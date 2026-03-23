#' Inspect dataset schema and detect common data quality issues.
#'
#' Output is designed to feed a (potentially) LLM-assisted cleaning pipeline:
#' - issues have stable `id` values
#' - each issue has a numeric `severity` score in [0, 1]
#'
#' @param data data.frame
#' @return list(schema, issues)
inspect_schema <- function(data) {
  if (!is.data.frame(data)) stop("`data` must be a data.frame")

  cols <- names(data)
  infer_col_type <- function(x) {
    # Handle all-NA vectors: treat as character.
    if (all(is.na(x))) return("all_na")

    if (is.numeric(x) || is.integer(x)) return("numeric")
    if (is.logical(x)) return("logical")
    if (inherits(x, "Date")) return("date")

    if (is.character(x) || is.factor(x)) {
      # Try numeric conversion on non-missing values.
      xx <- as.character(x)
      non_na <- xx[!is.na(xx) & xx != ""]
      if (length(non_na) == 0) return("character")

      suppressWarnings(num <- as.numeric(non_na))
      parse_success_rate <- mean(!is.na(num))

      if (parse_success_rate >= 0.95) return("numeric_string")
      return("categorical_string")
    }

    # Fallback
    "other"
  }

  schema <- lapply(data, infer_col_type)
  schema <- unlist(schema)
  names(schema) <- cols

  list(schema = schema)
}

compute_missing_rate <- function(x) {
  # Treat "" as missing for character vectors (common CSV artifact).
  if (is.character(x) || is.factor(x)) {
    x <- as.character(x)
    return(mean(is.na(x) | x == "", na.rm = FALSE))
  }
  mean(is.na(x), na.rm = FALSE)
}

detect_numeric_outliers <- function(x) {
  # Robust outliers via IQR rule.
  # Returns list(count, total, upper_bound)
  x <- x[!is.na(x)]
  if (length(x) < 10) {
    return(list(count = 0L, total = 0L, upper_bound = NA_real_, method = "iqr"))
  }

  q1 <- stats::quantile(x, 0.25, na.rm = TRUE, names = FALSE)
  q3 <- stats::quantile(x, 0.75, na.rm = TRUE, names = FALSE)
  iqr <- q3 - q1
  if (iqr <= 0) {
    return(list(count = 0L, total = length(x), upper_bound = q3, method = "iqr"))
  }

  upper <- q3 + 1.5 * iqr
  outliers <- sum(x > upper, na.rm = TRUE)
  list(count = outliers, total = length(x), upper_bound = upper, method = "iqr")
}

detect_categorical_imbalance <- function(x) {
  # Flag if a single level dominates.
  if (is.factor(x)) x <- as.character(x)
  if (is.null(x)) return(NULL)
  non_na <- x[!is.na(x) & x != ""]
  if (length(non_na) < 10) return(NULL)

  tab <- sort(table(non_na), decreasing = TRUE)
  top_prop <- as.numeric(tab[1] / sum(tab))
  list(top_prop = top_prop, levels = length(tab))
}

detect_issues <- function(data) {
  schema <- inspect_schema(data)$schema
  issues <- list()

  add_issue <- function(id, kind, column, severity, details) {
    issues[[length(issues) + 1]] <<- list(
      id = id,
      kind = kind,
      column = column,
      severity = max(0, min(1, as.numeric(severity))),
      details = details
    )
  }

  for (col in names(schema)) {
    x <- data[[col]]
    miss_rate <- compute_missing_rate(x)
    if (miss_rate > 0) {
      # Scale severity: 0 -> 0, 50% missing -> ~1
      add_issue(
        id = paste0("missing_", col),
        kind = "missing",
        column = col,
        severity = miss_rate / 0.5,
        details = paste0("missing_rate=", signif(miss_rate, 4))
      )
    }

    col_type <- schema[[col]]

    # Type mismatch style issue: numeric-looking values in a character vector.
    if (col_type == "numeric_string") {
      add_issue(
        id = paste0("type_mismatch_numeric_", col),
        kind = "type_mismatch",
        column = col,
        severity = 0.6,
        details = "Column looks numeric but is stored as character/factor (numeric_string)."
      )
    }

    # Numeric distribution anomaly
    if (col_type == "numeric" && is.numeric(x)) {
      out <- detect_numeric_outliers(x)
      if (out$total > 0) {
        outlier_rate <- out$count / out$total
        if (outlier_rate > 0) {
          add_issue(
            id = paste0("outlier_upper_", col),
            kind = "outlier",
            column = col,
            severity = min(1, outlier_rate / 0.05),
            details = paste0("outlier_count=", out$count, "/", out$total, ", upper_bound=", signif(out$upper_bound, 4))
          )
        }
      }
    }

    # Categorical imbalance
    if (col_type %in% c("categorical_string", "other") && (is.character(x) || is.factor(x))) {
      imb <- detect_categorical_imbalance(x)
      if (!is.null(imb) && imb$levels >= 2 && imb$top_prop >= 0.95) {
        add_issue(
          id = paste0("categorical_imbalance_", col),
          kind = "distribution_imbalance",
          column = col,
          severity = min(1, (imb$top_prop - 0.95) / 0.05),
          details = paste0("top_category_prop=", signif(imb$top_prop, 4), ", levels=", imb$levels)
        )
      }
    }
  }

  # Special-case: gender normalization heuristics if present.
  if ("gender" %in% names(data)) {
    gender <- as.character(data$gender)
    known_codes <- c("M", "F", "Male", "Female")
    present_known <- unique(gender[!is.na(gender) & gender != "" & gender %in% known_codes])
    if (length(present_known) > 0) {
      # If we see codes M/F alongside full labels (or instead), flag.
      if (any(gender %in% c("M", "F")) && any(gender %in% c("Male", "Female"))) {
        add_issue(
          id = "gender_standardization",
          kind = "standardization",
          column = "gender",
          severity = 0.4,
          details = "Gender contains mixed representations (e.g., M/F and Male/Female)."
        )
      }
    }
  }

  list(schema = schema, issues = issues)
}

issues_to_short_text <- function(issues, max_issues = 12) {
  if (is.null(issues) || length(issues) == 0) return("No issues detected.")
  if (length(issues) > max_issues) issues <- issues[1:max_issues]
  vapply <- function(x) {
    paste0(
      "[", x$id, "] kind=", x$kind,
      ", column=", x$column,
      ", severity=", signif(x$severity, 3),
      ", details=", x$details
    )
  }
  paste(vapply(issues[[1]]), collapse = "\n")
}

compute_issue_severity <- function(issues) {
  if (is.null(issues) || length(issues) == 0) return(0)
  mean(sapply(issues, function(i) as.numeric(i$severity)), na.rm = TRUE)
}

