#' Apply an LLM-generated (or default) transformation plan to a dataset.
#'
#' Plan format:
#' - list(fixes = list(
#'     list(operation="impute_median", column="age"),
#'     list(operation="impute_constant", column="gender", value="Unknown"),
#'     list(operation="normalize_mapping", column="gender", mapping=c("M"="Male","F"="Female")),
#'     list(operation="cast_type", column="salary", target_type="numeric"),
#'     list(operation="clip_quantile", column="salary", q=0.99)
#'   ))
#'
#' @param data data.frame
#' @param plan list or NULL
#' @return data.frame
apply_transformations <- function(data, plan) {
  if (is.null(plan)) return(data)
  if (!is.list(plan)) stop("`plan` must be a list or NULL")

  fixes <- plan$fixes
  if (is.null(fixes) || length(fixes) == 0) return(data)

  if (!is.data.frame(data)) stop("`data` must be a data.frame")
  out <- data

  require_col <- function(col) {
    if (!(col %in% names(out))) {
      warning("Plan references missing column (skipping): ", col)
      return(FALSE)
    }
    TRUE
  }

  for (fix in fixes) {
    if (is.null(fix$operation)) next
    op <- as.character(fix$operation)

    if (op == "normalize_mapping") {
      col <- fix$column
      if (!require_col(col)) next
      mapping <- fix$mapping
      if (is.null(mapping) || length(mapping) == 0) next

      # mapping should be a named character vector: old -> new
      if (is.null(names(mapping))) {
        warning("normalize_mapping expects a named vector mapping for column=", col)
        next
      }
      x <- as.character(out[[col]])
      for (old in names(mapping)) {
        x[x == old] <- mapping[[old]]
      }
      out[[col]] <- x
    }

    if (op == "impute_median") {
      col <- fix$column
      if (!require_col(col)) next
      if (!is.numeric(out[[col]])) {
        suppressWarnings(out[[col]] <- as.numeric(out[[col]]))
      }
      med <- stats::median(out[[col]], na.rm = TRUE)
      out[[col]][is.na(out[[col]])] <- med
    }

    if (op == "impute_constant") {
      col <- fix$column
      if (!require_col(col)) next
      val <- fix$value
      out[[col]][is.na(out[[col]])] <- val
    }

    if (op == "cast_type") {
      col <- fix$column
      if (!require_col(col)) next
      target <- as.character(fix$target_type %||% "numeric")

      if (target %in% c("numeric", "double")) {
        suppressWarnings(out[[col]] <- as.numeric(out[[col]]))
      } else if (target %in% c("integer", "int")) {
        suppressWarnings(out[[col]] <- as.integer(out[[col]]))
      } else if (target %in% c("character", "string")) {
        out[[col]] <- as.character(out[[col]])
      } else {
        warning("Unknown cast_type target_type: ", target)
      }
    }

    if (op == "clip_quantile") {
      col <- fix$column
      if (!require_col(col)) next
      if (!is.numeric(out[[col]])) {
        suppressWarnings(out[[col]] <- as.numeric(out[[col]]))
      }
      q <- fix$q
      if (is.null(q) || !is.finite(q)) q <- 0.99
      qv <- stats::quantile(out[[col]], probs = q, na.rm = TRUE, names = FALSE)
      out[[col]] <- ifelse(is.na(out[[col]]), NA, pmin(out[[col]], qv))
    }
  }

  out
}

`%||%` <- function(a, b) if (!is.null(a)) a else b

#' Generate a deterministic fallback plan based on detected issues.
#'
#' This ensures the pipeline still works when LLM is disabled/unavailable.
#'
#' @param issues list of issue objects (from detect_issues())
#' @return list(plan)
generate_default_fix_plan <- function(issues) {
  fixes <- list()

  has_issue <- function(kind, column = NULL) {
    if (is.null(issues) || length(issues) == 0) return(FALSE)
    for (iss in issues) {
      if (identical(iss$kind, kind)) {
        if (is.null(column) || identical(iss$column, column)) return(TRUE)
      }
    }
    FALSE
  }

  # Always try to normalize gender if present.
  if (has_issue("missing", "gender") || has_issue("standardization", "gender") || (!is.null(issues))) {
    # Mapping is safe even if gender wasn't the issue; apply only if column exists.
    fixes[[length(fixes) + 1]] <- list(
      operation = "normalize_mapping",
      column = "gender",
      mapping = c("M" = "Male", "F" = "Female", "m" = "Male", "f" = "Female")
    )
  }

  # Missing imputations
  if (has_issue("missing", "age") || has_issue("missing", "Age")) {
    fixes[[length(fixes) + 1]] <- list(operation = "impute_median", column = "age")
  }
  if (has_issue("missing", "gender")) {
    fixes[[length(fixes) + 1]] <- list(operation = "impute_constant", column = "gender", value = "Unknown")
  }

  # Type mismatch numeric fixes
  if (has_issue("type_mismatch", "salary")) {
    fixes[[length(fixes) + 1]] <- list(operation = "cast_type", column = "salary", target_type = "numeric")
  }
  if (has_issue("type_mismatch", "age")) {
    fixes[[length(fixes) + 1]] <- list(operation = "cast_type", column = "age", target_type = "numeric")
  }

  # Outlier clipping (winsorize)
  if (has_issue("outlier", "salary")) {
    fixes[[length(fixes) + 1]] <- list(operation = "clip_quantile", column = "salary", q = 0.99)
  }

  if (length(fixes) == 0) return(NULL)
  list(fixes = fixes)
}

