rule_spec_to_expr <- function(rule_spec) {
  # Build a validate-style expression as a language object.
  col <- as.character(rule_spec$column)
  op <- as.character(rule_spec$op)

  if (!(op %in% c("between", "gt", "gte", "lt", "lte", "eq"))) {
    stop("Unsupported rule op: ", op)
  }
  if (!(col %in% names(rule_spec$data_columns %||% character(0)))) {
    # (best-effort check; if schema-based enforcement is desired, do it upstream)
  }

  if (op == "between") {
    lower <- rule_spec$lower
    upper <- rule_spec$upper
    parse(text = paste0(col, " >= ", lower, " & ", col, " <= ", upper))[[1]]
  } else if (op == "gt") {
    parse(text = paste0(col, " > ", rule_spec$value))[[1]]
  } else if (op == "gte") {
    parse(text = paste0(col, " >= ", rule_spec$value))[[1]]
  } else if (op == "lt") {
    parse(text = paste0(col, " < ", rule_spec$value))[[1]]
  } else if (op == "lte") {
    parse(text = paste0(col, " <= ", rule_spec$value))[[1]]
  } else if (op == "eq") {
    parse(text = paste0(col, " == ", rule_spec$value))[[1]]
  } else {
    stop("Unsupported rule op: ", op)
  }
}

`%||%` <- function(a, b) if (!is.null(a)) a else b

evaluate_rule_specs <- function(data, rule_specs) {
  if (is.null(rule_specs) || length(rule_specs) == 0) {
    stop("`rule_specs` must be non-empty")
  }
  if (!is.data.frame(data)) stop("`data` must be a data.frame")

  rule_results <- lapply(seq_along(rule_specs), function(i) {
    spec <- rule_specs[[i]]
    col <- as.character(spec$column)
    op <- as.character(spec$op)

    if (!(col %in% names(data))) {
      return(data.frame(
        rule_index = i,
        column = col,
        op = op,
        n_non_missing = 0,
        n_violations = NA_integer_,
        violation_rate = NA_real_
      ))
    }

    x <- data[[col]]
    # Cast to numeric for numeric constraints. If conversion fails, NA means violation.
    suppressWarnings(x_num <- as.numeric(x))

    non_missing <- !is.na(x_num)
    n_non_missing <- sum(non_missing)
    if (n_non_missing == 0) {
      return(data.frame(
        rule_index = i,
        column = col,
        op = op,
        n_non_missing = 0,
        n_violations = 0L,
        violation_rate = 0
      ))
    }

    cond <- rep(FALSE, length(x_num))
    if (op == "between") {
      cond <- (x_num >= spec$lower) & (x_num <= spec$upper) & non_missing
    } else if (op == "gt") {
      cond <- (x_num > spec$value) & non_missing
    } else if (op == "gte") {
      cond <- (x_num >= spec$value) & non_missing
    } else if (op == "lt") {
      cond <- (x_num < spec$value) & non_missing
    } else if (op == "lte") {
      cond <- (x_num <= spec$value) & non_missing
    } else if (op == "eq") {
      cond <- (x_num == spec$value) & non_missing
    } else {
      stop("Unsupported rule op: ", op)
    }

    n_violations <- sum(!cond & non_missing)
    violation_rate <- if (n_non_missing > 0) n_violations / n_non_missing else NA_real_

    data.frame(
      rule_index = i,
      column = col,
      op = op,
      n_non_missing = n_non_missing,
      n_violations = n_violations,
      violation_rate = violation_rate
    )
  })

  rule_results <- do.call(rbind, rule_results)

  # Overall: row passes only if all rules pass (missing => failure)
  pass_mat <- lapply(seq_along(rule_specs), function(i) {
    spec <- rule_specs[[i]]
    col <- as.character(spec$column)
    op <- as.character(spec$op)
    x <- data[[col]]
    suppressWarnings(x_num <- as.numeric(x))
    non_missing <- !is.na(x_num)

    if (op == "between") {
      (x_num >= spec$lower) & (x_num <= spec$upper) & non_missing
    } else if (op == "gt") {
      (x_num > spec$value) & non_missing
    } else if (op == "gte") {
      (x_num >= spec$value) & non_missing
    } else if (op == "lt") {
      (x_num < spec$value) & non_missing
    } else if (op == "lte") {
      (x_num <= spec$value) & non_missing
    } else if (op == "eq") {
      (x_num == spec$value) & non_missing
    } else {
      stop("Unsupported rule op: ", op)
    }
  })
  pass_mat <- do.call(cbind, pass_mat)
  row_pass <- apply(pass_mat, 1, all)

  list(
    rule_results = rule_results,
    row_pass_rate = mean(row_pass, na.rm = TRUE),
    violation_rate = 1 - mean(row_pass, na.rm = TRUE)
  )
}

#' Validate dataset rules using either validate::confront (if available) and/or spec-based evaluation.
#'
#' @param data data.frame
#' @param rule_specs list of rule specs (see nl_rule_translation.R)
#' @return list(evaluation, validate_results)
validate_data <- function(data, rule_specs) {
  if (missing(rule_specs) || is.null(rule_specs)) {
    stop("`rule_specs` must be provided (use translate_rules() for NL->spec).")
  }

  evaluation <- evaluate_rule_specs(data, rule_specs)

  # Optional validate::confront for human-readable detail (best-effort).
  validate_results <- NULL
  if (requireNamespace("validate", quietly = TRUE)) {
    validate_results <- tryCatch({
      exprs <- lapply(rule_specs, function(spec) rule_spec_to_expr(spec))
      rules <- do.call(validate::validator, as.list(exprs))
      validate::confront(data, rules)
    }, error = function(e) NULL)

    if (!is.null(validate_results)) {
      cat("\n===== VALIDATION RESULTS =====\n")
      print(summary(validate_results))
    }
  }

  if (is.null(validate_results)) {
    cat("\n===== VALIDATION (SPEC-BASED) RESULTS =====\n")
    print(evaluation$rule_results)
  }

  evaluation_out <- list(
    evaluation = evaluation,
    validate_results = validate_results
  )

  evaluation_out
}
