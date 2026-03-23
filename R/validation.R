#' Validate basic dataset rules using validate package
#'
#' @param data data.frame
#' @return validate_results
validate_data <- function(data) {
  if (!requireNamespace("validate", quietly = TRUE)) {
    stop("Please install the 'validate' package (install.packages('validate'))")
  }

  rules <- validate::validator(
    age >= 18 & age <= 70,
    salary > 0,
    experience >= 0
  )

  results <- validate::confront(data, rules)

  cat("\n===== VALIDATION RESULTS =====\n")
  print(summary(results))

  return(results)
}
