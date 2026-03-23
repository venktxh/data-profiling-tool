#' Profile data using summary and skimr
#'
#' @param data data.frame
#' @return invisible(NULL)
profile_data <- function(data) {
  if (!requireNamespace("skimr", quietly = TRUE)) {
    stop("Please install the 'skimr' package (install.packages('skimr'))")
  }

  cat("\n===== DATA SUMMARY =====\n")
  print(summary(data))

  cat("\n===== SKIM REPORT =====\n")
  skimr::skim(data)
}
