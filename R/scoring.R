#' Score LLM output for basic relevance indicators
#'
#' @param llm_output character
#' @return numeric between 0 and 1
score_llm <- function(llm_output) {
  if (length(llm_output) == 0 || is.null(llm_output) || all(is.na(llm_output))) {
    llm_output <- ""
  }

  llm_output <- paste(llm_output, collapse = " ")
  score <- 0

  if (grepl("missing", llm_output, ignore.case = TRUE)) score <- score + 1
  if (grepl("outlier", llm_output, ignore.case = TRUE)) score <- score + 1
  if (grepl("type", llm_output, ignore.case = TRUE)) score <- score + 1

  final_score <- score / 3

  cat("\n===== LLM RELIABILITY SCORE =====\n")
  print(final_score)

  return(final_score)
}
