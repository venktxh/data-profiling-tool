#' Clean the dataset with either an LLM plan or deterministic defaults.
#'
#' @param data data.frame
#' @param plan list or NULL (output of get_llm_transformation_plan())
#' @param issues list of issue objects (output of detect_issues())
#' @return cleaned data.frame
clean_data <- function(data, plan = NULL, issues = NULL) {
  cat("\n===== CLEANING DATA =====\n")

  if (is.null(issues)) {
    issues <- detect_issues(data)$issues
  }
  if (is.null(plan)) {
    plan <- generate_default_fix_plan(issues)
  }

  cleaned <- apply_transformations(data, plan)
  cleaned
}
