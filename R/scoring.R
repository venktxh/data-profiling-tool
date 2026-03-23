#' Compute an effectiveness-based reliability score for LLM recommendations.
#'
#' The score measures improvement across:
#' - constraint violations (rule-based)
#' - detected issue severities (statistical detectors)
#'
#' @param baseline_validation list from validate_data()$evaluation
#' @param after_validation list from validate_data()$evaluation
#' @param baseline_detect list from detect_issues()
#' @param after_detect list from detect_issues()
#' @param plan list or NULL
#' @return numeric in [0, 1]
score_recommendations <- function(
  baseline_validation,
  after_validation,
  baseline_detect,
  after_detect,
  plan
) {
  # Rule improvement: lower violation_rate is better.
  base_violation <- as.numeric(baseline_validation$violation_rate %||% 0)
  after_violation <- as.numeric(after_validation$violation_rate %||% base_violation)
  denom <- max(base_violation, 1e-9)
  rule_improvement <- (base_violation - after_violation) / denom
  rule_improvement <- max(0, min(1, rule_improvement))

  # Issue improvement: average severity of detected issues.
  base_issue_sev <- compute_issue_severity(baseline_detect$issues %||% list())
  after_issue_sev <- compute_issue_severity(after_detect$issues %||% list())
  denom2 <- max(base_issue_sev, 1e-9)
  issue_improvement <- (base_issue_sev - after_issue_sev) / denom2
  issue_improvement <- max(0, min(1, issue_improvement))

  # If no plan was provided, reliability should be low.
  plan_bonus <- if (is.null(plan) || is.null(plan$fixes) || length(plan$fixes) == 0) 0 else 1

  score <- 0.7 * rule_improvement + 0.3 * issue_improvement
  score <- score * plan_bonus

  cat("\n===== LLM RECOMMENDATION RELIABILITY =====\n")
  cat("rule_improvement=", signif(rule_improvement, 4), "\n")
  cat("issue_improvement=", signif(issue_improvement, 4), "\n")
  cat("final_score=", signif(score, 4), "\n")

  as.numeric(score)
}

`%||%` <- function(a, b) if (!is.null(a)) a else b
