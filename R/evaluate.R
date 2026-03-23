#' Run a synthetic evaluation loop to test recommendation reliability.
#'
#' This acts as a calibration/evaluation harness:
#' - generate corrupted datasets
#' - run detectors + rule validation
#' - generate/apply transformation plan (LLM if available, else default)
#' - re-run detectors + rule validation
#' - score effectiveness
#'
#' @param api_key string (GEMINI_API_KEY)
#' @param output_path path to write `eval_results.csv`
run_evaluation <- function(api_key, output_path = "output/eval_results.csv") {
  dir.create(dirname(output_path), showWarnings = FALSE, recursive = TRUE)

  scenarios <- list(
    list(name = "missing_only", corruption = list(missing_age_rate = 0.15, missing_gender_rate = 0.1, type_mismatch_salary_rate = 0, outlier_salary_count = 0)),
    list(name = "type_mismatch_only", corruption = list(missing_age_rate = 0, missing_gender_rate = 0, type_mismatch_salary_rate = 0.25, outlier_salary_count = 0)),
    list(name = "outliers_only", corruption = list(missing_age_rate = 0, missing_gender_rate = 0, type_mismatch_salary_rate = 0, outlier_salary_count = 250, outlier_multiplier = 12)),
    list(name = "mixed", corruption = list(missing_age_rate = 0.1, missing_gender_rate = 0.05, type_mismatch_salary_rate = 0.12, outlier_salary_count = 200, outlier_multiplier = 10))
  )

  results <- list()

  for (s in scenarios) {
    cat("\n===== EVAL SCENARIO: ", s$name, " =====\n")
    data <- generate_corrupted_dataset(
      n = 5000,
      seed = 42,
      corruption = s$corruption
    )

    baseline_detect <- detect_issues(data)
    rule_specs <- translate_rules(DEFAULT_RULES_TEXT, schema = baseline_detect$schema, api_key = api_key)
    baseline_validation_out <- validate_data(data, rule_specs)
    baseline_validation <- baseline_validation_out$evaluation

    plan <- get_llm_transformation_plan(data, api_key, baseline_detect$issues)
    cleaned <- clean_data(data, plan = plan, issues = baseline_detect$issues)

    after_detect <- detect_issues(cleaned)
    after_validation_out <- validate_data(cleaned, rule_specs)
    after_validation <- after_validation_out$evaluation

    reliability <- score_recommendations(
      baseline_validation = baseline_validation,
      after_validation = after_validation,
      baseline_detect = baseline_detect,
      after_detect = after_detect,
      plan = plan
    )

    results[[length(results) + 1]] <- data.frame(
      scenario = s$name,
      baseline_row_pass_rate = baseline_validation$row_pass_rate,
      after_row_pass_rate = after_validation$row_pass_rate,
      baseline_violation_rate = baseline_validation$violation_rate,
      after_violation_rate = after_validation$violation_rate,
      baseline_issue_severity = compute_issue_severity(baseline_detect$issues),
      after_issue_severity = compute_issue_severity(after_detect$issues),
      reliability_score = reliability
    )
  }

  results_df <- do.call(rbind, results)
  utils::write.csv(results_df, output_path, row.names = FALSE)
  cat("\nWrote evaluation results to: ", output_path, "\n")
  invisible(results_df)
}

