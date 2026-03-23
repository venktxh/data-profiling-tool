# Entry point for the data profiling & cleaning pipeline

# Load config
source("config.R")

# Load all modules
files <- list.files("R", full.names = TRUE)
lapply(files, source)

# Ensure data exists
if (!file.exists(DATA_PATH)) {
  message("Data not found at ", DATA_PATH, "; generating sample dataset...")
  source("R/generate_data.R")
}

data <- load_data(DATA_PATH)

# Optional: run a synthetic evaluation loop (calibration / reliability testing).
if (isTRUE(EVALUATE_MODE)) {
  source("R/evaluate.R")
  run_evaluation(api_key = API_KEY, output_path = EVAL_OUTPUT_PATH)
  cat("\n===== EVALUATION COMPLETED =====\n")
  quit(save = "no")
}

# Step 1: Profiling + anomaly detection (machine-readable)
cat("\n===== DATA PROFILE =====\n")
profile_data(data)
detect_report <- detect_issues(data)
issues <- detect_report$issues

# Step 2: Translate NL rules into executable rule specs, then validate
rule_specs <- translate_rules(DEFAULT_RULES_TEXT, schema = detect_report$schema, api_key = API_KEY)
baseline_validation <- validate_data(data, rule_specs)

# Step 3: LLM suggestions (structured transformation plan)
plan <- get_llm_transformation_plan(data, API_KEY, issues)

# Step 4: Cleaning (apply LLM plan or deterministic fallback)
cleaned_data <- clean_data(data, plan = plan, issues = issues)

# Step 5: Re-run detection + validation after cleaning
after_detect_report <- detect_issues(cleaned_data)
after_issues <- after_detect_report$issues
after_validation <- validate_data(cleaned_data, rule_specs)

# Step 6: Trust calibration / reliability scoring
reliability_score <- score_recommendations(
  baseline_validation = baseline_validation$evaluation,
  after_validation = after_validation$evaluation,
  baseline_detect = detect_report,
  after_detect = after_detect_report,
  plan = plan
)

# Step 7: Save output
dir.create("output", showWarnings = FALSE)
write.csv(cleaned_data, OUTPUT_PATH, row.names = FALSE)

cat("\n===== PROCESS COMPLETED =====\n")
cat("Reliability score: ", signif(reliability_score, 4), "\n")