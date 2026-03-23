# Central configuration
# Set GEMINI_API_KEY as an environment variable to avoid checking in secrets.
API_KEY <- Sys.getenv("GEMINI_API_KEY", "YOUR_GEMINI_API_KEY")

DATA_PATH <- "data/dataset.csv"
OUTPUT_PATH <- "output/cleaned_data.csv"

# Natural-language rules used for NL->executable rule spec translation.
# If GEMINI_API_KEY is not set, the translator falls back to deterministic specs.
DEFAULT_RULES_TEXT <- c(
  "age must be between 18 and 70",
  "salary must be greater than 0",
  "experience must be greater than or equal to 0"
)

# If TRUE, run the synthetic evaluation loop instead of the single pipeline.
EVALUATE_MODE <- FALSE
EVAL_OUTPUT_PATH <- "output/eval_results.csv"
