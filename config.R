# Central configuration
# Load values from .env when available.
if (file.exists(".env")) {
  if (!requireNamespace("dotenv", quietly = TRUE)) {
    warning("'.env' file found but the 'dotenv' package is not installed.")
  } else {
    dotenv::load_dot_env(file = ".env")
  }
}

# Set GEMINI_API_KEY as an environment variable to avoid checking in secrets.
API_KEY <- Sys.getenv("GEMINI_API_KEY", unset = "")
GEMINI_MODEL <- Sys.getenv("GEMINI_MODEL", unset = "gemini-1.5-flash")

DATA_PATH <- "data/dataset.csv"
OUTPUT_PATH <- "output/cleaned_data.csv"
