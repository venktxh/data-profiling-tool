# Central configuration
# Set GEMINI_API_KEY as an environment variable to avoid checking in secrets.
API_KEY <- Sys.getenv("GEMINI_API_KEY", "YOUR_GEMINI_API_KEY")

DATA_PATH <- "data/dataset.csv"
OUTPUT_PATH <- "output/cleaned_data.csv"
