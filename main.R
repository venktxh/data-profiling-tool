# Entry point for the data profiling & cleaning pipeline

# Load config
source("config.R")

# Load all modules
files <- list.files("R", full.names = TRUE)
invisible(lapply(files, source))

# Ensure data exists
if (!file.exists(DATA_PATH)) {
  message("Data not found at ", DATA_PATH, "; generating sample dataset...")
  source("R/generate_data.R")
}

# Load data
data <- load_data(DATA_PATH)

# Step 1: Profiling
profile_data(data)

# Step 2: Validation
validation_results <- validate_data(data)

# Step 3: LLM Suggestions
llm_output <- get_llm_suggestions(data, API_KEY, GEMINI_MODEL)

# Step 4: Cleaning
cleaned_data <- clean_data(data)

# Step 5: Scoring
score <- score_llm(llm_output)

# Step 6: Save output
dir.create("output", showWarnings = FALSE)
write.csv(cleaned_data, OUTPUT_PATH, row.names = FALSE)

cat("\n===== PROCESS COMPLETED =====\n")
