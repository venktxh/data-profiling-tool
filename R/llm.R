#' Get suggestions from a Gemini-style LLM (via Google Generative Language API)
#'
#' @param data data.frame
#' @param api_key string
#' @return character LLM output
get_llm_suggestions <- function(data, api_key) {
  if (is.null(api_key) || api_key == "" || api_key == "YOUR_GEMINI_API_KEY") {
    msg <- "[SKIPPED] API key not set; LLM suggestions are disabled. Set GEMINI_API_KEY env var."
    cat("\n===== LLM SUGGESTIONS =====\n")
    cat(msg, "\n")
    return(msg)
  }

  if (!requireNamespace("httr", quietly = TRUE) || !requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Please install the 'httr' and 'jsonlite' packages.")
  }

  summary_text <- paste(capture.output(summary(data)), collapse = "\n")

  prompt <- paste(
    "You are a data cleaning assistant.",
    "Analyze this dataset summary and suggest cleaning steps:",
    summary_text
  )

  response <- httr::POST(
    url = paste0(
      "https://generativelanguage.googleapis.com/v1beta/models/gemini-pro:generateContent?key=",
      api_key
    ),
    body = jsonlite::toJSON(list(
      contents = list(
        list(parts = list(
          list(text = prompt)
        ))
      )
    ), auto_unbox = TRUE),
    encode = "json"
  )

  result <- httr::content(response, "parsed")

  output <- tryCatch(
    result$candidates[[1]]$content$parts[[1]]$text,
    error = function(e) {
      warning("Unexpected response format from LLM: ", conditionMessage(e))
      return("")
    }
  )

  cat("\n===== LLM SUGGESTIONS =====\n")
  cat(output, "\n")

  return(output)
}

summarize_issues_for_llm <- function(issues, max_issues = 12) {
  if (is.null(issues) || length(issues) == 0) return("No issues detected.")
  issues_to_short_text(issues, max_issues = max_issues)
}

get_llm_transformation_plan <- function(data, api_key, issues, max_fixes = 6) {
  if (is.null(api_key) || api_key == "" || identical(api_key, "YOUR_GEMINI_API_KEY")) {
    cat("\n===== LLM PLAN [SKIPPED] =====\n")
    cat("API key not set; using default deterministic cleaning.\n")
    return(NULL)
  }

  if (!requireNamespace("httr", quietly = TRUE) || !requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Please install the 'httr' and 'jsonlite' packages.")
  }

  allowed_ops <- c("normalize_mapping", "impute_median", "impute_constant", "cast_type", "clip_quantile")
  allowed_cols <- names(data)
  issues_text <- summarize_issues_for_llm(issues, max_issues = 12)

  prompt <- paste0(
    "You are an expert data-cleaning assistant.\n",
    "You will be given a dataset and a list of detected issues.\n",
    "Your task is to output a JSON transformation plan that fixes the issues.\n\n",
    "Allowed operations (must match exactly):\n",
    paste(sprintf("- %s", allowed_ops), collapse = "\n"),
    "\n\nOperation schemas:\n",
    "- normalize_mapping: {operation, column, mapping: {\"old\":\"new\", ...}}\n",
    "- impute_median: {operation, column}\n",
    "- impute_constant: {operation, column, value}\n",
    "- cast_type: {operation, column, target_type: \"numeric\"}\n",
    "- clip_quantile: {operation, column, q}\n\n",
    "Dataset columns: ", paste(allowed_cols, collapse = ", "), "\n\n",
    "Detected issues summary (IDs help you pick targets):\n",
    issues_text,
    "\n\nReturn JSON only (no markdown) in the format:\n",
    "{ \"fixes\": [ {\"operation\":\"clip_quantile\",\"column\":\"salary\",\"q\":0.99}, ... ] }\n",
    "Only include fixes that are safe and deterministic.\n",
    "Limit to at most ", max_fixes, " fixes.\n"
  )

  response <- httr::POST(
    url = paste0(
      "https://generativelanguage.googleapis.com/v1beta/models/gemini-pro:generateContent?key=",
      api_key
    ),
    body = jsonlite::toJSON(list(
      contents = list(
        list(parts = list(
          list(text = prompt)
        ))
      )
    ), auto_unbox = TRUE),
    encode = "json"
  )

  result <- httr::content(response, "parsed")
  output_text <- tryCatch(
    result$candidates[[1]]$content$parts[[1]]$text,
    error = function(e) ""
  )

  if (is.null(output_text) || output_text == "") return(NULL)

  parsed <- tryCatch(jsonlite::fromJSON(output_text), error = function(e) NULL)
  if (is.null(parsed) || is.null(parsed$fixes)) return(NULL)

  fixes <- parsed$fixes
  if (!is.list(fixes)) return(NULL)

  # Normalize to list-of-lists.
  if (length(fixes) == 0) return(NULL)
  if (!is.null(fixes$operation)) {
    fixes <- list(fixes)
  }

  # Filter to allowed operations and known columns.
  filtered <- list()
  for (i in seq_along(fixes)) {
    f <- fixes[[i]]
    if (is.null(f$operation)) next
    op <- as.character(f$operation)
    if (!(op %in% allowed_ops)) next
    if (!is.null(f$column) && !(as.character(f$column) %in% allowed_cols)) next
    filtered[[length(filtered) + 1]] <- f
    if (length(filtered) >= max_fixes) break
  }

  if (length(filtered) == 0) return(NULL)

  plan <- list(fixes = filtered)
  cat("\n===== LLM PLAN =====\n")
  cat(jsonlite::toJSON(plan, auto_unbox = TRUE), "\n")
  plan
}
