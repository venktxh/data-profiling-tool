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
