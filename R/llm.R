#' Get suggestions from a Gemini-style LLM (via Google Generative Language API)
#'
#' @param data data.frame
#' @param api_key string
#' @param model string
#' @return character LLM output
get_llm_suggestions <- function(data, api_key, model = "gemini-1.5-flash") {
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

  model_path <- if (startsWith(model, "models/")) model else paste0("models/", model)

  response <- tryCatch(
    httr::POST(
      url = paste0(
        "https://generativelanguage.googleapis.com/v1beta/models/",
        sub("^models/", "", model_path),
        ":generateContent?key=",
        api_key
      ),
      body = jsonlite::toJSON(list(
        contents = list(
          list(parts = list(
            list(text = prompt)
          ))
        )
      ), auto_unbox = TRUE),
      encode = "json",
      httr::content_type_json()
    ),
    error = function(e) {
      return(structure(list(message = conditionMessage(e)), class = "llm_request_error"))
    }
  )

  if (inherits(response, "llm_request_error")) {
    output <- paste("[ERROR] LLM request failed:", response$message)
  } else {
    result <- httr::content(response, "parsed", simplifyVector = FALSE)

    if (httr::status_code(response) >= 300) {
      api_message <- tryCatch(
        result$error$message,
        error = function(e) NULL
      )

      if (is.null(api_message) || identical(api_message, "")) {
        api_message <- paste("HTTP", httr::status_code(response))
      }

      output <- paste("[ERROR] Gemini API returned:", api_message)
    } else {
      output <- tryCatch(
        {
          parts <- result$candidates[[1]]$content$parts
          text_parts <- vapply(parts, function(part) {
            if (is.null(part$text)) "" else part$text
          }, character(1))
          combined <- paste(text_parts[nzchar(text_parts)], collapse = "\n")

          if (!nzchar(combined)) {
            "[ERROR] Gemini returned an empty response."
          } else {
            combined
          }
        },
        error = function(e) {
          paste("[ERROR] Unexpected response format from LLM:", conditionMessage(e))
        }
      )
    }
  }

  cat("\n===== LLM SUGGESTIONS =====\n")
  cat(output, "\n")

  return(output)
}
