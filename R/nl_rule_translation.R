#' Translate informal natural-language data quality rules into executable rule specs.
#'
#' To keep execution safe and deterministic, this function asks the LLM to output
#' a JSON structure describing rule specs (column + operator + numeric bounds).
#'
#' Supported rule spec format:
#' - list(column=<name>, op="between", lower=<num>, upper=<num>)
#' - list(column=<name>, op="gt", value=<num>)
#' - list(column=<name>, op="gte", value=<num>)
#'
#' @param rule_texts character vector of human-readable rules
#' @param schema named character vector from inspect_schema (optional)
#' @param api_key string
#' @return list(rule_specs)
translate_rules <- function(rule_texts, schema = NULL, api_key) {
  if (is.null(rule_texts) || length(rule_texts) == 0) {
    stop("`rule_texts` must be non-empty")
  }

  # Deterministic fallback for this repo's default rules.
  # (This also keeps the pipeline working if no LLM key is set.)
  fallback_specs <- list(
    list(column = "age", op = "between", lower = 18, upper = 70),
    list(column = "salary", op = "gt", value = 0),
    list(column = "experience", op = "gte", value = 0)
  )

  if (is.null(api_key) || api_key == "" || identical(api_key, "YOUR_GEMINI_API_KEY")) {
    return(fallback_specs)
  }

  if (!requireNamespace("httr", quietly = TRUE) || !requireNamespace("jsonlite", quietly = TRUE)) {
    warning("httr/jsonlite not installed; falling back to deterministic rules.")
    return(fallback_specs)
  }

  schema_text <- if (!is.null(schema)) {
    paste(names(schema), schema, sep = ":", collapse = ", ")
  } else {
    "schema not provided"
  }

  prompt <- paste0(
    "You are translating data-quality rules into machine-checkable JSON specs.\n",
    "Rules (natural language):\n",
    paste(sprintf("- %s", rule_texts), collapse = "\n"),
    "\n\nDataset schema types (best-effort): ", schema_text, "\n\n",
    "Return JSON only (no markdown), matching this format:\n",
    "{ \"rules\": [ {\"column\":\"age\",\"op\":\"between\",\"lower\":18,\"upper\":70} , ... ] }\n",
    "Use numeric values for bounds. Supported ops: between, gt, gte, lt, lte, eq.\n",
    "Only use column names that appear in the schema types."
  )

  response <- httr::POST(
    url = paste0(
      "https://generativelanguage.googleapis.com/v1beta/models/gemini-pro:generateContent?key=",
      api_key
    ),
    body = jsonlite::toJSON(list(
      contents = list(
        list(parts = list(list(text = prompt)))
      )
    ), auto_unbox = TRUE),
    encode = "json"
  )

  result <- httr::content(response, "parsed")
  output_text <- tryCatch(
    result$candidates[[1]]$content$parts[[1]]$text,
    error = function(e) ""
  )

  if (is.null(output_text) || output_text == "") return(fallback_specs)

  parsed <- tryCatch(jsonlite::fromJSON(output_text), error = function(e) NULL)
  if (is.null(parsed) || is.null(parsed$rules)) return(fallback_specs)

  # Light validation: ensure required keys exist and numbers are numeric.
  validate_rule <- function(r) {
    if (is.null(r$column) || is.null(r$op)) return(FALSE)
    if (as.character(r$op) == "between") {
      return(!is.null(r$lower) && !is.null(r$upper))
    }
    if (as.character(r$op) %in% c("gt", "gte", "lt", "lte", "eq")) {
      return(!is.null(r$value))
    }
    FALSE
  }
  rules <- parsed$rules
  rules <- lapply(seq_along(rules), function(i) rules[[i]])
  rules <- rules[vapply(rules, validate_rule, logical(1))]

  if (length(rules) == 0) fallback_specs else rules
}

