#' Clean the dataset with basic heuristics
#'
#' @param data data.frame
#' @return cleaned data.frame
clean_data <- function(data) {
  cat("\n===== CLEANING DATA =====\n")

  # Fix gender labels
  data$gender <- ifelse(data$gender == "M", "Male",
                 ifelse(data$gender == "F", "Female", data$gender))

  # Fill missing age
  if ("age" %in% names(data)) {
    data$age[is.na(data$age)] <- median(data$age, na.rm = TRUE)
  }

  # Fill missing gender
  if ("gender" %in% names(data)) {
    data$gender[is.na(data$gender)] <- "Unknown"
  }

  # Remove salary outliers
  if ("salary" %in% names(data)) {
    upper_limit <- stats::quantile(data$salary, 0.99, na.rm = TRUE)
    data <- data[data$salary < upper_limit, ]
  }

  return(data)
}
