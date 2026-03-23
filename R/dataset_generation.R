#' Dataset generation utilities.
#'
#' - `generate_sample_dataset()` creates `data/dataset.csv` for the demo.
#' - `generate_corrupted_dataset()` creates synthetic datasets for evaluation.
generate_base_dataset <- function(n = 10000, seed = 42) {
  set.seed(seed)
  data <- data.frame(
    id = 1:n,
    age = sample(c(18:70, NA), n, replace = TRUE),
    salary = round(rnorm(n, mean = 50000, sd = 15000)),
    gender = sample(c("Male", "Female", "M", "F", NA), n, replace = TRUE),
    experience = sample(0:40, n, replace = TRUE)
  )

  outlier_idx <- sample(1:n, min(200, n))
  data$salary[outlier_idx] <- data$salary[outlier_idx] * 10
  data
}

generate_sample_dataset <- function(out_path = "data/dataset.csv", n = 10000, seed = 42) {
  data <- generate_base_dataset(n = n, seed = seed)
  dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)
  write.csv(data, out_path, row.names = FALSE)
  invisible(data)
}

apply_corruptions <- function(data, corruption = list()) {
  out <- data
  if (is.null(corruption) || length(corruption) == 0) return(out)

  # Missingness
  if (!is.null(corruption$missing_age_rate) && is.finite(corruption$missing_age_rate) && "age" %in% names(out)) {
    idx <- which(!is.na(out$age))
    k <- floor(length(idx) * corruption$missing_age_rate)
    if (k > 0) out$age[sample(idx, k)] <- NA
  }

  if (!is.null(corruption$missing_gender_rate) && is.finite(corruption$missing_gender_rate) && "gender" %in% names(out)) {
    idx <- which(!is.na(out$gender) & out$gender != "")
    k <- floor(length(idx) * corruption$missing_gender_rate)
    if (k > 0) out$gender[sample(idx, k)] <- NA
  }

  # Type mismatch for salary: store some salary values as character with some "unknown".
  if (!is.null(corruption$type_mismatch_salary_rate) && is.finite(corruption$type_mismatch_salary_rate) && "salary" %in% names(out)) {
    idx <- seq_len(nrow(out))
    k <- floor(length(idx) * corruption$type_mismatch_salary_rate)
    if (k > 0) {
      to_char_idx <- sample(idx, k)
      salary_chars <- as.character(out$salary)
      unknown_k <- floor(k * 0.2)
      if (unknown_k > 0) {
        salary_chars[sample(to_char_idx, unknown_k)] <- "unknown"
      }
      out$salary <- salary_chars
    }
  }

  # Outliers
  if (!is.null(corruption$outlier_salary_count) && is.finite(corruption$outlier_salary_count) && "salary" %in% names(out)) {
    outlier_n <- min(as.integer(corruption$outlier_salary_count), nrow(out))
    if (outlier_n > 0) {
      outlier_idx <- sample(seq_len(nrow(out)), outlier_n)
      multiplier <- if (!is.null(corruption$outlier_multiplier)) as.numeric(corruption$outlier_multiplier) else 10
      suppressWarnings(out$salary[outlier_idx] <- as.numeric(out$salary[outlier_idx]) * multiplier)
    }
  }

  out
}

generate_corrupted_dataset <- function(
  n = 10000,
  seed = 42,
  corruption = list(
    missing_age_rate = 0.1,
    missing_gender_rate = 0.05,
    type_mismatch_salary_rate = 0.1,
    outlier_salary_count = 200,
    outlier_multiplier = 10
  )
) {
  base <- generate_base_dataset(n = n, seed = seed)
  apply_corruptions(base, corruption = corruption)
}

