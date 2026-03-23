# Generate datasets for this demo (used both for the sample CSV and evaluation scenarios).

if (FALSE) {
set.seed(42)

n <- 10000

data <- data.frame(
  id = 1:n,
  age = sample(c(18:70, NA), n, replace = TRUE),
  salary = round(rnorm(n, mean = 50000, sd = 15000)),
  gender = sample(c("Male", "Female", "M", "F", NA), n, replace = TRUE),
  experience = sample(0:40, n, replace = TRUE)
)

# Introduce some extreme outliers
outlier_idx <- sample(1:n, 200)
data$salary[outlier_idx] <- data$salary[outlier_idx] * 10

write.csv(data, "data/dataset.csv", row.names = FALSE)
}