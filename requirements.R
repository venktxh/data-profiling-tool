packages <- c(
  "dotenv",
  "httr",
  "jsonlite",
  "skimr",
  "validate"
)

installed <- rownames(installed.packages())
missing <- setdiff(packages, installed)

if (length(missing) > 0) {
  install.packages(missing, repos = "https://cloud.r-project.org")
}

cat("Installed packages checked:", paste(packages, collapse = ", "), "\n")
