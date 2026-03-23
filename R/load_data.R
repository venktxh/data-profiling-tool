load_data <- function(path) {
  if (!file.exists(path)) {
    stop("Data file not found: ", path)
  }

  data <- read.csv(path, stringsAsFactors = FALSE)
  return(data)
}
