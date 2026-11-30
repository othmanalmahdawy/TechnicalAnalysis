# Linear Regression (linreg)
# Calculates the slope, intercept, and fitted values for the selected source range.

linreg <- function(regressionSource, regressionLength, regressionOffset) {
  n <- length(regressionSource)

  if (!is.numeric(regressionSource) || n == 0) {
    stop("regressionSource must be a non-empty numeric vector")
  }
  if (length(regressionLength) != 1 || is.na(regressionLength) ||
      regressionLength < 1 || regressionLength > n ||
      regressionLength != as.integer(regressionLength)) {
    stop("regressionLength cannot be greater than the number of elements in regressionSource")
  }
  if (length(regressionOffset) != 1 || is.na(regressionOffset) ||
      regressionOffset < 0 || regressionOffset != as.integer(regressionOffset)) {
    stop("regressionOffset must be a non-negative integer")
  }
  if (regressionOffset >= regressionLength) {
    stop("regressionOffset must be less than regressionLength")
  }

  regressionLength <- as.integer(regressionLength)
  regressionOffset <- as.integer(regressionOffset)

  start_index <- max(1, n - regressionLength + regressionOffset)
  end_index <- min(n, n - regressionOffset)
  source_subset <- regressionSource[start_index:end_index]

  index_values <- seq_along(source_subset)
  sum_index <- sum(index_values)
  sum_source <- sum(source_subset)
  mean_index <- sum_index / length(index_values)
  mean_source <- sum_source / length(source_subset)

  numerator <- sum((index_values - mean_index) *
                     (source_subset - mean_source))
  denominator <- sum((index_values - mean_index)^2)

  if (denominator == 0) {
    stop("Regression cannot be calculated for a single data point")
  }

  slope <- numerator / denominator
  intercept <- mean_source - slope * mean_index
  predicted_values <- slope * index_values + intercept

  result <- list(
    slope = slope,
    intercept = intercept,
    predicted_values = predicted_values
  )

  return(result)
}
