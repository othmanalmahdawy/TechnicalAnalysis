# Simple Moving Average (SMA)
# Calculates the average of each consecutive window of the requested period.

sma <- function(data, period) {
  if (!is.numeric(data)) {
    stop("data must be a numeric vector")
  }
  if (length(period) != 1 || is.na(period) || period < 1 ||
      period != as.integer(period)) {
    stop("period must be a positive integer")
  }
  if (length(data) < period) {
    stop("Data length should be greater than or equal to the period")
  }

  period <- as.integer(period)
  sma_values <- numeric(length(data) - period + 1)

  for (i in seq_len(length(data) - period + 1)) {
    current_window <- data[i:(i + period - 1)]
    sma_values[i] <- sum(current_window) / period
  }

  return(sma_values)
}
