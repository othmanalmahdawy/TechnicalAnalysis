# Exponential Moving Average (EMA)
# Gives more weight to recent observations using a recursive calculation.

ema <- function(data, period) {
  if (!is.numeric(data)) {
    stop("data must be a numeric vector")
  }
  if (length(period) != 1 || is.na(period) || period < 1 ||
      period != as.integer(period)) {
    stop("period must be a positive integer")
  }
  if (length(data) == 0) {
    stop("data must contain at least one value")
  }

  period <- as.integer(period)
  multiplier <- 2 / (period + 1)
  ema_values <- numeric(length(data))

  for (i in seq_along(data)) {
    if (i == 1) {
      ema_values[i] <- data[i]
    } else {
      ema_values[i] <- (data[i] - ema_values[i - 1]) * multiplier +
        ema_values[i - 1]
    }
  }

  return(ema_values)
}
