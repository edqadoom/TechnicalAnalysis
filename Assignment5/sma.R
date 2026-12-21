# Keep complete windows only. An NA in a window propagates.
sma <- function(data, period) {
  stopifnot(is.numeric(data), length(period)==1, is.finite(period),
            period >= 1, period == floor(period))
  if (length(data) < period) stop("Data length should be greater than or equal to the period")
  sma_values <- numeric(length(data)-period+1)
  for (i in seq_along(sma_values))
    sma_values[i] <- sum(data[i:(i+period-1)]) / period
  return(sma_values)
}
