ema <- function(data, period) {
  stopifnot(is.numeric(data), all(is.finite(data)), length(period)==1,
            is.finite(period), period >= 1, period == floor(period))
  multiplier <- 2 / (period+1)
  ema_values <- numeric(length(data))
  for (i in seq_along(data)) {
    # Seed with the first observation.
    ema_values[i] <- if (i==1) data[i] else
      ema_values[i-1] + multiplier * (data[i]-ema_values[i-1])
  }
  return(ema_values)
}
