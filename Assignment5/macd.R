# Requires ema.R
macd <- function(data, short_period, long_period, signal_period) {
  stopifnot(short_period < long_period)
  macd_line <- ema(data, short_period) - ema(data, long_period)
  signal_line <- ema(macd_line, signal_period)
  result <- list(macd_line=macd_line, signal_line=signal_line,
                 histogram=macd_line-signal_line)
  return(result)
}
