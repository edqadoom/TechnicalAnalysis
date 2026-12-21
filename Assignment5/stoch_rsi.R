# Requires sma.R and rsi.R. Full-series normalization is retrospective.
stoch_rsi <- function(data, period, k_period, d_period) {
  v <- rsi(data, period)
  k_values <- rep(NA_real_,length(v))
  ok <- is.finite(v)
  if (any(ok)) {
    lo <- min(v[ok])
    span <- max(v[ok])-lo
    k_values[ok] <- if (span==0) 0.5 else (v[ok]-lo)/span
  }
  k_line <- sma(k_values,k_period)
  d_line <- sma(k_line,d_period)
  result <- list(k_line=k_line,d_line=d_line)
  return(result)
}
