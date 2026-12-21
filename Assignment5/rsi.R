rsi <- function(data, period) {
  n <- length(data)
  stopifnot(is.numeric(data), all(is.finite(data)), length(period)==1,
            is.finite(period), period>=1, period==floor(period))
  rsi_values <- rep(NA_real_, n)
  if (n<=period) return(rsi_values)
  delta <- data[-1] - data[-n]
  gains <- pmax(delta,0)
  losses <- pmax(-delta,0)
  g <- sum(gains[seq_len(period)])/period
  l <- sum(losses[seq_len(period)])/period
  # Apply the assignment's update starting at period + 1.
  for (i in (period+1):n) {
    g <- (g*(period-1)+gains[i-1])/period
    l <- (l*(period-1)+losses[i-1])/period
    rsi_values[i] <- if (g+l==0) 50 else 100*g/(g+l)
  }
  return(rsi_values)
}
