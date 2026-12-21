stdev <- function(data) {
  n <- length(data)
  stopifnot(n>0, is.numeric(data), all(is.finite(data)))
  deviations <- data - sum(data)/n
  # Population variance uses every observation in the input.
  standard_deviation <- sqrt(sum(deviations^2)/n)
  return(standard_deviation)
}
