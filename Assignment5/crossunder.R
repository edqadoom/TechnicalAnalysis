crossunder <- function(arr1, arr2) {
  n <- length(arr1)
  if (n!=length(arr2)) stop("Both arrays should have the same length")
  stopifnot(is.numeric(arr1),is.numeric(arr2))
  crossunder_signals <- rep("None",n)
  # A missing pair cannot establish a crossing.
  if (n>=2) for (i in 2:n) {
    j <- (i-1):i
    if (!all(is.finite(c(arr1[j],arr2[j])))) next
    crossunder_signals[i] <- if (arr1[i]<arr2[i] && arr1[i-1]>=arr2[i-1]) "True" else "False"
  }
  return(crossunder_signals)
}
