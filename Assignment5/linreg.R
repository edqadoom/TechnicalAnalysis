linreg <- function(regressionSource, regressionLength, regressionOffset) {
  n <- length(regressionSource)
  L <- regressionLength
  off <- regressionOffset
  stopifnot(is.numeric(regressionSource), all(is.finite(regressionSource)),
            length(L)==1, length(off)==1, is.finite(L), is.finite(off),
            L==floor(L), L>=2, off==floor(off), off>=0)
  if (L>n) stop("regressionLength cannot be greater than the number of data points")
  if (off>=L) stop("regressionOffset must be less than regressionLength")
  # Inclusive endpoints from the course pseudocode.
  first <- max(1,n-L+off)
  last <- min(n,n-off)
  if (last<=first) stop("At least two observations required")
  y <- regressionSource[first:last]
  x <- seq_along(y)
  dx <- x - sum(x)/length(x)
  center <- sum(y)/length(y)
  slope <- sum(dx*(y-center))/sum(dx^2)
  intercept <- center - slope*sum(x)/length(x)
  result <- list(slope=slope, intercept=intercept,
                 predicted_values=slope*x+intercept)
  return(result)
}
