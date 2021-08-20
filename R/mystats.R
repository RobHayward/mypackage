#' My statistics
#' This function will calculate a series of descriptive statistics and some tests
#'
#' mystats will calculate stats from a vector
#'
#' @param x This is a vector to be assessed.  NA will be removed with a warning.
#'
#' @return A dataframe the length of the statistics to be calculated.
#' @export
#'
#' @examples
#'x <- c(NA, seq(1:10))
#'mystats(x)
mystats <- function(x) {
if (NA %in% x) {
  x <- x[!is.na(x)]
  warning("na removed")
}
n <- length(x)
m <- mean(x)
s <- stats::sd(x)
t <- (m-1)/(s/n^0.5)
med <- stats::median(x)
skew <- sum((x-m)^3/s^3)/n
ses <- ((6*n*(n-1))/((n-1)*(n+1)*(n+3)))^0.5
kurt <- sum((x-m)^4/s^4)/n - 3
sek <- ((n^2-1)/((n-3)*(n + 5)))^0.5
max <- max(x)
min <- min(x)
return(c("Number" = round(n, 0), "Mean" = round(m, 2), "T-stat" = round(t, 2),
         "Medium" = round(med, 2), "Standard Deviation" = round(s, 2), "Skew"= round(skew, 2),
         "Probability of Skew" = round(2*ses, 2), "Kurtosis" = round(kurt, 2),
         "Probabiluty of Kurtosis" = round(2*sek, 2), "Max" = round(max, 2), "Min" = round(min, 2)))
}
