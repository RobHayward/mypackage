#' myreturns
#'
#' Calculate returns from a series
#'
#' myreturns will calculate the returns from a vector.  The raw series (price) are expected to
#' be running from top to bottom.  If they are reversed (bottom to top) use the reverse = TRUE.
#'
#' @param x numeric vector
#' @param reverse Boolean.  Numbers are expected to run from top to bottom. If they are from bottom to top, make reverse TRUE.
#'
#' @return
#' Series of returns with one less value than the original input
#' @export
#'
#' @examples
#' x <- rnorm(100)
#' \code{myreturns}(x)
myreturns <- function(x, reverse = FALSE){
  if(reverse == FALSE){
  returnvalue <- x[1:length(x) - 1]/x[2:length(x)] - 1
  } else
    returnvalue <- x[2:length(x)]/x[1:length(x) -1] -1
  return(returnvalue)
  }
