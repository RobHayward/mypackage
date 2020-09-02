# Calculate returns
# This will calculate the returns from a vector.
#'
#' myreturns will calculate the returns from a vector.
#'
#' @param x numeric vector
#' @param reverse Boolean.  Numbers are expected to run from top to bottom. If they are from bottom to top, make reverse TRUE.
#'
#' @return
#' @export
#'
#' @examples
myreturns <- function(x, reverse = FALSE){
  if(reverse == FALSE){
  returnvalue <- x[1:length(x) - 1]/x[2:length(x)] - 1
  } else
    returnvalue <- x[2:length(x)]/x[1:length(x) -1] -1
  return(returnvalue)
  }
