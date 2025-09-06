#' myreturns
#'
#' Calculate returns from a series
#'
#' myreturns will calculate the returns from a vector.  The raw series (price) are expected to
#' be running from top to bottom.  If they are reversed (bottom to top) use the reverse = TRUE.
#'
#' @param x numeric vector
#' @param series Either 'ascending' or 'descending' depending on whether the data is running from bottom to top or top to bottom.
#' @param calculation Either 'simple' for simple returns or 'continuous' for continuously compounded returns.
#'
#' @return
#' Series of returns with one less value than the original input
#' @export
#'
#' @examples
#' x <- rnorm(100)
#' myreturns(x)
#' myreturns(x, 'ascending', 'continuous')
myreturns <- function(x, series = c('ascending',
                                    'descending'),
                      calculation = c('simple',
                                  'continuous')){
  if(!is.numeric(x)){
  stop("Input must be numeric")
}
 direction <- match.arg(series)
 calculation <- match.arg(calculation)

 if(direction == "ascending"){
   if(calculation == "simple"){
     myreturns <- diff(x)/x[-length(x)]
   } else {
  if(calculation == 'continuous'){
    myretrurns <- diff(log(x))
  }}}
if(direction == 'descending'){
    if(calculation  == 'simple'){
  myreturns <- rev(diff(x[length(x):1]) / x[length(x):2])
  } else {
  myreturns <- rev(diff(log(x[length(x):1])))
  myreturns <- (myreturns)
  }
  }
 return(myreturns)
  }

