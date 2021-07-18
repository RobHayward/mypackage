#' acf2
#' This function will report and plot the acf and pcf while removing the zero lag.
#'
#' @param x This is a vector to be assessed.
#'
#' @param max.lag The maximum number of lages to use
#'
#' @export the acf and pcf series
#'
#' @examples
#'x <- c(NA, seq(1:10))
#'acfs(x)
#'# This is not mine.  I forget whoes it is.  Sorry.  By all means let me know and I will add it
acf2=function(x,max.lag=NULL){
  num=length(x)
  if (is.null(max.lag)) max.lag=ceiling(10+sqrt(num))
  if (max.lag > (num-1)) stop("Number of lags exceeds number of observations")
  ACF=acf(x, max.lag, plot=FALSE)$acf[-1]
  PACF=pacf(x, max.lag, plot=FALSE)$acf
  LAG=1:max.lag/frequency(x)
  minA=min(ACF)
  maxA=max(ACF)
  minP=min(PACF)
  maxP=max(PACF)
  U=2/sqrt(num)
  L=-U
  minu=min(minA,minP,L)-.01
  manu=max(maxA,maxP,U)+0.1
  old.par <- par(no.readonly = TRUE)
  par(mfrow=c(2,1), mar = c(3,3,2,0.8),
      oma = c(1,1.2,1,1), mgp = c(1.5,0.6,0))
  plot(LAG, ACF, type="h",ylim=c(minu,manu),
       main=paste("Series: ",deparse(substitute(series))))
  abline(h=c(0,L,U), lty=c(1,2,2), col=c(1,4,4))
  plot(LAG, PACF, type="h",ylim=c(minu,manu))
  abline(h=c(0,L,U), lty=c(1,2,2), col=c(1,4,4))
  on.exit(par(old.par))
  ACF<-round(ACF,2); PACF<-round(PACF,2)
  return(cbind(ACF, PACF))
}
