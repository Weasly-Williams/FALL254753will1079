#' @importFrom graphics abline curve polygon
#' @importFrom stats dnorm pbinom pnorm sd uniroot
NULL
#'
#' Negative Binomial Function
#'
#' @param y Number of trials until the rth success
#' @param r size
#' @param p Probability of success on a single Bernoulli trial
#'
#' @returns the probability distribution for a negative binomial random variable
#' @export
#'
#' @examples mynbin(10,3,0.4)

mynbin=function(y,r,p){
  choose(y-1,r-1)*p^r*(1-p)^(y-r)
}


