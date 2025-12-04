
#' The Normal Distribution function
#'
#' @param a the area under the curve less than or equal to a
#' @param mu the mean
#' @param sigma the standard deviation
#'
#' @returns a list of the area, mean, and standard deviations. Also makes a graph of the distribution
#' @export
#'
#' @examples myncurve(a=5, mu=10, sigma=2)
myncurve = function(a, mu, sigma){
  x <- NULL
  curve(dnorm(x,mean=mu,sd=sigma), xlim = c(-2,22), ylab = "Normal density")

  xcurve = seq(-1000, a, length = 1000)
  ycurve = dnorm(xcurve, mean = mu, sd = sigma)

  polygon(c(-1000, xcurve, a), c(0, ycurve, 0), col = "cyan")

  area = pnorm(a, mean = mu, sd = sigma)
  area = round(area, 4)

  list(area = area, mu = mu, sigma = sigma)
}
