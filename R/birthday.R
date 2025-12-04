#' The Birthday Probability function
#'
#' @param x Number or Vector of people in the group
#'
#' @returns the probability of two people sharing a birthday in a group of size x
#' @export
#'
#' @examples birthday(c(20,21,22,23,24))
birthday <- function(x) {
  1 - exp(lchoose(365,x) + lfactorial(x) - x*log(365))
}
 birthday(c(1,2,3,4))
