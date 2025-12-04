#' Title
#'
#' @param x A numeric vector.
#'
#' @returns a vector of z-scores
#' @export
#'
#' @examples my_z(1:10)
my_z <- function(x) {
 (x-mean(x))/sd(x)
}
