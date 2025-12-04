#'
#' nTickets Function
#'
#' @param N Number of seats on the flight
#' @param gamma Probability of overbooking (between 0 and 1)
#' @param p Probability a booked passenger shows up
#'
#' @returns a named list containing the discrete binomial distribution, the normal approximation, the number of seats, the overbooking probability, and the show up probability
#' @export
#'
#' @examples ntickets(N=200, gamma=0.02, p=0.95)
ntickets <- function(N, gamma, p) {

  # Discrete objective function
  ntickets_discrete_distribution <- function(n) {
    return(1 - gamma - pbinom(N, size = n, prob = p))
  }


  # Continuous objective function
  ntickets_continuous_norm <- function(n) {
    return(1 - gamma - pnorm(N + 0.5, mean = n * p, sd = sqrt(n * p * (1-p))))
  }


  # Find optimal tickets (continuous approximation) using uniroot to solve f(n)=0
  c_root = uniroot(ntickets_continuous_norm, lower = N, upper = N*2)
  nc = c_root$root


  # Nested if statement to set a better evaluation range based on the number of tickets
  if (N <= 200) {
    x = 20
  } else if (N > 200 & N <= 400) {
    x = 40
  } else {
    x = 50
  }


  # Find optimal tickets (discrete)
  n_vals = seq(N, N + x, by = 1)
  nd = n_vals[which.min(abs(ntickets_discrete_distribution(n_vals)))]


  # Plot discrete objective function with points and lines connecting them
  # Highlight solution with vertical line and zero objective with horizontal line
  plot(n_vals, ntickets_discrete_distribution(n_vals), type = "b",
       ylim=c(0,1), pch=19, cex = 0.7, col="blue",
       xlab = "Number of Tickets", ylab = "Objective",
       main = paste("Objective Vs n to find optimal tickets sold\n(",
                    nd, ") gamma=", gamma, " N=", N, " discrete", sep=""))
  abline(h=0, col="red", lwd=2)
  abline(v = nd, col = "red", lwd=2)


  # Plot continuous objective function (normal approximation)
  # Highlight solution with vertical line and zero objective with horizontal line
  plot(n_vals, ntickets_continuous_norm(n_vals),type="l",
       ylim=c(0,1), col="black",
       xlab = "Number of Tickets", ylab="Objective",
       main = paste("Objective Vs n to find optimal tickets sold\n(",
                    nc, ") gamma=", gamma, " N=", N, " continuous", sep=""))
  abline(h=0, col="blue", lwd=2)
  abline(v=nc, col="blue", lwd=2)


  # Create and return the named list containing nd, nc, N, gamma, and p
  answer <- list(
    nd = nd,
    nc = nc,
    N = N,
    gamma = gamma,
    p = p
  )

  return(answer)
}
