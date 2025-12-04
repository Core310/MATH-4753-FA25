#' Hypergeometric Simulation
#'
#' Simulates `iter` samples of size `n` from a population of size `N`
#' containing `r` successes. Each column of the output matrix is one sample.
#' Returns the relative frequency of number of successes in each sample and
#' plots a barplot of proportions.
#'
#' @param iter Integer. Number of iterations/samples.
#' @param N Integer. Total population size.
#' @param r Integer. Number of successes in the population.
#' @param n Integer. Sample size per iteration.
#'
#' @return A numeric vector of relative frequencies (proportions) of 0 to n successes.
#'
#' @examples
#' # Simulate 10,000 draws of size 5 from a population of 20 with 8 successes
#' myhyper(iter = 10000, N = 20, r = 8, n = 5)
#'
#' @export
myhyper <- function(iter, N, r, n) {
  sam.mat <- matrix(NA, nrow = n, ncol = iter, byrow = TRUE)
  succ <- numeric(iter)

  for(i in 1:iter) {
    sam.mat[, i] <- sample(rep(c(1, 0), c(r, N - r)), n, replace = FALSE)
    succ[i] <- sum(sam.mat[, i])
  }

  succ.tab <- table(factor(succ, levels = 0:n))
  barplot(succ.tab / iter, col = grDevices::rainbow(n + 1),
          main = "HYPERGEOMETRIC simulation", xlab = "Number of successes")

  succ.tab / iter
}


#' Binomial Simulation
#'
#' Simulates `iter` experiments of `n` Bernoulli trials with probability `p`
#' and returns the empirical distribution of the number of successes.
#' Also plots a barplot of the relative frequencies.
#'
#' @param iter Integer. Number of experiments to simulate.
#' @param n Integer. Number of Bernoulli trials per experiment.
#' @param p Numeric. Probability of success (between 0 and 1).
#'
#' @return A numeric vector of relative frequencies (proportions) of 0 to n successes.
#'
#' @examples
#' # Simulate 10,000 experiments of 10 trials with p = 0.5
#' mybin(iter = 10000, n = 10, p = 0.5)
#'
#' @export
mybin <- function(iter, n, p) {
  sam.mat <- matrix(NA, nrow = n, ncol = iter, byrow = TRUE)
  succ <- numeric(iter)

  for(i in 1:iter) {
    sam.mat[, i] <- sample(c(1, 0), n, replace = TRUE, prob = c(p, 1 - p))
    succ[i] <- sum(sam.mat[, i])
  }

  succ.tab <- table(factor(succ, levels = 0:n))
  barplot(succ.tab / iter, col = grDevices::rainbow(n + 1),
          main = "Binomial simulation", xlab = "Number of successes")

  succ.tab / iter
}
