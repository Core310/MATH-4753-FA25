utils::globalVariables(c("x"))


#' Square a Number
#'
#' Computes the square of a numeric input.
#' Defaults to 6 when no value is provided.
#' @param X Numeric value to be squared. Defaults to 6.
#' @return The square of `X`.
#' @examples
#' myfun(3)
#' myfun()
#' @export
myfun <- function(X = 6) X^2


#' Central Limit Theorem Demonstration using Uniform Sums
#'
#' Generates random samples from a uniform distribution, computes their sums,
#' and plots the resulting distribution alongside a normal approximation.
#'
#' @param n Integer. Sample size per iteration.
#' @param iter Integer. Number of iterations.
#' @param a Numeric. Lower bound of the uniform distribution. Defaults to 0.
#' @param b Numeric. Upper bound of the uniform distribution. Defaults to 5.
#' @return A numeric vector containing the sums of samples from each iteration.
#' @examples
#' w <- myclt(n = 50, iter = 10000, a = 5, b = 10)
#' @export
myclt <- function(n, iter, a = 0, b = 5) {
  y <- runif(n * iter, a, b)
  data <- matrix(y, nrow = n, ncol = iter, byrow = TRUE)
  sm <- apply(data, 2, sum)
  h <- hist(sm, plot = FALSE)
  hist(sm, col = rainbow(length(h$mids)), freq = FALSE,
       main = "Distribution of the sum of uniforms")
  curve(dnorm(x, mean = n * (a + b) / 2, sd = sqrt(n * (b - a)^2 / 12)),
        add = TRUE, lwd = 2, col = "Blue")
  sm
}


#' Central Limit Theorem Simulation for Uniform Distribution
#'
#' Demonstrates the Central Limit Theorem by sampling from a uniform
#' distribution, computing sample means, and comparing them to a theoretical
#' normal curve.
#' @description Calculate the empirical-rule-based range around a mean.\
#' @param n Integer. Sample size per iteration.
#' @param iter Integer. Number of iterations.
#' @param a Numeric. Lower bound of the uniform distribution. Defaults to 0.
#' @param b Numeric. Upper bound of the uniform distribution. Defaults to 10.
#'
#' @return A histogram and density plot of sample means, plus overlaid
#' theoretical curves.
#' @examples
#' mycltu(n = 20, iter = 100000)
#' @export
mycltu <- function(n, iter, a = 0, b = 10) {
  y <- runif(n * iter, a, b)
  data <- matrix(y, nrow = n, ncol = iter, byrow = TRUE)
  w <- apply(data, 2, mean)
  param <- hist(w, plot = FALSE)
  ymax <- 1.1 * max(param$density)
  hist(w, freq = FALSE, ylim = c(0, ymax),
       main = paste("Histogram of sample mean", "\n", "sample size= ", n, sep = ""),
       xlab = "Sample mean")
  lines(density(w), col = "Blue", lwd = 3)
  curve(dnorm(x, mean = (a + b) / 2, sd = (b - a) / sqrt(12 * n)),
        add = TRUE, col = "Red", lty = 2, lwd = 3)
  curve(dunif(x, a, b), add = TRUE, lwd = 4)
}


#' Central Limit Theorem Simulation for Binomial Distribution
#'
#' Demonstrates the Central Limit Theorem using random samples from a
#' binomial distribution, showing convergence toward a normal distribution.
#'
#' @param n Integer. Number of trials in the binomial distribution.
#' @param iter Integer. Number of iterations.
#' @param p Numeric. Probability of success in each trial. Defaults to 0.5.
#' @param ... Additional graphical parameters passed to `hist()`.
#'
#' @return A histogram with overlaid theoretical normal curve.
#' @examples
#' mycltb(n = 5, iter = 10000, p = 0.5)
#' @export
mycltb <- function(n, iter, p = 0.5, ...) {
  y <- rbinom(n * iter, size = n, prob = p)
  data <- matrix(y, nrow = n, ncol = iter, byrow = TRUE)
  w <- apply(data, 2, mean)
  param <- hist(w, plot = FALSE)
  ymax <- 1.1 * max(param$density)
  hist(w, freq = FALSE, ylim = c(0, ymax),
       main = paste("Histogram of sample mean", "\n", "sample size= ", n, sep = ""),
       xlab = "Sample mean", ...)
  curve(dnorm(x, mean = n * p, sd = sqrt(p * (1 - p))),
        add = TRUE, col = "Red", lty = 2, lwd = 3)
}


#' Central Limit Theorem Simulation for Poisson Distribution
#'
#' Demonstrates the Central Limit Theorem using random samples from a
#' Poisson distribution, showing the sampling distribution of means and
#' comparing it to the theoretical normal approximation.
#'
#' @param n Integer. Sample size per iteration.
#' @param iter Integer. Number of iterations.
#' @param lambda Numeric. Mean (rate) parameter of the Poisson distribution. Defaults to 10.
#' @param ... Additional graphical parameters passed to plotting functions.
#'
#' @return Displays histograms and barplots comparing empirical and theoretical distributions.
#' @examples
#' mycltp(n = 10, iter = 10000)
#' @export
mycltp <- function(n, iter, lambda = 10, ...) {
  y <- rpois(n * iter, lambda = lambda)
  data <- matrix(y, nrow = n, ncol = iter, byrow = TRUE)
  w <- apply(data, 2, mean)
  param <- hist(w, plot = FALSE)
  ymax <- 1.1 * max(param$density)
  layout(matrix(c(1, 1, 2, 3), nrow = 2, ncol = 2, byrow = TRUE))
  hist(w, freq = FALSE, ylim = c(0, ymax), col = rainbow(max(w)),
       main = paste("Histogram of sample mean", "\n", "sample size= ", n,
                    " iter=", iter, " lambda=", lambda, sep = ""),
       xlab = "Sample mean", ...)
  curve(dnorm(x, mean = lambda, sd = sqrt(lambda / n)),
        add = TRUE, col = "Red", lty = 2, lwd = 3)
  barplot(table(y) / (n * iter), col = rainbow(max(y)),
          main = "Barplot of sampled y", ylab = "Rel. Freq", xlab = "y")
  x <- 0:max(y)
  plot(x, dpois(x, lambda = lambda), type = "h", lwd = 5,
       col = rainbow(max(y)),
       main = "Probability function for Poisson", ylab = "Probability", xlab = "y")
}
