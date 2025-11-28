# Global variables to satisfy R CMD check
utils::globalVariables(c("x"))

#' Hello, World!
#'
#' A simple function that prints "Hello, World!" to the console.
#' @return NULL
#' @export
#' @examples
#' hello()
hello <- function() {
  print("Hello, World!")
}

#' Bootstrap Confidence Interval Function
#'
#' Performs a nonparametric bootstrap to estimate the confidence interval for a
#' statistic from a given sample.
#'
#' @param iter Number of bootstrap iterations (default = 10000)
#' @param x Numeric vector of sample data
#' @param fun Function to apply to each bootstrap sample (default = mean)
#' @param alpha Significance level for CI (default = 0.05)
#' @param cx Character expansion for text in plot (default = 1.5)
#' @param ... Additional graphical parameters for hist()
#' @return A list with ci, fun, x
#' @importFrom stats quantile
#' @importFrom graphics segments text abline
#' @export
#' @examples
#' set.seed(123)
#' sample_data <- rnorm(30, 10, 2)
#' result <- myboot2(iter = 5000, x = sample_data, fun = mean)
myboot2 <- function(iter = 10000, x, fun = mean, alpha = 0.05, cx = 1.5, ...) {
  n <- length(x)

  # Resampling
  y <- sample(x, n * iter, replace = TRUE)
  rs.mat <- matrix(y, nrow = n, ncol = iter, byrow = TRUE)
  xstat <- apply(rs.mat, 2, fun)

  # Confidence interval
  ci <- quantile(xstat, c(alpha / 2, 1 - alpha / 2))

  # Histogram
  para <- hist(xstat, freq = FALSE, las = 1,
               main = paste("Histogram of Bootstrap sample statistics", "\n",
                            "alpha =", alpha, " iter =", iter),
               ...)

  # Point estimate
  mat <- matrix(x, nrow = length(x), ncol = 1, byrow = TRUE)
  pte <- apply(mat, 2, fun)

  # Annotations
  abline(v = pte, lwd = 3, col = "black")
  segments(ci[1], 0, ci[2], 0, lwd = 4)
  text(ci[1], 0, paste0("(", round(ci[1], 2)), col = "red", cex = cx)
  text(ci[2], 0, paste0(round(ci[2], 2), ")"), col = "red", cex = cx)
  text(pte, max(para$density)/2, round(pte, 2), cex = cx)

  return(list(ci = ci, fun = fun, x = x))
}

#' Plot Normal Curve with Shaded Area
#'
#' @param mu Mean
#' @param sigma SD
#' @param a Upper bound for shading
#' @return Named list: mu, sigma, prob
#' @importFrom graphics curve polygon
#' @importFrom stats dnorm pnorm
#' @export
#' @examples
#' myncurve(mu = 10, sigma = 2, a = 9)
myncurve <- function(mu, sigma, a) {
  plot_min <- mu - 3*sigma
  plot_max <- mu + 3*sigma

  curve(dnorm(x, mu, sigma),
        xlim = c(plot_min, plot_max),
        lwd = 2, ylab = "Density", xlab = "Y",
        main = paste0("Normal(mu = ", mu, ", sigma = ", sigma, ")"))

  if(a > plot_min){
    x_coords <- seq(plot_min, min(a, plot_max), length.out = 1000)
    y_coords <- dnorm(x_coords, mu, sigma)
    polygon(c(plot_min, x_coords, min(a, plot_max)),
            c(0, y_coords, 0),
            col = "red")
  }

  prob <- pnorm(a, mu, sigma)
  return(list(mu = mu, sigma = sigma, prob = prob))
}

#' Calculate Empirical Rule Range
#'
#' @param mean Numeric mean
#' @param sd Numeric SD
#' @param n_sigma Number of sigmas (default 3)
#' @return Numeric vector c(lower, upper)
#' @export
empirical_range <- function(mean, sd, n_sigma = 3) {
  c(mean - n_sigma*sd, mean + n_sigma*sd)
}

#' Compute z-score
#'
#' @param x Numeric vector
#' @return Numeric vector
#' @export
z_score <- function(x) {
  (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
}

#' Bayes' Theorem
#' @param p_a Prior probability P(A)
#' @param p_b Marginal probability P(B)
#' @param p_b_given_a Conditional probability P(B|A)
#' @return Posterior probability P(A|B)
#' @export
bayes_theorem <- function(p_a, p_b, p_b_given_a) {
  if(p_b == 0) stop("P(B) cannot be zero.")
  (p_a * p_b_given_a)/p_b
}

#' Multiple and Adjusted R-squared
#' @export
multiple_r2 <- function(linear_model) summary(linear_model)$r.squared
adjusted_r2 <- function(linear_model) summary(linear_model)$adj.r.squared

#' Sum of Squares
#' @export
TSS <- function(y) sum((y - mean(y, na.rm = TRUE))^2, na.rm = TRUE)
RSS <- function(y, yhat) sum((y - yhat)^2, na.rm = TRUE)

#' Summarize numeric column (mean, median, mode)
#' @export
mmm <- function(df, value_col) {
  getmode <- function(v) { uniqv <- unique(v); uniqv[which.max(tabulate(match(v, uniqv)))] }
  df %>%
    summarize(
      mean = mean({{ value_col }}, na.rm = TRUE),
      median = median({{ value_col }}, na.rm = TRUE),
      mode = getmode({{ value_col }})
    )
}

#' Identify Possible and Definite Outliers
#' @export
p_outlier <- function(df, z) df[abs(z) >= 2 & abs(z) <= 3, ]
def_outlier <- function(df, z) df[abs(z) > 3, ]

#' Optimal ticket number (discrete & continuous)
#' @export
ntickets <- function(N, gamma, p){
  n <- seq(N, floor(N + N/10), by = 1)
  obj_discrete <- 1 - gamma - pbinom(N, size = n, prob = p)
  nd <- n[which.min(abs(obj_discrete))]

  plot(n, obj_discrete, type = "n", ylab = "Obj",
       main = paste("Discrete case gamma =", gamma, "N =", N))
  points(n, obj_discrete, col = ifelse(n==nd,"red","black"))
  lines(n, obj_discrete, col = ifelse(n==nd,"red","black"))
  abline(h=obj_discrete[which.min(abs(obj_discrete))], v=nd, col="red")

  n_cont <- seq(N, floor(N + N/10), by=0.001)
  obj_cont <- 1 - gamma - pnorm(N + 0.5, mean = n_cont*p, sd = sqrt(n_cont*p*(1-p)))
  nc <- n_cont[which.min(abs(obj_cont))]

  plot(n_cont, obj_cont, type="l", xlab="n", ylab="Obj",
       main=paste("Continuous case gamma =", gamma, "N =", N))
  abline(h=obj_cont[which.min(abs(obj_cont))], v=nc, col="blue")

  return(list(nd = nd, nc = round(nc,2), N = N, p = p, gamma = gamma))
}

#' A scatter plot with marginal histograms
#'
#' @param x a quantitative vector
#' @param y a quantitative vector
#' @param xlab x label
#' @param ylab y label
#'
#' @importFrom graphics barplot hist layout mtext par
#'
#' @returns A scatter plot of x vs y
#' @export
#'
#' @examples
#' scatterhist(x = 1:10, y = 11:20)
scatterhist = function(x, y, xlab="", ylab=""){
  zones=matrix(c(2,0,1,3), ncol=2, byrow=TRUE)
  layout(zones, widths=c(4/5,1/5), heights=c(1/5,4/5))
  xhist = hist(x, plot=FALSE)
  yhist = hist(y, plot=FALSE)
  top = max(c(xhist$counts, yhist$counts))
  par(mar=c(3,3,1,1))
  plot(x,y)
  par(mar=c(0,3,1,1))
  barplot(xhist$counts, axes=FALSE, ylim=c(0, top), space=0)
  par(mar=c(3,0,1,1))
  barplot(yhist$counts, axes=FALSE, xlim=c(0, top), space=0, horiz=TRUE)
  par(oma=c(3,3,0,0))
  mtext(xlab, side=1, line=1, outer=TRUE, adj=0,
        at=.8 * (mean(x) - min(x))/(max(x)-min(x)))
  mtext(ylab, side=2, line=1, outer=TRUE, adj=0,
        at=(.8 * (mean(y) - min(y))/(max(y) - min(y))))
}

