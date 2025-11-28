#' Some title
#' @export
#' @param n num people
#' @return birthday problem!
#' @param d days
b_day_problem <- function(n, d = 365) {
  1 - exp(lchoose(d,n) + lfactorial(n) - n*log(d))
}


