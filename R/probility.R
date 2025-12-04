#' Compute Probability of Union (Inclusion–Exclusion)
#'
#' Calculates the probability of the union of two events A and B:
#'
#' \deqn{P(A \cup B) = \frac{count(A) + count(B) - count(A \cap B)}{total}}
#'
#' @param A_count Numeric. Count of elements in event A.
#' @param B_count Numeric. Count of elements in event B.
#' @param AB_count Numeric. Count of elements in both A and B (intersection).
#' @param total Numeric. Total number of elements in the dataset.
#' @return Numeric. Probability of A ∪ B, rounded to 4 decimal places.
#' @examples
#' # Public wells = 120, Detect wells = 70, Public&Detect = 48, total = 223
#' union_prob(120, 70, 48, 223)
#' @export
union_prob <- function(A_count, B_count, AB_count, total) {
  P <- (A_count + B_count - AB_count) / total
  return(round(P, 4))
}


#' Compute Conditional Probability P(A | B)
#'
#' Calculates the probability of event A given event B:
#'
#' \deqn{P(A \mid B) = \frac{count(A \cap B)}{count(B)}}
#'
#' @param AB_count Numeric. Count of elements in both A and B (intersection).
#' @param B_count Numeric. Count of elements in event B.
#' @return Numeric. Conditional probability P(A|B), rounded to 4 decimal places.
#' @examples
#' # Public & Detect = 48, Public = 120
#' cond_prob(48, 120)
#' @export
cond_prob <- function(AB_count, B_count) {
  if(B_count == 0) return(NA)
  P <- AB_count / B_count
  return(round(P, 4))
}
