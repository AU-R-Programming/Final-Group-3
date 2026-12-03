#' Keep the models at or below the q-quantile
#'
#' The threshold is the q-quantile of the finite scores. Every model at or
#' below the threshold plus the tolerance is kept, so ties are all kept.
#'
#' @param scores Numeric vector of scores, with NA for failed fits.
#' @param q Retention fraction in (0, 1].
#' @param quantile_type Whole number from 1 to 9 passed to quantile().
#' @param tol Absolute tolerance for comparing scores to the threshold.
#'
#' @return A list with `threshold` and `selected`, the kept row numbers in
#'   increasing order.
#'
#' @noRd
retain_by_quantile <- function(scores, q, quantile_type, tol) {

  # Only finite scores count toward the quantile
  finite_scores <- scores[is.finite(scores)]

  threshold <- stats::quantile(finite_scores, probs = q, type = quantile_type,
                               names = FALSE)

  # NA rows are never selected
  selected <- which(is.finite(scores) & scores <= threshold + tol)

  list(threshold = threshold, selected = selected)
}
