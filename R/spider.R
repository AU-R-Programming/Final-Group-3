#' SPIDER model search
#'
#' Searches for predictor subsets one dimension at a time and returns the
#' collection of models it kept at each dimension. See DESIGN.md for the
#' full algorithm and policies.
#'
#' @param y A numeric response vector with one value for each row of `X`.
#' @param X A numeric predictor matrix. Column positions identify the
#'   predictors.
#' @param p_max Largest model dimension to search, a whole number from 1 to
#'   `ncol(X)`.
#' @param q Retention fraction in (0, 1], used through the q-quantile of the
#'   criterion.
#' @param m Maximum number of distinct models scored at each dimension
#'   d >= 2, or `NULL` for no cap.
#' @param family Model family. Only `"gaussian"` is supported.
#' @param eval_func Function applied to each fitted model to give its score.
#'   Smaller is better.
#' @param seed Single finite number used to set the seed for sampling.
#' @param quantile_type Whole number from 1 to 9 passed to
#'   `stats::quantile()`.
#'
#' @return An object of class `"spider"`.
#'
#' @export
spider <- function(
    y,
    X,
    p_max,
    q,
    m = NULL,
    family = "gaussian",
    eval_func = stats::AIC,
    seed = 123,
    quantile_type = 1
) {

  # Check every input before starting the search
  validate_spider_inputs(y = y, X = X, p_max = p_max, q = q, m = m,
                         family = family, eval_func = eval_func,
                         seed = seed, quantile_type = quantile_type)

  # Dimension 1 screening, then d = 2 to p_max

}
