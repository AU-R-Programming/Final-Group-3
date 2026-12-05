#' Rank-weighted SPIDER model search
#'
#' A variant of [spider()] that changes only how candidates are sampled when
#' a dimension has more than `m` of them. Instead of sampling every candidate
#' with equal probability, each candidate gets the rank of its best kept
#' parent at the previous dimension (rank 1 is the parent with the lowest
#' criterion score), and candidates are sampled with weights proportional to
#' 1 / rank^`gamma`. Screening, growth, deduplication, scoring and the
#' q-quantile retention are the same as in [spider()], so with no sampling
#' the two functions give the same models.
#'
#' @inheritParams spider
#' @param gamma Single non-negative number. `gamma = 0` samples every
#'   candidate with equal probability, and a larger `gamma` favors children
#'   of the best-ranked parents more strongly.
#'
#' @return An object of class `"spider"` with the same parts as [spider()],
#'   plus:
#'   \itemize{
#'     \item `model_weights`: list lined up with `group`; entry d holds the
#'       sampling weight of each row of `group[[d]]` (`NA` at d = 1, where
#'       nothing is sampled);
#'     \item `meta$variant`: `"rank_weighted"`;
#'     \item `meta$gamma`: the `gamma` used.
#'   }
#'
#' @seealso [spider()]
#'
#' @export
#'
#' @examples
#' set.seed(1)
#' X <- matrix(rnorm(100 * 8), 100, 8)
#' y <- X[, 1] + X[, 2] + rnorm(100)
#' fit <- spider_rank_weighted(y, X, p_max = 3, q = 0.5, m = 4, gamma = 2)
#' fit$meta$sampled
#' fit$model_weights[[2]]
spider_rank_weighted <- function(
    y,
    X,
    p_max,
    q,
    m = NULL,
    family = "gaussian",
    eval_func = stats::AIC,
    seed = 123,
    quantile_type = 1,
    gamma = 1
) {

  # Save the criterion label before eval_func is used
  criterion_label <- paste(deparse(substitute(eval_func)), collapse = "")
  if(nchar(criterion_label) > 30){
    criterion_label <- "custom eval_func"
  }

  if(!is.numeric(gamma) || length(gamma) != 1L || !is.finite(gamma) || gamma < 0){
    stop("'gamma' must be a single finite number of 0 or more.", call. = FALSE)
  }

  spider_search(y = y, X = X, p_max = p_max, q = q, m = m, family = family,
                eval_func = eval_func, seed = seed, quantile_type = quantile_type,
                criterion_label = criterion_label, gamma = gamma)
}
