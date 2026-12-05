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
#' @return An object of class `"spider"`, a list with:
#'   \itemize{
#'     \item `group`: list of length `p_max`; entry d is an integer matrix of
#'       models with d columns, or `NULL` if d was never reached;
#'     \item `criteria`: list of scores lined up with `group`, `NA` for
#'       failed fits;
#'     \item `selected_group`: list of the kept row numbers at each dimension;
#'     \item `id_screening`: predictor positions kept at d = 1;
#'     \item `thresholds`: threshold at each completed dimension;
#'     \item `meta`: settings, completed depth, stop reason and failure counts.
#'   }
#'
#' @details
#' `spider()` calls `set.seed(seed)` once at the start, so running it
#' changes your random number stream for the rest of the session. A fit
#' that errors or gives a score that isn't a single finite number is stored
#' as `NA` and never selected, and one warning is given per run if any fit
#' failed.
#'
#' @export
#'
#' @examples
#' set.seed(1)
#' X <- matrix(rnorm(100 * 8), 100, 8)
#' y <- X[, 1] + X[, 2] + rnorm(100)
#' fit <- spider(y, X, p_max = 3, q = 0.5, m = 4)
#' fit$meta$stop_reason
#' fit$meta$sampled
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

  # Save the criterion label before eval_func is used
  criterion_label <- paste(deparse(substitute(eval_func)), collapse = "")

  # Long labels come from anonymous functions, so use a short one instead
  if(nchar(criterion_label) > 30){
    criterion_label <- "custom eval_func"
  }

  spider_search(y = y, X = X, p_max = p_max, q = q, m = m, family = family,
                eval_func = eval_func, seed = seed, quantile_type = quantile_type,
                criterion_label = criterion_label, gamma = NULL)
}


#' Run the SPIDER search
#'
#' The search shared by spider() and spider_rank_weighted(). With
#' `gamma = NULL` it's the baseline algorithm. With a number, candidates are
#' sampled with rank-based weights when N_d > m, and the object also gets
#' `model_weights`.
#'
#' @inheritParams spider
#' @param criterion_label Label for the criterion, saved in `meta`.
#' @param gamma `NULL` for the baseline, or a single non-negative number.
#'
#' @return An object of class `"spider"`.
#'
#' @noRd
spider_search <- function(y, X, p_max, q, m, family, eval_func, seed,
                          quantile_type, criterion_label, gamma = NULL) {

  # Check every input before starting the search
  validate_spider_inputs(y = y, X = X, p_max = p_max, q = q, m = m,
                         family = family, eval_func = eval_func,
                         seed = seed, quantile_type = quantile_type)

  set.seed(seed)

  p <- ncol(X)
  p_max <- as.integer(p_max)
  tol <- sqrt(.Machine$double.eps)

  # Display names, generated for any column with no name or a blank name
  if(is.null(colnames(X))){
    predictor_names <- rep(NA_character_, p)
  } else {
    predictor_names <- colnames(X)
  }
  blank_names <- is.na(predictor_names) | predictor_names == ""
  predictor_names[blank_names] <- paste0("X", which(blank_names))
  names_generated <- any(blank_names)

  # Fit with internal names x1 to xp so the formula always works
  model_data <- data.frame(y, X)
  colnames(model_data) <- c("y", paste0("x", seq_len(p)))

  # Full-length lists, so unreached dimensions stay NULL
  group <- vector("list", p_max)
  criteria <- vector("list", p_max)
  selected_group <- vector("list", p_max)
  thresholds <- rep(NA_real_, p_max)
  n_failed <- rep(0L, p_max)
  sampled <- rep(FALSE, p_max)
  model_weights <- vector("list", p_max)


  # Dimension 1: screening

  group[[1]] <- matrix(seq_len(p), ncol = 1)
  model_weights[[1]] <- rep(NA_real_, p)

  scores <- rep(NA_real_, p)
  for(j in seq_len(p)){
    scores[j] <- fit_and_score(model_data, j, eval_func)
  }
  criteria[[1]] <- scores
  n_failed[1] <- sum(is.na(scores))

  if(all(is.na(scores))){
    stop("Every single-predictor fit failed, so there is no screening pool.",
         call. = FALSE)
  }

  kept <- retain_by_quantile(scores, q, quantile_type, tol)
  selected_group[[1]] <- kept$selected
  thresholds[1] <- kept$threshold
  id_screening <- group[[1]][selected_group[[1]], 1]

  completed_depth <- 1L
  stop_reason <- "reached p_max"


  # Dimensions 2 to p_max

  for(d in seq_len(p_max)[-1]){

    parents <- group[[d - 1]][selected_group[[d - 1]], , drop = FALSE]
    candidates <- canonicalize(grow_children(parents, id_screening))

    if(nrow(candidates) == 0L){
      stop_reason <- "no eligible children"
      break
    }

    if(is.null(gamma)){
      capped <- cap_candidates(candidates, m)
    } else {
      # Rank-weighted variant: weight each child by its best kept parent
      parent_scores <- criteria[[d - 1]][selected_group[[d - 1]]]
      weights <- rank_weights(candidates, parents, parent_scores, gamma)
      capped <- cap_candidates(candidates, m, weights)
      model_weights[[d]] <- weights[capped$keep]
    }
    group[[d]] <- capped$rows
    sampled[d] <- capped$sampled

    scores <- rep(NA_real_, nrow(group[[d]]))
    for(r in seq_len(nrow(group[[d]]))){
      scores[r] <- fit_and_score(model_data, group[[d]][r, ], eval_func)
    }
    criteria[[d]] <- scores
    n_failed[d] <- sum(is.na(scores))

    # Keep the rows so we can see what was tried, but don't complete d
    if(all(is.na(scores))){
      selected_group[[d]] <- integer(0)
      stop_reason <- "all candidates failed"
      break
    }

    kept <- retain_by_quantile(scores, q, quantile_type, tol)
    selected_group[[d]] <- kept$selected
    thresholds[d] <- kept$threshold
    completed_depth <- d
  }


  # One warning per run if any fit failed

  run_warnings <- character(0)
  if(sum(n_failed) > 0L){
    run_warnings <- paste0(sum(n_failed),
                           " model fit(s) failed and were stored as NA. ",
                           "See meta$n_failed.")
    warning(run_warnings, call. = FALSE)
  }

  meta <- list(
    p_max = p_max,
    q = q,
    m = m,
    family = family,
    criterion = criterion_label,
    quantile_type = quantile_type,
    tol = tol,
    seed = seed,
    seed_rule = "set.seed(seed) once at the start; rows sampled only when N_d > m",
    completed_depth = completed_depth,
    stop_reason = stop_reason,
    warnings = run_warnings,
    n_failed = n_failed,
    sampled = sampled,
    predictor_names = predictor_names,
    names_generated = names_generated
  )

  output <- list(
    group = group,
    criteria = criteria,
    selected_group = selected_group,
    id_screening = id_screening,
    thresholds = thresholds[seq_len(completed_depth)],
    meta = meta
  )

  # The variant adds its weights and settings, and the baseline is unchanged
  if(!is.null(gamma)){
    output$model_weights <- model_weights
    output$meta$variant <- "rank_weighted"
    output$meta$gamma <- gamma
  }

  class(output) <- "spider"

  output
}
