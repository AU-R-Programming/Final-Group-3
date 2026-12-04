#' Rank-Weighted SPIDER Subset Search
#'
#' Runs a rank-weighted variant of the SPIDER subset search for Gaussian
#' linear models, weighting candidate models by rank rather than raw criterion
#' score alone during selection.
#'
#' @param X Numeric predictor matrix with rows as observations and columns as
#'   predictors.
#' @param y Numeric response vector with length equal to `nrow(X)`.
#' @param p_max Positive integer giving the maximum subset size to explore.
#' @param q Numeric value in `(0, 1]` controlling the quantile threshold for
#'   keeping models at each dimension.
#' @param m `NULL` or a positive whole number capping candidate subsets evaluated
#'   per dimension after deduplication.
#' @param family Character string specifying the model family; currently only
#'   `"gaussian"` is supported.
#' @param eval_func Function taking `(fit, ...)` or `(pred, actual)`—here
#'   called as `eval_func(fit)` on each fitted `lm` object and returning a
#'   single numeric score (lower is better, matching AIC).
#' @param seed Single finite integer/numeric seed set once at the start of the
#'   search.
#' @param quantile_type Integer from `1` to `9` passed to [stats::quantile()].
#' @param rank_power Positive numeric scalar controlling how strongly rank
#'   weights favor better-ranked models. Higher values place more weight on
#'   top-ranked models.
#'
#' @return An object of class `"spider"` containing `group`, `criteria`,
#'   `selected_group`, `id_screening`, `thresholds`, and `meta`.
#' @export
spider_rank_weighted <- function(X,
                                 y,
                                 p_max = min(ncol(X), 5L),
                                 q = 0.25,
                                 m = NULL,
                                 family = "gaussian",
                                 eval_func = stats::AIC,
                                 seed = 1L,
                                 quantile_type = 1L,
                                 rank_power = 1) {
  validate_spider_inputs(
    y = y,
    X = X,
    p_max = p_max,
    q = q,
    m = m,
    family = family,
    eval_func = eval_func,
    seed = seed,
    quantile_type = quantile_type
  )

  if (!is.numeric(rank_power) || length(rank_power) != 1L ||
      !is.finite(rank_power) || rank_power <= 0) {
    stop("'rank_power' must be a single positive finite numeric value.",
         call. = FALSE)
  }

  p_max <- as.integer(p_max)
  quantile_type <- as.integer(quantile_type)
  m_cap <- if (is.null(m)) NULL else as.integer(m)
  tol <- sqrt(.Machine$double.eps)

  set.seed(seed)

  n <- nrow(X)
  p <- ncol(X)

  raw_names <- colnames(X)
  generated_names <- FALSE
  if (is.null(raw_names)) {
    col_names <- paste0("X", seq_len(p))
    generated_names <- TRUE
  } else {
    col_names <- raw_names
    for (j in seq_len(p)) {
      if (is.na(col_names[j]) || !nzchar(trimws(col_names[j]))) {
        col_names[j] <- paste0("X", j)
        generated_names <- TRUE
      }
    }
  }

  internal_names <- paste0("x", seq_len(p))
  df_work <- as.data.frame(X, stringsAsFactors = FALSE)
  colnames(df_work) <- internal_names
  df_work$.y_spider <- y

  fit_and_score <- function(cols_idx) {
    terms_str <- paste(internal_names[cols_idx], collapse = " + ")
    form <- stats::as.formula(paste(".y_spider ~", terms_str))
    fit <- tryCatch(
      stats::lm(form, data = df_work),
      error = function(e) NULL
    )
    if (is.null(fit)) {
      return(list(ok = FALSE, score = NA_real_))
    }
    sc <- tryCatch(
      eval_func(fit),
      error = function(e) NA_real_
    )
    if (!is.numeric(sc) || length(sc) != 1L || !is.finite(sc)) {
      return(list(ok = FALSE, score = NA_real_))
    }
    list(ok = TRUE, score = as.numeric(sc))
  }

  # Compute rank weights where rank 1 = lowest (best) score.
  # Higher rank weight means stronger candidate preference (lower score is better,
  # so we invert rank position among valid scores).
  compute_rank_weights <- function(scores) {
    weights <- rep(NA_real_, length(scores))
    valid_idx <- which(is.finite(scores))
    if (length(valid_idx) == 0L) {
      return(weights)
    }
    valid_scores <- scores[valid_idx]
    # Rank 1 is best (smallest score); average ties so tied scores share rank
    ranks <- rank(valid_scores, ties.method = "average")
    n_valid <- length(valid_scores)
    # Weight in (0, 1], with rank 1 receiving weight 1
    weights[valid_idx] <- ((n_valid - ranks + 1) / n_valid) ^ rank_power
    weights
  }

  sort_lex_matrix <- function(mat) {
    if (nrow(mat) <= 1L) {
      return(mat)
    }
    ord <- do.call(order, as.data.frame(mat))
    mat[ord, , drop = FALSE]
  }

  group <- vector("list", p_max)
  criteria <- vector("list", p_max)
  selected_group <- vector("list", p_max)
  thresholds <- numeric(0)
  failed_counts <- integer(p_max)
  sampled_dims <- logical(p_max)

  completed_depth <- 0L
  stop_reason <- "reached p_max"
  failure_warning_emitted <- FALSE

  # Dimension 1: single-predictor screening
  cand_d1 <- matrix(seq_len(p), nrow = p, ncol = 1L)
  scores_d1 <- rep(NA_real_, p)
  for (i in seq_len(p)) {
    res <- fit_and_score(cand_d1[i, 1L])
    if (res$ok) {
      scores_d1[i] <- res$score
    } else {
      failed_counts[1L] <- failed_counts[1L] + 1L
    }
  }

  group[[1L]] <- cand_d1
  criteria[[1L]] <- scores_d1

  finite_d1 <- scores_d1[is.finite(scores_d1)]
  if (length(finite_d1) == 0L) {
    stop("All single-predictor models failed at dimension 1.", call. = FALSE)
  }

  weights_d1 <- compute_rank_weights(scores_d1)
  finite_w1 <- weights_d1[is.finite(weights_d1)]
  thresh_w1 <- as.numeric(stats::quantile(
    finite_w1,
    probs = 1 - q,
    type = quantile_type,
    names = FALSE
  ))
  sel_d1 <- which(!is.na(weights_d1) & (weights_d1 >= (thresh_w1 - tol)))
  sel_d1 <- sort(unique(as.integer(sel_d1)))

  selected_group[[1L]] <- sel_d1
  thresholds <- c(thresholds, thresh_w1)
  completed_depth <- 1L

  pool <- sort(unique(as.integer(cand_d1[sel_d1, 1L])))

  if (p_max >= 2L) {
    for (d in 2:p_max) {
      parents <- group[[d - 1L]][selected_group[[d - 1L]], , drop = FALSE]
      children_list <- list()

      for (r in seq_len(nrow(parents))) {
        par_vec <- parents[r, ]
        avail <- setdiff(pool, par_vec)
        if (length(avail) > 0L) {
          for (add_idx in avail) {
            child_vec <- sort(as.integer(c(par_vec, add_idx)))
            children_list[[length(children_list) + 1L]] <- child_vec
          }
        }
      }

      if (length(children_list) == 0L) {
        stop_reason <- "no eligible children"
        break
      }

      cand_mat <- do.call(rbind, children_list)
      storage.mode(cand_mat) <- "integer"
      cand_mat <- unique(cand_mat)
      cand_mat <- sort_lex_matrix(cand_mat)

      if (!is.null(m_cap) && nrow(cand_mat) > m_cap) {
        sampled_dims[d] <- TRUE
        chosen_rows <- sort(sample.int(nrow(cand_mat), size = m_cap, replace = FALSE))
        cand_mat <- cand_mat[chosen_rows, , drop = FALSE]
        cand_mat <- sort_lex_matrix(cand_mat)
      }

      n_cand <- nrow(cand_mat)
      scores_d <- rep(NA_real_, n_cand)
      for (i in seq_len(n_cand)) {
        res <- fit_and_score(cand_mat[i, ])
        if (res$ok) {
          scores_d[i] <- res$score
        } else {
          failed_counts[d] <- failed_counts[d] + 1L
        }
      }

      group[[d]] <- cand_mat
      criteria[[d]] <- scores_d

      finite_d <- scores_d[is.finite(scores_d)]
      if (length(finite_d) == 0L) {
        selected_group[[d]] <- integer(0)
        stop_reason <- "all candidates failed"
        break
      }

      weights_d <- compute_rank_weights(scores_d)
      finite_wd <- weights_d[is.finite(weights_d)]
      thresh_wd <- as.numeric(stats::quantile(
        finite_wd,
        probs = 1 - q,
        type = quantile_type,
        names = FALSE
      ))
      sel_d <- which(!is.na(weights_d) & (weights_d >= (thresh_wd - tol)))
      sel_d <- sort(unique(as.integer(sel_d)))

      selected_group[[d]] <- sel_d
      thresholds <- c(thresholds, thresh_wd)
      completed_depth <- d
    }
  }

  if (sum(failed_counts) > 0L) {
    warning("One or more model fits or evaluations failed during rank-weighted SPIDER search.",
            call. = FALSE)
    failure_warning_emitted <- TRUE
  }

  out <- list(
    group = group,
    criteria = criteria,
    selected_group = selected_group,
    id_screening = pool,
    thresholds = thresholds,
    meta = list(
      p_max = p_max,
      q = q,
      m = m_cap,
      family = family,
      criterion_label = paste0("rank_weighted:", deparse(substitute(eval_func))[1L]),
      quantile_type = quantile_type,
      tolerance = tol,
      seed = seed,
      seed_rule = "set once at start of search",
      completed_depth = completed_depth,
      stop_reason = stop_reason,
      failure_warning = failure_warning_emitted,
      n_failed_per_dim = failed_counts,
      sampled_dims = sampled_dims,
      generated_names = generated_names,
      predictor_names = col_names,
      variant = "rank_weighted",
      rank_power = rank_power
    )
  )

  class(out) <- "spider"
  out
}
