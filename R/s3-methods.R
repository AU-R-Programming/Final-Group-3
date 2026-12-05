#' Extract Models from a SPIDER Search
#'
#' Returns a tidy table of the models in a `"spider"` object, one row per
#' model, with its dimension, predictor set, criterion score, whether it was
#' selected, and a canonical model key.
#'
#' @param x An object to extract models from.
#' @param ... Additional arguments passed to methods.
#'
#' @return A data frame with columns `dimension`, `row_index`, `key`,
#'   `predictors`, `predictor_names`, `score` and `selected`. `key` is the
#'   sorted predictor positions joined by `"-"`, so the same subset always has
#'   the same key.
#'
#' @examples
#' set.seed(1)
#' X <- matrix(rnorm(100 * 6), 100, 6)
#' y <- X[, 1] + X[, 2] + rnorm(100)
#' fit <- spider(y, X, p_max = 2, q = 0.5)
#' head(extract_models(fit))
#' extract_models(fit, selected_only = TRUE)
#' @export
extract_models <- function(x, ...) {
  UseMethod("extract_models")
}

#' @rdname extract_models
#' @param dimension Optional integer vector of dimensions to extract. Defaults
#'   to every dimension that was reached.
#' @param selected_only If `TRUE`, only the selected models are returned.
#'   Defaults to `FALSE`, which returns every evaluated model.
#' @export
extract_models.spider <- function(x, dimension = NULL, selected_only = FALSE, ...) {
  if (!inherits(x, "spider")) {
    stop("'x' must inherit from class \"spider\".", call. = FALSE)
  }

  n_dims <- length(x$group)
  dims_to_check <- if (is.null(dimension)) seq_len(n_dims) else as.integer(dimension)
  dims_to_check <- dims_to_check[dims_to_check >= 1L & dims_to_check <= n_dims]

  pred_names <- x$meta$predictor_names
  if (is.null(pred_names)) {
    p_infer <- max(vapply(x$group, function(m) if (is.null(m)) 0L else max(m), integer(1L)))
    pred_names <- paste0("X", seq_len(max(p_infer, 1L)))
  }

  rows <- list()

  for (d in dims_to_check) {
    grp <- x$group[[d]]
    sel <- x$selected_group[[d]]
    crit <- x$criteria[[d]]

    if (is.null(grp)) {
      next
    }

    row_ids <- if (selected_only) sel else seq_len(nrow(grp))

    for (idx in row_ids) {
      cols_idx <- as.integer(grp[idx, ])
      score_val <- if (!is.null(crit) && length(crit) >= idx) crit[idx] else NA_real_
      rows[[length(rows) + 1L]] <- data.frame(
        dimension = as.integer(d),
        row_index = as.integer(idx),
        key = paste(sort(cols_idx), collapse = "-"),
        predictors = paste(cols_idx, collapse = ","),
        predictor_names = paste(pred_names[cols_idx], collapse = " + "),
        score = as.numeric(score_val),
        selected = idx %in% sel,
        stringsAsFactors = FALSE
      )
    }
  }

  if (length(rows) == 0L) {
    return(data.frame(
      dimension = integer(0),
      row_index = integer(0),
      key = character(0),
      predictors = character(0),
      predictor_names = character(0),
      score = numeric(0),
      selected = logical(0),
      stringsAsFactors = FALSE
    ))
  }

  do.call(rbind, rows)
}

#' Print a SPIDER Object
#'
#' Displays a compact summary of a `"spider"` search result and returns the
#' object invisibly.
#'
#' @param x An object of class `"spider"`.
#' @param ... Additional arguments (unused).
#'
#' @return Invisibly returns `x`.
#' @export
print.spider <- function(x, ...) {
  meta <- x$meta %||% list()
  crit_label <- meta$criterion %||% meta$criterion_label %||% "criterion"
  completed <- meta$completed_depth %||% 0L
  stop_reason <- meta$stop_reason %||% "unknown"
  p_max <- meta$p_max %||% length(x$group)
  q_val <- meta$q %||% NA_real_
  m_val <- meta$m

  cat("SPIDER subset search object\n")
  cat(sprintf(
    "  p_max: %s | q: %s | m: %s | criterion: %s\n",
    p_max,
    format(q_val, digits = 4),
    if (is.null(m_val)) "NULL" else as.character(m_val),
    crit_label
  ))
  cat(sprintf("  Completed depth: %d | Stop reason: %s\n", completed, stop_reason))

  if (!is.null(meta$variant) && !identical(meta$variant, "standard")) {
    cat(sprintf("  Variant: %s\n", meta$variant))
  }

  n_dims <- length(x$group)
  if (n_dims > 0L) {
    cat("  Selected models by dimension:\n")
    for (d in seq_len(n_dims)) {
      grp <- x$group[[d]]
      sel <- x$selected_group[[d]]
      if (is.null(grp)) {
        cat(sprintf("    d = %d: <not reached>\n", d))
      } else if (is.null(sel) || length(sel) == 0L) {
        cat(sprintf("    d = %d: %d evaluated, 0 selected\n", d, nrow(grp)))
      } else {
        cat(sprintf("    d = %d: %d evaluated, %d selected\n", d, nrow(grp), length(sel)))
      }
    }
  }

  invisible(x)
}

#' Summarize a SPIDER Search Object
#'
#' Computes dimension-level evaluation, failure, selection, and threshold
#' statistics for a `"spider"` object.
#'
#' @param object An object of class `"spider"`.
#' @param ... Additional arguments (unused).
#'
#' @return An object of class `"summary.spider"`.
#' @export
summary.spider <- function(object, ...) {
  if (!inherits(object, "spider")) {
    stop("'object' must inherit from class \"spider\".", call. = FALSE)
  }

  n_dims <- length(object$group)
  meta <- object$meta %||% list()

  dim_rows <- lapply(seq_len(n_dims), function(d) {
    grp <- object$group[[d]]
    crit <- object$criteria[[d]]
    sel <- object$selected_group[[d]]
    thresh <- if (length(object$thresholds) >= d) object$thresholds[d] else NA_real_

    if (is.null(grp)) {
      data.frame(
        dimension = as.integer(d),
        status = "unreached",
        evaluated = 0L,
        failed = 0L,
        selected = 0L,
        threshold = NA_real_,
        best_score = NA_real_,
        stringsAsFactors = FALSE
      )
    } else {
      n_eval <- nrow(grp)
      n_fail <- if (!is.null(crit)) sum(!is.finite(crit)) else n_eval
      n_sel <- if (!is.null(sel)) length(sel) else 0L
      finite_scores <- if (!is.null(crit)) crit[is.finite(crit)] else numeric(0)
      best_sc <- if (length(finite_scores) > 0L) min(finite_scores) else NA_real_
      status_lbl <- if (d <= (meta$completed_depth %||% 0L)) "completed" else "failed"

      data.frame(
        dimension = as.integer(d),
        status = status_lbl,
        evaluated = as.integer(n_eval),
        failed = as.integer(n_fail),
        selected = as.integer(n_sel),
        threshold = as.numeric(thresh),
        best_score = as.numeric(best_sc),
        stringsAsFactors = FALSE
      )
    }
  })

  summary_tbl <- if (length(dim_rows) > 0L) do.call(rbind, dim_rows) else data.frame()

  out <- list(
    table = summary_tbl,
    n_selected_total = sum(summary_tbl$selected),
    completed_depth = meta$completed_depth %||% 0L,
    stop_reason = meta$stop_reason %||% "unknown",
    criterion = meta$criterion %||% meta$criterion_label %||% "criterion"
  )
  class(out) <- "summary.spider"
  out
}

#' Print a SPIDER Summary Object
#'
#' @param x An object of class `"summary.spider"`.
#' @param ... Additional arguments passed to `print.data.frame()`.
#'
#' @return Invisibly returns `x`.
#' @export
print.summary.spider <- function(x, ...) {
  cat(sprintf(
    "Summary of SPIDER search (criterion: %s | completed depth: %d | total selected: %d | stop: %s)\n\n",
    x$criterion,
    x$completed_depth,
    x$n_selected_total,
    x$stop_reason
  ))
  print(x$table, row.names = FALSE, ...)
  invisible(x)
}

#' Plot a SPIDER Search Object
#'
#' Plots the criterion scores, selected model counts, or best criterion
#' scores across the evaluated dimensions of a `"spider"` object.
#'
#' @param x An object of class `"spider"`.
#' @param type Character string indicating what to plot: `"criteria"` (the
#'   default) for every model's score by dimension, with selected models
#'   filled in and each dimension's threshold marked; `"selected"` for
#'   selected counts per dimension; or `"scores"` for the best criterion
#'   score per dimension.
#' @param ... Additional arguments passed to [graphics::barplot()] or
#'   [graphics::plot()].
#'
#' @return Invisibly returns `x`.
#' @export
plot.spider <- function(x, type = c("criteria", "selected", "scores"), ...) {
  if (!inherits(x, "spider")) {
    stop("'x' must inherit from class \"spider\".", call. = FALSE)
  }
  type <- match.arg(type)

  s <- summary.spider(x)
  tbl <- s$table
  active <- tbl[tbl$status != "unreached", , drop = FALSE]

  if (nrow(active) == 0L) {
    graphics::plot.new()
    graphics::title(main = "SPIDER search: no evaluated dimensions")
    return(invisible(x))
  }

  labels_d <- paste0("d=", active$dimension)

  if (identical(type, "criteria")) {
    models <- extract_models(x)
    models <- models[is.finite(models$score), , drop = FALSE]

    graphics::plot(
      x = jitter(models$dimension, amount = 0.15),
      y = models$score,
      pch = ifelse(models$selected, 19, 1),
      col = ifelse(models$selected, "black", "grey60"),
      xaxt = "n",
      xlab = "Dimension",
      ylab = s$criterion,
      main = "Criterion by Model Dimension",
      ...
    )
    graphics::axis(1, at = active$dimension, labels = labels_d)
    n_thresholds <- length(x$thresholds)
    graphics::segments(
      x0 = seq_len(n_thresholds) - 0.3,
      x1 = seq_len(n_thresholds) + 0.3,
      y0 = x$thresholds,
      y1 = x$thresholds,
      lty = 2
    )
    graphics::legend(
      "topright",
      legend = c("Selected", "Not selected", "Threshold"),
      pch = c(19, 1, NA),
      lty = c(NA, NA, 2),
      col = c("black", "grey60", "black"),
      bty = "n"
    )
  } else if (identical(type, "selected")) {
    graphics::barplot(
      height = active$selected,
      names.arg = labels_d,
      xlab = "Dimension",
      ylab = "Selected Models",
      main = "Selected Models per Dimension",
      ...
    )
  } else {
    graphics::plot(
      x = active$dimension,
      y = active$best_score,
      type = "b",
      xaxt = "n",
      xlab = "Dimension",
      ylab = paste("Best", s$criterion),
      main = "Best Criterion Score by Dimension",
      ...
    )
    graphics::axis(1, at = active$dimension, labels = labels_d)
  }

  invisible(x)
}

`%||%` <- function(a, b) {
  if (!is.null(a)) a else b
}
