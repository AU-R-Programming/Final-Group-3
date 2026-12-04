# Shared data: 6 named predictors, only the first two matter
set.seed(3)
X_edge <- matrix(rnorm(100 * 6), 100, 6)
colnames(X_edge) <- paste0("v", 1:6)
y_edge <- X_edge[, 1] + X_edge[, 2] + rnorm(100)


test_that("p_max = 1 stops after screening", {
  fit <- spider(y_edge, X_edge, p_max = 1, q = 0.5)

  expect_identical(fit$meta$stop_reason, "reached p_max")
  expect_identical(fit$meta$completed_depth, 1L)
  expect_length(fit$group, 1)
  expect_length(fit$thresholds, 1)
})

test_that("no eligible children stops cleanly and leaves later dimensions NULL", {
  fit <- spider(y_edge, X_edge, p_max = 6, q = 0.2)
  pool_size <- length(fit$id_screening)

  expect_identical(fit$meta$stop_reason, "no eligible children")
  expect_identical(fit$meta$completed_depth, pool_size)
  expect_length(fit$thresholds, pool_size)

  # The pool has to be smaller than p_max for later dimensions to exist
  expect_lt(pool_size, 6)

  for(d in (pool_size + 1):6){
    expect_null(fit$group[[d]])
    expect_null(fit$criteria[[d]])
    expect_null(fit$selected_group[[d]])
  }
})

test_that("one retained singleton stops at d = 2", {
  # A very small q screens only one predictor, so there's nothing to grow
  fit <- spider(y_edge, X_edge, p_max = 3, q = 0.01)

  expect_length(fit$id_screening, 1)
  expect_identical(fit$meta$stop_reason, "no eligible children")
  expect_identical(fit$meta$completed_depth, 1L)
  expect_null(fit$group[[2]])
})

test_that("a single candidate row stays a matrix", {
  fit <- spider(y_edge, X_edge[, 1:2], p_max = 2, q = 1)

  expect_true(is.matrix(fit$group[[2]]))
  expect_identical(dim(fit$group[[2]]), c(1L, 2L))
  expect_type(fit$group[[2]], "integer")
})

test_that("m larger than the number of candidates keeps every row", {
  fit_big_m <- spider(y_edge, X_edge, p_max = 3, q = 0.5, m = 1000)
  fit_no_m <- spider(y_edge, X_edge, p_max = 3, q = 0.5, m = NULL)

  expect_identical(fit_big_m$group, fit_no_m$group)
  expect_identical(fit_big_m$criteria, fit_no_m$criteria)
  expect_false(any(fit_big_m$meta$sampled))
})

test_that("an exact tie at the threshold keeps both models", {
  # Columns 1 and 2 are identical, so their singletons tie exactly
  X_tie <- cbind(X_edge[, 1], X_edge[, 1], X_edge[, 3:6])
  colnames(X_tie) <- paste0("t", 1:6)
  y_tie <- 3 * X_edge[, 1] + rnorm(100)

  # With q = 1/6, ceiling(q * p) = 1, but both copies should be kept
  fit <- spider(y_tie, X_tie, p_max = 1, q = 1 / 6)

  expect_identical(fit$selected_group[[1]], c(1L, 2L))
  expect_gt(length(fit$selected_group[[1]]), ceiling(6 / 6))
})

test_that("a constant eval_func ties every row, so every row is kept", {
  fit <- spider(y_edge, X_edge[, 1:4], p_max = 3, q = 0.25,
                eval_func = function(fit) 5)

  for(d in seq_len(fit$meta$completed_depth)){
    expect_length(fit$selected_group[[d]], nrow(fit$group[[d]]))
  }
})

test_that("one failed fit gives one warning and keeps everything aligned", {
  # Any model with v3 (x3 internally) fails
  fail_x3 <- function(fit) {
    if("x3" %in% names(stats::coef(fit))) Inf else stats::AIC(fit)
  }

  expect_warning(fit <- spider(y_edge, X_edge, p_max = 3, q = 0.5,
                               eval_func = fail_x3),
                 "failed")

  expect_identical(fit$meta$n_failed[1], 1L)
  expect_true(is.na(fit$criteria[[1]][3]))
  expect_false(3L %in% fit$selected_group[[1]])
  expect_length(fit$meta$warnings, 1)

  for(d in seq_len(fit$meta$completed_depth)){
    expect_length(fit$criteria[[d]], nrow(fit$group[[d]]))
  }
})

test_that("every fit failing at d = 2 keeps the rows and stops", {
  # Any model with more than one predictor fails
  fail_above_one <- function(fit) {
    if(length(stats::coef(fit)) > 2) NA else stats::AIC(fit)
  }

  expect_warning(fit <- spider(y_edge, X_edge, p_max = 4, q = 0.5,
                               eval_func = fail_above_one),
                 "failed")

  expect_identical(fit$meta$stop_reason, "all candidates failed")
  expect_identical(fit$meta$completed_depth, 1L)
  expect_gt(nrow(fit$group[[2]]), 0)
  expect_true(all(is.na(fit$criteria[[2]])))
  expect_identical(fit$meta$n_failed[2], nrow(fit$group[[2]]))
  expect_identical(fit$selected_group[[2]], integer(0))
  expect_length(fit$thresholds, 1)
  expect_null(fit$group[[3]])
})

test_that("every fit failing at d = 1 gives an error", {
  expect_error(spider(y_edge, X_edge, p_max = 2, q = 0.5,
                      eval_func = function(fit) NA),
               "screening pool")
})

test_that("unnamed columns run and get generated names", {
  fit <- spider(y_edge, unname(X_edge), p_max = 2, q = 0.5)

  expect_true(fit$meta$names_generated)
  expect_identical(fit$meta$predictor_names, paste0("X", 1:6))
  expect_s3_class(fit, "spider")
})

test_that("blank or NA column names get generated names, and the rest are kept", {
  X_blank <- X_edge
  colnames(X_blank) <- c("", NA, "v3", "v4", "v5", "v6")

  fit <- spider(y_edge, X_blank, p_max = 2, q = 0.5)

  expect_true(fit$meta$names_generated)
  expect_identical(fit$meta$predictor_names, c("X1", "X2", "v3", "v4", "v5", "v6"))
})

test_that("fully named columns are kept as they are", {
  fit <- spider(y_edge, X_edge, p_max = 2, q = 0.5)

  expect_false(fit$meta$names_generated)
  expect_identical(fit$meta$predictor_names, colnames(X_edge))
})
