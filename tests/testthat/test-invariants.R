# Shared data: 8 named predictors, only the first two matter
set.seed(5)
X_inv <- matrix(rnorm(100 * 8), 100, 8)
colnames(X_inv) <- paste0("v", 1:8)
y_inv <- X_inv[, 1] + X_inv[, 2] + rnorm(100)


test_that("invariants hold on a run that samples", {
  fit <- spider(y_inv, X_inv, p_max = 4, q = 0.5, m = 3)

  expect_true(any(fit$meta$sampled))
  expect_spider_invariants(fit)
})

test_that("invariants hold on a run with no cap", {
  fit <- spider(y_inv, X_inv, p_max = 4, q = 0.5, m = NULL)

  expect_false(any(fit$meta$sampled))
  expect_spider_invariants(fit)
})

test_that("invariants hold with a different quantile type", {
  fit <- spider(y_inv, X_inv, p_max = 3, q = 0.4, m = 10, quantile_type = 7)

  expect_spider_invariants(fit)
})

test_that("invariants hold when a column is duplicated", {
  X_dup <- cbind(X_inv[, 1], X_inv)
  colnames(X_dup) <- paste0("d", 1:9)

  fit <- spider(y_inv, X_dup, p_max = 3, q = 0.5, m = 10)

  expect_spider_invariants(fit)
})

test_that("invariants hold when every row ties", {
  fit <- spider(y_inv, X_inv[, 1:5], p_max = 3, q = 0.25,
                eval_func = function(fit) 5)

  expect_spider_invariants(fit)
})

test_that("invariants hold when one fit fails", {
  fail_x3 <- function(fit) {
    if("x3" %in% names(stats::coef(fit))) Inf else stats::AIC(fit)
  }

  expect_warning(fit <- spider(y_inv, X_inv, p_max = 3, q = 0.5,
                               eval_func = fail_x3),
                 "failed")
  expect_spider_invariants(fit)
})

test_that("invariants 1 to 4 hold on a dimension where every fit failed", {
  fail_above_one <- function(fit) {
    if(length(stats::coef(fit)) > 2) NA else stats::AIC(fit)
  }

  expect_warning(fit <- spider(y_inv, X_inv, p_max = 3, q = 0.5,
                               eval_func = fail_above_one),
                 "failed")
  expect_identical(fit$meta$stop_reason, "all candidates failed")
  expect_spider_invariants(fit)
})

test_that("invariants hold when the search stops early", {
  fit <- spider(y_inv, X_inv, p_max = 8, q = 0.2)

  expect_identical(fit$meta$stop_reason, "no eligible children")
  expect_spider_invariants(fit)
})

test_that("invariants hold with unnamed columns", {
  fit <- spider(y_inv, unname(X_inv), p_max = 3, q = 0.5, m = 6)

  expect_spider_invariants(fit)
})

test_that("the helper catches a broken object", {
  fit <- spider(y_inv, X_inv, p_max = 3, q = 0.5, m = 6)

  # A row out of order breaks invariant 3
  unsorted <- fit
  unsorted$group[[2]][1, ] <- rev(unsorted$group[[2]][1, ])
  expect_failure(expect_spider_invariants(unsorted))

  # A duplicated row breaks invariant 4
  duplicated_row <- fit
  duplicated_row$group[[2]][2, ] <- duplicated_row$group[[2]][1, ]
  expect_failure(expect_spider_invariants(duplicated_row))

  # A missing score breaks invariant 2
  short_criteria <- fit
  short_criteria$criteria[[2]] <- short_criteria$criteria[[2]][-1]
  expect_failure(expect_spider_invariants(short_criteria))
})
