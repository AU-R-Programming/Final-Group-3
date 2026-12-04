test_that("spider() is reproducible with the same seed", {
  X <- matrix(rnorm(40), nrow = 10, ncol = 4)
  y <- rnorm(10)

  fit1 <- spider(X = X, y = y, p_max = 2L, q = 0.5, seed = 101L)
  if (!is.list(fit1)) skip("spider() not yet returning object")

  fit2 <- spider(X = X, y = y, p_max = 2L, q = 0.5, seed = 101L)
  expect_equal(fit1, fit2)
})

# Shared data where m = 3 forces sampling after dimension 1
set.seed(6)
X_rep <- matrix(rnorm(100 * 8), 100, 8)
y_rep <- X_rep[, 1] + X_rep[, 2] + rnorm(100)

test_that("the same seed gives identical subsets and scores when sampling happens", {
  fit1 <- spider(y_rep, X_rep, p_max = 3, q = 0.5, m = 3, seed = 101)
  fit2 <- spider(y_rep, X_rep, p_max = 3, q = 0.5, m = 3, seed = 101)

  expect_true(any(fit1$meta$sampled))
  expect_identical(fit1$group, fit2$group)
  expect_identical(fit1$criteria, fit2$criteria)
})

test_that("different seeds only change the dimensions that sample", {
  fit_a <- spider(y_rep, X_rep, p_max = 3, q = 0.5, m = 3, seed = 101)
  fit_b <- spider(y_rep, X_rep, p_max = 3, q = 0.5, m = 3, seed = 202)

  # Dimensions before the first one that samples are identical
  first_sampled <- which(fit_a$meta$sampled)[1]
  expect_false(is.na(first_sampled))
  for(d in seq_len(first_sampled - 1)){
    expect_identical(fit_a$group[[d]], fit_b$group[[d]])
    expect_identical(fit_a$criteria[[d]], fit_b$criteria[[d]])
  }

  # The sampled dimensions pick different subsets
  expect_false(identical(fit_a$group, fit_b$group))
})

test_that("different seeds give identical results when nothing samples", {
  fit_a <- spider(y_rep, X_rep, p_max = 3, q = 0.5, m = NULL, seed = 101)
  fit_b <- spider(y_rep, X_rep, p_max = 3, q = 0.5, m = NULL, seed = 202)

  expect_false(any(fit_a$meta$sampled))
  expect_identical(fit_a$group, fit_b$group)
  expect_identical(fit_a$criteria, fit_b$criteria)
  expect_identical(fit_a$selected_group, fit_b$selected_group)
})
