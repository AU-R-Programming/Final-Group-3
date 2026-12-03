test_that("spider() is reproducible with the same seed", {
  X <- matrix(rnorm(40), nrow = 10, ncol = 4)
  y <- rnorm(10)

  fit1 <- spider(X = X, y = y, p_max = 2L, q = 0.5, seed = 101L)
  if (!is.list(fit1)) skip("spider() not yet returning object")

  fit2 <- spider(X = X, y = y, p_max = 2L, q = 0.5, seed = 101L)
  expect_equal(fit1, fit2)
})

test_that("spider() varies across different seeds when stochastic", {
  X <- matrix(rnorm(40), nrow = 10, ncol = 4)
  y <- rnorm(10)

  fit_a <- spider(X = X, y = y, p_max = 2L, q = 0.5, seed = 101L)
  if (!is.list(fit_a)) skip("spider() not yet returning object")

  fit_b <- spider(X = X, y = y, p_max = 2L, q = 0.5, seed = 202L)
  expect_false(identical(fit_a, fit_b))
})
