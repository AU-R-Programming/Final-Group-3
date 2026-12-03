test_that("spider object contract (placeholder until spider() exists)", {
  skip("spider() not written yet")
})


#Starting template for expect_error()

test_that("validate_spider_inputs rejects invalid scalar and function controls", {
  base_X <- matrix(rnorm(30), nrow = 10, ncol = 3)
  base_y <- rnorm(10)
  base_eval <- function(pred, actual) mean((pred - actual)^2)

  expect_error(
    validate_spider_inputs(
      y = base_y,
      X = base_X,
      p_max = 2L,
      q = 0.5,
      m = NULL,
      family = "binomial",
      eval_func = base_eval,
      seed = 123L,
      quantile_type = 7L
    )
  )
  expect_error(
    validate_spider_inputs(
      y = base_y,
      X = base_X,
      p_max = 2L,
      q = 0.5,
      m = NULL,
      family = "gaussian",
      eval_func = "not_a_function",
      seed = 123L,
      quantile_type = 7L
    )
  )
})

test_that("validate_spider_inputs rejects invalid search bounds", {
  base_X <- matrix(rnorm(30), nrow = 10, ncol = 3)
  base_y <- rnorm(10)
  base_eval <- function(pred, actual) mean((pred - actual)^2)

  expect_error(
    validate_spider_inputs(
      y = base_y,
      X = base_X,
      p_max = 99L,
      q = 0.5,
      m = NULL,
      family = "gaussian",
      eval_func = base_eval,
      seed = 123L,
      quantile_type = 7L
    )
  )
  expect_error(
    validate_spider_inputs(
      y = base_y,
      X = base_X,
      p_max = 2L,
      q = 1.5,
      m = NULL,
      family = "gaussian",
      eval_func = base_eval,
      seed = 123L,
      quantile_type = 7L
    )
  )
})
