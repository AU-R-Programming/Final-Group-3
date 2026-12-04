make_valid_spider_inputs <- function() {
  set.seed(123)
  list(
    y = rnorm(12),
    X = matrix(rnorm(12 * 4), nrow = 12, ncol = 4),
    p_max = 2L,
    q = 0.5,
    m = 5L,
    family = "gaussian",
    eval_func = function(pred, actual) mean((pred - actual)^2),
    seed = 123L,
    quantile_type = 7L
  )
}

call_with_override <- function(override) {
  args <- modifyList(make_valid_spider_inputs(), override)
  do.call(validate_spider_inputs, args)
}

test_that("validate_spider_inputs rejects bad scalar and function controls", {
  expect_error(call_with_override(list(family = "binomial")))
  expect_error(call_with_override(list(family = 123)))
  expect_error(call_with_override(list(family = c("gaussian", "gaussian"))))
  expect_error(call_with_override(list(eval_func = NULL)))
  expect_error(call_with_override(list(eval_func = "mse")))
  expect_error(call_with_override(list(seed = "123")))
  expect_error(call_with_override(list(seed = c(1L, 2L))))
  expect_error(call_with_override(list(seed = 1.5)))
  expect_error(call_with_override(list(quantile_type = "7")))
  expect_error(call_with_override(list(quantile_type = c(7L, 8L))))
  expect_error(call_with_override(list(quantile_type = 7.5)))
})

test_that("validate_spider_inputs rejects bad data inputs and dimensions", {
  expect_error(call_with_override(list(y = matrix(rnorm(12), nrow = 6, ncol = 2))))
  expect_error(call_with_override(list(y = as.character(rnorm(12)))))
  expect_error(call_with_override(list(y = numeric(0))))
  expect_error(call_with_override(list(X = data.frame(a = rnorm(12)))))
  expect_error(call_with_override(list(X = rnorm(12))))
  expect_error(call_with_override(list(X = matrix(as.character(1:48), nrow = 12, ncol = 4))))
  expect_error(call_with_override(list(X = matrix(rnorm(10 * 4), nrow = 10, ncol = 4))))
  expect_error(call_with_override(list(X = matrix(rnorm(12), nrow = 12, ncol = 1))))
})

test_that("validate_spider_inputs rejects non-finite values", {
  bad_y_na <- rnorm(12)
  bad_y_na[1] <- NA_real_
  bad_y_inf <- rnorm(12)
  bad_y_inf[1] <- Inf
  bad_X_na <- matrix(rnorm(48), nrow = 12, ncol = 4)
  bad_X_na[2, 3] <- NA_real_
  bad_X_inf <- matrix(rnorm(48), nrow = 12, ncol = 4)
  bad_X_inf[2, 3] <- -Inf

  expect_error(call_with_override(list(y = bad_y_na)))
  expect_error(call_with_override(list(y = bad_y_inf)))
  expect_error(call_with_override(list(X = bad_X_na)))
  expect_error(call_with_override(list(X = bad_X_inf)))
})

test_that("validate_spider_inputs rejects invalid search bounds", {
  expect_error(call_with_override(list(p_max = 0L)))
  expect_error(call_with_override(list(p_max = 10L)))
  expect_error(call_with_override(list(p_max = "2")))
  expect_error(call_with_override(list(p_max = c(1L, 2L))))
  expect_error(call_with_override(list(q = -0.1)))
  expect_error(call_with_override(list(q = 1.2)))
  expect_error(call_with_override(list(q = "0.5")))
  expect_error(call_with_override(list(q = c(0.2, 0.5))))
  expect_error(call_with_override(list(m = 0L)))
  expect_error(call_with_override(list(m = -3L)))
  expect_error(call_with_override(list(m = "5")))
  expect_error(call_with_override(list(m = c(2L, 5L))))
})
