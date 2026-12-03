make_valid_inputs <- function() {
  list(
    y = rnorm(12),
    X = matrix(rnorm(12 * 4), nrow = 12, ncol = 4),
    p_max = 3L,
    q = 0.5,
    m = 5L,
    family = "gaussian",
    eval_func = function(x, y) mean((x - y)^2),
    seed = 42L,
    quantile_type = 7L
  )
}

call_with_override <- function(overrides = list()) {
  args <- make_valid_inputs()
  for (nm in names(overrides)) {
    args[[nm]] <- overrides[[nm]]
  }
  do.call(validate_spider_inputs, args)
}

test_that("validate_spider_inputs satisfies key invariants on valid inputs", {
  args <- make_valid_inputs()

  expect_invisible(do.call(validate_spider_inputs, args))
  expect_true(do.call(validate_spider_inputs, args))

  expect_silent(do.call(validate_spider_inputs, args))

  expect_invisible(validate_spider_inputs(
    y = args$y,
    X = args$X,
    p_max = args$p_max,
    q = args$q,
    m = NULL,
    family = args$family,
    eval_func = args$eval_func,
    seed = args$seed,
    quantile_type = args$quantile_type
  ))
  expect_true(validate_spider_inputs(
    y = args$y,
    X = args$X,
    p_max = args$p_max,
    q = args$q,
    m = NULL,
    family = args$family,
    eval_func = args$eval_func,
    seed = args$seed,
    quantile_type = args$quantile_type
  ))

  expect_invisible(call_with_override(list(p_max = ncol(args$X))))
  expect_invisible(call_with_override(list(q = 1)))
})

test_that("validate_spider_inputs leaves input objects unchanged", {
  y_orig <- rnorm(10)
  X_orig <- matrix(rnorm(10 * 3), nrow = 10, ncol = 3)
  fn_orig <- function(a, b) sum(a + b)

  y_copy <- y_orig
  X_copy <- X_orig
  fn_copy <- fn_orig

  res <- validate_spider_inputs(
    y = y_copy,
    X = X_copy,
    p_max = 2L,
    q = 0.25,
    m = 3L,
    family = "gaussian",
    eval_func = fn_copy,
    seed = 1L,
    quantile_type = 5L
  )

  expect_true(res)
  expect_identical(y_copy, y_orig)
  expect_identical(X_copy, X_orig)
  expect_identical(fn_copy, fn_orig)
})

test_that("validate_spider_inputs enforces dimension and range invariants", {
  n <- 8L
  p <- 5L
  X_mat <- matrix(seq_len(n * p), nrow = n, ncol = p)
  y_vec <- seq_len(n)

  expect_true(call_with_override(list(y = y_vec, X = X_mat, p_max = p)))
  expect_error(call_with_override(list(y = y_vec[-1L], X = X_mat)))
  expect_error(call_with_override(list(y = y_vec, X = X_mat, p_max = p + 1L)))
})
