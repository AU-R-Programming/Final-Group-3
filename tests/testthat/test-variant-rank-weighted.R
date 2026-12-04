make_variant_test_data <- function(n = 60, p = 8, seed = 42) {
  set.seed(seed)
  X <- matrix(stats::rnorm(n * p), nrow = n, ncol = p)
  colnames(X) <- paste0("V", seq_len(p))
  y <- 2 * X[, 1] - 1.5 * X[, 2] + 0.8 * X[, 3] + stats::rnorm(n, sd = 0.5)
  list(X = X, y = y)
}

test_that("spider_rank_weighted validates rank-weight and standard inputs", {
  dat <- make_variant_test_data()

  expect_error(
    spider_rank_weighted(dat$X, dat$y, p_max = 3, q = 0.5, rank_power = 0)
  )
  expect_error(
    spider_rank_weighted(dat$X, dat$y, p_max = 3, q = 0.5, rank_power = -1)
  )
  expect_error(
    spider_rank_weighted(dat$X, dat$y, p_max = 3, q = 0.5, rank_power = NA_real_)
  )
  expect_error(
    spider_rank_weighted(dat$X, dat$y, p_max = 3, q = 0.5, rank_power = c(1, 2))
  )
  expect_error(
    spider_rank_weighted(dat$X, dat$y, p_max = 3, q = 1.5, rank_power = 1)
  )
  expect_error(
    spider_rank_weighted(dat$X, dat$y, p_max = 3, q = 0.5, family = "binomial")
  )
})

test_that("spider_rank_weighted returns a valid spider object and records metadata", {
  dat <- make_variant_test_data()
  res <- spider_rank_weighted(
    X = dat$X,
    y = dat$y,
    p_max = 3,
    q = 0.5,
    m = NULL,
    seed = 101,
    rank_power = 1.5
  )

  expect_s3_class(res, "spider")
  expect_named(
    res,
    c("group", "criteria", "selected_group", "id_screening", "thresholds", "meta")
  )
  expect_length(res$group, 3L)
  expect_length(res$criteria, 3L)
  expect_length(res$selected_group, 3L)
  expect_true(is.integer(res$id_screening) || is.numeric(res$id_screening))
  expect_true(is.numeric(res$thresholds))
  expect_equal(res$meta$variant, "rank_weighted")
  expect_equal(res$meta$rank_power, 1.5)
  expect_equal(res$meta$seed, 101)
})

test_that("spider_rank_weighted is reproducible with same seed and varies under sampling", {
  dat <- make_variant_test_data(n = 80, p = 14, seed = 77)

  run_a <- spider_rank_weighted(
    X = dat$X,
    y = dat$y,
    p_max = 4,
    q = 0.75,
    m = 3L,
    seed = 2026,
    rank_power = 2
  )
  run_b <- spider_rank_weighted(
    X = dat$X,
    y = dat$y,
    p_max = 4,
    q = 0.75,
    m = 3L,
    seed = 2026,
    rank_power = 2
  )
  run_other_seed <- spider_rank_weighted(
    X = dat$X,
    y = dat$y,
    p_max = 4,
    q = 0.75,
    m = 3L,
    seed = 9999,
    rank_power = 2
  )

  expect_identical(run_a$group, run_b$group)
  expect_identical(run_a$criteria, run_b$criteria)
  expect_identical(run_a$selected_group, run_b$selected_group)

  if (any(run_a$meta$sampled_dims)) {
    sampled_d <- which(run_a$meta$sampled_dims)[1L]
    expect_false(identical(run_a$group[[sampled_d]], run_other_seed$group[[sampled_d]]))
  }
})

test_that("spider_rank_weighted handles failed/non-finite scores and tied scores", {
  dat <- make_variant_test_data(n = 50, p = 6, seed = 19)

  # Force non-finite/failing evaluation on models containing predictor 5
  failing_eval <- function(fit) {
    coefs <- stats::coef(fit)
    if ("x5" %in% names(coefs) && !is.na(coefs[["x5"]])) {
      return(NA_real_)
    }
    stats::AIC(fit)
  }

  expect_warning(
    res_na <- spider_rank_weighted(
      X = dat$X,
      y = dat$y,
      p_max = 2,
      q = 0.5,
      eval_func = failing_eval,
      seed = 12,
      rank_power = 1
    )
  )
  expect_true(any(is.na(unlist(res_na$criteria))))
  for (d in seq_along(res_na$selected_group)) {
    if (!is.null(res_na$selected_group[[d]]) && length(res_na$selected_group[[d]]) > 0L) {
      expect_false(any(is.na(res_na$criteria[[d]][res_na$selected_group[[d]]])))
    }
  }

  # Constant score forces exact ties across candidates
  tied_eval <- function(fit) 100
  res_ties <- spider_rank_weighted(
    X = dat$X,
    y = dat$y,
    p_max = 2,
    q = 0.5,
    eval_func = tied_eval,
    seed = 12,
    rank_power = 1
  )
  expect_s3_class(res_ties, "spider")
  expect_true(length(res_ties$selected_group[[1L]]) >= 1L)
})
