make_variant_test_data <- function(n = 80, p = 10, seed = 42) {
  set.seed(seed)
  X <- matrix(stats::rnorm(n * p), nrow = n, ncol = p)
  colnames(X) <- paste0("V", seq_len(p))
  y <- 2 * X[, 1] - 1.5 * X[, 2] + 0.8 * X[, 3] + stats::rnorm(n, sd = 0.5)
  list(X = X, y = y)
}

test_that("spider_rank_weighted rejects a bad gamma and bad standard inputs", {
  dat <- make_variant_test_data()

  expect_error(spider_rank_weighted(dat$y, dat$X, p_max = 3, q = 0.5, gamma = -1), "gamma")
  expect_error(spider_rank_weighted(dat$y, dat$X, p_max = 3, q = 0.5, gamma = NA_real_), "gamma")
  expect_error(spider_rank_weighted(dat$y, dat$X, p_max = 3, q = 0.5, gamma = c(1, 2)), "gamma")
  expect_error(spider_rank_weighted(dat$y, dat$X, p_max = 3, q = 0.5, gamma = Inf), "gamma")
  expect_error(spider_rank_weighted(dat$y, dat$X, p_max = 3, q = 1.5), "'q'")
  expect_error(spider_rank_weighted(dat$y, dat$X, p_max = 3, q = 0.5, family = "binomial"), "family")
})

test_that("spider_rank_weighted returns a spider object with model_weights and its settings", {
  dat <- make_variant_test_data()
  res <- spider_rank_weighted(dat$y, dat$X, p_max = 3, q = 0.5, m = 5, seed = 101, gamma = 1.5)

  expect_s3_class(res, "spider")
  expect_named(res, c("group", "criteria", "selected_group", "id_screening",
                      "thresholds", "meta", "model_weights"))
  expect_identical(res$meta$variant, "rank_weighted")
  expect_identical(res$meta$gamma, 1.5)
  expect_identical(res$meta$seed, 101)

  # One weight per stored row at every reached dimension
  for(d in seq_len(res$meta$completed_depth)){
    expect_length(res$model_weights[[d]], nrow(res$group[[d]]))
  }
  expect_true(all(is.na(res$model_weights[[1]])))
})

test_that("the variant keeps every baseline invariant", {
  dat <- make_variant_test_data()

  for(g in c(0, 1, 5)){
    expect_spider_invariants(spider_rank_weighted(dat$y, dat$X, p_max = 4, q = 0.5,
                                                  m = 5, gamma = g))
  }
})

test_that("spider() is unchanged and has no variant parts", {
  dat <- make_variant_test_data()
  base <- spider(dat$y, dat$X, p_max = 3, q = 0.5, m = 5)

  expect_null(base$model_weights)
  expect_null(base$meta$variant)
})

test_that("with no sampling, the variant finds exactly the baseline's models", {
  dat <- make_variant_test_data()
  base <- spider(dat$y, dat$X, p_max = 3, q = 0.5, m = NULL)
  variant <- spider_rank_weighted(dat$y, dat$X, p_max = 3, q = 0.5, m = NULL, gamma = 3)

  expect_false(any(variant$meta$sampled))
  expect_identical(variant$group, base$group)
  expect_identical(variant$criteria, base$criteria)
  expect_identical(variant$selected_group, base$selected_group)
  expect_identical(variant$thresholds, base$thresholds)
})

test_that("gamma = 0 gives every candidate the same weight", {
  dat <- make_variant_test_data()
  res <- spider_rank_weighted(dat$y, dat$X, p_max = 3, q = 0.5, m = 5, gamma = 0)

  for(d in 2:res$meta$completed_depth){
    expect_true(all(res$model_weights[[d]] == 1))
  }
})

test_that("a larger gamma samples more children of the best-ranked parents", {
  dat <- make_variant_test_data()
  seeds <- 1:20
  mean_rank <- matrix(NA_real_, length(seeds), 2, dimnames = list(NULL, c("g0", "g5")))

  for(i in seq_along(seeds)){
    fit_g0 <- spider_rank_weighted(dat$y, dat$X, p_max = 2, q = 0.5, m = 5,
                                   seed = seeds[i], gamma = 0)
    fit_g5 <- spider_rank_weighted(dat$y, dat$X, p_max = 2, q = 0.5, m = 5,
                                   seed = seeds[i], gamma = 5)

    # With gamma = 1, each weight is 1 / (best parent rank)
    parents <- fit_g0$group[[1]][fit_g0$selected_group[[1]], , drop = FALSE]
    parent_scores <- fit_g0$criteria[[1]][fit_g0$selected_group[[1]]]
    mean_rank[i, "g0"] <- mean(1 / rank_weights(fit_g0$group[[2]], parents, parent_scores, 1))
    mean_rank[i, "g5"] <- mean(1 / rank_weights(fit_g5$group[[2]], parents, parent_scores, 1))
  }

  expect_true(all(fit_g0$meta$sampled[2], fit_g5$meta$sampled[2]))
  expect_lt(mean(mean_rank[, "g5"]), mean(mean_rank[, "g0"]))
})

test_that("spider_rank_weighted is reproducible with the same seed", {
  dat <- make_variant_test_data(n = 80, p = 14, seed = 77)

  run_a <- spider_rank_weighted(dat$y, dat$X, p_max = 4, q = 0.75, m = 3, seed = 2026, gamma = 2)
  run_b <- spider_rank_weighted(dat$y, dat$X, p_max = 4, q = 0.75, m = 3, seed = 2026, gamma = 2)

  expect_true(any(run_a$meta$sampled))
  expect_identical(run_a$group, run_b$group)
  expect_identical(run_a$criteria, run_b$criteria)
  expect_identical(run_a$model_weights, run_b$model_weights)
})

test_that("spider_rank_weighted handles failed fits and tied scores", {
  dat <- make_variant_test_data(n = 50, p = 6, seed = 19)

  failing_eval <- function(fit) {
    if("x5" %in% names(stats::coef(fit))) NA_real_ else stats::AIC(fit)
  }
  expect_warning(res_na <- spider_rank_weighted(dat$y, dat$X, p_max = 2, q = 0.5,
                                                eval_func = failing_eval, seed = 12),
                 "failed")
  expect_true(any(is.na(unlist(res_na$criteria))))
  expect_spider_invariants(res_na)

  res_ties <- spider_rank_weighted(dat$y, dat$X, p_max = 2, q = 0.5, m = 4,
                                   eval_func = function(fit) 100, seed = 12)
  expect_spider_invariants(res_ties)
  expect_length(res_ties$selected_group[[1]], 6)
})
