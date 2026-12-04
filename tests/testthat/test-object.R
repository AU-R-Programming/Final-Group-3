# Small fixed dataset: 8 named predictors, reaches p_max and samples at d = 2
set.seed(1)
X_obj <- matrix(rnorm(100 * 8), 100, 8)
colnames(X_obj) <- paste0("v", 1:8)
y_obj <- X_obj[, 1] + X_obj[, 2] + rnorm(100)

fit_obj <- spider(y_obj, X_obj, p_max = 3, q = 0.5, m = 4)
fit_null_m <- spider(y_obj, X_obj, p_max = 3, q = 0.5, m = NULL)

meta_fields <- c("p_max", "q", "m", "family", "criterion", "quantile_type",
                 "tol", "seed", "seed_rule", "completed_depth", "stop_reason",
                 "warnings", "n_failed", "sampled", "predictor_names",
                 "names_generated")


test_that("spider() returns class spider with the six required parts", {
  expect_s3_class(fit_obj, "spider")
  expect_named(fit_obj, c("group", "criteria", "selected_group",
                          "id_screening", "thresholds", "meta"))
})

test_that("group, criteria and selected_group are lists of length p_max", {
  expect_type(fit_obj$group, "list")
  expect_type(fit_obj$criteria, "list")
  expect_type(fit_obj$selected_group, "list")
  expect_length(fit_obj$group, 3)
  expect_length(fit_obj$criteria, 3)
  expect_length(fit_obj$selected_group, 3)
})

test_that("each completed dimension has the right storage types", {
  for(d in seq_len(fit_obj$meta$completed_depth)){
    expect_true(is.matrix(fit_obj$group[[d]]))
    expect_type(fit_obj$group[[d]], "integer")
    expect_type(fit_obj$criteria[[d]], "double")
    expect_type(fit_obj$selected_group[[d]], "integer")
  }
  expect_type(fit_obj$id_screening, "integer")
  expect_type(fit_obj$thresholds, "double")
  expect_null(names(fit_obj$thresholds))
})

test_that("group[[1]] holds every singleton as a p x 1 matrix", {
  expect_identical(fit_obj$group[[1]], matrix(seq_len(8), ncol = 1))
})

test_that("id_screening comes from the kept singletons", {
  expect_identical(fit_obj$id_screening,
                   fit_obj$group[[1]][fit_obj$selected_group[[1]], 1])
})

test_that("selected_group is in increasing order", {
  for(d in seq_len(fit_obj$meta$completed_depth)){
    expect_false(is.unsorted(fit_obj$selected_group[[d]], strictly = TRUE))
  }
})

test_that("thresholds has one value per completed dimension, each an actual score", {
  expect_length(fit_obj$thresholds, fit_obj$meta$completed_depth)
  for(d in seq_len(fit_obj$meta$completed_depth)){
    expect_true(fit_obj$thresholds[d] %in% fit_obj$criteria[[d]])
  }
})

test_that("meta has every field, and m is stored even when it's NULL", {
  expect_named(fit_obj$meta, meta_fields)
  expect_named(fit_null_m$meta, meta_fields)
  expect_null(fit_null_m$meta$m)
})

test_that("meta records the inputs and settings", {
  expect_identical(fit_obj$meta$p_max, 3L)
  expect_identical(fit_obj$meta$q, 0.5)
  expect_identical(fit_obj$meta$m, 4)
  expect_identical(fit_obj$meta$family, "gaussian")
  expect_identical(fit_obj$meta$quantile_type, 1)
  expect_identical(fit_obj$meta$seed, 123)
  expect_identical(fit_obj$meta$tol, sqrt(.Machine$double.eps))
  expect_identical(fit_obj$meta$predictor_names, colnames(X_obj))
  expect_false(fit_obj$meta$names_generated)
})

test_that("meta tracks failures and sampling for every dimension", {
  expect_identical(fit_obj$meta$warnings, character(0))
  expect_type(fit_obj$meta$n_failed, "integer")
  expect_length(fit_obj$meta$n_failed, 3)
  expect_type(fit_obj$meta$sampled, "logical")
  expect_length(fit_obj$meta$sampled, 3)
  expect_false(fit_obj$meta$sampled[1])
})

test_that("stop_reason is one of the three documented values", {
  expect_true(fit_obj$meta$stop_reason %in%
                c("reached p_max", "no eligible children", "all candidates failed"))
})

test_that("sampled agrees with the m cap", {
  # Make sure the fixture actually samples, so this test checks something
  expect_true(any(fit_obj$meta$sampled))
  expect_false(any(fit_null_m$meta$sampled))

  for(d in seq_len(fit_obj$meta$completed_depth)[-1]){
    if(fit_obj$meta$sampled[d]){
      expect_identical(nrow(fit_obj$group[[d]]), 4L)
    } else {
      expect_lte(nrow(fit_obj$group[[d]]), 4L)
    }
  }
})

test_that("the criterion label follows the eval_func passed in", {
  fit_bic <- spider(y_obj, X_obj, p_max = 2, q = 0.5, eval_func = BIC)
  fit_long <- spider(y_obj, X_obj, p_max = 2, q = 0.5,
                     eval_func = function(fit) AIC(fit) + 0 * length(coef(fit)))

  expect_identical(fit_obj$meta$criterion, "stats::AIC")
  expect_identical(fit_bic$meta$criterion, "BIC")
  expect_identical(fit_long$meta$criterion, "custom eval_func")
})

test_that("a normal run gives no warnings or output", {
  expect_silent(spider(y_obj, X_obj, p_max = 3, q = 0.5, m = 4))
})
