make_s3_test_data <- function(n = 60, p = 7, seed = 101) {
  set.seed(seed)
  X <- matrix(stats::rnorm(n * p), nrow = n, ncol = p)
  colnames(X) <- paste0("Var", seq_len(p))
  y <- 1.5 * X[, 1] - 2.0 * X[, 2] + stats::rnorm(n, sd = 0.6)
  list(X = X, y = y)
}

test_that("extract_models() returns selected subsets and respects dimension filtering", {
  dat <- make_s3_test_data()
  fit <- spider(y = dat$y, X = dat$X, p_max = 3, q = 0.5, m = NULL, seed = 42)

  models_sel <- extract_models(fit, selected_only = TRUE)
  expect_s3_class(models_sel, "data.frame")
  expect_named(
    models_sel,
    c("dimension", "row_index", "key", "predictors", "predictor_names", "score", "selected")
  )
  expect_true(nrow(models_sel) >= 1L)
  expect_true(all(models_sel$dimension %in% 1:3))
  expect_true(all(is.finite(models_sel$score)))
  expect_true(all(models_sel$selected))

  models_d1 <- extract_models(fit, dimension = 1L, selected_only = TRUE)
  expect_true(all(models_d1$dimension == 1L))
  expect_equal(nrow(models_d1), length(fit$selected_group[[1L]]))
})

test_that("extract_models() returns every evaluated model with selected status and a key", {
  dat <- make_s3_test_data()
  fit <- spider(y = dat$y, X = dat$X, p_max = 3, q = 0.5, m = NULL, seed = 42)
  models <- extract_models(fit)

  n_evaluated <- 0L
  n_selected <- 0L
  for (d in seq_len(fit$meta$completed_depth)) {
    n_evaluated <- n_evaluated + nrow(fit$group[[d]])
    n_selected <- n_selected + length(fit$selected_group[[d]])
  }

  expect_equal(nrow(models), n_evaluated)
  expect_equal(sum(models$selected), n_selected)
  expect_identical(anyDuplicated(models$key), 0L)
  expect_identical(models$key[models$dimension == 1L], as.character(seq_len(ncol(dat$X))))
})

test_that("print.spider() outputs key metadata and returns object invisibly", {
  dat <- make_s3_test_data()
  fit <- spider(y = dat$y, X = dat$X, p_max = 2, q = 0.5, seed = 7)

  out_lines <- character(0)
  ret <- NULL
  expect_invisible({
    out_lines <- utils::capture.output({
      ret <- print(fit)
    })
  })

  expect_identical(ret, fit)
  combined <- paste(out_lines, collapse = "\n")
  expect_match(combined, "SPIDER subset search object")
  expect_match(combined, "Completed depth:")
  expect_match(combined, "Stop reason:")
})

test_that("summary.spider() and print.summary.spider() report counts and thresholds", {
  dat <- make_s3_test_data()
  fit <- spider(y = dat$y, X = dat$X, p_max = 3, q = 0.5, seed = 21)

  summ <- summary(fit)
  expect_s3_class(summ, "summary.spider")
  expect_named(
    summ,
    c("table", "n_selected_total", "completed_depth", "stop_reason", "criterion")
  )
  expect_s3_class(summ$table, "data.frame")
  expect_equal(nrow(summ$table), 3L)
  expect_equal(summ$completed_depth, fit$meta$completed_depth)

  expect_invisible({
    summ_lines <- utils::capture.output(print(summ))
  })
  expect_true(length(summ_lines) > 0L)
  expect_match(paste(summ_lines, collapse = "\n"), "Summary of SPIDER search")
})

test_that("plot.spider() works for both plot types and returns invisibly", {
  dat <- make_s3_test_data()
  fit <- spider(y = dat$y, X = dat$X, p_max = 3, q = 0.5, seed = 99)

  pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  expect_invisible(ret_sel <- plot(fit, type = "selected"))
  expect_identical(ret_sel, fit)

  expect_invisible(ret_sc <- plot(fit, type = "scores"))
  expect_identical(ret_sc, fit)
})

test_that("S3 methods handle early stops, NULL dimensions, and failed fits safely", {
  dat <- make_s3_test_data(n = 45, p = 5, seed = 55)

  # Force all fits at d >= 2 to return NA so search stops with all candidates failed
  fail_at_d2 <- function(fit) {
    coefs <- stats::coef(fit)
    # Intercept + >= 2 predictors means >= 3 coefficients
    if (length(stats::na.omit(coefs)) >= 3L) {
      return(NA_real_)
    }
    stats::AIC(fit)
  }

  expect_warning(
    fit_fail <- spider(
      y = dat$y,
      X = dat$X,
      p_max = 4,
      q = 0.5,
      eval_func = fail_at_d2,
      seed = 12
    )
  )

  # d = 2 should be a failed entry and d = 3, 4 should be NULL entries
  expect_null(fit_fail$group[[3L]])
  expect_null(fit_fail$group[[4L]])

  summ_fail <- summary(fit_fail)
  expect_equal(summ_fail$table$status[3L], "unreached")
  expect_equal(summ_fail$table$status[4L], "unreached")
  expect_equal(summ_fail$table$failed[2L], summ_fail$table$evaluated[2L])

  expect_output(print(fit_fail), "<not reached>")

  mods_fail <- extract_models(fit_fail, selected_only = TRUE)
  expect_true(all(mods_fail$dimension == 1L))

  # The failed d = 2 rows are listed with an NA score and never selected
  mods_all <- extract_models(fit_fail)
  failed_rows <- mods_all[mods_all$dimension == 2L, ]
  expect_equal(nrow(failed_rows), nrow(fit_fail$group[[2L]]))
  expect_true(all(is.na(failed_rows$score)))
  expect_false(any(failed_rows$selected))

  pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_invisible(plot(fit_fail))
  expect_invisible(plot(fit_fail, type = "selected"))
  expect_invisible(plot(fit_fail, type = "scores"))
})
