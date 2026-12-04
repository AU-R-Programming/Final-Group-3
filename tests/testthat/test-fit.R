# Small data frame with the internal names spider() uses
set.seed(2)
X_fit <- matrix(rnorm(50 * 3), 50, 3)
y_fit <- X_fit[, 1] + rnorm(50)
dat_fit <- data.frame(y_fit, X_fit)
colnames(dat_fit) <- c("y", "x1", "x2", "x3")


test_that("a normal fit matches AIC() on the same model", {
  expect_identical(fit_and_score(dat_fit, c(1L, 3L), stats::AIC),
                   AIC(lm(y ~ x1 + x3, data = dat_fit)))
})

test_that("an error from lm() gives NA", {
  # A column that's all NA makes lm() stop with "0 (non-NA) cases"
  dat_na <- dat_fit
  dat_na$x2 <- NA_real_

  expect_identical(fit_and_score(dat_na, c(1L, 2L), stats::AIC), NA_real_)
})

test_that("an error from eval_func gives NA", {
  expect_identical(fit_and_score(dat_fit, 1L, function(fit) stop("boom")),
                   NA_real_)
})

test_that("a score that isn't a single finite number gives NA", {
  bad_scores <- list(Inf, -Inf, NaN, NA_real_, c(1, 2), "a", NULL)

  for(i in seq_along(bad_scores)){
    expect_identical(fit_and_score(dat_fit, 1L, function(fit) bad_scores[[i]]),
                     NA_real_)
  }
})

test_that("a named score comes back as a plain number", {
  expect_identical(fit_and_score(dat_fit, 1L, function(fit) c(a = 5)), 5)
})

test_that("eval_func sees coefficients named x1 to xp", {
  seen <- NULL
  fit_and_score(dat_fit, c(1L, 2L), function(fit) {
    seen <<- names(stats::coef(fit))
    0
  })
  expect_identical(seen, c("(Intercept)", "x1", "x2"))
})

test_that("a bad predictor position errors instead of becoming NA", {
  expect_error(fit_and_score(dat_fit, 0L, stats::AIC), "Internal error")
  expect_error(fit_and_score(dat_fit, c(1L, 4L), stats::AIC), "Internal error")
  expect_error(fit_and_score(dat_fit, c(1L, 1L), stats::AIC), "Internal error")
  expect_error(fit_and_score(dat_fit, 1.5, stats::AIC), "Internal error")
})

test_that("a stray x7 in the global environment doesn't get fit", {
  # Without the position check, lm() would find this x7 and fit on it
  had_x7 <- exists("x7", envir = globalenv(), inherits = FALSE)
  if(!had_x7){
    assign("x7", rnorm(50), envir = globalenv())
  }

  result <- tryCatch(fit_and_score(dat_fit, c(1L, 7L), stats::AIC),
                     error = function(e) e)

  if(!had_x7){
    rm("x7", envir = globalenv())
  }

  expect_s3_class(result, "error")
  expect_match(conditionMessage(result), "Internal error")
})

test_that("a duplicated column gives the same AIC as the smaller model", {
  dat_dup <- dat_fit
  dat_dup$x2 <- dat_dup$x1

  expect_equal(fit_and_score(dat_dup, c(1L, 2L), stats::AIC),
               fit_and_score(dat_dup, 1L, stats::AIC))
})
