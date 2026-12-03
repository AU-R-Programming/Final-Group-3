# Bug Log

## Check notes (setup)

- Nov 30: `devtools::check()` gave the NOTE "checking for future file timestamps ... unable to verify current time".
  Cause: check tries to reach an online time server, and the request failed on my machine. Not a package problem.
  Fix: added `_R_CHECK_SYSTEM_CLOCK_=0` to my `.Renviron` (local setting only, not part of the package).

## Input checks (validate.R)

Found Dec 2 while reviewing Sam's first commit of the input checks, before building on it.

- Dec 2: an `NA` in `X` didn't give an error. Failing input: `X[3, 2] <- NA; spider(y, X, 2, 0.5)`.
  Cause: typo in the loop, `basd_x_cols` instead of `bad_x_cols`, so `bad_x_cols` stayed empty and the check never fired. R doesn't warn because it just makes a new object.
  Test: the same call now gives "'X' has non-finite or missing values in columns: 2." Needs an `expect_error(..., regexp = "columns: 2")` in `test-inputs.R`.
  Fix: fixed the name and preallocated `bad_x_cols` instead of growing it with `c()`. Commit 0c8b1b8.

- Dec 2: most of the checks ran outside `spider()`, so `load_all()` would fail with "object 'X' not found".
  Cause: an extra `}` after the `quantile_type` check closed the function early.
  Test: `load_all()` runs, and `spider(y, X, p_max = 0, q = 0.5)` gives the `p_max` error, which only happens if the later checks are inside the function.
  Fix: moved the checks into `validate_spider_inputs()` in `R/validate.R` and called it first in `spider()`. Commit 0c8b1b8.

- Dec 2: the `quantile_type` check tested `seed`. Failing input: `quantile_type = Inf` with a valid seed gave no error.
  Cause: copied from the seed check without changing the names or the message.
  Test: `spider(y, X, 2, 0.5, quantile_type = Inf)` should give the `quantile_type` error. Needs a test in `test-inputs.R`.
  Fix: changed it to check `quantile_type`. Commit 0c8b1b8.

- Dec 2: smaller typos in the same commit.
  - Argument was `x` but the code used `X`. Renamed to `X`.
  - `past0(` instead of `paste0(`, so a bad `y` gave "could not find function".
  - `is.numeric(p_max)` was missing a `!`, so every valid `p_max` errored, and `islfinite` should be `is.finite`.
  - The `p_max` message said "whole number from 1 to ncol(X)" but didn't check it. Added the range check.
  Test: `spider(y, X, p_max = 2, q = 0.5)` runs, and `p_max = 0` gives the `p_max` error.
  Fix: commit 0c8b1b8.
