#' Check the inputs to spider()
#'
#' Stops with an informative error if any input to spider() breaks the
#' rules in DESIGN.md.
#'
#' @inheritParams spider
#'
#' @return TRUE, invisibly, if every check passes.
#'
#' @noRd
validate_spider_inputs <- function(y, X, p_max, q, m, family,
                                   eval_func, seed, quantile_type) {

  #1. Scalar control arguments/Evaluation function:

  if (!is.character(family) || length(family) != 1L || is.na(family) ||
      family != "gaussian") {
    stop("'family' must be the single character string \"gaussian\".",
         call. = FALSE)
  }
  if (!is.function(eval_func)) {
    stop("'eval_func' must be a function.", call. = FALSE)
  }
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) || seed %% 1 != 0) {
    stop("'seed' must be a single finite numeric value.", call. = FALSE)
  }
  if (!is.numeric(quantile_type) || length(quantile_type) != 1L ||
      !is.finite(quantile_type)) {
    stop("'quantile_type' must be a single whole number from 1 to 9.",
         call. = FALSE)
  }
  if (quantile_type %% 1 != 0 || quantile_type < 1 || quantile_type > 9) {
    stop("'quantile_type' must be a single whole number from 1 to 9.",
         call. = FALSE)
  }


  #2. Predictor matrix X and response vector y structure:

  if (!is.matrix(X) || !is.numeric(X)) {
    stop("'X' must be a non-empty numeric matrix.", call. = FALSE)
  }
  if (nrow(X) == 0L || ncol(X) == 0L) {
    stop("'X' must be a non-empty numeric matrix.", call. = FALSE)
  }
  if (!is.numeric(y) || is.matrix(y) || length(y) != nrow(X)) {
    stop("'y' must be a numeric vector with length equal to nrow(X).",
         call. = FALSE)
  }


  #3. Missing/non-finite values in y and X

  bad_y <- which(!is.finite(y))
  if (length(bad_y) > 0L) {
    stop(
      paste0(
        "'y' has non-finite or missing values at positions: ",
        paste(bad_y, collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }

  bad_x_cols <- rep(FALSE, ncol(X))
  for (j in seq_len(ncol(X))) {
    bad_x_cols[j] <- any(!is.finite(X[, j]))
  }
  bad_x_cols <- which(bad_x_cols)
  if (length(bad_x_cols) > 0L) {
    stop(
      paste0(
        "'X' has non-finite or missing values in columns: ",
        paste(bad_x_cols, collapse = ","),
        "."
      ),
      call. = FALSE
    )
  }


  #4. Search controls p_max, q, and m

  if (!is.numeric(p_max) || length(p_max) != 1L || !is.finite(p_max) ||
      p_max %% 1 != 0 || p_max < 1 || p_max > ncol(X)) {
    stop(
      paste0("'p_max' must be a single whole number from 1 to ncol(X) (",
             ncol(X), ")."),
      call. = FALSE
    )
  }
  if (!is.numeric(q) || length(q) != 1L || !is.finite(q) || q <= 0 || q > 1) {
    stop("'q' must be a single numeric value in (0, 1].", call. = FALSE)
  }
  if (!is.null(m)) {
    if (!is.numeric(m) || length(m) != 1L || !is.finite(m) || m %% 1 != 0 || m < 1) {
      stop("'m' must be NULL or a single positive whole number.", call. = FALSE)
    }
  }

  invisible(TRUE)
}
