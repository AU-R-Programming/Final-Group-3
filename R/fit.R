#' Fit and score one model
#'
#' Fits one predictor subset with lm() and scores it with eval_func.
#' Any failure gives NA_real_, following the failures policy in DESIGN.md.
#'
#' @param model_data A data frame with the response `y` and the predictors
#'   renamed to `x1` to `xp`.
#' @param cols Integer vector of predictor positions in the model.
#' @param eval_func Function applied to the fitted model to give its score.
#'
#' @return A single number, or NA_real_ if the fit or the score failed.
#'
#' @noRd
fit_and_score <- function(model_data, cols, eval_func) {

  # A bad position is a bug in our code, not a failed fit, so stop loudly
  p <- ncol(model_data) - 1L
  if(!is.numeric(cols) || length(cols) == 0L || any(cols %% 1 != 0) ||
     any(cols < 1) || any(cols > p) || anyDuplicated(cols) > 0L){
    stop("Internal error: 'cols' must be distinct predictor positions from 1 to ",
         p, ".", call. = FALSE)
  }

  # Build the formula from the internal names so it always works
  model_formula <- stats::reformulate(paste0("x", cols), response = "y")

  # An error from lm() or eval_func becomes NA
  score <- tryCatch({
    fit <- stats::lm(model_formula, data = model_data)
    eval_func(fit)
  }, error = function(e) NA_real_)

  # Anything that isn't a single finite number also becomes NA
  if(!is.numeric(score) || length(score) != 1L || !is.finite(score)){
    return(NA_real_)
  }

  as.numeric(score)
}
