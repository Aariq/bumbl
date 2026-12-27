#' Predictions and residuals of a fitted GLM
#'
#' Returns one row for each observation that was used in the fit, on the scale of
#' the linear predictor.
#'
#' @param model a model fit by [stats::glm()] or [MASS::glm.nb()]
#' @param tvar the name of the time variable, a string
#'
#' @return a tibble with the time variable and the columns `.fitted`, `.se.fit`,
#'   and `.resid`
#' @noRd
augment_glm <- function(model, tvar) {
  pred <- stats::predict(model, se.fit = TRUE)
  mf <- stats::model.frame(model)
  fitted <- unname(pred$fit)
  se_fit <- unname(pred$se.fit)
  resid <- unname(stats::residuals(model))
  if (inherits(model$na.action, "exclude")) {
    excluded <- as.integer(model$na.action)
    fitted <- fitted[-excluded]
    se_fit <- se_fit[-excluded]
    resid <- resid[-excluded]
  }
  tibble(
    !!tvar := mf[[tvar]],
    .fitted = fitted,
    .se.fit = se_fit,
    .resid = resid
  )
}

#' Coefficients of a fitted model
#'
#' @param model a model fit by [stats::glm()] or [MASS::glm.nb()]
#'
#' @return a tibble with the columns `term` and `estimate`
#' @noRd
tidy_coefs <- function(model) {
  coefs <- stats::coef(model)
  tibble(term = names(coefs), estimate = unname(coefs))
}
