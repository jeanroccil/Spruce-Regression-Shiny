#' Piecewise Regression Prediction Function
#'
#' Computes predicted values from a two-knot piecewise regression model.
#'
#' @param x A numeric vector of predictor values.
#' @param xk First knot value.
#' @param xk2 Second knot value.
#' @param coef A numeric vector of coefficients (from the model fitted by \code{coeff()}).
#'
#' @return A numeric vector of predicted values.
#' @export
myf2 <- function(x, xk, xk2, coef) {
  coef[1] +
    coef[2] * x +
    coef[3] * (x - xk) * (x > xk) +
    coef[4] * (x - xk2) * (x > xk2)
}
