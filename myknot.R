#' Find R-squared for a Single Knot Model
#'
#' Fits a single-knot piecewise linear model and returns the R-squared.
#'
#' @param x_k Knot location.
#' @param x Predictor vector (e.g., BHDiameter).
#' @param y Response vector (e.g., Height).
#'
#' @return R-squared value from the linear model.
#' @export
myknot <- function(x_k, x, y) {
  Z <- (x - x_k) * (x > x_k)
  model <- lm(y ~ x + I(Z))
  summary(model)$r.squared
}
