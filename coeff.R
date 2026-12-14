#' Piecewise Regression Coefficient Function
#'
#' Fits a two-knot piecewise linear regression model.
#'
#' @param xk First knot value.
#' @param xk2 Second knot value.
#' @param data A data frame that must include BHDiameter and Height.
#'
#' @return A vector of regression coefficients.
#' @export
coeff <- function(xk, xk2, data) {
  df <- within(data, {
    X <- (BHDiameter - xk) * (BHDiameter > xk)
    X2 <- (BHDiameter - xk2) * (BHDiameter > xk2)
  })
  model <- lm(Height ~ BHDiameter + X + X2, data = df)
  coef(model)
}
