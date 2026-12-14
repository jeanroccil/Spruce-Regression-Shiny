#' Regression diagnostics and confidence intervals
#' @param x A fitted lm object
#' @param alpha Confidence level
#' @param f Smoother parameter
#' @return A list with estimates, fitted values, and plots
#' @export
myciplot <- function(x, alpha = 0.05, f = 0.6) {
  coefs <- coef(x)
  resids <- residuals(x)
  fitted_vals <- fitted(x)
  df <- length(resids) - length(coefs)
  s2 <- sum(resids^2) / df
  s <- sqrt(s2)
  se <- sqrt(diag(vcov(x)))
  t_crit <- qt(1 - alpha/2, df)
  CI_beta <- cbind(
    lower = coefs - t_crit * se,
    upper = coefs + t_crit * se
  )

  chi_low <- qchisq(1 - alpha/2, df)
  chi_high <- qchisq(alpha/2, df)
  CI_sigma2 <- c(
    lower = df * s2 / chi_low,
    upper = df * s2 / chi_high
  )

  hist(resids, freq = FALSE, col = heat.colors(6), main = "Distribution of the residuals", xlab = "residuals")
  curve(dnorm(x, mean = mean(resids), sd = sd(resids)), add = TRUE, col = "limegreen", lwd = 2)

  plot(fitted_vals, resids, pch = 21, bg = "limegreen", main = "Diagnostic Plot", xlab = "fitted", ylab = "residuals")
  lines(lowess(fitted_vals, resids, f = f), col = "blue", lwd = 2)

  return(list(
    CI_beta = CI_beta,
    CI_sigma2 = CI_sigma2,
    beta_hat = coefs,
    sigma2_hat = s2,
    fitted = fitted_vals,
    residuals = resids
  ))
}

