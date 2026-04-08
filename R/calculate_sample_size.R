#' Sample size calculation with measurement error
#'
#' @param alpha Type I error rate (e.g., 0.05 for 5%)
#' @param beta Type II error rate (e.g., 0.20 for 80% power)
#' @param d Effect size (e.g., mean difference to detect in standard deviation units of sigma_true)
#' @param sem Standard error of measurement (SEM)
#' @param sigma_pop Population standard deviation (σ_pop)
#'
#' @return Required sample size (n)
#' @examples
#' sample_size(alpha = 0.05, beta = 0.20, d = 0.5, sem = 1, sigma_true = 5)
#' sample_size(alpha = 0.05, beta = 0.20, d = 0.5, sem = c(0, 0.22, 0.32, 0.45, 0.55), sigma_true = 1)
sample_size <- function(alpha, beta, d, sigma_error, sigma_true) {
  dadj <- d / ((1 + (sem^2 / sigma_true^2))^0.5)
  z_alpha <- qnorm(1 - alpha / 2)
  z_beta <- qnorm(1 - beta)
  n <- ((z_alpha + z_beta)^2 / dadj^2) * (1 + (sem^2 / sigma_true^2))
  ceiling(n) # Round up to next whole number
}
