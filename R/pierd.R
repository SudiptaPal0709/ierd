#' Cumulative Distribution Function of the Inverted Exponentiated Rayleigh Distribution
#'
#' This function computes the Cumulative Distribution Function (CDF) of the
#' Inverted Exponentiated Rayleigh distribution.
#'
#' @details
#' The cumulative distribution function is mathematically defined as:
#' \deqn{F(t) = 1 - (1 - \exp(-\beta / t^2))^\alpha}
#' for \eqn{t > 0}, where \eqn{\alpha} is the shape parameter and \eqn{\beta} is the scale parameter.
#'
#' @param t A numeric vector of quantiles.
#' @param shape A strictly positive numeric value for the shape parameter (\eqn{\alpha}).
#' @param scale A strictly positive numeric value for the scale parameter (\eqn{\beta}).
#'
#' @return A numeric vector of cumulative probabilities evaluated at \code{t}.
#' @export
#'
#' @examples
#' # Compute the cumulative probabilities at various values of t
#' pierd(t = c(0.5, 1, 1.5, 2), shape = 2, scale = 1)
pierd <- function(t, shape, scale) {
  if (any(shape <= 0) | any(scale <= 0)) {
    stop("Parameters 'shape' and 'scale' must be strictly positive (> 0).")
  }

  cdf <- 1 - ((1 - exp(-scale / (t^2)))^shape)

  # Ensure CDF is 0 for t <= 0
  cdf[t <= 0] <- 0

  return(cdf)
}
