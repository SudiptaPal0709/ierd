#' Density of the Inverted Exponentiated Rayleigh Distribution
#'
#' This function computes the probability density function (PDF) of the
#' Inverted Exponentiated Rayleigh distribution.
#'
#' @details
#' The probability density function is mathematically defined as:
#' \deqn{f(x) = 2 \alpha \beta x^{-3} \exp(-\beta / x^2) (1 - \exp(-\beta / x^2))^{\alpha - 1}}
#' for \eqn{x > 0}, where \eqn{\alpha} is the shape parameter and \eqn{\beta} is the scale parameter.
#'
#' @param x A numeric vector of quantiles.
#' @param shape A strictly positive numeric value for the shape parameter (\eqn{\alpha}).
#' @param scale A strictly positive numeric value for the scale parameter (\eqn{\beta}).
#'
#' @return A numeric vector of density values evaluated at \code{x}.
#' @export
#'
#' @examples
#' # Compute the density at various values of x
#' dierd(x = c(0.5, 1, 1.5, 2), shape = 2, scale = 1)
dierd <- function(x, shape, scale) {
  if (any(shape <= 0) | any(scale <= 0)) {
    stop("Parameters 'shape_alpha' and 'scale_beta' must be strictly positive (> 0).")
  }

  suppressWarnings({
    density <- 2 * shape * scale * (x^(-3)) * exp(-scale / (x^2)) * (1 - exp(-scale / (x^2)))^(shape - 1)
  })

  # Ensure density is 0 for x <= 0
  density[x <= 0] <- 0

  return(density)
}
