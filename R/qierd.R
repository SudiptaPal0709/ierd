#' Quantile Function of the Inverted Exponentiated Rayleigh Distribution
#'
#' This function computes the quantile function (inverse CDF) of the
#' Inverted Exponentiated Rayleigh distribution.
#'
#' @details
#' The quantile function is mathematically defined as:
#' \deqn{Q(p) = \sqrt{\frac{-\beta}{\log(1 - (1 - p)^{1/\alpha})}}}
#' for \eqn{0 \le p \le 1}, where \eqn{\alpha} is the shape parameter and \eqn{\beta} is the scale parameter.
#'
#' @param p A numeric vector of probabilities.
#' @param shape A strictly positive numeric value for the shape parameter (\eqn{\alpha}).
#' @param scale A strictly positive numeric value for the scale parameter (\eqn{\beta}).
#'
#' @return A numeric vector of quantiles evaluated at \code{p}.
#' @export
#'
#' @examples
#' # Compute the quantiles at various probability values (e.g., quartiles)
#' qierd(p = c(0.25, 0.5, 0.75), shape = 2, scale = 1)
qierd <- function(p, shape, scale) {
  if (any(shape <= 0) | any(scale <= 0)) {
    stop("Parameters 'shape' and 'scale' must be strictly positive (> 0).")
  }
  if (any(p < 0 | p > 1, na.rm = TRUE)) {
    warning("NaNs produced: probabilities 'p' must be between 0 and 1.")
  }

  q <- sqrt(-scale / log(1 - (1 - p)^(1 / shape)))

  # Handle edge cases and out-of-bounds values
  q[p < 0 | p > 1] <- NaN
  q[p == 0] <- 0
  q[p == 1] <- Inf

  return(q)
}
