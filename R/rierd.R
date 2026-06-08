#' Random Numbers from the Inverted Exponentiated Rayleigh Distribution
#'
#' This function generates random numbers from an Inverted Exponentiated
#' Rayleigh distribution using inverse transform sampling.
#'
#' @param n An integer specifying the number of random values to return.
#' @param shape A strictly positive numeric value for the shape parameter.
#' @param scale A strictly positive numeric value for the scale parameter.
#'
#' @return A numeric vector of length \code{n} containing the generated random numbers.
#' @export
#'
#' @examples
#' # Generate 10 random numbers with shape = 2 and scale = 1
#' rierd(n = 10, shape = 2, scale = 1)
rierd <- function(n, shape, scale) {
  if (any(shape <= 0) | any(scale <= 0)) {
    stop("Parameters 'shape_alpha' and 'scale_beta' must be strictly positive (> 0).")
  }
  if (n < 0 || !is.numeric(n)) {
    stop("Sample size 'n' must be a positive integer.")
  }

  # Using stats::runif() to follow strict package rules!
  u <- stats::runif(n)
  x <- sqrt(-scale / log(1 - (1 - u)^(1 / shape)))

  return(x)
}
