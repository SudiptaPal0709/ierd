# Prevent CRAN warnings about unquoted variables in dplyr and ggplot2
utils::globalVariables(c("t", "shape", "scale", "cdf", "combo_label"))

#' Plot Multiple Inverted Exponentiated Rayleigh CDFs
#'
#' This function creates a ggplot2 visualization of the pierd CDF
#' across combinations of shape and scale parameters.
#'
#' @param shape A numeric vector of strictly positive shape parameters.
#' @param scale A numeric vector of strictly positive scale parameters.
#' @param lower A numeric value for the lower bound of the x-axis (default is 0.01).
#' @param upper A numeric value for the upper bound of the x-axis (default is 7.5).
#' @param paired Logical. If FALSE (default), creates a full grid of all possible
#'   shape and scale combinations. If TRUE, pairs the shape and scale vectors
#'   element-by-element (vectors must be the same length).
#'
#' @return A \code{ggplot} object showing the cumulative distribution curves.
#' @export
#'
#' @examples
#' # Full grid: 2 shapes * 2 scales = 4 curves
#' plot_pierd(shape = c(1, 2), scale = c(1, 2))
#'
#' # Paired: 2 specific combinations = 2 curves
#' plot_pierd(shape = c(1, 2), scale = c(1, 2), paired = TRUE)
plot_pierd <- function(shape, scale, lower = 0.01, upper = 7.5, paired = FALSE) {
  if (any(shape <= 0) | any(scale <= 0)) {
    stop("Parameters 'shape' and 'scale' must be strictly positive (> 0).")
  }
  if (lower >= upper) {
    stop("'lower' must be strictly less than 'upper'.")
  }

  # 1. Create a sequence of t values
  t_seq <- seq(lower, upper, length.out = 1000)

  # 2. Handle Paired vs. Grid combinations
  if (paired) {
    if (length(shape) != length(scale)) {
      stop("When paired = TRUE, 'shape' and 'scale' vectors must be the exact same length.")
    }
    # Bind them side-by-side to prevent mixing all combinations
    param_pairs <- data.frame(shape = shape, scale = scale)
    df_base <- tidyr::crossing(t = t_seq, param_pairs)
  } else {
    # Build the full cartesian grid of all combinations
    df_base <- tidyr::crossing(t = t_seq, shape = shape, scale = scale)
  }

  # 3. Calculate CDF and Labels
  df_ierd <- df_base %>%
    dplyr::mutate(
      cdf = pierd(t = t, shape = shape, scale = scale),
      combo_label = paste("Shape:", shape, "| Scale:", scale)
    )

  # 4. Generate the plot
  p <- ggplot2::ggplot(df_ierd, ggplot2::aes(x = t, y = cdf, color = combo_label)) +
    ggplot2::geom_line(linewidth = 1.2) +
    ggplot2::labs(
      title = "IERD CDF Curves",
      subtitle = ifelse(paired, "Specific paired shape and scale parameters", "Grid of shape and scale parameters"),
      x = "Time (t)",
      y = "Cumulative Probability F(t)",
      color = "Parameter Pairs"
    ) +
    ggplot2::theme_minimal()

  return(p)
}
