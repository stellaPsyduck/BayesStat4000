#' Trace Conjugate
#'
#' Creates trace plot for given samples
#'
#' @param samples the samples of the posterior
#' @param true_value the true value of interest
#' @param title the titile of the values
#'
#' @return a ggplot of the traced data
#' @export
#'
trace <- function(samples, true_value, title) {

  trace_data <- data.frame(
    iteration = seq_along(samples),
    draw = samples
  )

  the_plot <- ggplot(trace_data, aes(x = iteration, y = draw)) +
    geom_line(linewidth = 0.3, alpha = 0.7) +
    geom_hline(
      yintercept = true_value,
      colour = "green",
      linetype = "dashed",
      linewidth = 1.3
    ) +
    labs(
      x = "Gibbs iteration",
      y = "Sampled value",
      title=title
    ) +
    theme_minimal()

  return(the_plot)
}
