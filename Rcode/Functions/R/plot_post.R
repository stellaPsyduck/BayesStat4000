#' Plot Posterior
#'
#' Makes a basic R plot of the posterior
#'
#' @param samples vector of samples to find interval of
#' @param title string for title of plot
#' @param truth true value of parameter (optional)
#' @param alpha the confidence level of interest
#' @param legend bool on if you want a legent
#' @param hdi if you want the high density interval
#'
#' @return ggplot object with data relevant to sampled data
#' @export
#'
#'
plot_post <- function(samples, title, truth=NULL, alpha=0.05, legend=FALSE) {
                      # curve_func=NULL, curve_val=NULL) {
  library(ggplot2)

  cred <- cred_int_et(samples, alpha = alpha)
  cred_name <- sprintf("%.0f%% credible interval", 100 * (1 - alpha))

  # Match the breaks from hist(samples, "FD")
  breaks <- hist(samples, breaks = "FD", plot = FALSE)$breaks

  interval <- data.frame(
    low = cred$low,
    up = cred$up,
    label = cred_name
  )

  reference_lines <- data.frame(
    value = mean(samples),
    label = "Sample Mean"
  )

  colour_values <- c("Sample Mean" = "red")

  if (!is.null(truth)) {
    reference_lines <- rbind(
      reference_lines,
      data.frame(value = truth, label = "True Value")
    )

    colour_values <-c(colour_values, "True Value" = "purple")
  }

  # if (!is.null(curve_func)) {
  #   colour_values <-c(colour_values, "Prior" = "orange")
  # }


  df <- data.frame(value = samples)

  return_me <- ggplot(df, aes(x = value)) +
    geom_histogram(
      breaks = breaks, fill = "#BBD7EA", colour = "white"
    ) +
    geom_rect(
      data = interval,
      aes(xmin = low, xmax = up, ymin = -Inf, ymax = Inf,
          fill = label),
      inherit.aes = FALSE, alpha = 0.2
    ) +
    geom_vline(
      data = reference_lines,
      aes(xintercept = value, colour = label), linewidth = 0.8
    ) +
    scale_fill_manual(values = setNames("pink", cred_name), name = NULL) +
    scale_colour_manual(
      values = colour_values,
      name = NULL
    ) +
    guides(
      colour = guide_legend(order = 1),
      fill = guide_legend(order = 2)
    ) +
    labs(title = title, x = "Value", y = "Frequency") +
    theme_minimal() +
    theme(legend.position = if (legend) "right" else "none")

  # if (!is.null(curve_func)) {
  #   return_me <- return_me +
  #     stat_function(
  #       fun = curve_func,
  #       args = curve_val,
  #       colour = "orange",
  #       linewidth = 0.8
  #     )
  # }

  return(return_me)

}
