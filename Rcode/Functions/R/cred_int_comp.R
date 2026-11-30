#' Credible Interval Comparison
#'
#' Creates a ggplot for easy comparisoin of the HDI and ET credible
#' intervals
#'
#' @param samples vector of samples to find interval of
#' @param title of the plot
#' @param alpha the confidence level of interest
#'
#' @return ggplot of comparision
#' @export
#'


cred_int_comp <- function(samples, title, alpha = 0.05) {

  samples <- na.omit(samples)

  # Labels used consistently throughout the function
  percent <- sprintf("%g%%", ((1-alpha) * 100))

  posterior_label    <- "Posterior"
  hdi_region_label   <- paste(percent, "HDI region")
  hdi_boundary_label <- paste(percent, "HDI boundaries")
  threshold_label    <- paste(percent, "HDI threshold")
  eti_label          <- paste(percent, "equal-tailed interval")

  # Density estimate
  density_estimate <- density(samples)

  density_df <- data.frame(
    x = density_estimate$x,
    y = density_estimate$y
  )

  # HDI
  hdi <- cred_int_hd(samples, prob = 1-alpha)

  lower <- hdi[["lower"]]
  upper <- hdi[["upper"]]

  # Density heights at the HDI endpoints
  endpoint_heights <- approx(
    x = density_df$x,
    y = density_df$y,
    xout = c(lower, upper)
  )$y

  lower_height <- endpoint_heights[1]
  upper_height <- endpoint_heights[2]

  hdi_threshold <- mean(endpoint_heights)

  # Shade between the parameter endpoints, not density heights
  shaded_df <- density_df[
    density_df$x >= lower &
      density_df$x <= upper,
  ]

  hdi_boundaries <- data.frame(
    boundary = c(lower, upper),
    component = hdi_boundary_label
  )

  threshold_data <- data.frame(
    threshold = hdi_threshold,
    component = threshold_label
  )

  # Equal-tailed interval
  eti <- cred_int_et(samples, alpha = alpha)

  eti_boundaries <- data.frame(
    boundary = c(eti$low, eti$up),
    component = eti_label
  )

  colour_values <- setNames(
    c(
      "black",
      "#3B82F6",
      "red",
      "orange"
    ),
    c(
      posterior_label,
      hdi_boundary_label,
      threshold_label,
      eti_label
    )
  )

  fill_values <- setNames(
    "#9DB9E2",
    hdi_region_label
  )

  return_me <- ggplot(density_df, aes(x = x, y = y)) +
    geom_area(
      data = shaded_df,
      aes(fill = hdi_region_label),
      alpha = 0.7
    ) +
    geom_line(
      aes(colour = posterior_label),
      linewidth = 0.7
    ) +
    geom_vline(
      data = hdi_boundaries,
      aes(
        xintercept = boundary,
        colour = component
      ),
      linetype = "dashed",
      linewidth = 1
    ) +
    geom_hline(
      data = threshold_data,
      aes(
        yintercept = threshold,
        colour = component
      ),
      linetype = "dashed",
      linewidth = 1
    ) +
    geom_vline(
      data = eti_boundaries,
      aes(
        xintercept = boundary,
        colour = component
      ),
      linetype = "dotted",
      linewidth = 1
    ) +
    scale_colour_manual(
      name = NULL,
      values = colour_values,
      breaks = names(colour_values)
    ) +
    scale_fill_manual(
      name = NULL,
      values = fill_values,
      breaks = names(fill_values)
    ) +
    guides(
      colour = guide_legend(order = 1),
      fill = guide_legend(order = 2)
    ) +
    labs(
      title = title,
      x = "Value",
      y = "Density"
    ) +
    theme_minimal() +
    theme(
      legend.position = "right",
      legend.key = element_blank()
    )

  return(return_me)
}
