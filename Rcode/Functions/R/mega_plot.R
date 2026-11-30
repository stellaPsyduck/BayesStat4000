#' Saving Mega Plot
#'
#' Makes a bigger plot for all the results on a readable grid.
#' SPECIFIC FOR SIMLUATION STUDY 1
#'
#' @param plots Vector of plots added and initialized with package functions
#' @param title of plot
#' @param file_name the output file name you wnat (include folder path)
#'
#' @return list of the "low"er and "up"per bounds
#' @export
#'

mega_plot <- function(plots, title, file_name){
  grid <- patchwork::wrap_plots(
    plots,
    ncol = 4,
    guides = "collect",
    axis_titles = "collect"
  ) & patchwork::plot_annotation(title = title) &
    theme_minimal(base_size = 8) &
    theme(
      plot.title = element_text(size = 9, hjust = 0.5),
      axis.text = element_text(size = 7),
      axis.title = element_text(size = 9),
      panel.grid.minor = element_blank(),
      plot.margin = margin(2, 2, 2, 2),
      legend.position = "bottom"
    )

  ggsave(file_name, plot = grid,
         width = 16, height = 12, units = "in", dpi = 300)
  }
