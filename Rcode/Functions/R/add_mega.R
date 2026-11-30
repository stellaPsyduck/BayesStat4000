#' Add to Mega plot
#'
#' Way to easily add a plot to the mega plot in a pakcage friendly manner
#'
#' @param name is a string to name the plot
#' @param plot is the ggplot object to add to megaplot
#' @param plot_count the plot you are at
#'
#' @return The new mega plot
#' @export
#'

add_mega <- function(name, mega_plot, plot, plot_count) {
  mega_plot[[plot_count]] <- plot
  names(mega_plot)[plot_count] <- name

  return(mega_plot)
}
