#' Initialize mega plot
#'
#' Creates a mega plot in a fomrat friendly for package
#'
#'
#' @return A mega plot with nothing saved to it
#' @export
#'

init_mega_plot <- function() {
    mega_plot <- vector("list", 16)
    names(mega_plot) <- rep("", 16)

    return(mega_plot)
}
