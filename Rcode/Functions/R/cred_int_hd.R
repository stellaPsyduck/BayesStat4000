#' Credible Interval (High Density)
#'
#' Calculates the credible interval high density.
#'
#' From: https://rpubs.com/enwuliu/1433110
#'
#' @param samples vector of samples to find interval of
#' @param alpha the confidence level of interest
#'
#' @return list of the "low"er and "up"per bounds
#' @export
#'

cred_int_hd <- function(samples, prob = 0.95) {
    alpha <- 1 - prob
    n <- length(samples)
    sorted_samples <- sort(samples)

    # Number of samples to include
    interval_size <- floor(prob * n)

    # Find shortest interval
    widths <- sorted_samples[(interval_size):n] - sorted_samples[1:(n - interval_size + 1)]
    idx <- which.min(widths)

    return(c(lower = sorted_samples[idx],
      upper = sorted_samples[idx + interval_size - 1]))

}
