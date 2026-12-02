#' Gelman Rubin
#'
#' Calculating the Gelman rubin statistic from the caculation in pg 184 of BDA
#' Also referencing the CRAN library to see their function set up
#'
#' @param x a list of MCMC chains using the mc.list() object form
#'
#' @return the R hat
#' @export
#'
#'

gelman_rubin <- function(psi) {

  # robust code :-)
  if (nchain(psi) < 2)
    stop("You need at least two chains")

  Niter <- niter(psi)
  Nchain <- nchain(psi)
  Nvar <- nvar(psi)
  psi_names <- varnames(psi)

  # Calculating the W
  psi <- lapply(psi, as.matrix)
  ## sample variance in equation
  s2 <- array(sapply(psi, var, simplify=TRUE), dim=c(Nvar,Nvar,Nchain))
  W <- (1/Nchain)*sum(s2) # The means

  # Calculating B - the two chains
  psi_bars <- sapply(psi, mean)
  psi_bar <- sum(psi_bars)/Nchain

  B <- (Niter / (Nchain - 1)) * sum((psi_bars - psi_bar)^2)

  # Calculating Var Hat
  var_hat <- (((Niter-1)/(Niter))*W) + (1/Niter)*B

  # Getting Rhat
  R_hat <- sqrt(var_hat/W)

  return(R_hat)
}
