#' Paired Hotelling T^2 test for the effluent data (Example 6.1)
#'
#' Performs a paired multivariate comparison of the commercial lab and the
#' state lab using Hotelling's T^2 statistic, based on the effluent data.
#' The function computes the T^2 statistic, its F-equivalent, a p-value,
#' simultaneous confidence intervals for the mean differences, and produces
#' a simple plot of the paired differences.
#'
#' @param alpha Significance level for the test and simultaneous intervals.
#'   Default is 0.05.
#'
#' @return A list with components:
#' \describe{
#'   \item{T2}{Hotelling's T^2 statistic.}
#'   \item{F_equiv}{The F-equivalent of T^2.}
#'   \item{df1}{Numerator degrees of freedom (p).}
#'   \item{df2}{Denominator degrees of freedom (n - p).}
#'   \item{p_value}{P-value for the test.}
#'   \item{mean_diff}{Vector of mean differences (commercial - state).}
#'   \item{Sd}{Sample covariance matrix of the differences.}
#'   \item{ci}{Data frame of simultaneous confidence intervals for each
#'     component of the mean difference.}
#' }
#'
#' @importFrom stats cov qf pf
#' @importFrom graphics plot points segments abline
#' @export
paired_hotelling_effluent <- function(alpha = 0.05) {

  # Prevent R CMD check NOTE about effluent
  effluent <- effluent

  # Use only the BOD and SS measurements
  d1 <- effluent$bod_commercial - effluent$bod_state
  d2 <- effluent$ss_commercial - effluent$ss_state

  D <- cbind(d1, d2)
  colnames(D) <- c("BOD_diff", "SS_diff")

  n <- nrow(D)
  p <- ncol(D)

  # Sample mean vector and covariance matrix of differences
  dbar <- colMeans(D)
  Sd   <- cov(D)

  # Hotelling's T^2 statistic
  T2 <- as.numeric(n * t(dbar) %*% solve(Sd) %*% dbar)

  # F-equivalent, critical region is based on:
  # (p (n-1) / (n - p)) * F_{p, n-p}(alpha)
  F_equiv <- ( (n - p) / (p * (n - 1)) ) * T2
  df1 <- p
  df2 <- n - p

  p_value <- 1 - pf(F_equiv, df1, df2)

  # Simultaneous confidence intervals for each component
  # factor = sqrt( (p (n-1) / (n - p)) * F_{p, n-p}(1 - alpha) )
  factor <- sqrt( (p * (n - 1) / (n - p)) * qf(1 - alpha, df1, df2) )

  se <- sqrt( diag(Sd) / n )

  lower <- dbar - factor * se
  upper <- dbar + factor * se

  ci_tab <- data.frame(
    component = c("BOD_diff", "SS_diff"),
    mean      = as.numeric(dbar),
    lower     = as.numeric(lower),
    upper     = as.numeric(upper)
  )

  # --------- Plot: differences with mean and intervals ----------
  plot(
    D[, 1], D[, 2],
    xlab = "BOD difference (commercial - state)",
    ylab = "SS difference (commercial - state)",
    main = "Paired differences and mean (Example 6.1)"
  )

  # Add mean difference as a highlighted point
  points(dbar[1], dbar[2], pch = 19)

  # Add lines showing the simultaneous CIs for each axis
  segments(lower[1], dbar[2], upper[1], dbar[2])   # horizontal CI for BOD
  segments(dbar[1], lower[2], dbar[1], upper[2])   # vertical CI for SS

  abline(h = 0, lty = 2)
  abline(v = 0, lty = 2)

  # Return results as a list
  list(
    T2        = T2,
    F_equiv   = F_equiv,
    df1       = df1,
    df2       = df2,
    p_value   = p_value,
    mean_diff = dbar,
    Sd        = Sd,
    ci        = ci_tab
  )
}
