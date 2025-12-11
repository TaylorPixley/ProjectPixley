#' Factor analysis of the stock return data (Example 9.4)
#'
#' Performs orthogonal factor analysis of the \code{stockReturns} data using
#' the principal component method, for 1- and 2-factor solutions as in
#' Example 9.4. The function returns loadings, communalities, specific
#' variances, and proportion of variance explained, and produces a loading
#' plot for the two-factor solution.
#'
#' @return A list with components:
#' \describe{
#'   \item{R}{Sample correlation matrix.}
#'   \item{eigenvalues}{Eigenvalues of the correlation matrix.}
#'   \item{loadings_1}{Factor loadings for the 1-factor solution.}
#'   \item{communalities_1}{Communalities for the 1-factor solution.}
#'   \item{specific_1}{Specific variances for the 1-factor solution.}
#'   \item{prop_var_1}{Proportion of variance explained by 1 factor.}
#'   \item{loadings_2}{Factor loadings for the 2-factor solution.}
#'   \item{communalities_2}{Communalities for the 2-factor solution.}
#'   \item{specific_2}{Specific variances for the 2-factor solution.}
#'   \item{prop_var_2}{Proportion of variance explained by 2 factors.}
#'   \item{table_1}{Summary table for the one-factor solution
#'     (similar to left part of Table 9.2).}
#'   \item{table_2}{Summary table for the two-factor solution
#'     (similar to right part of Table 9.2).}
#' }
#'
#' @importFrom stats cor
#' @importFrom graphics plot text abline
#' @export
stock_factor_analysis <- function() {

  # Avoid R CMD check NOTE
  stockReturns <- stockReturns

  # Correlation matrix for the 5 stocks
  R <- cor(stockReturns)

  # Eigen decomposition
  eig <- eigen(R)
  values  <- eig$values
  vectors <- eig$vectors
  p <- ncol(R)

  # Helper: principal-component factor solution with m factors
  get_factor_solution <- function(m) {
    A   <- vectors[, 1:m, drop = FALSE]         # eigenvectors
    lam <- values[1:m]                          # eigenvalues
    L   <- A %*% diag(sqrt(lam), nrow = m)      # loadings
    communalities <- rowSums(L^2)
    specific      <- 1 - communalities
    prop_var      <- sum(lam) / p
    list(
      loadings = L,
      communalities = communalities,
      specific = specific,
      prop_var = prop_var
    )
  }

  # 1-factor solution
  sol1 <- get_factor_solution(1)

  # 2-factor solution
  sol2 <- get_factor_solution(2)

  var_names <- colnames(stockReturns)

  # Tables similar to Table 9.2
  table_1 <- data.frame(
    Variable   = var_names,
    Loading_F1 = as.numeric(sol1$loadings[, 1]),
    Specific   = as.numeric(sol1$specific)
  )

  table_2 <- data.frame(
    Variable   = var_names,
    Loading_F1 = as.numeric(sol2$loadings[, 1]),
    Loading_F2 = as.numeric(sol2$loadings[, 2]),
    Specific   = as.numeric(sol2$specific)
  )

  # ----- Loading plot for the 2-factor solution -----
  plot(
    sol2$loadings[, 1], sol2$loadings[, 2],
    xlab = "Factor 1 loading",
    ylab = "Factor 2 loading",
    main = "Two-factor loadings (Example 9.4)",
    xlim = range(sol2$loadings[, 1]) * 1.2,
    ylim = range(sol2$loadings[, 2]) * 1.2
  )
  abline(h = 0, v = 0, lty = 2)
  text(
    sol2$loadings[, 1],
    sol2$loadings[, 2],
    labels = var_names,
    pos = 3
  )

  # Return results
  list(
    R              = R,
    eigenvalues    = values,
    loadings_1     = sol1$loadings,
    communalities_1= sol1$communalities,
    specific_1     = sol1$specific,
    prop_var_1     = sol1$prop_var,
    loadings_2     = sol2$loadings,
    communalities_2= sol2$communalities,
    specific_2     = sol2$specific,
    prop_var_2     = sol2$prop_var,
    table_1        = table_1,
    table_2        = table_2
  )
}
