#' PCA for the Madison socioeconomic data (Example 8.3)
#'
#' Perform principal component analysis on the \code{madisonSocio} dataset
#' from Johnson & Wichern Example 8.3. By default, PCA is done on the
#' covariance matrix (no scaling), as in the textbook. A scree plot is
#' automatically produced.
#'
#' @param scale_data Logical; should the variables be scaled to unit variance
#'   before performing PCA? Default is \code{FALSE}, corresponding to PCA on
#'   the covariance matrix as in the example.
#'
#' @return A list with elements:
#' \describe{
#'   \item{pca}{The \code{prcomp} object.}
#'   \item{eigenvalues}{Vector of eigenvalues (variances of the components).}
#'   \item{prop_var}{Proportion of variance explained by each component.}
#'   \item{cum_prop_var}{Cumulative proportion of variance explained.}
#' }
#' @importFrom stats prcomp
#' @importFrom utils data
#'
#' @examples
#' \dontrun{
#'   out <- madison_pca()
#'   out$prop_var
#' }
#'
#' @export
madison_pca <- function(scale_data = FALSE) {

  # make dataset available
  madisonSocio <- get("madisonSocio", envir = asNamespace("ProjectPixley"))


  # run PCA
  fit <- prcomp(
    madisonSocio,
    center = TRUE,
    scale. = scale_data
  )

  # eigenvalues and variance explained
  eigenvalues <- fit$sdev^2
  prop_var <- eigenvalues / sum(eigenvalues)
  cum_prop_var <- cumsum(prop_var)

  # ----- Scree Plot -----
  plot(
    seq_along(eigenvalues), eigenvalues,
    type = "b",
    xlab = "Principal Component",
    ylab = "Eigenvalue",
    main = "Scree Plot for Madison PCA"
  )

  # return analysis results
  list(
    pca = fit,
    eigenvalues = eigenvalues,
    prop_var = prop_var,
    cum_prop_var = cum_prop_var
  )
}
