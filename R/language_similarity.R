#' Language similarity via concordance, clustering, and MDS
#'
#' Uses the concordance matrix \code{langConcord} (Table 12.3) to measure
#' similarities among 11 European languages. Concordances are converted to
#' distances, hierarchical clustering is performed, and a two-dimensional
#' classical multidimensional scaling (MDS) solution is computed. A
#' dendrogram and an MDS map are produced.
#'
#' By default the function uses the packaged dataset \code{langConcord}, but
#' a user-supplied concordance matrix can be given via the \code{concord}
#' argument.
#'
#' @param concord Optional symmetric matrix of concordance counts.
#'   If \code{NULL}, the internal dataset \code{langConcord} is used.
#' @param max_score The maximum possible concordance score; for numerals
#'   1--10 this is 10. Distances are computed as \code{max_score - concord}.
#'
#' @return A list with components:
#' \describe{
#'   \item{concord}{The concordance matrix used in the analysis.}
#'   \item{dist_matrix}{The full distance matrix (11 x 11 numeric).}
#'   \item{dist}{The corresponding \code{"dist"} object.}
#'   \item{hclust}{The hierarchical clustering object from \code{hclust}.}
#'   \item{mds}{A data frame with the two-dimensional MDS coordinates.}
#' }
#'
#' @importFrom stats as.dist hclust cmdscale
#' @importFrom graphics plot text abline
#' @export
language_similarity <- function(concord = NULL, max_score = 10) {

  if (is.null(concord)) {
    concord <- get("langConcord", envir = asNamespace("ProjectPixley"))
  }

  C <- as.matrix(concord)

  # Convert concordances to distances
  Dmat <- max_score - C
  diag(Dmat) <- 0
  D <- as.dist(Dmat)

  # ---- Hierarchical clustering (average linkage) ----
  hc <- hclust(D, method = "average")

  # Plot dendrogram
  plot(
    hc,
    main = "Language similarity dendrogram",
    xlab = "",
    sub  = ""
  )

  # ---- Classical MDS in 2 dimensions ----
  coords <- cmdscale(D, k = 2)
  mds_df <- data.frame(
    Dim1 = coords[, 1],
    Dim2 = coords[, 2],
    Language = rownames(C)
  )

  # Plot MDS map
  plot(
    mds_df$Dim1, mds_df$Dim2,
    type = "n",
    xlab = "MDS Dimension 1",
    ylab = "MDS Dimension 2",
    main = "MDS map of language similarity"
  )
  abline(h = 0, v = 0, lty = 2)
  text(
    mds_df$Dim1,
    mds_df$Dim2,
    labels = mds_df$Language,
    pos = 3
  )

  # Return results
  list(
    concord     = C,
    dist_matrix = Dmat,
    dist        = D,
    hclust      = hc,
    mds         = mds_df
  )
}
