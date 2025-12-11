#' Concordant first letters for numerals in 11 languages
#'
#' A symmetric 11 x 11 matrix giving, for each pair of languages, the number
#' of numerals from 1 to 10 that share the same first letter (concordant) when
#' written in the Roman alphabet. The diagonal elements are 10, corresponding
#' to comparing each language with itself.
#'
#' These data are based on Tables 12.2 and 12.3 in Johnson and Wichern and are
#' used in Example 12.2 to illustrate similarity and clustering of languages.
#'
#' \itemize{
#'   \item English
#'   \item Norwegian
#'   \item Danish
#'   \item Dutch
#'   \item German
#'   \item French
#'   \item Spanish
#'   \item Italian
#'   \item Polish
#'   \item Hungarian
#'   \item Finnish
#' }
#'
#' Row and column names of the matrix are the full language names.
#'
#' @format An 11 x 11 numeric matrix.
#'
#' @source Johnson & Wichern, \emph{Applied Multivariate Statistical Analysis},
#'   Tables 12.2 and 12.3.
"langConcord"
