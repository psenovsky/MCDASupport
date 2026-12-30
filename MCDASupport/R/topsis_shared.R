#' Shared helpers for the TOPSIS family of methods (internal use only)
#'
#' @description
#' Common building blocks used by \link{topsis} and its fuzzy/grey variants
#' (e.g. \link{grey_topsis}): weighting of a normalized performance matrix,
#' relative closeness and assembly of the final result data frame.
#'
#' @name topsis_shared
#' @keywords internal
NULL

#' Relative closeness of alternatives to the ideal solution
#'
#' @description
#' Computes \mjsdeqn{C_i = \frac{D^-_i}{D^-_i + D^*_i}} from crisp distances to
#' the anti-ideal and ideal solution. Shared by all TOPSIS variants.
#'
#' @param d_ideal numeric vector of distances to the ideal solution
#' @param d_anti numeric vector of distances to the anti-ideal solution
#'
#' @return named numeric vector of closeness values in interval 0-1
#'
#' @keywords internal
topsis_closeness <- function(d_ideal, d_anti) {
  closenes <- d_anti / (d_anti + d_ideal)
  names(closenes) <- names(d_anti)
  closenes
}

#' Assemble the final TOPSIS result
#'
#' @description
#' Computes relative closeness, ordering and the result data frame from crisp
#' distances to the ideal and anti-ideal solution. Shared by all TOPSIS
#' variants.
#'
#' @param d_ideal numeric vector of distances to the ideal solution
#' @param d_anti numeric vector of distances to the anti-ideal solution
#'
#' @return list with elements \code{closeness} (named vector),
#'   \code{closeness_ord} (descending order) and \code{result} (data frame with
#'   \code{ideal}, \code{anti-ideal}, \code{closeness} and \code{rank})
#'
#' @keywords internal
topsis_result <- function(d_ideal, d_anti) {
  closenes <- topsis_closeness(d_ideal, d_anti)
  ordered_c <- sort(closenes, decreasing = TRUE)
  result <- data.frame(
    d_ideal,
    d_anti,
    closenes,
    rank(-closenes, ties.method = "max")
  )
  colnames(result) <- c("ideal", "anti-ideal", "closeness", "rank")
  rownames(result) <- names(d_ideal)
  list(
    closeness = closenes,
    closeness_ord = ordered_c,
    result = result
  )
}

#' Apply criteria weights to a normalized performance matrix
#'
#' @description
#' Multiplies each criterion (all its components in case of a 3D array of fuzzy
#' / grey numbers) by the corresponding crisp weight.
#'
#' @param pm normalized performance matrix (2D matrix/data frame or 3D array
#'   with criteria in columns)
#' @param w numeric vector of criteria weights
#'
#' @return weighted normalized performance matrix with preserved dimnames
#'
#' @keywords internal
topsis_weight_pm <- function(pm, w) {
  v <- sweep(pm, MARGIN = 2, STATS = w, FUN = `*`)
  dimnames(v) <- dimnames(pm)
  v
}
