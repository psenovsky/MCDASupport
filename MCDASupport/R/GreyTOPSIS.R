#' TOPSIS decision support method for grey (interval) numbers
#'
#' @description
#' Grey-TOPSIS extends the classical TOPSIS method (\link{topsis}) to
#' evaluations expressed as grey (interval) numbers \mjseqn{[a_{ij}^l, a_{ij}^r]}.
#' Values of each criterion are normalized using vector normalization, cost
#' criteria are converted by taking the reciprocal of the interval, and the
#' given crisp weights are applied to both bounds of each interval.
#'
#' Positive and negative ideal solutions are determined component-wise:
#'
#' \mjsdeqn{v_j^+ = (max_i v_{ij}^l, max_i v_{ij}^r)}
#'
#' \mjsdeqn{v_j^- = (min_i v_{ij}^l, min_i v_{ij}^r)}
#'
#' Distances between two interval numbers \mjseqn{C = [c^l, c^r]} and
#' \mjseqn{D = [d^l, d^r]} are crisp numbers computed as
#'
#' \mjsdeqn{d(C, D) = \sqrt{((c^l - d^l)^2 + (c^r - d^r)^2)/2}}
#'
#' and summed over criteria to obtain separation from the ideal and anti-ideal
#' solution. Relative closeness \mjsdeqn{C_i = D_i^- / (D_i^- + D_i^+)} is then
#' used to rank alternatives identically to the classical method.
#'
#' Note: cost criteria require strictly positive bounds (both endpoints), since
#' their normalization takes the reciprocal of the interval. Non-positive bounds
#' in a cost criterion stop the computation with an error.
#'
#' @references
#' Zhang, X., Feng, S., Shen, M. et al. An Extended G-TOPSIS Method for Hybrid
#' Multi-criteria Group Decision-Making Based on Prospect Theory. Int. J. Fuzzy
#' Syst. (2026). https://doi.org/10.1007/s40815-026-02224-z
#'
#' @author Pavel Šenovský \email{pavel.senovsky@vsb.cz}
#'
#' @keywords TOPSIS grey intervals
grey_topsis <- R6Class("grey_topsis",
  public = list(

    #' @field pm_orig original (not transformed) grey performance matrix
    pm_orig = NULL,

    #' @field pm grey performance matrix in original scale (normalization
    #'  handles cost criteria directly)
    pm = NULL,

    #' @field w vector of criteria weights
    w = NULL,

    #' @field minmax validated direction (max or min) of each criterion
    minmax = NULL,

    #' @field normPM normalized grey performance matrix
    normPM = NULL,

    #' @field weightPM weighted normalized grey performance matrix
    weightPM = NULL,

    #' @field A_ideal positive ideal solution (intervals per criterion)
    A_ideal = NULL,

    #' @field A_anti anti-ideal solution (intervals per criterion)
    A_anti = NULL,

    #' @field D_ideal crisp distance of alternatives to ideal variant
    D_ideal = NULL,

    #' @field D_anti crisp distance of alternatives to anti-ideal variant
    D_anti = NULL,

    #' @field closeness closeness measure (C) of the alternatives
    closeness = NULL,

    #' @field closeness_ord ordered list of alternatives using closeness (C)
    #'  criterium
    closeness_ord = NULL,

    #' @field result dataframe with ideal, anti-ideal distances, closeness and
    #'  rank based on closeness
    result = NULL,

    #' @description
    #' Public constructor for grey_topsis object. Validates input parameters
    #' and computes the model.
    #'
    #' @param pm grey performance matrix: a numeric 3D array of dimension
    #'  \code{alternatives x criteria x 2}, where \code{pm[i, j, ]} is the
    #'  interval \code{c(l, r)} with \code{l <= r}. Rows and columns must be
    #'  named. Alternatively, a data frame/matrix with paired columns
    #'  \code{<criterion>_l} and \code{<criterion>_r} is accepted and converted
    #'  via \link{as_grey_pm}.
    #' @param w numeric vector containing the weights of the criteria (must sum
    #'  to 1).
    #' @param minmax criteria preference direction ("min" or "max") for all
    #'  criteria or a vector of length equal to the number of criteria.
    #'  Default value: "max".
    #'
    #' @return Instance of grey_topsis class including inputs and model results
    #'  in class's properties.
    #'
    #' @examples
    #' pm <- array(0, dim = c(3, 2, 2),
    #'             dimnames = list(c("A1", "A2", "A3"),
    #'                             c("Benefit", "Cost"), c("l", "r")))
    #' pm[, "Benefit", "l"] <- c(2, 5, 3)
    #' pm[, "Benefit", "r"] <- c(5, 8, 6)
    #' pm[, "Cost", "l"] <- c(20, 15, 12)
    #' pm[, "Cost", "r"] <- c(25, 18, 16)
    #' w <- c(0.6, 0.4)
    #' result <- grey_topsis$new(pm, w, minmax = c("max", "min"))
    initialize = function(pm, w, minmax = "max") {
      self$pm_orig <- as_grey_pm(pm)
      ncri <- ncol(self$pm_orig)
      self$minmax <- util_prepare_minmaxcriteria(ncri, minmax)
      validation$validate_pm_grey(self$pm_orig, self$minmax)
      validation$validate_scalar_same(length(w), ncri,
        "No. of criteria in weight vector and performance matrix")
      if (!(is.vector(w, mode = "numeric"))) {
        stop("criteria weights should be a vector")
      }
      if (any(w < 0)) {
        stop("criteria weights must be non-negative")
      }
      validation$validate_w_sum_eq_1(w)

      names(w) <- colnames(self$pm_orig)
      self$w <- w
      self$pm <- self$pm_orig
      self$compute()
      self
    },

    #' @description
    #' Computes the Grey-TOPSIS model based on parameters specified in the
    #' constructor. Normally called automatically; manual re-computation is
    #' needed only after changing class fields directly.
    compute = function() {
      alt <- rownames(self$pm)
      cri <- colnames(self$pm)

      # Step 1. Normalization of the decision matrix (eq. 52 / corrected 53)
      r <- private$normalize(self$pm, self$minmax)
      dimnames(r) <- list(alt, cri, c("l", "r"))

      # Step 2. Weighted normalized decision matrix
      v <- topsis_weight_pm(r, self$w)

      # Steps 3 - 5. Ideals, interval distances, closeness
      top_i <- topsis_ideal(v, ideal_fn = private$ideal,
                            distance_fn = private$distance)
      fin <- topsis_result(top_i$d_ideal, top_i$d_anti)

      self$normPM <- r
      self$weightPM <- v
      self$A_ideal <- top_i$a_ideal
      self$A_anti <- top_i$a_anti
      self$D_ideal <- top_i$d_ideal
      self$D_anti <- top_i$d_anti
      self$closeness <- fin$closeness
      self$closeness_ord <- fin$closeness_ord
      self$result <- fin$result
    },

    #' @description
    #' Creates summary for the Grey-TOPSIS model and sends it to console.
    summary = function() {
      cat(paste0("Grey TOPSIS\nprocessed ", nrow(self$pm), " alternatives in ",
                 length(self$w), " criteria\n\nResult\n"))
      print(self$result, pretty = TRUE)
    }
  ),
  private = list(
    normalize = function(pm, minmax) {
      out <- pm
      for (j in seq_len(ncol(pm))) {
        if (minmax[j] == "min") {
          # reciprocal of the interval [a^l, a^r] is [1/a^r, 1/a^l]
          l <- 1 / pm[, j, 2]
          r <- 1 / pm[, j, 1]
        } else {
          l <- pm[, j, 1]
          r <- pm[, j, 2]
        }
        den <- sqrt(sum(l^2 + r^2))
        if (den == 0) {
          stop(paste0("Benefit criterion '", colnames(pm)[j],
                      "' has all-zero values, normalization denominator is 0"))
        }
        out[, j, 1] <- l / den
        out[, j, 2] <- r / den
      }
      out
    },
    ideal = function(pm, fun) {
      apply(pm, c(2, 3), fun)
    },
    distance = function(pm, ref) {
      diff <- sweep(pm, MARGIN = c(2, 3), STATS = ref, FUN = `-`)
      d <- sqrt(rowSums(diff^2, dims = 2) / dim(pm)[3])
      rowSums(d)
    }
  )
)

#' Convert grey (interval) performance data to a 3D array
#'
#' @description
#' Helper preparing input for \link{grey_topsis}. Accepts a numeric 3D array
#' \code{alternatives x criteria x 2} (only ensures consistent dimnames), two
#' matrices \code{pm_l} and \code{pm_r} with the same dimensions and dimnames,
#' or a matrix/data frame with paired columns \code{<criterion>_l} and
#' \code{<criterion>_r}.
#'
#' @param pm grey performance data in one of the supported formats
#' @param pm_l matrix of lower bounds (used together with \code{pm_r})
#' @param pm_r matrix of upper bounds (used together with \code{pm_l})
#'
#' @return numeric 3D array of dimension \code{alternatives x criteria x 2}
#'   with \code{dimnames = list(alternatives, criteria, c("l", "r"))}
#'
#' @examples
#' pm <- data.frame(
#'   Benefit_l = c(2, 5, 3), Benefit_r = c(5, 8, 6),
#'   row.names = c("A1", "A2", "A3")
#' )
#' as_grey_pm(pm)
#'
#' @export
as_grey_pm <- function(pm = NULL, pm_l = NULL, pm_r = NULL) {
  if (!is.null(pm_l) || !is.null(pm_r)) {
    if (is.null(pm_l) || is.null(pm_r)) {
      stop("Both pm_l and pm_r must be provided")
    }
    drop3 <- function(x) {
      if (is.array(x) && length(dim(x)) == 3 && dim(x)[3] == 1) x[, , 1] else as.matrix(x)
    }
    l <- drop3(pm_l)
    r <- drop3(pm_r)
    if (!identical(dim(l), dim(r))) {
      stop("pm_l and pm_r must have the same dimensions")
    }
    if (!identical(dimnames(l), dimnames(r))) {
      stop("pm_l and pm_r must have the same dimnames")
    }
    out <- array(0, dim = c(dim(l), 2),
                 dimnames = list(rownames(l), colnames(l), c("l", "r")))
    out[, , 1] <- l
    out[, , 2] <- r
    return(out)
  }
  if (is.null(pm)) {
    stop("Provide pm, or both pm_l and pm_r")
  }
  if (is.array(pm) && length(dim(pm)) == 3) {
    if (dim(pm)[3] != 2) {
      stop("Third dimension of grey performance matrix must have size 2 (l, r)")
    }
    out <- pm
    if (is.null(dimnames(out))) {
      dimnames(out) <- list(NULL, NULL, c("l", "r"))
    } else if (is.null(dimnames(out)[[3]])) {
      dimnames(out)[[3]] <- c("l", "r")
    }
    return(out)
  }
  if (!(is.matrix(pm) || is.data.frame(pm))) {
    stop("Grey performance matrix must be a 3D array, or a matrix/data frame with <criterion>_l and <criterion>_r columns")
  }
  cn <- colnames(pm)
  if (is.null(cn)) {
    stop("Grey performance matrix must have named columns (<criterion>_l, <criterion>_r)")
  }
  parsed <- regmatches(cn, regexec("^(.*)[._]([lr])$", cn))
  if (any(lengths(parsed) != 3)) {
    stop("Columns of grey performance matrix must be paired as <criterion>_l and <criterion>_r")
  }
  base <- vapply(parsed, `[`, character(1), 2)
  bound <- vapply(parsed, `[`, character(1), 3)
  idx_l <- which(bound == "l")
  idx_r <- which(bound == "r")
  if (length(idx_l) != length(idx_r) || length(idx_l) == 0 ||
        !identical(base[idx_l], base[idx_r]) || anyDuplicated(base[idx_l])) {
    stop("Each criterion must have exactly one <criterion>_l and one <criterion>_r column")
  }
  mat <- as.matrix(pm)
  out <- array(0, dim = c(nrow(mat), length(idx_l), 2),
               dimnames = list(rownames(mat), base[idx_l], c("l", "r")))
  out[, , 1] <- mat[, idx_l, drop = FALSE]
  out[, , 2] <- mat[, idx_r, drop = FALSE]
  out
}
