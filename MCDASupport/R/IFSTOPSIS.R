#' TOPSIS decision support method for intuitionistic fuzzy numbers (IFS)
#'
#' @description
#' IFS-TOPSIS extends the classical TOPSIS method (\link{topsis}) to
#' evaluations expressed as intuitionistic fuzzy numbers
#' \mjseqn{<u_{ij}, v_{ij}>}, where \mjseqn{u} is the membership degree,
#' \mjseqn{v} is the non-membership degree and the hesitation degree is derived
#' as \mjsdeqn{\pi_{ij} = 1 - u_{ij} - v_{ij}}.
#'
#' Normalization keeps benefit criteria unchanged and complements cost criteria
#' (\mjsdeqn{<u_{ij}', v_{ij}'> = <v_{ij}, u_{ij}>}). Positive and negative
#' ideal solutions are determined component-wise:
#'
#' \mjsdeqn{v_j^+ = <\max_i u_{ij}', \min_i v_{ij}'>}
#'
#' \mjsdeqn{v_j^- = <\min_i u_{ij}', \max_i v_{ij}'>}
#'
#' with the hesitation degree of each ideal derived from its own membership and
#' non-membership degrees. Separation measures use the IFS distance of
#'
#' \mjsdeqn{d(a, b) = \sqrt{((u_a - u_b)^2 + (v_a - v_b)^2 + (\pi_a - \pi_b)^2)/2}}
#'
#' evaluated per alternative and criterion. Crisp criteria weights are then
#' applied to these crisp distances
#'
#' \mjsdeqn{D_i^+ = \sum_j w_j d(v_{ij}, v_j^+)}
#'
#' and
#' \mjsdeqn{D_i^- = \sum_j w_j d(v_{ij}, v_j^-)}
#'
#' and relative closeness
#'
#' \mjsdeqn{C_i = D_i^- / (D_i^- + D_i^+)}
#'
#' is used to rank alternatives identically to the classical method.
#'
#' @references
#' Zhang, X., Feng, S., Shen, M. et al. An Extended G-TOPSIS Method for Hybrid
#' Multi-criteria Group Decision-Making Based on Prospect Theory. Int. J. Fuzzy
#' Syst. (2026). https://doi.org/10.1007/s40815-026-02224-z
#'
#' @author Pavel Šenovský \email{pavel.senovsky@vsb.cz}
#'
#' @keywords TOPSIS IFS intuitionistic fuzzy
ifs_topsis <- R6Class("ifs_topsis",
  public = list(

    #' @field pm_orig original (not transformed) IFS performance matrix
    pm_orig = NULL,

    #' @field pm IFS performance matrix in original scale (normalization
    #'  handles cost criteria directly)
    pm = NULL,

    #' @field w vector of criteria weights
    w = NULL,

    #' @field minmax validated direction (max or min) of each criterion
    minmax = NULL,

    #' @field normPM normalized IFS performance matrix with components
    #'  \code{u}, \code{v}, \code{pi}
    normPM = NULL,

    #' @field weightPM always \code{NULL}: weights are applied to the crisp
    #'  distances, not to the IFNs (see \code{weightD_ideal} /
    #'  \code{weightD_anti})
    weightPM = NULL,

    #' @field weightD_ideal matrix of weighted crisp per-criterion distances to
    #'  the ideal solution; row sums give \code{D_ideal}
    weightD_ideal = NULL,

    #' @field weightD_anti matrix of weighted crisp per-criterion distances to
    #'  the anti-ideal solution; row sums give \code{D_anti}
    weightD_anti = NULL,

    #' @field A_ideal positive ideal solution (IFNs with derived \code{pi} per
    #'  criterion)
    A_ideal = NULL,

    #' @field A_anti anti-ideal solution (IFNs with derived \code{pi} per
    #'  criterion)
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
    #' Public constructor for ifs_topsis object. Validates input parameters
    #' and computes the model.
    #'
    #' @param pm IFS performance matrix: a numeric 3D array of dimension
    #'  \code{alternatives x criteria x 2}, where \code{pm[i, j, ]} is the
    #'  intuitionistic fuzzy number \code{c(u, v)} with \code{0 <= u, v <= 1}
    #'  and \code{u + v <= 1}. Rows and columns must be named. Alternatively,
    #'  a data frame/matrix with paired columns \code{<criterion>_u} and
    #'  \code{<criterion>_v} is accepted and converted via \link{as_ifs_pm}.
    #' @param w numeric vector containing the weights of the criteria (must sum
    #'  to 1).
    #' @param minmax criteria preference direction ("min" or "max") for all
    #'  criteria or a vector of length equal to the number of criteria.
    #'  Default value: "max".
    #'
    #' @return Instance of ifs_topsis class including inputs and model results
    #'  in class's properties.
    #'
    #' @examples
    #' pm <- array(0, dim = c(3, 2, 2),
    #'             dimnames = list(c("A1", "A2", "A3"),
    #'                             c("Benefit", "Cost"), c("u", "v")))
    #' pm[, "Benefit", "u"] <- c(0.8, 0.5, 0.3)
    #' pm[, "Benefit", "v"] <- c(0.1, 0.3, 0.6)
    #' pm[, "Cost", "u"] <- c(0.2, 0.5, 0.7)
    #' pm[, "Cost", "v"] <- c(0.7, 0.4, 0.2)
    #' w <- c(0.6, 0.4)
    #' result <- ifs_topsis$new(pm, w, minmax = c("max", "min"))
    initialize = function(pm, w, minmax = "max") {
      self$pm_orig <- as_ifs_pm(pm)
      ncri <- ncol(self$pm_orig)
      self$minmax <- util_prepare_minmaxcriteria(ncri, minmax)
      validation$validate_pm_ifs(self$pm_orig)
      validation$validate_scalar_same(length(w), ncri,
        "No. of criteria in weight vector and performance matrix")
      if (!(is.vector(w, mode = "numeric"))) {
        stop("criteria weights should be a vector")
      }
      if (any(!is.finite(w))) {
        stop("criteria weights must be finite numbers")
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
    #' Computes the IFS-TOPSIS model based on parameters specified in the
    #' constructor. Normally called automatically; manual re-computation is
    #' needed only after changing class fields directly.
    compute = function() {
      # Step 1. Normalization of the decision matrix (eq. 14 for cost criteria)
      r <- private$normalize(self$pm, self$minmax)

      # Steps 2 - 4. Ideals, crisp IFS distances, weight aggregation, closeness
      # topsis_ideal calls distance_fn for the ideal first, then the anti-ideal
      private$weighted_distances <- list()
      top_i <- topsis_ideal(r, ideal_fn = private$ideal,
                            distance_fn = private$distance)
      fin <- topsis_result(top_i$d_ideal, top_i$d_anti)

      self$normPM <- r
      self$weightPM <- NULL
      self$weightD_ideal <- private$weighted_distances[[1]]
      self$weightD_anti <- private$weighted_distances[[2]]
      self$A_ideal <- top_i$a_ideal
      self$A_anti <- top_i$a_anti
      self$D_ideal <- top_i$d_ideal
      self$D_anti <- top_i$d_anti
      self$closeness <- fin$closeness
      self$closeness_ord <- fin$closeness_ord
      self$result <- fin$result
    },

    #' @description
    #' Creates summary for the IFS-TOPSIS model and sends it to console.
    summary = function() {
      cat(paste0("IFS TOPSIS\nprocessed ", nrow(self$pm), " alternatives in ",
                 length(self$w), " criteria\n\nResult\n"))
      print(self$result, pretty = TRUE)
    }
  ),
  private = list(
    weighted_distances = NULL,
    normalize = function(pm, minmax) {
      dn <- dimnames(pm)
      out <- array(0, dim = c(dim(pm)[1], dim(pm)[2], 3),
                   dimnames = list(dn[[1]], dn[[2]], c("u", "v", "pi")))
      for (j in seq_len(dim(pm)[2])) {
        if (minmax[j] == "min") {
          u <- pm[, j, 2]
          v <- pm[, j, 1]
        } else {
          u <- pm[, j, 1]
          v <- pm[, j, 2]
        }
        out[, j, 1] <- u
        out[, j, 2] <- v
        out[, j, 3] <- 1 - u - v
      }
      out
    },
    ideal = function(pm, fun) {
      other_fun <- if (identical(fun, max)) min else max
      u <- apply(pm[, , 1], 2, fun)
      v <- apply(pm[, , 2], 2, other_fun)
      out <- cbind(u = u, v = v, pi = 1 - u - v)
      rownames(out) <- colnames(pm)
      out
    },
    distance = function(pm, ref) {
      diff <- sweep(pm, MARGIN = c(2, 3), STATS = ref, FUN = `-`)
      d <- sqrt(rowSums(diff^2, dims = 2) / 2)
      wd <- sweep(d, MARGIN = 2, STATS = self$w, FUN = `*`)
      dimnames(wd) <- list(rownames(pm), colnames(pm))
      private$weighted_distances <- c(private$weighted_distances, list(wd))
      out <- rowSums(wd)
      names(out) <- rownames(pm)
      out
    }
  )
)

#' Convert intuitionistic fuzzy performance data to a 3D array
#'
#' @description
#' Helper preparing input for \link{ifs_topsis}. Accepts a numeric 3D array
#' \code{alternatives x criteria x 2} (ensures consistent dimnames), two
#' matrices \code{pm_u} and \code{pm_v} with the same dimensions and dimnames,
#' or a matrix/data frame with paired columns \code{<criterion>_u} and
#' \code{<criterion>_v}. The hesitation degree is derived from \code{u} and
#' \code{v} and is not an input.
#'
#' @param pm IFS performance data in one of the supported formats
#' @param pm_u matrix of membership degrees (used together with \code{pm_v})
#' @param pm_v matrix of non-membership degrees (used together with \code{pm_u})
#'
#' @return numeric 3D array of dimension \code{alternatives x criteria x 2}
#'   with \code{dimnames = list(alternatives, criteria, c("u", "v"))}
#'
#' @examples
#' pm <- data.frame(
#'   Benefit_u = c(0.8, 0.5, 0.3), Benefit_v = c(0.1, 0.3, 0.6),
#'   row.names = c("A1", "A2", "A3")
#' )
#' as_ifs_pm(pm)
#'
#' @export
as_ifs_pm <- function(pm = NULL, pm_u = NULL, pm_v = NULL) {
  if (!is.null(pm_u) || !is.null(pm_v)) {
    if (is.null(pm_u) || is.null(pm_v)) {
      stop("Both pm_u and pm_v must be provided")
    }
    drop3 <- function(x) {
      if (is.array(x) && length(dim(x)) == 3 && dim(x)[3] == 1) x[, , 1] else as.matrix(x)
    }
    u <- drop3(pm_u)
    v <- drop3(pm_v)
    if (!identical(dim(u), dim(v))) {
      stop("pm_u and pm_v must have the same dimensions")
    }
    if (!identical(dimnames(u), dimnames(v))) {
      stop("pm_u and pm_v must have the same dimnames")
    }
    out <- array(0, dim = c(dim(u), 2),
                 dimnames = list(rownames(u), colnames(u), c("u", "v")))
    out[, , 1] <- u
    out[, , 2] <- v
    return(out)
  }
  if (is.null(pm)) {
    stop("Provide pm, or both pm_u and pm_v")
  }
  if (is.array(pm) && length(dim(pm)) == 3) {
    if (dim(pm)[3] != 2) {
      stop("Third dimension of IFS performance matrix must have size 2 (u, v)")
    }
    out <- pm
    dn <- dimnames(out)
    if (is.null(dn)) {
      dimnames(out) <- list(NULL, NULL, c("u", "v"))
    } else {
      dimnames(out)[[3]] <- c("u", "v")
    }
    return(out)
  }
  if (!(is.matrix(pm) || is.data.frame(pm))) {
    stop("IFS performance matrix must be a 3D array, or a matrix/data frame with <criterion>_u and <criterion>_v columns")
  }
  cn <- colnames(pm)
  if (is.null(cn)) {
    stop("IFS performance matrix must have named columns (<criterion>_u, <criterion>_v)")
  }
  parsed <- regmatches(cn, regexec("^(.*)[._]([uv])$", cn))
  if (any(lengths(parsed) != 3)) {
    stop("Columns of IFS performance matrix must be paired as <criterion>_u and <criterion>_v")
  }
  base <- vapply(parsed, `[`, character(1), 2)
  bound <- vapply(parsed, `[`, character(1), 3)
  idx_u <- which(bound == "u")
  idx_v <- which(bound == "v")
  if (length(idx_u) != length(idx_v) || length(idx_u) == 0 ||
        !identical(base[idx_u], base[idx_v]) || anyDuplicated(base[idx_u])) {
    stop("Each criterion must have exactly one <criterion>_u and one <criterion>_v column")
  }
  mat <- as.matrix(pm)
  out <- array(0, dim = c(nrow(mat), length(idx_u), 2),
               dimnames = list(rownames(mat), base[idx_u], c("u", "v")))
  out[, , 1] <- mat[, idx_u, drop = FALSE]
  out[, , 2] <- mat[, idx_v, drop = FALSE]
  out
}
