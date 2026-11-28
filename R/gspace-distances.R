#-------------------------------------------------------------------------------
#' Distances between nodes
#'
#' Computes distances between nodes, either from each node to its nearest 
#' neighbouring nodes or between all pairs of nodes, in coordinate units or 
#' in a physical unit.
#'
#' @param x A \code{GraphSpace} object.
#' @param k Number of nearest neighbours per node (default 1); not used with 
#' \code{format = "dense"}.
#' @param radius Optional distance threshold. Nearest neighbours farther 
#' than \code{radius} are dropped; with \code{format = "dense"}, distances 
#' greater than \code{radius} are set to \code{NA}.
#' @param format Format of the result: \code{"edge_list"} (default), 
#' \code{"sparse"} or \code{"dense"} (see Value).
#' @param summary Logical; if \code{TRUE}, returns a summary of the 
#' distances instead of the distances themselves (see Value).
#' @param RANN Logical; if \code{TRUE}, nearest neighbours are found with 
#' \code{RANN::nn2()}, much faster for large data, which requires the 
#' \pkg{RANN} package. If \code{FALSE} (default), base R is used. Not used 
#' with \code{format = "dense"}.
#' @param raw,unit Passed to \code{\link{gs_coords}}: whether to use the 
#' raw coordinates rather than the transformed ones, and the unit of the 
#' distances (e.g. \code{"um"}), which requires a coordinate unit set with 
#' \code{\link{gs_coords_unit}}. With \code{unit = NULL}, distances are in 
#' coordinate units.
#'
#' @details
#' For nearest neighbours, base R computes distances between all pairs of 
#' nodes in blocks, so the run time grows with the square of the number of 
#' nodes; for large data (e.g. over about 10,000 nodes), use 
#' \code{RANN = TRUE}. Both give the same distances, though neighbours at 
#' exactly the same distance may be ranked in a different order. Each node 
#' is excluded from its own neighbours, including when other nodes share its 
#' position. Pairs are listed from each node to its neighbours, so mutual 
#' nearest neighbours appear twice, once in each direction. To keep all 
#' neighbours within \code{radius}, set \code{k} large enough.
#' 
#' \code{format = "dense"} holds a distance for every pair of nodes, so its 
#' size grows with the square of the number of nodes (about 100 MB for 
#' 3,500 nodes); for large data, use \code{"sparse"} or \code{"edge_list"}.
#'
#' @return
#' With \code{summary = FALSE}:
#' \itemize{
#'   \item \code{"edge_list"}: a \code{data.frame} with one row per node and 
#'   neighbour, and columns \code{from}, \code{to}, \code{distance} and 
#'   \code{rank} (1 for the nearest neighbour).
#'   \item \code{"sparse"}: a sparse matrix (\code{dgCMatrix}) with one row 
#'   and one column per node, holding the distance from each node (row) to 
#'   each of its nearest neighbours (column); other entries are empty. Zero 
#'   distances, between nodes at the same position, are stored explicitly.
#'   \item \code{"dense"}: a numeric matrix with the distance between every 
#'   pair of nodes, with rows and columns named by node.
#' }
#' With \code{summary = TRUE}, a named numeric vector: the smallest 
#' (\code{min}), median (\code{median}), mean (\code{mean}) and largest 
#' (\code{max}) distance among the pairs in the result (nearest neighbours, 
#' or all pairs for \code{"dense"}), and the mean nearest-neighbour distance 
#' (\code{mean_nn}), the typical spacing between nodes. Its \code{"unit"} 
#' attribute gives the unit of the distances (\code{unit}, or 
#' \code{"coordinate units"}).
#'
#' @seealso
#' \code{\link{gs_coords}}, \code{\link{gs_coords_unit}}, 
#' \code{\link{gs_add_edges}}
#'
#' @examples
#' data('gtoy1', package = 'RGraphSpace')
#' gs <- GraphSpace(gtoy1)
#' 
#' # Nearest neighbour of each node, in coordinate units
#' gs_distances(gs)
#' 
#' # Two nearest neighbours within 4 units, and their summary
#' gs_distances(gs, k = 2, radius = 4)
#' gs_distances(gs, k = 2, radius = 4, summary = TRUE)
#' 
#' # In micrometers (one coordinate unit = 0.5 um), as a sparse matrix
#' gs_coords_unit(gs) <- c(um = 0.5)
#' gs_distances(gs, k = 2, unit = "um", format = "sparse")
#' 
#' # All against all
#' gs_distances(gs, unit = "um", format = "dense")
#' 
#' # Faster search for large data
#' if (requireNamespace("RANN", quietly = TRUE)) {
#'   gs_distances(gs, k = 2, RANN = TRUE)
#' }
#'
#' @export
gs_distances <- function(x, k = 1, radius = NULL, 
  format = c("edge_list", "sparse", "dense"), summary = FALSE, 
  RANN = FALSE, raw = FALSE, unit = NULL) {
  
  if (!inherits(x, "GraphSpaceInterface")) {
    rlang::abort("'x' must be a GraphSpace object.")
  }
  format <- rlang::arg_match(format)
  if (!is.null(radius) && !(is.numeric(radius) && length(radius) == 1 && 
      radius >= 0)) {
    rlang::abort("'radius' must be NULL or a single non-negative number.")
  }
  
  xy <- gs_coords(x, raw = raw, unit = unit)
  ids <- rownames(xy)
  n <- nrow(xy)
  
  # All against all; distances beyond 'radius' are set to NA
  if (format == "dense") {
    d <- as.matrix(stats::dist(xy))
    dimnames(d) <- list(ids, ids)
    if (!is.null(radius)) d[d > radius] <- NA
    if (summary) {
      diag(d) <- NA
      nn <- apply(d, 1, function(r) {
        if (all(is.na(r))) NA else min(r, na.rm = TRUE)
      })
      return(.gs_dist_summary(d[upper.tri(d)], nn, unit))
    }
    return(d)
  }
  
  # Nearest neighbours; those beyond 'radius' are dropped
  if (RANN && !requireNamespace("RANN", quietly = TRUE)) {
    rlang::abort("Package 'RANN' is required for RANN = TRUE.")
  }
  if (k < 1 || k >= n) {
    rlang::abort(sprintf("'k' must be between 1 and %d.", n - 1))
  }
  k <- as.integer(k)
  nn <- if (RANN) .gs_knn_rann(xy, k) else .gs_knn_base(xy, k)
  el <- data.frame(from = rep(ids, each = k), to = ids[t(nn$idx)],
    distance = as.vector(t(nn$dist)), rank = rep(seq_len(k), n))
  if (!is.null(radius)) el <- el[el$distance <= radius, , drop = FALSE]
  rownames(el) <- NULL
  
  if (summary) {
    return(.gs_dist_summary(el$distance, el$distance[el$rank == 1], unit))
  }
  
  if (format == "sparse") {
    return(Matrix::sparseMatrix(i = match(el$from, ids), 
      j = match(el$to, ids), x = el$distance, 
      dims = c(n, n), dimnames = list(ids, ids)))
  }
  
  el
  
}

#-------------------------------------------------------------------------------
# Smallest, median, mean and largest distance, and mean nearest-neighbour 
# distance, with the unit of the distances as an attribute
.gs_dist_summary <- function(d, nn, unit) {
  d <- d[!is.na(d)]
  nn <- nn[!is.na(nn)]
  s <- if (length(d) == 0) {
    c(min = NA, median = NA, mean = NA, max = NA, mean_nn = NA)
  } else {
    c(min = min(d), median = stats::median(d), mean = mean(d), 
      max = max(d), mean_nn = mean(nn))
  }
  attr(s, "unit") <- if (is.null(unit)) "coordinate units" else unit
  s
}

#-------------------------------------------------------------------------------
# k nearest neighbours with base R: distances from blocks of nodes to all 
# nodes, keeping memory to about 1e7 distances per block; each node is 
# excluded from its own neighbours
.gs_knn_base <- function(xy, k) {
  n <- nrow(xy)
  block <- max(1L, floor(1e7 / n))
  idx <- matrix(0L, n, k)
  dist <- matrix(0, n, k)
  for (s in seq(1L, n, by = block)) {
    i <- s:min(n, s + block - 1L)
    d2 <- outer(xy[i, 1], xy[, 1], "-")^2 + outer(xy[i, 2], xy[, 2], "-")^2
    d2[cbind(seq_along(i), i)] <- Inf
    o <- matrix(apply(d2, 1, function(d) order(d)[seq_len(k)]), 
      ncol = k, byrow = TRUE)
    idx[i, ] <- o
    dist[i, ] <- sqrt(d2[cbind(rep(seq_along(i), k), as.vector(o))])
  }
  list(idx = idx, dist = dist)
}

#-------------------------------------------------------------------------------
# k nearest neighbours with RANN::nn2(): k + 1 neighbours, so that each node 
# can be dropped from its own list; when other nodes share its position, the 
# node may not be listed, and the farthest neighbour is dropped instead
.gs_knn_rann <- function(xy, k) {
  n <- nrow(xy)
  nn <- RANN::nn2(xy, xy, k = k + 1)
  self <- nn$nn.idx == seq_len(n)
  self[rowSums(self) == 0, k + 1] <- TRUE
  keep <- t(!self)
  list(idx = matrix(t(nn$nn.idx)[keep], ncol = k, byrow = TRUE),
    dist = matrix(t(nn$nn.dists)[keep], ncol = k, byrow = TRUE))
}
