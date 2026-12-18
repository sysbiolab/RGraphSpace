
#-------------------------------------------------------------------------------
#' @title Map coordinates into the plotted frame of a GraphSpace
#'
#' @description
#' \code{gs_frame_map()} places points given in the coordinates of the input
#' data into the current plotted frame of a \linkS4class{GraphSpace} object,
#' following every transformation applied to its nodes.
#'
#' @param x A \linkS4class{GraphSpace} object.
#' @param coords A numeric matrix or data frame with two columns (x, y), one
#' row per point. Columns named \code{x} and \code{y} are matched by name;
#' otherwise, the first two columns are used.
#' @param ... Not used.
#'
#' @details
#' Each transformation of a \linkS4class{GraphSpace} (normalization,
#' cropping, rotation, flipping, transposition, the image origin and the 
#' scale factor) is recorded as a single affine map, from the coordinates 
#' of the input data to the node positions used for plotting. 
#' \code{gs_frame_map()} applies this map to any points given in the units
#' of the input data, so that points from the same source as the nodes, 
#' such as molecule positions or annotations, can be drawn in the same frame.
#' 
#' Coordinates are taken as given when the object was built, in the units of 
#' the graph's \code{x} and \code{y} attributes: the image origin, the scale
#' factor and transformations made with \code{persist = TRUE} are applied
#' by the map. Node positions edited by hand (e.g. with \code{gs_coords<-}) 
#' are not part of the map.
#'
#' @return A numeric matrix with columns \code{x} and \code{y}, one row per
#' point, with the row names of \code{coords}.
#'
#' @seealso
#' \code{\link{gs_frame}}, \code{\link{gs_coords}},
#' \code{\link{normalizeGraphSpace}}, \code{\link{cropGraphSpace}},
#' \code{\link{rotateGraphSpace}}
#'
#' @examples
#' library(RGraphSpace)
#' 
#' data("gs_image_toy", package = "RGraphSpace")
#' 
#' # Raw coordinates (scale factor 1, so in the units of the input data)
#' xy <- gs_coords(gs_image_toy, raw = TRUE)
#' 
#' gs <- normalizeGraphSpace(gs_image_toy)
#' gs <- rotateGraphSpace(gs)
#' 
#' # Mapped into the current frame, they match the node positions
#' all.equal(gs_frame_map(gs, xy), gs_coords(gs))
#' 
#' # Any other point in the same units, e.g. a molecule position
#' gs_frame_map(gs, cbind(x = 300, y = 300))
#' 
#' # With a scale factor, coordinates stay in the units of the input data
#' gs <- gs_image_toy
#' gs_scale_factor(gs) <- 0.5
#' gs <- normalizeGraphSpace(gs)
#' all.equal(gs_frame_map(gs, xy), gs_coords(gs))
#' 
#' @aliases gs_frame_map
#' @name gs_frame_map
NULL

#' @rdname gs_frame_map
#' @export
setMethod("gs_frame_map", "GraphSpaceInterface", function(x, coords, ...) {
  if (!(is.matrix(coords) || is.data.frame(coords)) || ncol(coords) < 2L) {
    rlang::abort(
      "'coords' must be a matrix or data frame with two columns (x, y).")
  }
  if (all(c("x", "y") %in% colnames(coords))) {
    xy <- coords[, c("x", "y"), drop = FALSE]
  } else {
    xy <- coords[, seq_len(2), drop = FALSE]
  }
  if(is.data.frame(xy)){
    xy <- as.matrix(xy[, , drop = FALSE])
  }
  # as.matrix() gives a logical matrix for a data frame with no rows
  if (nrow(xy) == 0L) storage.mode(xy) <- "double"
  if (!is.numeric(xy)) rlang::abort("'coords' must be numeric.")
  p <- .frame_map(x, xy[, 1], xy[, 2])
  out <- cbind(x = p$x, y = p$y)
  rownames(out) <- rownames(xy)
  out
})

#-------------------------------------------------------------------------------
#' @title Get the frame of a GraphSpace
#'
#' @description
#' \code{gs_frame()} returns the current plotted frame of a 
#' \linkS4class{GraphSpace} object: how coordinates of the input data map 
#' to the plot, and back, and the region shown after crops.
#'
#' @param x A \linkS4class{GraphSpace} object.
#' @param ... Not used.
#'
#' @details
#' Each transformation of a \linkS4class{GraphSpace} (normalization, 
#' cropping, rotation, flipping, transposition, the image origin and the 
#' scale factor) is recorded as a single affine map, a 3x3 matrix on 
#' homogeneous column vectors (x, y, 1). Coordinates of the input data are 
#' taken as given when the object was built (see \code{\link{gs_frame_map}}). 
#' The frame lets data from the same source as the nodes, such as molecule 
#' positions, be selected and drawn in the same plot as the nodes.
#'
#' @return A list with:
#' \describe{
#'   \item{affine}{A 3x3 matrix that maps the input data to the plot. Use 
#'   it to place points in the plot (\code{\link{gs_frame_map}} applies 
#'   it), or pass its first two rows, the usual 2x3 form, to other 
#'   frameworks that transform spatial points.}
#'   \item{inverse}{A 3x3 matrix that maps the plot back to the input data. 
#'   Use it to find where positions picked on the plot lie in the input 
#'   data. \code{NULL} if all nodes share one position.}
#'   \item{view.window}{The region shown in the plot, as 
#'   \code{c(xmin, xmax, ymin, ymax)} in plot coordinates: the whole plot 
#'   after normalization, narrowed by each crop. Use it to keep only 
#'   mapped points that fall in view. \code{NULL} if the object is not 
#'   normalized.}
#'   \item{data.window}{The same region, in units of the input data. Use it 
#'   to select points before mapping or loading them, e.g. to query 
#'   molecule positions stored on disk.}
#' }
#'
#' @seealso
#' \code{\link{gs_frame_map}}, \code{\link{cropGraphSpace}}
#'
#' @examples
#' library(RGraphSpace)
#' 
#' data("gs_image_toy", package = "RGraphSpace")
#' 
#' gs <- normalizeGraphSpace(gs_image_toy)
#' gs <- cropGraphSpace(gs, xmin = 0.3, xmax = 0.8, ymin = 0.3, ymax = 0.8)
#' gs <- rotateGraphSpace(gs)
#' 
#' fr <- gs_frame(gs)
#' fr
#' 
#' # Nodes of the input data inside the region shown
#' xy <- gs_coords(gs_image_toy, raw = TRUE)
#' w <- fr$data.window
#' xy[xy[, "x"] >= w["xmin"] & xy[, "x"] <= w["xmax"] &
#'   xy[, "y"] >= w["ymin"] & xy[, "y"] <= w["ymax"], ]
#' 
#' @aliases gs_frame
#' @name gs_frame
NULL

#' @rdname gs_frame
#' @export
setMethod("gs_frame", "GraphSpaceInterface", function(x, ...) {
  M <- .frame_matrix(x)
  Mi <- tryCatch(solve(M), error = function(e) NULL)
  w <- .frame_record(x)$window
  wd <- if (!is.null(w) && !is.null(Mi)) .window_map(w, Mi)
  nm <- c("xmin", "xmax", "ymin", "ymax")
  if (!is.null(w)) w <- stats::setNames(w, nm)
  if (!is.null(wd)) wd <- stats::setNames(wd, nm)
  list(affine = M, inverse = Mi, view.window = w, data.window = wd)
})

################################################################################
### Frame record: the map from data coordinates to plotted coordinates
################################################################################
# Every operation that moves nodes is an affine map, so the whole history
# fits in two matrices and a window, kept in @pars$frame:
#   raw:    data units -> current raw units; persisted raw transforms
#           (rotate/flip/transpose with persist = TRUE)
#   view:   scaled raw coordinates (@coords) -> plotted coordinates;
#           normalization, then rotate/flip/transpose/crop
#   window: plotted region kept by crops, c(xmin, xmax, ymin, ymax),
#           or NULL when the object is not normalized
# Denormalization resets view and window; raw is kept.
# Data coordinates map to plotted ones as view %*% S %*% raw, where S is
# the image origin and the scale factor (.gs_raw_affine()). Matrices are 
# 3x3, homogeneous, on column vectors (x, y, 1). The record does not move 
# nodes; it lets other layers in data units (e.g. molecules) follow the 
# same frame, see gs_frame_map() and gs_frame().

#-------------------------------------------------------------------------------
# One affine step as a 3x3 homogeneous matrix: linear part A (2x2; scaling,
# flips, rotations) and shift b. Applied to (x, y, 1), it gives A %*% (x, y)
# + b; consecutive steps combine by matrix product. Defaults: no change
.affine3 <- function(A = diag(2), b = c(0, 0)) {
  rbind(cbind(A, b, deparse.level = 0), c(0, 0, 1))
}

#-------------------------------------------------------------------------------
# Per-axis step: x -> ax * x + bx, y -> ay * y + by, with no mixing of x
# and y. Covers shifts, rescaling and flips (e.g. ay = -1, by = nrow + 1)
.aff_axes <- function(ax = 1, bx = 0, ay = 1, by = 0) {
  .affine3(diag(c(ax, ay)), c(bx, by))
}

#-------------------------------------------------------------------------------
# Swap step: x -> y, y -> x. Used for 'swap.xy' in normalization and for
# transposition in the plotted frame
.aff_swap <- function() {
  .affine3(matrix(c(0, 1, 1, 0), 2, 2))
}

#-------------------------------------------------------------------------------
# From data units (the graph's x and y) to raw coordinates (@coords): the 
# image origin moves to 0, then the scale factor applies
.gs_raw_affine <- function(gs) {
  sf <- gs_scale_factor(gs)
  o <- gs_image_origin(gs)
  .aff_axes(sf, -sf * o[["x"]], sf, -sf * o[["y"]])
}

#-------------------------------------------------------------------------------
# The frame record, from @pars$frame; when absent (new or older objects), 
# the record of an untransformed object: identity maps, no window. 
# Normalized objects without a record are caught in .frame_matrix()
.frame_record <- function(gs) {
  fr <- gs@pars$frame
  if (is.null(fr)) fr <- list(raw = diag(3), view = diag(3), window = NULL)
  fr
}

#-------------------------------------------------------------------------------
# Start the view map after normalization: replaces it with 'Tm', since node
# positions are rebuilt from the raw coordinates, and resets the window to
# the whole view area; the raw map (persisted transforms) is kept
.frame_set_view <- function(gs, Tm) {
  fr <- .frame_record(gs)
  fr$view <- Tm
  fr$window <- c(0, 1, 0, 1)
  gs@pars$frame <- fr
  gs
}

#-------------------------------------------------------------------------------
# Add a step to the view map, for transforms of a normalized object: the 
# step applies after those already recorded (Tm %*% view), so calls follow 
# the order of the transforms; the window follows the same step
.frame_compose_view <- function(gs, Tm) {
  fr <- .frame_record(gs)
  fr$view <- Tm %*% fr$view
  if (!is.null(fr$window)) fr$window <- .window_map(fr$window, Tm)
  gs@pars$frame <- fr
  gs
}

#-------------------------------------------------------------------------------
# Back to raw coordinates, when denormalized: identity view map and no
# window; the raw map (persisted transforms) is kept
.frame_reset_view <- function(gs) {
  fr <- .frame_record(gs)
  fr$view <- diag(3)
  fr$window <- NULL
  gs@pars$frame <- fr
  gs
}

#-------------------------------------------------------------------------------
# Compose a persisted raw transform, given in scaled raw units (@coords),
# into the raw map, which is kept in data units
.frame_compose_raw <- function(gs, Tm) {
  fr <- .frame_record(gs)
  S <- .gs_raw_affine(gs)
  fr$raw <- solve(S) %*% Tm %*% S %*% fr$raw
  gs@pars$frame <- fr
  gs
}

#-------------------------------------------------------------------------------
# Intersect the window with a crop box, both in plotted coordinates
.frame_crop_window <- function(gs, crop.box) {
  fr <- .frame_record(gs)
  w <- fr$window %||% c(0, 1, 0, 1)
  fr$window <- c(max(w[1], crop.box[1]), min(w[2], crop.box[2]),
    max(w[3], crop.box[3]), min(w[4], crop.box[4]))
  gs@pars$frame <- fr
  gs
}

#-------------------------------------------------------------------------------
# Map a window through an affine step: the box of its mapped corners
.window_map <- function(w, Tm) {
  p <- Tm %*% rbind(w[c(1, 2, 2, 1)], w[c(3, 3, 4, 4)], 1)
  c(range(p[1, ]), range(p[2, ]))
}

#-------------------------------------------------------------------------------
# Full map from data units to plotted coordinates (view %*% S %*% raw)
.frame_matrix <- function(gs) {
  if (.is_normalized(gs) && is.null(gs@pars$frame)) {
    rlang::abort(c(
      "This 'GraphSpace' object has no frame record.",
      "i" = "Re-run 'normalizeGraphSpace()' to record the frame."))
  }
  fr <- .frame_record(gs)
  fr$view %*% .gs_raw_affine(gs) %*% fr$raw
}

#-------------------------------------------------------------------------------
# Map data coordinates (x, y) into the current plotted frame
.frame_map <- function(gs, x, y) {
  M <- .frame_matrix(gs)
  list(x = M[1, 1] * x + M[1, 2] * y + M[1, 3],
    y = M[2, 1] * x + M[2, 2] * y + M[2, 3])
}

################################################################################
### Affine maps of the normalization steps
################################################################################

#-------------------------------------------------------------------------------
# Graph space: the steps of .setCoordToGraph() and .fit_graph_space(),
# on the scaled raw coordinates; x and y follow each step, since the
# flips and the centering depend on their current range
.graph_norm_affine <- function(x, y, flip.x, flip.y, swap.xy, mar) {
  Tm <- diag(3)
  if (swap.xy) {
    Tm <- .aff_swap() %*% Tm
    tmp <- x; x <- y; y <- tmp
  }
  if (flip.y) {
    c0 <- max(y) + min(y)
    Tm <- .aff_axes(1, 0, -1, c0) %*% Tm
    y <- c0 - y
  }
  if (flip.x) {
    c0 <- max(x) + min(x)
    Tm <- .aff_axes(-1, c0, 1, 0) %*% Tm
    x <- c0 - x
  }
  mar <- max(0, min(mar, 0.49))
  cx <- mean(range(x))
  cy <- mean(range(y))
  Tm <- .aff_axes(1, -cx, 1, -cy) %*% Tm
  from <- range(c(x - cx, y - cy))
  # all nodes at one point: placed at the center, as in .fit_graph_space()
  if (diff(from) == 0) return(.aff_axes(0, 0.5, 0, 0.5) %*% Tm)
  s <- (1 - 2 * mar) / diff(from)
  .aff_axes(s, mar - from[1] * s, s, mar - from[1] * s) %*% Tm
}

#-------------------------------------------------------------------------------
# Image space: the steps of .setCoordToImage(), on the scaled raw
# coordinates (pixel indices of the source image); the window and
# rescale steps of .fitImageNodes() are added by the caller
.image_set_affine <- function(image, flip.x, flip.y, swap.xy) {
  Tm <- if (swap.xy) .aff_swap() else diag(3)
  if (flip.y) Tm <- .aff_axes(1, 0, -1, nrow(image) + 1) %*% Tm
  if (flip.x) Tm <- .aff_axes(-1, ncol(image) + 1, 1, 0) %*% Tm
  Tm
}
