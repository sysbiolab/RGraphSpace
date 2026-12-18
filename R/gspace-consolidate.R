#-------------------------------------------------------------------------------
#' Consolidate a GraphSpace on the view it shows
#'
#' \code{gs_consolidate()} makes the current view of a \code{GraphSpace} 
#' its base, and its image independent of the source file, keeping the 
#' same view. Node coordinates, geometries and the frame record are 
#' re-expressed in the units of the input data, so distances and the 
#' coordinate unit (see \code{\link{gs_coords_unit}}) are kept. The object 
#' can then be saved with \code{\link{saveGraphSpace}()} without the 
#' source image, e.g. after \code{\link{cropGraphSpace}()}.
#'
#' @param x A \code{GraphSpace}, or another object of the \code{GraphSpace} 
#' family.
#' @param maxpixels A single number: the pixel budget of the new source 
#' image, read from a \code{SpatRaster} source image (see 
#' \code{\link{gs_image_maxpixels}}). The default, \code{Inf}, keeps its 
#' full resolution; a smaller budget aggregates its pixels. Not used for 
#' a \code{raster} source image, or for an object that is not normalized: 
#' its image is kept at full resolution.
#' @param ... Not used.
#' @details
#' For an object normalized to image space, the new source image is the 
#' region shown, read from the source image and oriented as shown. It also 
#' covers the window that \code{\link{normalizeGraphSpace}()} fits to the 
#' nodes, so that normalizing the consolidated object again gives the same 
#' view as normalizing the original one.
#' 
#' For an object normalized to graph space, the image, if any, is a 
#' background, not tied to the nodes: it is kept whole, read into memory.
#' 
#' For a normalized object, transforms made after normalizing (e.g. 
#' \code{\link{rotateGraphSpace}()}) are kept, and positions relative to 
#' the original data are not. An object that is not normalized keeps its 
#' coordinates; its image, if any, is read into memory.
#' @return The object, with the same view.
#' @examples
#' data("gs_image_toy", package = "RGraphSpace")
#' gs <- normalizeGraphSpace(gs_image_toy)
#' gs <- cropGraphSpace(gs, xmin = 0.2, xmax = 0.8)
#' gs <- gs_consolidate(gs)
#' @aliases gs_consolidate
#' @rdname gs_consolidate
#' @export
setMethod("gs_consolidate", "GraphSpaceInterface", 
  function(x, maxpixels = Inf, ...) {
    
    x <- updateGraphSpace(x)
    
    .abort_image_lost(x)
    
    .validate_gs_args("singleNumber", "maxpixels", maxpixels)
    if (maxpixels < 1) rlang::abort("'maxpixels' must be at least 1.")
    
    # Normalized to image space: the region shown, as the new source image
    if (.is_normalized(x) && .has_canvas(x)) {
      return(.consolidate_image_space(x, maxpixels))
    }
    # Otherwise, the image is kept whole, in memory; aggregated only as a 
    # background (normalized to graph space), not tied to the nodes
    if (.has_image(x)) {
      x@image <- .image_in_memory(x@image, 
        if (.is_normalized(x)) maxpixels else Inf)
      if (!.is_normalized(x) && is.finite(maxpixels)) {
        rlang::inform("'maxpixels' not used: the object is not normalized.")
      }
    }
    # Normalized to graph space: the view becomes the base
    if (.is_normalized(x)) x <- .consolidate_graph_space(x)
    
    x
    
  })

#-------------------------------------------------------------------------------
# Normalized to image space: the region shown, read from the source image 
# and oriented as shown, becomes the new source image
.consolidate_image_space <- function(x, maxpixels) {
  
  img <- .get_image(x)
  pars <- x@pars
  
  # Data units -> plotted coordinates (M); source pixel indices, columns 
  # and rows from the bottom (J), as in .setCoordToImage(), -> plotted (G)
  M <- .frame_matrix(x)
  S <- .gs_raw_affine(x) %*% .frame_record(x)$raw
  I <- .image_set_affine(img, isTRUE(pars$flip.x), isTRUE(pars$flip.y), 
    isTRUE(pars$swap.xy))
  G <- M %*% solve(I %*% S)
  
  # The region shown (plotted [0, 1]), in source pixels
  Gi <- solve(G)
  cr <- Gi %*% rbind(c(0, 1, 1, 0), c(0, 0, 1, 1), 1)
  d <- dim(img)[1:2]
  x_s <- max(1, floor(min(cr[1, ]) + 0.5))
  x_e <- min(d[2], ceiling(max(cr[1, ]) - 0.5))
  y_s <- max(1, floor(min(cr[2, ]) + 0.5))
  y_e <- min(d[1], ceiling(max(cr[2, ]) - 0.5))
  
  # and the windows normalizeGraphSpace() would fit to the nodes (with the 
  # margin of the object and the default one), so that normalizing the 
  # consolidated object reads the same pixels as the original one
  nd <- (I %*% S) %*% rbind(igraph::V(x@graph)$x, igraph::V(x@graph)$y, 1)
  side <- 0
  if (diff(range(nd[1, ])) == 0 && diff(range(nd[2, ])) == 0) {
    side <- 1 / (pars$norm.scale %||% NA)
    if (!is.finite(side)) side <- max(d)
  }
  for (mar in unique(c(pars$mar %||% 0.1, 0.1))) {
    for (equal.mar in c(FALSE, TRUE)) {
      w <- .image_node_window(range(nd[1, ]), range(nd[2, ]), d, mar, 
        equal.mar, side)
      x_s <- min(x_s, w[1]); x_e <- max(x_e, w[2])
      y_s <- min(y_s, w[3]); y_e <- max(y_e, w[4])
    }
  }
  
  # Aggregation factor, for a SpatRaster above the budget: an integer, 
  # for square pixels
  f <- 1
  npix <- (x_e - x_s + 1) * (y_e - y_s + 1)
  if (inherits(img, "SpatRaster") && npix > maxpixels) {
    f <- ceiling(sqrt(npix / maxpixels))
  } else if (!inherits(img, "SpatRaster") && is.finite(maxpixels)) {
    rlang::inform("'maxpixels' not used: the source image is a 'raster'.")
  }
  
  # Widened so that each node is at least half a new pixel inside (f/2 
  # source pixels); clipped to the source image
  x_s <- max(1, min(x_s, floor(min(nd[1, ]) + 0.5 - f / 2)))
  x_e <- min(d[2], max(x_e, ceiling(max(nd[1, ]) - 0.5 + f / 2)))
  y_s <- max(1, min(y_s, floor(min(nd[2, ]) + 0.5 - f / 2)))
  y_e <- min(d[1], max(y_e, ceiling(max(nd[2, ]) - 0.5 + f / 2)))
  # whole blocks, as far as the source image goes: blocks start at the left 
  # column and at the top row (y_e, rows counting from the bottom)
  x_e <- min(d[2], x_s + ceiling((x_e - x_s + 1) / f) * f - 1)
  y_s <- max(1, y_e - ceiling((y_e - y_s + 1) / f) * f + 1)
  
  # Read the window at full resolution, with the image flips of the 
  # canvas; J -> window pixels (W)
  win <- .crop_image_window(img, y_s, y_e, x_s, x_e, maxpixels = Inf,
    flip.v = isTRUE(pars$flip.v), flip.h = isTRUE(pars$flip.h))
  W <- .aff_axes(1, 1 - x_s, 1, 1 - y_s)
  
  # Aggregate by the factor; blocks start at the left column and at the 
  # top row, so a partial block is at the bottom, while rows count from 
  # the bottom here
  if (f > 1) {
    h <- nrow(win)
    terra::ext(win) <- c(0, ncol(win), 0, h)
    win <- terra::aggregate(win, fact = f, fun = "mean", na.rm = TRUE)
    W <- .aff_axes(1 / f, 0.5 - 0.5 / f, 1 / f, 
      nrow(win) + 0.5 - (h + 0.5) / f) %*% W
  }
  
  # Orient the window as shown: transpose when the axes are swapped, then 
  # flips, so window columns and rows (from the bottom) follow plotted x 
  # and y; window pixels -> oriented pixels (O)
  L <- (G %*% solve(W))[1:2, 1:2]
  O <- diag(3)
  if (abs(L[1, 2]) > abs(L[1, 1])) {
    # in pixels counted from the bottom, .transpose_image() swaps x and y
    win <- .transpose_image(win)
    O <- .aff_swap()
    L <- L %*% O[1:2, 1:2]
  }
  nw <- dim(win)[1:2]
  if (L[1, 1] < 0) {
    win <- .flip_image(win, vertical = FALSE)
    O <- .aff_axes(-1, nw[2] + 1, 1, 0) %*% O
  }
  if (L[2, 2] < 0) {
    win <- .flip_image(win, vertical = TRUE)
    O <- .aff_axes(1, 0, -1, nw[1] + 1) %*% O
  }
  if (inherits(win, "SpatRaster")) {
    terra::ext(win) <- c(0, ncol(win), 0, nrow(win))
    win <- terra::toMemory(win)
  }
  
  # Data units -> new raw coordinates (Q): pixels of the new source, 
  # columns and rows from the top, as for any source image
  Q <- .aff_axes(1, 0, -1, nw[1] + 1) %*% O %*% W %*% I %*% S
  # its scale: new source pixels per data unit; the rest is a rigid map 
  # (flips, rotations, a shift), so data units are kept
  s <- sqrt(abs(det(Q[1:2, 1:2])))
  T <- Q %*% solve(.gs_raw_affine(x) %*% .frame_record(x)$raw)
  
  xy <- Q %*% rbind(igraph::V(x@graph)$x, igraph::V(x@graph)$y, 1)
  igraph::V(x@graph)$x <- xy[1, ] / s
  igraph::V(x@graph)$y <- xy[2, ] / s
  x@coords$x <- xy[1, ]
  x@coords$y <- xy[2, ]
  x@coords <- .affine_geometry(x@coords, t(T[1:2, 1:2]), T[1:2, 3])
  
  # The new source image, placed at the origin; the view is kept. The 
  # canvas can read from the source file (the whole image, at full 
  # resolution), so it is read into memory too
  x@image <- win
  cv <- .get_canvas(x)
  if (inherits(cv, "SpatRaster")) x@canvas <- terra::toMemory(cv)
  x@pars$scale.factor <- s
  x@pars$image.origin <- c(x = 0, y = 0)
  x@pars[c("flip.x", "flip.v", "flip.h", "swap.xy")] <- list(FALSE)
  x@pars$flip.y <- TRUE
  fr <- .frame_record(x)
  x@pars$frame <- list(raw = diag(3), view = M %*% solve(Q), 
    window = fr$window)
  x@pars$norm.scale <- .gs_estimate_norm_scale(x)
  
  x
  
}

#-------------------------------------------------------------------------------
# Normalized to graph space: the view becomes the base. The map from data 
# units to the plot is a uniform scale and a rigid map (flips, rotations, 
# a shift): new data coordinates follow the rigid map, in data units; the 
# scale factor is kept. A single point (no scale) is left as it is
.consolidate_graph_space <- function(x) {
  
  M <- .frame_matrix(x)
  s <- sqrt(abs(det(M[1:2, 1:2])))
  if (!is.finite(s) || s == 0) return(x)
  sf <- gs_scale_factor(x)
  
  # Data units -> new raw coordinates
  Q <- .aff_axes(sf / s, 0, sf / s, 0) %*% M
  T <- Q %*% solve(.gs_raw_affine(x) %*% .frame_record(x)$raw)
  
  xy <- Q %*% rbind(igraph::V(x@graph)$x, igraph::V(x@graph)$y, 1)
  igraph::V(x@graph)$x <- xy[1, ] / sf
  igraph::V(x@graph)$y <- xy[2, ] / sf
  x@coords$x <- xy[1, ]
  x@coords$y <- xy[2, ]
  x@coords <- .affine_geometry(x@coords, t(T[1:2, 1:2]), T[1:2, 3])
  
  x@pars$image.origin <- c(x = 0, y = 0)
  x@pars[c("flip.x", "flip.y", "swap.xy")] <- list(FALSE)
  fr <- .frame_record(x)
  x@pars$frame <- list(raw = diag(3), view = M %*% solve(Q), 
    window = fr$window)
  x@pars$norm.scale <- .gs_estimate_norm_scale(x)
  
  x
  
}

#-------------------------------------------------------------------------------
# An image read into memory, aggregated to the budget for a 'SpatRaster' 
# (an integer factor, for square pixels); a 'raster' is already in memory
.image_in_memory <- function(img, maxpixels) {
  if (!inherits(img, "SpatRaster")) {
    if (is.finite(maxpixels)) {
      rlang::inform("'maxpixels' not used: the image is a 'raster'.")
    }
    return(img)
  }
  if (terra::ncell(img) > maxpixels) {
    f <- ceiling(sqrt(terra::ncell(img) / maxpixels))
    img <- terra::aggregate(img, fact = f, fun = "mean", na.rm = TRUE)
  }
  terra::toMemory(img)
}
