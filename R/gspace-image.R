
#-------------------------------------------------------------------------------
#' Get or set the image of a GraphSpace object
#'
#' @description
#' \code{gs_image()} returns the image shown behind the graph, and
#' \code{gs_image<-} sets the image. \code{gs_image_maxpixels()} gets or
#' sets a pixel budget for large \code{SpatRaster} images.
#'
#' @param x A \linkS4class{GraphSpace} object.
#' @param raw For \code{gs_image()}: if \code{TRUE}, return the source image.
#' @param value For \code{gs_image<-}: a \code{raster}, a numeric matrix, or
#' a \code{SpatRaster} (requires the \pkg{terra} package). For
#' \code{gs_image_maxpixels<-}: a single number of at least 1; \code{Inf}
#' disables downsampling.
#' 
#' @details
#' \code{gs_image<-} accepts a \code{raster} or a numeric matrix; numeric
#' matrices are rescaled to \eqn{[0, 1]} when needed and converted to a
#' \code{raster}. When the object is normalized to image space
#' (see \code{\link{normalizeGraphSpace}}), \code{gs_image()}
#' returns the region around the nodes, aligned with their positions.
#' Setting a new image on an object normalized to image space denormalizes
#' it, since its node positions derive from the previous image. A new image 
#' replacing another also resets the scale factor and the image origin set 
#' for it (see \code{\link{gs_scale_factor}}).
#' 
#' For large images, \code{gs_image<-} also accepts a \code{SpatRaster},
#' which is stored as it is, so an image read from a file stays on disk.
#' A \linkS4class{GraphSpace} object keeps its image in two forms:
#' \itemize{
#'   \item \strong{Source image}, as set by \code{gs_image<-}.
#'   \item \strong{Canvas image}, built from the source image for display
#'   when the object is normalized to image space: the region around the
#'   nodes, aligned with their positions.
#' }
#' 
#' \code{gs_image()} returns the canvas image when available, otherwise
#' the source image; with \code{raw = TRUE}, the source image.
#' 
#' \code{gs_image_maxpixels()} limits the size of \code{SpatRaster} images:
#' when an image is normalized or plotted, it is downsampled to about that
#' many pixels. Other images are used at full resolution. The default is
#' \code{4e6}.
#'
#' @return
#' \code{gs_image()} returns a \code{raster} or a \code{SpatRaster}, and
#' \code{gs_image_maxpixels()} a single number. The replacement forms return
#' the updated \linkS4class{GraphSpace} object.
#'
#' @seealso
#' \code{\link{normalizeGraphSpace}}, \code{\link{plotGraphSpace}},
#' \code{\link{as_colorraster}}, \code{\link{GraphSpace-accessors}},
#' \code{\link{gs_image_origin}}
#'
#' @examples
#' library(RGraphSpace)
#'
#' # A GraphSpace object with an image
#' data("gs_image_toy", package = "RGraphSpace")
#' gs <- gs_image_toy
#' dim(gs_image(gs))
#'
#' # Normalized to image space, gs_image() returns the canvas image
#' gs <- normalizeGraphSpace(gs, image.space = TRUE)
#' dim(gs_image(gs))
#'
#' # Set an image from a numeric matrix (rescaled and rasterized)
#' data("gtoy1", package = "RGraphSpace")
#' gs1 <- GraphSpace(gtoy1)
#' gs_image(gs1) <- volcano
#'
#' # Or from a color raster
#' gs_image(gs1) <- as_colorraster(volcano)
#'
#' # Pixel budget for 'SpatRaster' images
#' gs_image_maxpixels(gs1)
#' gs_image_maxpixels(gs1) <- 1e6
#'
#' @aliases gs_image 
#' @aliases gs_image<- 
#' @aliases gs_image_maxpixels 
#' @aliases gs_image_maxpixels<-
#' @name GraphSpace-image
NULL

#' @rdname GraphSpace-image
#' @export
setMethod("gs_image", "GraphSpaceInterface", function(x, raw = FALSE) {
  
  .check_outdated_gs(x, c("image", "canvas"), type = "abort")
  
  .validate_gs_args("singleLogical", "raw", raw)
  
  if (raw || !.has_canvas(x)) return(.get_image(x))
  .get_canvas(x)
  
})

#' @rdname GraphSpace-image
#' @export
setReplaceMethod("gs_image", "GraphSpaceInterface", function(x, value) {

  .check_outdated_gs(x, c("image", "canvas"), type = "abort")
  
  had <- .has_image(x)
  same <- identical(value, x@image)
  
  # NULL removes the image (e.g. one lost)
  if (is.null(value)) value <- as.raster(matrix())
  
  # Lazy image: a terra SpatRaster is stored as-is;
  # The canvas is built from it during normalizeGraphSpace().
  if (is.raster(value) || inherits(value, "SpatRaster")) {
    x@image <- value
  } else if(is.matrix(value)){
    .validate_gs_args("numeric_mtx", "value", value)
    rlang::inform(
      c("i" = "Rasterizing numeric matrix.",
        "*" = "Values outside [0,1] are rescaled before conversion.")
    )
    rng <- range(value, na.rm = TRUE)
    if (diff(rng) == 0) {
      if (rng[1] < 0 || rng[1] > 1) {
        value[] <- 0
      }
    } else if (rng[1] < 0 || rng[2] > 1) {
      value <- (value - rng[1]) / diff(rng)
    }
    x@image <- as.raster(value)
  } else {
    rlang::abort(
      "`value` must be a 'SpatRaster', 'raster', or numeric matrix."
    )
  }
  
  # The canvas and image-space coordinates derive from the previous image
  if (.is_image_space(x)) {
    x <- .denormalize_graph_space(x)
  }
  
  # A new image replacing another doesn't take its placement: reset the 
  # scale factor and the image origin, when set
  sf <- gs_scale_factor(x)
  o <- gs_image_origin(x)
  if (had && !same && sf != 1) {
    gs_scale_factor(x) <- 1
    rlang::inform("Scale factor reset for the new image.")
  }
  if (had && !same && any(o != 0)) {
    gs_image_origin(x) <- c(0, 0)
    rlang::inform("Image origin reset for the new image.")
  }
  
  x
  
})

#' @rdname GraphSpace-image
#' @export
setMethod("gs_image_maxpixels", "GraphSpaceInterface", function(x) {
  x@pars$image.maxpixels %||% 4e6
})

#' @rdname GraphSpace-image
#' @export
setReplaceMethod("gs_image_maxpixels", "GraphSpaceInterface",
  function(x, value) {
  .validate_gs_args("singleNumber", "value", value)
  if (value < 1) {
    rlang::abort(c("`value` must be at least 1.",
      i = "Use `Inf` to disable downsampling."))
  }
  x@pars$image.maxpixels <- value
  x
})

#-------------------------------------------------------------------------------
#' @title Find nodes within the image of a GraphSpace
#'
#' @description
#' \code{gs_in_image()} tells which nodes of a \linkS4class{GraphSpace} 
#' object fall within its image, in image pixels: their coordinates, 
#' multiplied by the scale factor, must lie within the image columns and 
#' rows. This is what \code{\link{normalizeGraphSpace}} requires to place 
#' nodes on the image; nodes outside it (e.g. beyond the tissue borders) can 
#' be removed with this result.
#'
#' @param x A \linkS4class{GraphSpace} object with an image.
#' @param swap.xy A single logical value; whether x coordinates are compared 
#' with image rows, and y coordinates with image columns, as with 
#' \code{swap.xy = TRUE} in \code{\link{normalizeGraphSpace}}.
#'
#' @return A logical vector, one value per node, named by node.
#'
#' @seealso
#' \code{\link{gs_image}}, \code{\link{gs_scale_factor}}, 
#' \code{\link{normalizeGraphSpace}}
#'
#' @examples
#' library(RGraphSpace)
#' 
#' data("gs_image_toy", package = "RGraphSpace")
#' 
#' # Nodes within the image
#' gs_in_image(gs_image_toy)
#' 
#' # Keep only nodes within the image, before normalizing
#' gs <- gs_image_toy[gs_in_image(gs_image_toy), ]
#' 
#' @aliases gs_in_image
#' @name gs_in_image
NULL

#' @rdname gs_in_image
#' @export
setMethod("gs_in_image", "GraphSpaceInterface", 
  function(x, swap.xy = FALSE) {
    .validate_gs_args("singleLogical", "swap.xy", swap.xy)
    if (!.has_image(x)) rlang::abort("'x' has no image.")
    # The raw image, not the canvas of gs_image(), as in normalizeGraphSpace()
    d <- dim(.get_image(x))[1:2]
    # Raw coordinates with the scale factor applied, i.e. in image pixels
    xy <- gs_coords(x, raw = TRUE)
    if (swap.xy) xy <- xy[, c("y", "x")]
    inside <- xy[, 1] >= 1 & xy[, 1] <= d[2] & xy[, 2] >= 1 & xy[, 2] <= d[1]
    inside[is.na(inside)] <- FALSE
    stats::setNames(inside, rownames(xy))
  })

