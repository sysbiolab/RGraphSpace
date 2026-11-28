
#-------------------------------------------------------------------------------
#' Get or set the image of a GraphSpace object
#'
#' @description
#' \code{gs_image()} returns the image shown behind the graph, and
#' \code{gs_image<-} sets the source image. \code{gs_image_maxpixels()} gets
#' or sets a pixel budget for \code{SpatRaster} images.
#'
#' @param x A \linkS4class{GraphSpace} object.
#' @param value For \code{gs_image<-}: a \code{raster}, a numeric matrix, or
#' a \code{SpatRaster} (requires the \pkg{terra} package). For
#' \code{gs_image_maxpixels<-}: a single number of at least 1; \code{Inf}
#' disables downsampling.
#' 
#' @details
#' A \linkS4class{GraphSpace} object keeps its image in two forms:
#' \itemize{
#'   \item \strong{Source image}, as set by \code{gs_image<-}. Numeric
#'   matrices are rescaled to \eqn{[0, 1]} when needed and converted to a
#'   \code{raster}; \code{SpatRaster} objects are stored as they are.
#'   \item \strong{Display image}, built from the source image when the
#'   object is normalized to image space
#'   (\code{normalizeGraphSpace(image.space = TRUE)}): the region around
#'   the nodes, aligned with their positions.
#' }
#' 
#' \code{gs_image()} returns the display image when available, otherwise
#' the source image. Setting a new image on an object normalized to image
#' space denormalizes it, since its display image and node positions derive
#' from the previous image.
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
#' \code{\link{as_colorraster}}, \code{\link{GraphSpace-accessors}}
#'
#' @examples
#' library(RGraphSpace)
#'
#' # A GraphSpace object with an image
#' data("gs_image_toy", package = "RGraphSpace")
#' gs <- gs_image_toy
#' dim(gs_image(gs))
#'
#' # Normalized to image space, gs_image() returns the display image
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
setMethod("gs_image", "GraphSpaceInterface", function(x) {
  
  .check_outdated_gs(x, c("image", "canvas"), type = "abort")
  
  # NOTE: returns the display CANVAS (materialized window via .get_canvas),
  # not @image. The `gs_image<-` setter writes @image -- getter/setter are
  # intentionally asymmetric: the "image" a caller sees is the rendered canvas
  .get_canvas(x)
  
})

#' @rdname GraphSpace-image
#' @export
setReplaceMethod("gs_image", "GraphSpaceInterface", function(x, value) {

  .check_outdated_gs(x, c("image", "canvas"), type = "abort")
  
  # Lazy image: a terra SpatRaster is stored as-is;
  # The display canvas is built from it during normalizeGraphSpace().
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

