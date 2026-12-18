#-------------------------------------------------------------------------------
#' Save and read a GraphSpace
#'
#' \code{saveGraphSpace()} saves a \code{GraphSpace} in one RDS file, and 
#' \code{readGraphSpace()} reads it back. An image held by \code{terra} (a 
#' \code{SpatRaster}) is saved as a reference to its file, which must stay 
#' in place and unchanged, or by value if it has no file (e.g. the canvas 
#' image) or its file is one of \code{terra}'s temporary files.
#'
#' @param gs A \code{GraphSpace}, or another object of the 
#' \code{GraphSpace} family (e.g. a \code{GraphSpaceExperiment}).
#' @param file A file name, as in \code{\link[base]{saveRDS}}.
#' @param ... Further arguments passed to \code{\link[base]{saveRDS}}.
#' @return \code{saveGraphSpace}: \code{NULL}, invisibly. 
#' \code{readGraphSpace}: the object.
#' @examples
#' data("gtoy1", package = "RGraphSpace")
#' gs <- GraphSpace(gtoy1)
#' f <- tempfile(fileext = ".rds")
#' saveGraphSpace(gs, f)
#' gs <- readGraphSpace(f)
#' @aliases saveGraphSpace
#' @rdname saveGraphSpace
#' @export
setMethod("saveGraphSpace", "GraphSpaceInterface", 
  function(gs, file, ...) {
    ondisk <- gs_on_disk(gs)
    gs <- .gs_pack_image(gs)
    if (any(ondisk)) {
      rlang::inform(c("Some data were saved as references to their files:",
        "*" = toString(names(ondisk)[ondisk]),
        "i" = "Keep these files in place to read the object back."))
    }
    base::saveRDS(gs, file = file, ...)
  })

#-------------------------------------------------------------------------------
#' Find the data of a GraphSpace held on disk
#'
#' \code{gs_on_disk()} tells which data of an object of the \code{GraphSpace} 
#' family are read from files on disk, rather than held in memory. These 
#' are the data that \code{\link{saveGraphSpace}} saves as references to 
#' their files, and that \code{\link{gs_consolidate}} brings into memory.
#'
#' For a \code{GraphSpace}, this is its image, if it has one: a 
#' \code{SpatRaster} read from a file (other than one of \code{terra}'s 
#' temporary files). Classes extending \code{GraphSpaceInterface} add their 
#' own data (e.g. molecules and assays of a \code{GraphSpaceExperiment}).
#'
#' @param x An object of the \code{GraphSpace} family.
#' @param ... Not used.
#' @return A named logical vector, one value per kind of data the object 
#' holds; \code{TRUE} when it is read from files on disk.
#' @examples
#' data("gs_image_toy", package = "RGraphSpace")
#' gs_on_disk(gs_image_toy)
#' @aliases gs_on_disk
#' @rdname gs_on_disk
#' @export
setMethod("gs_on_disk", "GraphSpaceInterface", function(x, ...) {
  out <- stats::setNames(logical(0), character(0))
  if (.has_image(x)) {
    out["image"] <- .image_on_disk(.get_image(x)) || 
      .image_on_disk(.get_canvas(x))
  }
  out
})

# A SpatRaster read from a file, other than one of terra's temporary files
.image_on_disk <- function(v) {
  if (!inherits(v, "SpatRaster")) return(FALSE)
  src <- terra::sources(v)
  all(nzchar(src)) && !any(src %in% terra::tmpFiles())
}

#-------------------------------------------------------------------------------
#' @rdname saveGraphSpace
#' @export
readGraphSpace <- function(file) {
  gs <- base::readRDS(file)
  if (!methods::is(gs, "GraphSpaceInterface")) {
    rlang::abort("'file' does not hold an object of the GraphSpace family.")
  }
  gs <- .gs_check_lost_image(gs)
  packed <- gs@pars$image.packed
  if (length(packed)) {
    rlang::check_installed("terra", reason = "to read the image.")
  }
  for (s in names(packed)) {
    methods::slot(gs, s, check = FALSE) <- .gs_unwrap_image(
      methods::slot(gs, s))
  }
  gs@pars$image.packed <- NULL
  gs
}

#-------------------------------------------------------------------------------
# A packed image, unpacked; when its file can't be read (e.g. it was moved), 
# a lost image (see below), so that the rest of the object is still read
.gs_unwrap_image <- function(v) {
  tryCatch(terra::unwrap(v), error = function(e) {
    rlang::warn(c("The image was lost: its file could not be read.",
      "i" = sub("\\n.*", "", conditionMessage(e))))
    methods::new("SpatRaster")
  })
}

#-------------------------------------------------------------------------------
# An image held by terra is a pointer to a C++ object, which can't be 
# saved: it is packed, by reference to its file, unless the file is one 
# of terra's temporary files (deleted when the session ends), or there is 
# none: then by value. The flag records the slots packed, each TRUE if by 
# reference
.gs_pack_image <- function(gs) {
  packed <- NULL
  for (s in c("image", "canvas")) {
    v <- methods::slot(gs, s)
    if (inherits(v, "SpatRaster")) {
      proxy <- .image_on_disk(v)
      # By value, with the values in memory: wrap() keeps the file of an
      # image not in memory (e.g. a temporary file)
      if (!proxy) v <- terra::toMemory(v)
      methods::slot(gs, s, check = FALSE) <- terra::wrap(v, proxy = proxy)
      packed[s] <- proxy
    }
  }
  gs@pars$image.packed <- packed
  gs
}

#-------------------------------------------------------------------------------
# A SpatRaster read from the file was not packed when saved (e.g. saved 
# by saveRDS()), so its data are lost: it is kept, with a warning, and 
# the accessors stop on it
.gs_check_lost_image <- function(gs) {
  if (.gs_image_lost(gs)) rlang::warn(.msg_image_lost())
  gs
}

#-------------------------------------------------------------------------------
# A SpatRaster whose data were lost: the object was saved without packing
# (e.g. by saveRDS()), so it no longer reaches its data
.image_lost <- function(v) {
  inherits(v, "SpatRaster") &&
    inherits(try(terra::nlyr(v), silent = TRUE), "try-error")
}

.gs_image_lost <- function(gs) {
  .image_lost(gs@image) || .image_lost(gs@canvas)
}

.abort_image_lost <- function(gs) {
  if (.gs_image_lost(gs)) rlang::abort(.msg_image_lost(), call = NULL)
  invisible(gs)
}

.msg_image_lost <- function() {
  c("The image of this object was lost.",
    "i" = "It may have been saved without it, or its file moved.",
    "*" = paste("Set it again with `gs_image<-`, or remove it with",
      "`gs_image(x) <- NULL`."))
}
