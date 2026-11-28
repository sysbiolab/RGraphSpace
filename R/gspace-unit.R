################################################################################
### Physical unit: physical length of graph coordinates
################################################################################
# Naming convention: in this package, "unit" refers to the physical
# coordinate unit (gs_coords_unit(), gs_coords(unit = ), @pars$coord.unit); 
# drawing sizes use grid units, named as such (e.g. .gs_as_grid_unit()).

#-------------------------------------------------------------------------------
#' Get or set the physical unit of a GraphSpace object
#'
#' @description
#' \code{gs_coords_unit()} returns the physical length of one unit of the input
#' coordinates, and \code{gs_coords_unit<-} sets it. \code{gs_coords_extent()} 
#' returns the width and height of the plotted area, in coordinate units or in
#' a physical unit; \code{\link{gs_coords}} likewise returns the coordinates. 
#' The unit is metadata: it does not change the coordinates, and it is 
#' preserved across normalization, cropping, rotation and other transformations.
#' 
#' @param x A \linkS4class{GraphSpace} object.
#' @param raw For \code{gs_coords_extent()}: a single logical value, as in 
#' \code{\link{gs_coords}}. If \code{FALSE} (default), the coordinates are 
#' the current coordinates, \code{gs_coords(x)} (e.g. of the normalized 
#' \eqn{[0, 1]} space); if \code{TRUE}, the raw coordinates,
#' \code{gs_coords(x, raw = TRUE)}.
#' @param unit For \code{gs_coords_extent()}: a length unit, such as 
#' \code{"um"} or \code{"mm"}; \code{NULL} (default) means coordinate units.
#' @param as_units For \code{gs_coords_unit()}: a single logical value. If
#' \code{TRUE}, return a \code{units} object (requires the \pkg{units}
#' package).
#' @param value The physical length of one unit of the input coordinates,
#' i.e. the coordinates as provided (e.g. \code{gs_vertex_attr(x, "x")}): a
#' single named number, such as \code{c(um = 0.2125)}; a unit name, such as
#' \code{"um"}, for one unit of that length; or a \code{units} object. Or
#' \code{NULL} to remove the unit.
#'
#' @details
#' Metric units are built in: \code{"nm"}, \code{"um"} (micrometer),
#' \code{"mm"}, \code{"cm"}, \code{"m"} and \code{"km"}; micrometers can
#' also be named with the micro sign (\eqn{\mu}m) or as \code{"micron"}.
#' Any other length unit, such as the imperial \code{"mi"} or \code{"ft"},
#' is handled by the \pkg{units} package, using its unit names.
#'
#' Geographic coordinates in degrees (longitude, latitude) are not lengths,
#' and a degree of longitude has no constant length: project such
#' coordinates first (e.g. with \code{sf::st_transform()}), then set the
#' unit of the projected coordinates.
#' 
#' Like the scale factor (\code{\link{gs_scale_factor}}), the unit
#' describes the input coordinates, i.e. the coordinates as provided: it is
#' returned as set, and can be set or corrected at any time.
#'
#' \code{gs_coords(x, raw, unit)} and \code{gs_coords_extent(x, raw, unit)}
#' follow the same rule: \code{raw} selects the coordinates, and \code{unit}
#' the physical unit. Physical lengths do not change with the scale factor,
#' normalization or cropping, although the coordinates do.
#' \code{gs_coords_extent(x)} is the size of the plotted area (the \eqn{[0, 1]}
#' space once normalized), and \code{gs_coords_extent(x, raw = TRUE)} the 
#' size of the data.
#' 
#' @return
#' \code{gs_coords_unit()} returns a named number (or a \code{units} object), 
#' or \code{NULL} if no unit is set. \code{gs_coords_extent()} returns a named 
#' vector, \code{width} and \code{height}; it stops with an error if a 
#' \code{unit} is requested and none is set.
#' \code{gs_coords_unit<-} returns the updated \linkS4class{GraphSpace} object.
#'
#' @seealso
#' \code{\link{annotation_gspace_scalebar}}, \code{\link{gs_scale_factor}},
#' \code{\link{normalizeGraphSpace}}
#' 
#' @examples
#' library(RGraphSpace)
#' data("gtoy1", package = "RGraphSpace")
#' gs <- GraphSpace(gtoy1)
#'
#' # One graph-coordinate unit is 10 micrometers (a map would use, e.g.,
#' # c(km = 1) for coordinates projected in kilometers)
#' gs_coords_unit(gs) <- c(um = 10)
#' gs_coords_unit(gs)
#'
#' # After normalization, the unit of the input coordinates is unchanged
#' gs <- normalizeGraphSpace(gs)
#' gs_coords_unit(gs)
#'
#' # Coordinates in micrometers, current and raw
#' head(gs_coords(gs, unit = "um"))
#' head(gs_coords(gs, raw = TRUE, unit = "um"))
#'
#' # Size of the plotted area, and of the data, in micrometers
#' gs_coords_extent(gs, unit = "um")
#' gs_coords_extent(gs, raw = TRUE, unit = "um")
#'
#' @aliases gs_coords_unit
#' @aliases gs_coords_unit<-
#' @aliases gs_coords_extent
#' @name GraphSpace-unit
NULL

#' @rdname GraphSpace-unit
#' @export
setReplaceMethod("gs_coords_unit", "GraphSpaceInterface", function(x, value) {
  # the unit describes the input coordinates, like the scale factor: it is
  # stored as given, whatever the scale factor and normalization of 'x'
  x@pars$coord.unit <- if (is.null(value)) NULL else .gs_parse_unit(value)
  # objects normalized by older versions: record the missing factor
  if (.is_normalized(x) && is.null(x@pars$norm.scale)) {
    x@pars$norm.scale <- .gs_estimate_norm_scale(x)
  }
  x
})

#' @rdname GraphSpace-unit
#' @export
setMethod("gs_coords_unit", "GraphSpaceInterface",
  function(x, as_units = FALSE) {
  .validate_gs_args("singleLogical", "as_units", as_units)
  m <- x@pars$coord.unit
  if (is.null(m)) return(NULL)
  .gs_unit_out(m, as_units)
})

#' @rdname GraphSpace-unit
#' @export
setMethod("gs_coords_extent", "GraphSpaceInterface", function(x, raw = FALSE, 
  unit = NULL) {
  .validate_gs_args("singleLogical", "raw", raw)
  ext <- if (raw) {
    r <- x@coords[x@nodes$name, c("x", "y"), drop = FALSE]
    list(x = range(r$x), y = range(r$y))
  } else .gs_plot_extent(x)
  v <- c(width = diff(ext$x), height = diff(ext$y))
  if (!is.null(unit)) v <- v * .gs_coords_factor(x, raw, unit)
  v
})

#-------------------------------------------------------------------------------
# Meters per unit of gs_coords(x, raw), from the parameters of a GraphSpace
# (or of its render copy): the stored unit, over the scale factor and, for
# current coordinates of a normalized object, the normalization factor;
# NULL without a unit
.gs_unit_m <- function(pars, raw = FALSE) {
  m <- pars$coord.unit
  if (is.null(m)) return(NULL)
  k <- pars$scale.factor %||% 1
  if (!raw && isTRUE(pars$is.normalized)) k <- k * (pars$norm.scale %||% NA_real_)
  m$meters / k
}

#-------------------------------------------------------------------------------
# Factor from gs_coords(x, raw) to the physical 'unit'; an error without a unit
.gs_coords_factor <- function(x, raw, unit) {
  .validate_gs_args("singleString", "unit", unit)
  m <- .gs_unit_m(x@pars, raw)
  if (is.null(m)) {
    rlang::abort(c("No unit is set for `x`.",
      i = "Set it with `gs_coords_unit(x) <- c(um = ...)`."))
  }
  m / .gs_length_m(1, unit, "unit")
}

#-------------------------------------------------------------------------------
# Built-in metric units (length in meters); other lengths go through 'units'
.gs_metric_units <- c(nm = 1e-9, um = 1e-6, mm = 1e-3, cm = 1e-2, m = 1,
  km = 1e3)
# (built with setNames: Unicode only in strings, never in symbols, so the
# file parses in any locale)
.gs_metric_alias <- stats::setNames(
  c("um", "um", "um", "um", "nm", "mm", "cm", "m", "km"),
  c("\u00b5m", "\u03bcm", "micrometer", "micron", "nanometer", "millimeter",
    "centimeter", "meter", "kilometer"))

#-------------------------------------------------------------------------------
# Length of 'value' units of 'u', in meters: built in for metric units,
# through the 'units' package otherwise
.gs_length_m <- function(value, u, arg = "value") {
  if (u %in% names(.gs_metric_alias)) u <- unname(.gs_metric_alias[u])
  # degrees are angles, not lengths (checked first: no 'units' needed)
  if (tolower(u) %in% c("deg", "degree", "degrees", "arc_degree", "\u00b0")) {
    rlang::abort(c(sprintf("`%s` must be a length; '%s' is not.", arg, u),
      i = paste("Geographic coordinates in degrees are not lengths:",
        "project them first, e.g. with `sf::st_transform()`.")))
  }
  if (u %in% names(.gs_metric_units)) return(value * .gs_metric_units[[u]])
  if (!requireNamespace("units", quietly = TRUE)) {
    rlang::abort(c(sprintf("Unit '%s' requires the 'units' package.", u),
      i = sprintf("Built-in units: %s.",
        paste(names(.gs_metric_units), collapse = ", "))))
  }
  ok <- tryCatch(units::ud_are_convertible(u, "m"), error = function(e) FALSE)
  if (!isTRUE(ok)) {
    angle <- tryCatch(units::ud_are_convertible(u, "rad"),
      error = function(e) FALSE)
    rlang::abort(c(sprintf("`%s` must be a length; '%s' is not.", arg, u),
      i = if (isTRUE(angle)) paste("Geographic coordinates in degrees are",
        "not lengths: project them first, e.g. with `sf::st_transform()`.")))
  }
  as.numeric(units::set_units(units::set_units(value, u, mode = "standard"),
    "m", mode = "standard"))
}

#-------------------------------------------------------------------------------
# Parse a unit to list(value, unit, meters): the unit as given, and the
# length in meters (so later computations never need 'units')
.gs_parse_unit <- function(value, arg = "value") {
  # a unit name alone, e.g. "um": one unit of that length
  if (is.character(value) && length(value) == 1L && is.null(names(value))) {
    value <- stats::setNames(1, value)
  }
  if (inherits(value, "units")) {
    if (!requireNamespace("units", quietly = TRUE)) {
      rlang::abort("The 'units' package is required to read 'units' objects.")
    }
    u <- units::deparse_unit(value)
    v <- as.numeric(value)
  } else {
    if (!is.numeric(value) || length(value) != 1L || is.null(names(value)) ||
        !nzchar(names(value))) {
      rlang::abort(c(
        sprintf("`%s` must be a unit name, a single named number or a 'units' object.", arg),
        i = "For example, `\"um\"`, `c(um = 0.2125)` or `c(km = 1)`."))
    }
    u <- names(value)
    v <- unname(value)
  }
  if (u %in% names(.gs_metric_alias)) u <- unname(.gs_metric_alias[u])
  if (length(v) != 1L || !is.finite(v) || v <= 0) {
    rlang::abort(sprintf("`%s` must be a single positive length.", arg))
  }
  list(value = v, unit = u, meters = .gs_length_m(v, u, arg))
}

#-------------------------------------------------------------------------------
.gs_unit_out <- function(m, as_units = FALSE) {
  if (as_units) {
    if (!requireNamespace("units", quietly = TRUE)) {
      rlang::abort("`as_units = TRUE` requires the 'units' package.")
    }
    return(units::set_units(m$value, m$unit, mode = "standard"))
  }
  stats::setNames(m$value, m$unit)
}

# Ratio of the spread (RMS distance to the centroid) of the plot positions
# to that of the raw positions; exact for similarity transformations
.gs_estimate_norm_scale <- function(x) {
  p <- as.matrix(x@nodes[, c("x", "y")])
  r <- as.matrix(x@coords[x@nodes$name, c("x", "y"), drop = FALSE])
  sr <- sum(sweep(r, 2, colMeans(r))^2)
  if (nrow(p) < 2L || !is.finite(sr) || sr == 0) return(NA_real_)
  sqrt(sum(sweep(p, 2, colMeans(p))^2) / sr)
}

#-------------------------------------------------------------------------------
# Extent of the plotted area, in plot coordinates: the [0, 1] space once
# normalized, otherwise the range of the node positions
.gs_plot_extent <- function(x) {
  if (.is_normalized(x)) return(list(x = c(0, 1), y = c(0, 1)))
  list(x = range(x@nodes$x), y = range(x@nodes$y))
}
