################################################################################
### Scale bar
################################################################################

#-------------------------------------------------------------------------------
#' Add a scale bar to a GraphSpace plot
#'
#' @description
#' \code{annotation_gspace_scalebar()} draws a horizontal scale bar, with its
#' length as a label, using the unit set with \code{\link{gs_coords_unit}}.
#'
#' @param x Optional \linkS4class{GraphSpace} object with a unit. By
#' default (\code{NULL}), the unit is taken from the plot data, as set by
#' \code{ggplot(gs)}, when the plot is drawn.
#' @param length The length of the bar: a single named number, such as
#' \code{c(um = 100)} or \code{c(km = 50)}, or a \code{units} object. If
#' \code{NULL} (default), the round length (1, 2 or 5 times a power of ten)
#' closest to a fifth of the plot width is chosen.
#' @param unit Unit of the label, such as \code{"km"} or \code{"mi"}. If
#' \code{NULL} (default), a readable metric unit is chosen. Units other than
#' the built-in metric ones require the \pkg{units} package.
#' @param position Corner of the plot: \code{"topleft"} (default),
#' \code{"topright"}, \code{"bottomleft"} or \code{"bottomright"}.
#' @param colour Colour of the bar and its label.
#' @param linewidth Width of the bar.
#' @param label.size Size of the label text.
#' @param inset Distance from the plot edges, as a fraction of the plot
#' width and height: one number for both directions, or two numbers for the
#' horizontal and vertical distances.
#' @param box A background box behind the bar and its label, to improve
#' visibility over complex backgrounds: \code{FALSE} (default) for no box,
#' \code{TRUE} for a semi-transparent white box, or an
#' \code{\link[ggplot2]{element_rect}} to set its \code{fill},
#' \code{colour}, \code{linewidth} and \code{linetype} (use
#' \code{\link[ggplot2]{alpha}} in \code{fill} for transparency).
#' @param box.padding Space between the box edges and the bar and label: a
#' grid \code{\link[grid]{unit}}, relative to the label size by default, as in
#' \code{\link[ggplot2]{geom_label}}; a number is taken as millimeters.
#' @param box.r Radius of the box corners: a grid \code{\link[grid]{unit}} (or
#' a number, in millimeters); \code{0} gives square corners.
#'
#' @details
#' By default, the scale bar uses the unit of the plot data, as in
#' \code{ggplot(gs) + ...}. Alternatively, the unit can be taken from
#' \code{x}, e.g. for plots without GraphSpace plot data, such as those of
#' \code{\link{plotGraphSpace}}.
#'
#' @return A 'ggplot2' layer, to add to a plot.
#'
#' @seealso \code{\link{gs_coords_unit}}, \code{\link{gs_coords_extent}},
#' \code{\link{plotGraphSpace}}
#'
#' @examples
#' library(RGraphSpace)
#' data("gtoy1", package = "RGraphSpace")
#' gs <- GraphSpace(gtoy1)
#' gs_coords_unit(gs) <- c(um = 10)
#' gs <- normalizeGraphSpace(gs)
#'
#' # A default scale bar, describing the plot data
#' ggplot(gs) + geom_edgespace() + geom_nodespace() +
#'   annotation_gspace_scalebar()
#'
#' # Adjust the scale bar length and position
#' ggplot(gs) + geom_edgespace() + geom_nodespace() +
#'   annotation_gspace_scalebar(length = c(um = 30), 
#'   position = "bottomright")
#'
#' # Include a background box, for complex backgrounds
#' ggplot(gs) + geom_edgespace() + geom_nodespace() +
#'   annotation_gspace_scalebar(box = TRUE)
#'
#' # Plots without GraphSpace plot data need the object
#' plotGraphSpace(gs) + 
#' annotation_gspace_scalebar(gs, colour = "white",
#'   box = element_rect(fill = ggplot2::alpha("black", 0.5)))
#'
#' @export
annotation_gspace_scalebar <- function(x = NULL, length = NULL, unit = NULL,
  position = c("topleft", "topright", "bottomleft", "bottomright"),
  colour = "black", linewidth = 1, label.size = 3, inset = 0.07,
  box = FALSE, box.padding = grid::unit(0.25, "lines"),
  box.r = grid::unit(0.15, "lines")) {
  
  if (!is.null(x) && !methods::is(x, "GraphSpaceInterface")) {
    rlang::abort("`x` must be a 'GraphSpace' object or `NULL`.")
  }
  position <- rlang::arg_match(position)
  .validate_gs_args("singleNumber", "linewidth", linewidth)
  .validate_gs_args("singleNumber", "label.size", label.size)
  if (!is.numeric(inset) || !length(inset) %in% 1:2 || anyNA(inset) ||
      any(inset < 0)) {
    rlang::abort("`inset` must be one or two non-negative numbers.")
  }
  box.padding <- .gs_as_grid_unit(box.padding, "box.padding")
  box.r <- .gs_as_grid_unit(box.r, "box.r")
  if (isTRUE(box)) {
    box <- ggplot2::element_rect(fill = ggplot2::alpha("white", 0.7),
      colour = NA)
  } else if (isFALSE(box)) {
    box <- NULL
  } else if (!inherits(box, "element_rect")) {
    rlang::abort(c("`box` must be `TRUE`, `FALSE` or an `element_rect()`.",
      i = "For example, `box = element_rect(fill = alpha(\"white\", 0.7))`."))
  }
  # validate length and unit now, rather than when the plot is drawn
  if (!is.null(length)) .gs_parse_unit(length, "length")
  if (!is.null(unit)) {
    .validate_gs_args("singleString", "unit", unit)
    .gs_length_m(1, unit, "unit")
  }
  
  if (!is.null(x)) {
    data <- .scalebar_handler()(x)
  } else {
    data <- .scalebar_handler()
  }
  x <- NULL
  
  ggplot2::layer(
    data = data, mapping = .mapping_scalebar(),
    stat = "identity", geom = GeomGSpaceScalebar, 
    position = "identity", inherit.aes = FALSE, show.legend = FALSE,
    params = list(length = length, unit = unit, position = position,
      colour = colour, linewidth = linewidth, label.size = label.size,
      inset = inset, box = box, box.padding = box.padding, box.r = box.r))
}

#-------------------------------------------------------------------------------
# Scale bar data handler, like nodespace_handler() and edgespace_handler()
.scalebar_handler <- function() {
  fn <- function(data) {
    if (inherits(data, c("GraphSpaceInterface", "GraphSpaceRender"))) {
      graph <- data
    } else if (inherits(data, "gspace_data")) {
      graph <- attr(data, ".gs_graph")
    } else {
      graph <- NULL
    }
    mpu <- if (isS4(graph) && methods::.hasSlot(graph, "pars")) {
      .gs_unit_m(graph@pars)
    }
    if (is.null(mpu) || !is.finite(mpu)) {
      rlang::warn(c("No physical unit set to draw a scale bar.",
        i = "Set one with `gs_coords_unit()`."))
      return(data.frame(mpu = numeric(0)))
    }
    data.frame(mpu = mpu)
  }
  fn
}

#-------------------------------------------------------------------------------
# Mapping of the scale bar layer
.mapping_scalebar <- function(){
  mpu <- NULL
  ggplot2::aes(mpu = mpu)
}

#-------------------------------------------------------------------------------
# Scale bar geom: drawn from the visible panel ranges, like 
# annotation_logticks()
GeomGSpaceScalebar <- ggplot2::ggproto("GeomGSpaceScalebar", 
  
  ggplot2::Geom, 
  
  required_aes = "mpu",
  
  draw_key = ggplot2::draw_key_blank,
  
  draw_panel = function(data, panel_params, coord, length = NULL, 
    unit = NULL, position = "topleft", colour = "black", 
    linewidth = 1, label.size = 3, inset = 0.07, box = NULL, 
    box.padding = grid::unit(0.25, "lines"), 
    box.r = grid::unit(0.15, "lines") ) {
    
    xr <- panel_params$x.range %||% panel_params$x_range
    yr <- panel_params$y.range %||% panel_params$y_range
    spec <- .scalebar_spec(data$mpu[1], xr, yr, length,
      unit, position, inset)
    
    # bar ends and label anchor, in panel coordinates (npc)
    pts <- coord$transform(data.frame(
      x = c(spec$x0, spec$x0 + spec$bar, spec$x0 + spec$bar / 2),
      y = c(spec$y0, spec$y0, spec$ylab)), panel_params)
    
    fontsize <- label.size * ggplot2::.pt
    
    seg <- grid::segmentsGrob(pts$x[1], pts$y[1], pts$x[2], pts$y[2],
      default.units = "npc", gp = grid::gpar(col = colour,
        lwd = linewidth * ggplot2::.pt, lineend = "butt"))
    
    txt <- grid::textGrob(spec$label, x = pts$x[3], y = pts$y[3], vjust = 0,
      default.units = "npc",
      gp = grid::gpar(col = colour, fontsize = fontsize))
    
    grobs <- grid::gList(seg, txt)
    
    if (!is.null(box)) {
      grobs <- grid::gList(.scalebar_box(pts, txt, fontsize, linewidth,
        box, box.padding, box.r), seg, txt)
    }
    
    grid::gTree(children = grobs,
      name = grid::grobName(prefix = "gspace_scalebar"))
  }
)

#-------------------------------------------------------------------------------
# Scale bar layout, in plot coordinates: bar start and length, label height
# and text, from the meters per plot unit and the visible ranges
.scalebar_spec <- function(mpu_m, xr, yr, length, 
  unit, position, inset) {
  w <- diff(xr); h <- diff(yr)
  if (!(w > 0)) rlang::abort("The plot has no horizontal extent.")
  if (!(h > 0)) h <- w
  if (!is.null(unit)) unit_m <- .gs_length_m(1, unit, "unit")
  # bar length, in meters, and the label unit
  disp <- c(nm = 1e-9, um = 1e-6, mm = 1e-3, m = 1, km = 1e3)
  if (is.null(length)) {
    target <- 0.2 * w * mpu_m
    base <- if (is.null(unit)) {
      # metric: round length in the readable unit of the target
      disp[[max(c(1L, which(target / disp >= 1)))]]
    } else unit_m
    t_u <- target / base
    p <- 10^floor(log10(t_u))
    # the round length (1, 2 or 5 times a power of ten) closest to the target
    cand <- c(1, 2, 5, 10) * p
    len_m <- cand[which.min(abs(log(cand / t_u)))] * base
  } else {
    len_m <- .gs_parse_unit(length, "length")$meters
  }
  bar <- len_m / mpu_m
  if (bar > w) {
    rlang::warn("The scale bar is longer than the plot width.")
  }
  if (is.null(unit)) {
    unit <- names(disp)[max(c(1L, which(len_m / disp >= 1)))]
    unit_m <- disp[[unit]]
  }
  sym <- if (unit %in% c("um", "micron")) "\u00b5m" else unit
  label <- paste(format(signif(len_m / unit_m, 6), scientific = FALSE,
    trim = TRUE, drop0trailing = TRUE), sym)
  right <- position %in% c("bottomright", "topright")
  bottom <- position %in% c("bottomright", "bottomleft")
  inset <- rep_len(inset, 2)   # horizontal, vertical
  x0 <- if (right) xr[2] - inset[1] * w - bar else xr[1] + inset[1] * w
  y0 <- if (bottom) yr[1] + inset[2] * h else yr[2] - inset[2] * h - 0.04 * h
  list(x0 = x0, bar = bar, y0 = y0, ylab = y0 + 0.015 * h, label = label)
}

#-------------------------------------------------------------------------------
# Background box of a scale bar: a rounded rectangle, as in geom_label(), that
# encloses the bar, whose half thickness extends below, and the label above,
# whichever is wider, plus padding. Its font size is the label's, so padding
# and radius in "lines" scale with the label. 'pts' are the bar ends and the
# label anchor, in npc.
.scalebar_box <- function(pts, txt, fontsize, linewidth, box, padding, r) {
  half_bar <- grid::unit(linewidth * ggplot2::.pt / 2, "points")
  grid::roundrectGrob(
    x = grid::unit(pts$x[3], "npc"),
    y = grid::unit(pts$y[1], "npc") - half_bar - padding,
    width = grid::unit.pmax(grid::unit(pts$x[2] - pts$x[1], "npc"),
      grid::grobWidth(txt)) + 2 * padding,
    height = grid::unit(pts$y[3] - pts$y[1], "npc") + grid::grobHeight(txt) +
      half_bar + 2 * padding,
    r = r, just = c("centre", "bottom"),
    gp = grid::gpar(fontsize = fontsize, fill = box$fill %||% NA,
      col = box$colour %||% NA, lwd = (box$linewidth %||% 0.5) * ggplot2::.pt,
      lty = box$linetype %||% 1))
}

#-------------------------------------------------------------------------------
# A single grid unit (drawing size), or a single number taken as millimeters
.gs_as_grid_unit <- function(x, arg) {
  if (grid::is.unit(x) && length(x) == 1L) return(x)
  if (is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 0) {
    return(grid::unit(x, "mm"))
  }
  rlang::abort(sprintf(
    "`%s` must be a single grid unit or a non-negative number (mm).", arg))
}
