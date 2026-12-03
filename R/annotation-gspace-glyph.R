#-------------------------------------------------------------------------------
#' Add free glyphs to a GraphSpace plot
#'
#' @description
#' \code{annotation_gspace_glyph()} draws glyphs from the glyph collection
#' (see \code{\link{glyph_list}}) at free positions, taken from a data
#' frame, such as the node or edge tables returned by \code{\link{gs_nodes}}
#' or \code{\link{gs_edges}}.
#'
#' @param x A data frame with the positions of the glyphs.
#' @param xy Names of the two columns holding the positions.
#' @param glyph Glyph token(s), as in \code{\link{glyph_list}}; the
#' default is a star. Glyphs are centred on their positions.
#' @param angle Rotation of the glyphs around their centre, in degrees,
#' counterclockwise; at \code{0}, a glyph points to the right.
#' @param size Size of the glyphs, as \code{arrow_size} in
#' \code{\link{geom_edgespace}}.
#' @param colour Colour of the glyphs.
#' @param linewidth Line width of open glyphs.
#'
#' @details
#' \code{glyph}, \code{angle}, \code{size}, \code{colour} and
#' \code{linewidth} take a single value, one value per position, or an
#' expression evaluated in the table of positions (e.g. a column name), as
#' in \code{\link{gs_subset_nodes}}.
#'
#' Positions are in the space of the plotted node coordinates, as given by
#' \code{\link{gs_nodes}}. Glyphs are free annotations: positions are read
#' as they are, and transformations of the GraphSpace (e.g.
#' \code{\link{normalizeGraphSpace}} or \code{\link{cropGraphSpace}}) do
#' not update them.
#'
#' @return A 'ggplot2' layer, to add to a plot.
#'
#' @seealso \code{\link{glyph_list}}, \code{\link{glyph_legend}},
#' \code{\link{geom_edgespace}}
#'
#' @examples
#' library(RGraphSpace)
#' data("gtoy1", package = "RGraphSpace")
#' gs <- GraphSpace(gtoy1)
#'
#' # Glyphs at free positions carried by the nodes, as node attributes
#' gs$gx <- runif(5, -2, 2)
#' gs$gy <- runif(5, -2, 2)
#' ggplot(gs) + geom_edgespace() + geom_nodespace() +
#'   annotation_gspace_glyph(gs_nodes(gs), xy = c("gx", "gy"))
#'
#' # Glyphs at free positions carried by the edges, as edge attributes
#' gs_edge_attr(gs, "gx") <- runif(4, -2, 2)
#' gs_edge_attr(gs, "gy") <- runif(4, -2, 2)
#' ggplot(gs) + geom_edgespace() + geom_nodespace() +
#'   annotation_gspace_glyph(gs_edges(gs), xy = c("gx", "gy"))
#'
#' # Glyphs at positions in a data frame
#' df <- data.frame(x = c(-2, 1), y = c(1, -1), tk = c(">01", "|07"))
#' ggplot(gs) + geom_edgespace() + geom_nodespace() +
#'   annotation_gspace_glyph(df, glyph = tk, size = 3)
#'
#' @export
annotation_gspace_glyph <- function(x, xy = c("x", "y"),
  glyph = "|07", angle = 0, size = 1, colour = "black", linewidth = 0.5) {
  
  if (!is.data.frame(x)) {
    rlang::abort("`x` must be a data frame.")
  }
  if (!.is_characterVector(xy) || length(xy) != 2) {
    rlang::abort("'xy' should be a character vector of length 2.")
  }
  
  # Glyph arguments are evaluated in the positions, as aesthetics
  mapping <- ggplot2::aes(x = !!rlang::data_sym(xy[1]),
    y = !!rlang::data_sym(xy[2]),
    glyph_token = !!rlang::enquo(glyph), glyph_angle = !!rlang::enquo(angle),
    glyph_size = !!rlang::enquo(size), glyph_colour = !!rlang::enquo(colour),
    glyph_lwd = !!rlang::enquo(linewidth))
  
  # Positions: keep only the columns used by the mapping
  vars <- .detect_mapping_vars(mapping)
  data <- x[, intersect(vars, names(x)), drop = FALSE]
  
  ggplot2::layer(
    data = data, mapping = mapping,
    stat = "identity", geom = GeomGSpaceGlyph,
    position = "identity", inherit.aes = FALSE,
    show.legend = FALSE)
}

#-------------------------------------------------------------------------------
# Glyph geom: positions are transformed here; glyphs are built at draw time
# (see makeContent.gs_glyphgrob()), when the panel size is known
GeomGSpaceGlyph <- ggplot2::ggproto("GeomGSpaceGlyph",
  
  ggplot2::Geom,
  
  required_aes = c("x", "y", "glyph_token", "glyph_angle", "glyph_size",
    "glyph_colour", "glyph_lwd"),
  
  draw_key = ggplot2::draw_key_blank,
  
  draw_panel = function(data, panel_params, coord) {
    data$glyph_token <- .normalize_token(as.character(data$glyph_token))
    unknown <- setdiff(data$glyph_token, names(.glyph_vocab()))
    if (length(unknown)) {
      rlang::abort(c(sprintf("Unknown glyph token(s): %s.", 
        paste(unknown, collapse = ", ")),
        i = "See `glyph_list()` for the available tokens."))
    }
    if (!is.numeric(data$glyph_angle) || !is.numeric(data$glyph_size) || 
        !is.numeric(data$glyph_lwd)) {
      rlang::abort("`angle`, `size` and `linewidth` must be numeric.")
    }
    coords <- coord$transform(data, panel_params)
    grid::gTree(coords = coords,
      name = grid::grobName(prefix = "annotation_gspace_glyph"),
      cl = "gs_glyphgrob")
  }
)

#-------------------------------------------------------------------------------
# Draw-time glyphs, in the edge frame (see .edge_frame()), sized as edge
# glyphs (see .adj_arrow_size()) and batched by draw primitive
#' @exportS3Method grid::makeContent
makeContent.gs_glyphgrob <- function(x) {
  
  frame <- .edge_frame()
  d <- x$coords
  if (is.null(frame) || nrow(d) == 0L) return(x)
  
  a <- d$glyph_angle * pi / 180
  place <- data.frame(x = d$x, y = d$y * frame$aspect,
    ox = cos(a), oy = sin(a),
    asize = d$glyph_size * .gs_pch_to_npc() * .size_to_npc("snpc"),
    colour = d$glyph_colour, linewidth = d$glyph_lwd,
    token = d$glyph_token, stringsAsFactors = FALSE)
  place <- place[place$token != "-", , drop = FALSE]
  if (nrow(place) == 0L) return(x)
  
  # One piece per token, then one grob per draw primitive
  vocab <- .glyph_vocab()
  pieces <- lapply(unique(place$token), function(tk) {
    glyph <- vocab[[tk]]
    # centre the shape on its position (a circle's point is its centre)
    s <- glyph$shape
    centre <- if (glyph$draw == "circle") s[1, ] else
      c(mean(range(s[, 1])), mean(range(s[, 2])))
    s <- sweep(s, 2, centre)
    p <- .place_shape(s, place[place$token == tk, ], sz2npc = 1)
    list(draw = glyph$draw, p = p)
  })
  grobs <- lapply(names(.draw_primitives), function(draw) {
    pcs <- .pieces_with_draw(pieces, draw)
    if (length(pcs) == 0L) return(NULL)
    .draw_primitives[[draw]]$build(pcs, "round", "mitre")
  })
  grobs <- grobs[!vapply(grobs, is.null, logical(1))]
  
  grid::setChildren(x, grid::gList(
    grid::gTree(children = do.call(grid::gList, grobs), 
      vp = frame$vp)))
}
