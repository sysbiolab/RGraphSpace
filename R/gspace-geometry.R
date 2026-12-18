#-------------------------------------------------------------------------------
#' Normalize or fit node geometry
#'
#' Two related operations for keeping an \code{sfc} geometry column
#' attached to a \code{GraphSpace}'s nodes in registration with the node
#' coordinates, for two different situations.
#'
#' @param gs A \code{GraphSpace} object.
#' @param name Character. Name of the geometry column to operate on.
#' @param use_node_size Logical. If \code{TRUE} (the default),
#' \code{fitGeometry()} also rescales each geometry to match its node's
#' \code{nodeSize}. If \code{FALSE}, only repositioning happens, each feature 
#' keeps its current size.
#' @param persist Logical; whether the 'fitGeometry' transformation persists 
#' through re-normalization. Defaults \code{TRUE}.
#' @param verbose Logical. Whether to report progress messages.
#'
#' @return The updated \code{GraphSpace} object.
#'
#' @details
#' **\code{normalizeGeometry}** is for geometry that is already spatially
#' meaningful, with its own coordinates genuinely correspond to the nodes
#' (e.g. real cell-segmentation boundaries) and only needs realigning
#' to the current, normalized node frame. It fits a linear regression
#' between the geometry's centroids and the node coordinates and rescales
#' the geometry accordingly, warning if the fit is poor (the geometry did
#' not, in fact, scale linearly with the nodes).
#'
#' **\code{fitGeometry}** is for geometry that is not yet spatially
#' related to the nodes, as arbitrary shapes used for node markers. It
#' repositions every shape so its centroid sits exactly at its node's
#' coordinates and, when \code{use_node_size = TRUE}, also rescales
#' each shape so its diameter matches \code{nodeSize}.
#'
#' Both require \code{gs} to already be normalized (see
#' \code{\link{normalizeGraphSpace}}), and both operate on a single named
#' geometry column, leaving any other geometry columns untouched.
#' 
#' @examples
#' if (requireNamespace("sf", quietly = TRUE)) {
#' data('gtoy1', package = 'RGraphSpace')
#' gs <- normalizeGraphSpace(GraphSpace(gtoy1))
#' 
#' # Set different node sizes to test the geometry fitting
#' gs$nodeShape <- 1
#' gs$nodeSize <- seq_len(gs_vcount(gs)) * 5
#' 
#' # fitGeometry(): fit arbitrary shapes to the graph layout,
#' # positioning them at the nodes and scaling to nodeSize
#' gs_geometry(gs) <- sfshape_ngons(n = gs_vcount(gs))
#' gs <- fitGeometry(gs)
#'   
#' ggplot(gs) +
#'   geom_edgespace() +
#'   geom_nodespace(colour = "red") +
#'   geom_sf(aes(geometry = geometry), fill = "lightblue") +
#'   theme_gspace_coords(is_norm = TRUE)
#'  
#' # normalizeGeometry(): shapes already in raw node coordinates,
#' # realigned to the normalized node frame
#' raw <- gs@coords
#' outlines <- sf::st_sfc(Map(sfshape_ngon, raw$x, raw$y, radius = 1))
#' gs_geometry(gs, name = "outline") <- outlines
#' gs <- normalizeGeometry(gs, name = "outline")
#'
#' ggplot(gs) +
#'  geom_edgespace() +
#'  geom_sf(aes(geometry = outline), fill = "lightblue") +
#'  geom_nodespace(colour = "red", size = 5) +
#'  theme_gspace_coords(is_norm = TRUE)
#' 
#' }
#' 
#' @section Online examples: 
#' 
#' For more information and examples, see the online tutorial:
#' 
#' \url{https://sysbiolab.github.io/RGraphSpace/articles/geometries.html}
#' 
#' @aliases normalizeGeometry
#' @rdname geometry-methods
#' @export
setMethod("normalizeGeometry", "GraphSpaceInterface",
  function(gs,  name = "geometry", verbose = TRUE){
    
    gs <- updateGraphSpace(gs)
    
    .gs_require_sf("geometry normalization")
    
    .validate_gs_args("singleString", "name", name)
    .validate_gs_args("singleLogical", "verbose", verbose)
    
    if(!.is_normalized(gs)){
      rlang::abort(
        message = c(
          "The 'GraphSpace' object must be normalized before normalizing geometry.",
          "i" = "Please run 'normalizeGraphSpace(gs)' first.") )
    }
    
    valid_names <- .gs_geometry_cols(gs@coords)
    
    if(name %in% valid_names){
      gs <- .gs_geometry_normalize(gs, name = name, verbose = verbose)
    } else {
      rlang::warn(
        sprintf("Name '%s' not a valid geometry in the `gs` object", name))
    }
    
    gs
  }
)

#-------------------------------------------------------------------------------
#' @aliases fitGeometry
#' @rdname geometry-methods
#' @export
setMethod("fitGeometry", "GraphSpaceInterface",
  function(gs, name = "geometry", use_node_size = TRUE, 
    persist= TRUE, verbose = TRUE){
    
    gs <- updateGraphSpace(gs)
    
    .gs_require_sf("geometry fitting")
    
    .validate_gs_args("singleString", "name", name)
    .validate_gs_args("singleLogical", "use_node_size", use_node_size)
    .validate_gs_args("singleLogical", "persist", persist)
    .validate_gs_args("singleLogical", "verbose", verbose)
    
    valid_names <- .gs_geometry_cols(gs@nodes)
    
    if(name %in% valid_names){
      gs <- .gs_fit_geometry(gs, name, use_node_size, persist, verbose)
    } else {
      rlang::warn(
        sprintf("Name '%s' not a valid geometry in the `gs` object", name))
    }
    
    gs
  }
)

#-------------------------------------------------------------------------------
#' @keywords internal
.gs_require_sf <- function(what = "geometry features") {
  if (!requireNamespace("sf", quietly = TRUE)) {
    rlang::abort(c(
      sprintf("The 'sf' package is required for %s.", what),
      i = "Install it with install.packages('sf')."
    ))
  }
}

#-------------------------------------------------------------------------------
#' @keywords internal
.gs_geometry_normalize <- function(x, name = "geometry", 
  r2_threshold = 0.99, verbose = TRUE) {
  
  geometry <- x@coords[[name]]
  
  if (!inherits(geometry, "sfc")) {
    rlang::abort(sprintf("`%s` is not a geometry (sfc) column.", name))
  }
  
  centers <- sf::st_coordinates(sf::st_centroid(geometry))
  
  fit_x <- lm(x@nodes$x ~ centers[, "X"])
  fit_y <- lm(x@nodes$y ~ centers[, "Y"])
  
  r_squared <- function(fit) {
    y <- fit$model[[1]]
    1 - sum(residuals(fit)^2) / sum((y - mean(y))^2)
  }
  r2_x <- r_squared(fit_x)
  r2_y <- r_squared(fit_y)
  
  if (verbose) rlang::inform(sprintf("Normalizing '%s' coordinates...", name))
  if (r2_x < r2_threshold || r2_y < r2_threshold) {
    rlang::warn( message = c(
      sprintf("'%s' did not scale linearly with node coordinates.", name),
      "i" = sprintf("R-squared: x = %.5f, y = %.5f (threshold = %.5f).",
        r2_x, r2_y, r2_threshold),
      "i" = sprintf(
        "Alignment between '%s' and the normalized nodes may be inaccurate.", 
        name)
    )
    )
  }
  
  bx <- coef(fit_x)[[2]]; ax <- coef(fit_x)[[1]]
  by <- coef(fit_y)[[2]]; ay <- coef(fit_y)[[1]]
  
  M <- matrix(c(bx, 0, 0,  by), nrow = 2, byrow = TRUE)
  geometry <- geometry * M + c(ax, ay)
  geometry <- sf::st_set_crs(geometry, NA)
  
  x@nodes[[name]] <- geometry
  
  x
}

#-------------------------------------------------------------------------------
.gs_fit_geometry <- function(x, name, use_node_size = TRUE,
  persist = TRUE, verbose = TRUE) {

  if (use_node_size && anyNA(x@nodes$nodeSize)) {
    rlang::abort(
      "nodeSize contains NA; every node needs a size to fit geometry to.")
  }
  
  slots <- if(persist) "coords&nodes" else "nodes" 
    
  geom <- x@nodes[[name]]
  
  if (use_node_size) {
    if (verbose){
      rlang::inform(sprintf("Fitting '%s' geometry to node size...", name))
    }
    bounds <- list(
      x = range(x@nodes$x, na.rm = TRUE),
      y = range(x@nodes$y, na.rm = TRUE)
    )
    space <- if(.is_normalized(x)) 1 else max(diff(bounds$x), diff(bounds$y))
    npc_per_unit <- .gs_nsz_to_npc() # same constant geom_nodespace() itself uses
    target_diam <- x@nodes$nodeSize * npc_per_unit * space
    current_diam <- .geometry_diameter(geom)
    
    zero_extent <- current_diam < 1e-9
    if (any(zero_extent)) {
      geom[zero_extent] <- sf::st_buffer(geom[zero_extent], 
        dist = target_diam[zero_extent] / 2)
    }
    
    scaled <- geom
    if (any(!zero_extent)) {
      centroids_s <- sf::st_centroid(geom[!zero_extent])
      scale_vec <- target_diam[!zero_extent] / current_diam[!zero_extent]
      scaled[!zero_extent] <- (sf::st_geometry(geom[!zero_extent]) - 
          centroids_s) * scale_vec + centroids_s
    }
  } else {
    scaled <- geom
  }
  
  if (verbose){
    rlang::inform(
      sprintf("Fitting '%s' geometry to node coordinates...", name))
  }
  centroids <- sf::st_centroid(scaled)
  
  # nodes
  targets <- sf::st_cast(sf::st_sfc(
    sf::st_multipoint(as.matrix(x@nodes[, c("x","y")]))), "POINT")
  geom_fixed <- (sf::st_geometry(scaled) - centroids) + targets
  x <- .add_node_geometry(x, name, geom_fixed, 
    slots = slots, verbose = FALSE)

  x
  
}

#-------------------------------------------------------------------------------
# Max pairwise distance between any two vertices of each feature,
# the exact geometric diameter, 0 for a bare POINT.
.geometry_diameter <- function(geom) {
  circles <- sf::st_minimum_bounding_circle(geom)
  areas <- sf::st_area(circles)
  2 * sqrt(areas / pi)   # area = pi*r^2, so diameter = 2*sqrt(area/pi)
}

#-------------------------------------------------------------------------------
# Recursively pulls coordinate matrices out of any sfg structure,
# regardless of type or nesting depth (POINT, POLYGON, etc).
.extract_sfg_coords <- function(g) {
  if (is.matrix(g)) return(list(g[, 1:2, drop = FALSE]))
  if (is.list(g)) return(do.call(c, lapply(g, .extract_sfg_coords)))
  if (is.numeric(g) && length(g) >= 2) return(list(matrix(g[1:2], nrow = 1)))
  list()
}

#-------------------------------------------------------------------------------
#' @keywords internal
.add_node_geometry <- function(x, name, value, 
  slots = c("coords&nodes","coords","nodes"), scale = FALSE, verbose = TRUE) {
  
  slots <- rlang::arg_match(slots)
  
  if (!.is_valid_geometry(value)){
    rlang::abort(sprintf(
      "'value' must be an 'sfc' geometry column, not '%s'.",
      paste(class(value), collapse = "/")))
  }
  
  if (inherits(value, "sfc")) {
    # already an sfc geometry column; keep as-is
  } else if (inherits(value, "sf")) {
    value <- sf::st_geometry(value)
    .check_sfc(value)
  } else {
    value <- sf::st_sfc(value)
    .check_sfc(value)
  }
  
  if(length(value) != gs_vcount(x)){
    rlang::abort(sprintf(
      "'value' has %d geometries but 'x' has %d nodes; lengths must match.",
      length(value), gs_vcount(x)))
  }
  
  # invalid geometries (e.g. self-intersecting outlines) are repaired
  value <- .gs_make_geometry_valid(value, name)
  
  if(slots == "coords&nodes"){
    # geometry given in the input frame (as node coordinates are): to the 
    # raw frame, which the scale factor applies to, shifted by the image 
    # origin (see gs_image_origin()), in one pass
    sf <- gs_scale_factor(x)
    o <- gs_image_origin(x)
    if (scale && (sf != 1 || any(o != 0))) {
      value <- .fast_affine_sfc(value, diag(sf, 2), c(0, 0), -sf * o)
    }
    x@coords[[name]] <- value
    x@nodes[[name]] <- value
  } else if(slots == "coords"){
    x@coords[[name]] <- value
  } else {
    x@nodes[[name]] <- value 
  }
  
  x
}

#-------------------------------------------------------------------------------
# Invalid geometries (e.g. self-intersecting outlines) are repaired, with a 
# message
.gs_make_geometry_valid <- function(value, name) {
  valid <- sf::st_is_valid(value)
  n_bad <- sum(!valid | is.na(valid))
  if (n_bad > 0) {
    value <- sf::st_make_valid(value)
    rlang::inform(sprintf("Geometry '%s': %d of %d repaired with %s.", 
      name, n_bad, length(valid), "'sf::st_make_valid()'"))
  }
  # Mixed POLYGON/MULTIPOLYGON columns (sfc_GEOMETRY, e.g. after a repair) as
  # MULTIPOLYGON: sf subsets single-type columns much faster
  if (inherits(value, "sfc_GEOMETRY") && all(as.character(
    sf::st_geometry_type(value)) %in% c("POLYGON", "MULTIPOLYGON"))) {
    value <- sf::st_cast(value, "MULTIPOLYGON")
  }
  value
}

#-------------------------------------------------------------------------------
#' @keywords internal
.check_sfc <- function(value){
  if(!inherits(value, "sfc")){
    rlang::abort("Attempt to convert 'value' to an 'sfc' geometry failed.")
  }
}

#-------------------------------------------------------------------------------
#' @keywords internal
.is_geometry <- function(value){
  inherits(value, "sfc") || inherits(value, "sf")
}

#-------------------------------------------------------------------------------
#' @keywords internal
.is_sfg_list <- function(value) {
  is.list(value) && length(value) > 0 && 
    all(vapply(value, inherits, logical(1), "sfg"))
}

#-------------------------------------------------------------------------------
#' @keywords internal
.is_valid_geometry <- function(value){
  .is_geometry(value) || .is_sfg_list(value)
}

