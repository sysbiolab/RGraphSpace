#-------------------------------------------------------------------------------
#' @title Accessors for GraphSpace objects
#' 
#' @description Access and modify individual components of a
#' \linkS4class{GraphSpace} object.
#' 
#' @param x A \linkS4class{GraphSpace} class object
#' @param ... Additional arguments passed to extraction methods. 
#' @details
#' For \code{gs_nodes()}, the optional \code{vars} argument specifies
#' node-associated features retrieved from the \code{fdata}
#' container. See also \code{\link{gs_fetch_features}}.
#' 
#' \code{rownames(x)} returns the node names, and \code{colnames(x)} the
#' node field names (i.e. attribute names). \code{rownames(x) <- value} 
#' renames the nodes, by position, wherever node names are used (graph, 
#' edges, coordinates, feature data); names must be unique and non-missing.
#' Node labels (\code{nodeLabel}) are not changed. Field names can't be
#' replaced. \code{gs_names(x)} also returns the node field names.
#' 
#' @return Updated \linkS4class{GraphSpace} object.
#' @seealso \code{\link{GraphSpace-geometry}},
#' \code{\link{GraphSpace-coords}}, \code{\link{GraphSpace-extraction}}, 
#' \code{\link{GraphSpace-payload}}, \code{\link{GraphSpace-features}}, 
#' \code{\link{GraphSpace-image}}
#' 
#' @examples
#' library(RGraphSpace)
#' library(igraph)
#' 
#' # Load a demo igraph
#' data('gtoy1', package = 'RGraphSpace')
#' 
#' # Create a new GraphSpace object
#' gs <- GraphSpace(gtoy1)
#' 
#' #--- Usage of GraphSpace accessors:
#' 
#' # Node names (vertex names)
#' rownames(gs)
#' 
#' # Node field names (vertex attributes)
#' colnames(gs)
#' 
#' # Get a data frame with nodes
#' gs_nodes(gs)
#' 
#' # Get a data frame with edges
#' gs_edges(gs)
#' 
#' # Vertex count
#' gs_vcount(gs)
#' 
#' # Edge count
#' gs_ecount(gs)
#' 
#' # Get the underlying igraph object
#' gs_graph(gs)
#' 
#' @name GraphSpace-accessors
#' @aliases names
#' @aliases gs_names
#' @aliases gs_nodes
#' @aliases gs_edges
#' @aliases gs_vcount
#' @aliases gs_ecount
#' @aliases gs_graph
NULL

################################################################################
### basic accessors
################################################################################

#' @rdname GraphSpace-accessors
#' @aliases dimnames,GraphSpace-method
#' @export
setMethod("dimnames", "GraphSpace", function(x) {
  # rownames(): node names; colnames(): node fields
  list(rownames(x@nodes), colnames(x@nodes))
})

#' @rdname GraphSpace-accessors
#' @aliases dimnames<-,GraphSpace-method
#' @usage NULL
#' @export
setReplaceMethod("dimnames", "GraphSpace", function(x, value) {
  # Only node names (rows) can be replaced; field names (columns) can't
  if (!is.list(value) || length(value) != 2L ||
      !identical(as.character(value[[2L]]), colnames(x@nodes))) {
    rlang::abort(c(
      x = "Field names of a 'GraphSpace' object can't be replaced.",
      i = "Node names can be replaced with 'rownames(x) <- value'."))
  }
  .gs_rename_nodes(x, value[[1L]])
})

# Renames nodes, by position, in every slot that holds node names
.gs_rename_nodes <- function(x, value) {
  
  .check_outdated_gs(x, "fdata", type = "abort")
  .validate_gs_args("atomic_vec", "value", value)
  value <- as.character(value)
  
  old <- x@nodes$name
  if (length(value) != length(old) || anyNA(value) || 
      any(value == "") || anyDuplicated(value)) {
    rlang::abort(paste("Node names must be unique and non-missing,", 
      "one per node."))
  }
  if (identical(value, old)) return(x)
  
  # Old names to new ones, for slots that hold node names (edges, 
  # coordinates, feature data)
  new_of <- function(nm) value[match(nm, old)]
  
  x@nodes$name <- value
  rownames(x@nodes) <- value
  igraph::V(x@graph)$name <- new_of(igraph::V(x@graph)$name)
  if (nrow(x@edges) > 0) {
    x@edges$name1 <- new_of(x@edges$name1)
    x@edges$name2 <- new_of(x@edges$name2)
  }
  if (nrow(x@coords) > 0) {
    rownames(x@coords) <- new_of(rownames(x@coords))
  }
  if (ncol(x@fdata) > 0) {
    colnames(x@fdata) <- new_of(colnames(x@fdata))
  }
  
  .gs_validate(x)
  x
}

#-------------------------------------------------------------------------------
# To revise after two release cycles
# names(): kept for backward compatibility with PathwaySpace; its usage is
# hidden in the .Rd documentation (@usage NULL) to discourage use

#' @rdname GraphSpace-accessors
#' @aliases names<-,GraphSpace-method
#' @usage NULL
#' @export
setReplaceMethod("names", "GraphSpace", function(x, value) {
  "Use `rownames(x) <- value` to rename nodes."
  rlang::abort("Node names can't be replaced with `names<-`.")
})

#' @rdname GraphSpace-accessors
#' @aliases names,GraphSpace-method
#' @usage NULL
#' @export
setMethod("names", "GraphSpace", function(x) {
  
  # todo: return colnames(x@nodes) once PathwaySpace no longer uses it
  
  lifecycle::deprecate_soft("1.5.8", I("Using `names()` to get node names"),
    "rownames()",
    details = "For node field names, use `colnames()`.",
    id = "gs_names_change")
  
  # node fields: the columns of the node table, the keys of `$` and `[[`
  #colnames(x@nodes)
  
  # for backward compatibility with PathwaySpace 
  rownames(x@nodes)
})

#-------------------------------------------------------------------------------

#' @rdname GraphSpace-accessors
#' @export
setMethod("gs_names", "GraphSpaceInterface", function(x) {
  colnames(x@nodes)
})

################################################################################
### igraph accessors
################################################################################

#' @rdname GraphSpace-accessors
#' @export
setMethod("gs_vcount", "GraphSpaceInterface", function(x) {
  igraph::vcount(x@graph)
})

#' @rdname GraphSpace-accessors
#' @export
setMethod("gs_ecount", "GraphSpaceInterface", function(x) {
  igraph::ecount(x@graph)
})

#' @rdname GraphSpace-accessors
#' @export
setMethod("gs_graph", "GraphSpaceInterface", function(x) {
  g <- x@graph
  attr(g, "gs_handler_type") <- "graph"
  class(g) <- c("gs_graph", class(g))
  g
})

#' @rdname GraphSpace-accessors
#' @method as.igraph GraphSpaceInterface
#' @export
as.igraph.GraphSpaceInterface <- function(x, ...) {
  x@graph
}

################################################################################
### gs_nodes and  gs_edges accessors
################################################################################

#-------------------------------------------------------------------------------
# Plot view of the node table: nested tables contribute their columns at
# top level (vectors shared, not copied); top-level columns take precedence
.flatten_nested <- function(nodes) {
  is_nested <- vapply(nodes, function(v) length(dim(v)) == 2L, logical(1))
  if (!any(is_nested)) return(nodes)
  out <- nodes[!is_nested]
  for (nm in names(nodes)[is_nested]) {
    tab <- nodes[[nm]]
    new <- setdiff(colnames(tab), names(out))
    if (length(new) < ncol(tab)) {
      rlang::warn(sprintf(
        "Column(s) of '%s' already in the node table were not used: %s.",
        nm, paste(setdiff(colnames(tab), new), collapse = ", ")),
        .frequency = "regularly", .frequency_id = paste0("gs_flatten_", nm))
    }
    out[new] <- tab[new]
  }
  out
}

.gs_nodes_method <- function(x, ...) {
  
  args <- list(...)
  
  vars <- args$vars %||% FALSE
  
  render <- args$render %||% FALSE
  
  nodes <- if (isTRUE(render)) .flatten_nested(.gs_nodes(x)) else x@nodes
  
  if (.all_characterValues(vars)) {
    
    signal_df <- gs_fetch_features(x, vars = vars, as_df = TRUE)
    
    if (!is.null(signal_df)) {
      
      signal_vars <- setdiff(colnames(signal_df), 
        union(names(nodes), .gs_flat_names(nodes)))
      
      # Node attributes take precedence over features with the same name
      for (nm in setdiff(colnames(signal_df), signal_vars)) {
        rlang::warn(c(
          sprintf("'%s' is both a node attribute and a feature.", nm),
          "i" = "The node attribute is used; rename it to plot the feature."),
          .frequency = "once", .frequency_id = paste0("gs_clash_", nm))
      }
      
      if (length(signal_vars) > 0) {
        signal_df <- signal_df[ rownames(nodes), signal_vars, drop = FALSE]
        nodes[, signal_vars] <- signal_df
      }
      
    }
    
  }
  
  if (render) {
    attr(nodes, "gs_id") <- x@uuid
    attr(nodes, "gs_handler_type") <- "node"
    class(nodes) <- c("gs_nodes", class(nodes))
  }
  
  nodes
  
}

#' @rdname GraphSpaceRender-internal
setMethod("gs_nodes", "GraphSpaceRender", .gs_nodes_method)

#' @rdname GraphSpace-accessors
#' @export
setMethod("gs_nodes", "GraphSpaceInterface", .gs_nodes_method)

#-------------------------------------------------------------------------------

.gs_edges_method <- function(x, ...) {
  
  args <- list(...)
  
  render <- args$render %||% FALSE
  
  if(isFALSE(render)) return(x@edges)
  
  edges <- .gs_edges(x)
  attr(edges, "gs_id") <- x@uuid
  attr(edges, "gs_handler_type") <- "edge"
  class(edges) <- c("gs_edges", class(edges))
  edges
}

#' @rdname GraphSpaceRender-internal
setMethod("gs_edges", "GraphSpaceRender", .gs_edges_method)

#' @rdname GraphSpace-accessors
#' @export
setMethod("gs_edges", "GraphSpaceInterface", .gs_edges_method)


################################################################################
### Geometry accessors
################################################################################

#-------------------------------------------------------------------------------
#' Get or set node geometry
#'
#' @description
#' \code{gs_geometry()} returns a node geometry column of a
#' \linkS4class{GraphSpace} object, and \code{gs_geometry<-} adds, replaces
#' or removes one. Geometry columns are \code{sfc} objects from the
#' \pkg{sf} package, with one geometry per node, such as node shapes or
#' cell boundaries.
#'
#' @param x A \linkS4class{GraphSpace} object.
#' @param name Name of the geometry column (a single string).
#' @param raw A single logical value. If \code{FALSE} (default), return 
#' the working copy; if \code{TRUE}, the pristine copy, in the frame of the 
#' raw coordinates. As in \code{\link{gs_coords}}.
#' @param unit Optional length unit, such as \code{"um"}, to return the 
#' geometry in, using the unit set with \code{\link{gs_coords_unit}}; 
#' scaled as \code{gs_coords(x, raw, unit)}, so that both stay aligned.
#' @param value An \code{sfc} geometry column, an \code{sf} object (its
#' geometry is used) or a list of \code{sfg} geometries, with one geometry
#' per node; or \code{NULL} to remove the column.
#'
#' @details
#' Like node coordinates, geometry is kept in two forms: a raw copy, which 
#' matches the raw coordinates, and a working copy, which matches the node 
#' positions (see \code{\link{normalizeGeometry}}). Both follow coordinate 
#' transformations and the scale factor. \code{gs_geometry()} returns the 
#' working copy, or the raw copy with \code{raw = TRUE}. Setting a geometry 
#' column updates both; invalid geometries are repaired with 
#' \code{sf::st_make_valid()}.
#'
#' If \code{name} is already used by another node field, that field is
#' removed and replaced, with a warning; structural columns and coordinates
#' can't be replaced. Geometry columns can also be removed with
#' \code{gs$name <- NULL}.
#'
#' @return
#' \code{gs_geometry()} returns an \code{sfc} object, or \code{NULL} if
#' \code{name} isn't a geometry column. \code{gs_geometry<-} returns the
#' updated \linkS4class{GraphSpace} object.
#'
#' @seealso
#' \code{\link{normalizeGeometry}}, \code{\link{sfshape_ngons}},
#' \code{\link{sfshape_stars}}
#'
#' @examples
#' library(RGraphSpace)
#' data("gtoy1", package = "RGraphSpace")
#' gs <- GraphSpace(gtoy1)
#' 
#' # Add node shapes as a geometry column (requires the 'sf' package)
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   gs_geometry(gs) <- sfshape_ngons(n = gs_vcount(gs))
#'   gs_geometry(gs)
#'   
#'   # The raw copy, in the frame of gs_coords(gs, raw = TRUE)
#'   gs_geometry(gs, raw = TRUE)
#'
#'   # A second column, under another name
#'   gs_geometry(gs, name = "stars") <- sfshape_stars(n = gs_vcount(gs))
#'
#'   # Remove a geometry column
#'   gs_geometry(gs, name = "stars") <- NULL
#' }
#' 
#' @aliases gs_geometry 
#' @aliases gs_geometry<-
#' @name GraphSpace-geometry
NULL

#' @rdname GraphSpace-geometry
#' @export
setMethod("gs_geometry", "GraphSpaceInterface", function(x, name = "geometry", 
  raw = FALSE, unit = NULL) {
  .validate_gs_args("singleString", "name", name)
  .validate_gs_args("singleLogical", "raw", raw)
  # geometry columns only: other node fields are not returned
  if (!name %in% .gs_geometry_cols(x@coords)) return(NULL)
  g <- if (raw) x@coords[[name]] else x@nodes[[name]]
  # the same factor as gs_coords(x, raw, unit)
  if (!is.null(unit)) {
    f <- .gs_coords_factor(x, raw = raw, unit)
    g <- .fast_affine_sfc(g, diag(f, 2), c(0, 0))
  }
  g
})

#' @rdname GraphSpace-geometry
#' @export
setReplaceMethod("gs_geometry", "GraphSpaceInterface", function(x, 
  name = "geometry", value) {
  .validate_gs_args("singleString", "name", name)
  is_geom <- name %in% .gs_geometry_cols(x@coords)
  # NULL removes a geometry column from @nodes and @coords
  if (is.null(value)) {
    if (is_geom) x <- .gs_delete_v_attr(x, name)
    return(x)
  }
  .gs_require_sf()
  replaced <- name %in% colnames(x@nodes) && !is_geom
  if (name %in% colnames(x@nodes)) {
    x <- .gs_delete_v_attr(x, name)
  }
  x <- .add_node_geometry(x, name, value, scale = TRUE)
  if (replaced) {
    rlang::warn(sprintf(
      "'%s' was a node field; it was removed and replaced by geometry.", name))
  }
  x
})

################################################################################
### coord accessors
################################################################################

#-------------------------------------------------------------------------------
#' Get or set node coordinates
#'
#' @description
#' \code{gs_coords()} returns the node coordinates of a
#' \linkS4class{GraphSpace} object as a two-column matrix, and
#' \code{gs_coords<-} replaces them.
#'
#' @param x A \linkS4class{GraphSpace} object.
#' @param raw A single logical value. If \code{FALSE} (default), get or set
#' the node positions used for plotting; if \code{TRUE}, the raw node
#' coordinates (see Details).
#' @param unit For \code{gs_coords()}: optional length unit, such as
#' \code{"um"} or \code{"mm"}, to return the coordinates in that unit,
#' using the unit set with \code{\link{gs_coords_unit}}. Node positions in a
#' physical unit are measured from the origin of the plot space.
#' @param value For \code{gs_coords<-}: a numeric matrix or data frame with
#' two columns (x, y) and one row per node. Columns named \code{x} and
#' \code{y} are matched by name, and rows named after nodes are matched by
#' node name; otherwise, both are taken in order. For
#' \code{gs_scale_factor<-}: a single positive number. For 
#' \code{gs_image_origin<-}: two numbers (x, y).
#'
#' @details
#' A \linkS4class{GraphSpace} object keeps two sets of node coordinates:
#' \itemize{
#'   \item \strong{Node positions} (\code{raw = FALSE}): the coordinates used
#'   for plotting. Normalization transforms them, and they can be edited with
#'   \code{gs_coords<-}, \code{$} or \code{[[} without changing the raw
#'   coordinates.
#'   \item \strong{Raw coordinates} (\code{raw = TRUE}): the \code{x} and
#'   \code{y} vertex attributes of the graph, with the image origin and the 
#'   scale factor applied.
#'   Setting them edits the graph, as \code{\link{gs_vertex_attr}} does, and
#'   resets the node positions; a normalized object is denormalized.
#' }
#' \code{\link{normalizeGraphSpace}} recomputes the node positions from the
#' raw coordinates, and \code{\link{denormalizeGraphSpace}} resets them to
#' the raw coordinates.
#'
#' The scale factor multiplies the graph's \code{x} and \code{y}
#' attributes to give the raw coordinates (default \code{1}). Setting it
#' recomputes the raw coordinates, and rescales geometries to match, and 
#' resets the node positions; a normalized object is denormalized.
#' 
#' The image origin (default \code{c(0, 0)}) is subtracted from the node 
#' coordinates before the scale factor applies, for an image that does 
#' not start at 0. Setting it shifts the raw coordinates and geometries; 
#' a normalized object is denormalized.
#' 
#' @return
#' \code{gs_coords()} returns a numeric matrix with columns \code{x} and
#' \code{y}, one row per node, named by node. \code{gs_coords<-} returns the
#' updated \linkS4class{GraphSpace} object.
#'
#' @seealso
#' \code{\link{normalizeGraphSpace}}, \code{\link{denormalizeGraphSpace}},
#' \code{\link{gs_vertex_attr}}, \code{\link{gs_coords_unit}}
#'
#' @examples
#' library(RGraphSpace)
#' library(igraph)
#'
#' g <- make_ring(5)
#' gs <- GraphSpace(g)
#' gs <- normalizeGraphSpace(gs)
#'
#' # Node positions (used for plotting) and raw coordinates
#' gs_coords(gs)
#' gs_coords(gs, raw = TRUE)
#'
#' # Coordinates in micrometers, once the physical unit is set
#' gs_coords_unit(gs) <- "um"
#' gs_coords(gs, raw = TRUE, unit = "um")
#' 
#' # Move one node; raw coordinates are unchanged
#' xy <- gs_coords(gs)
#' xy["n1", ] <- c(0.5, 0.5)
#' gs_coords(gs) <- xy
#'
#' # Set raw coordinates from a new layout (denormalizes the object)
#' gs_coords(gs, raw = TRUE) <- layout_in_circle(gs_graph(gs))
#' gs <- normalizeGraphSpace(gs)
#'
#' # Apply a scaling factor to node coordinates
#' gs_scale_factor(gs) <- 0.1
#' 
#' # Undo scaling 
#' gs_scale_factor(gs) <- 1
#' 
#' # Shift the image origin, and undo it
#' gs_image_origin(gs) <- c(10, 10)
#' gs_image_origin(gs) <- c(0, 0)
#' 
#' @aliases gs_coords 
#' @aliases gs_coords<-
#' @aliases gs_scale_factor
#' @aliases gs_scale_factor<-
#' @aliases gs_image_origin
#' @aliases gs_image_origin<-
#' @name GraphSpace-coords
NULL

#' @rdname GraphSpace-coords
#' @export
setMethod("gs_coords", "GraphSpaceInterface", function(x, raw = FALSE,
  unit = NULL) {
  .validate_gs_args("singleLogical", "raw", raw)
  xy <- if (raw) x@coords[, c("x", "y")] else x@nodes[, c("x", "y")]
  xy <- as.matrix(xy)
  rownames(xy) <- x@nodes$name
  if (!is.null(unit)) xy <- xy * .gs_coords_factor(x, raw, unit)
  xy
})

#' @rdname GraphSpace-coords
#' @export
setMethod("gs_coords<-", "GraphSpaceInterface", function(x, raw = FALSE,
  value) {
  .validate_gs_args("singleLogical", "raw", raw)
  xy <- .gs_check_xy(x, value)
  if (!raw) {
    # Like `$` and `[[`, edits the node positions in @nodes only; the raw
    # coordinates (@graph) and their pristine copy (@coords) are untouched
    x@nodes$x <- xy[, 1]
    x@nodes$y <- xy[, 2]
    return(x)
  }
  # Raw: same route as `gs_vertex_attr()`, editing the graph and rebuilding
  # @coords and @nodes (denormalizes when normalized). Values are in the
  # units of `gs_coords(x, raw = TRUE)`, i.e. with the scale factor applied
  g <- x@graph
  idx <- match(igraph::V(g)$name, x@nodes$name)
  sf <- gs_scale_factor(x)
  o <- gs_image_origin(x)
  igraph::vertex_attr(g, "x") <- xy[idx, 1] / sf + o[["x"]]
  igraph::vertex_attr(g, "y") <- xy[idx, 2] / sf + o[["y"]]
  .updateNodeSpace(x, g, keep_xy = FALSE)
})

#-------------------------------------------------------------------------------
# Node positions for `gs_coords<-`: a numeric matrix or data frame with two
# columns (x, y, matched by name when named) and one row per node (matched
# by node name when rows are named)
.gs_check_xy <- function(x, value) {
  if (!(is.matrix(value) || is.data.frame(value)) || ncol(value) != 2L) {
    rlang::abort("Node positions must be a matrix or data frame with two columns (x, y).")
  }
  if (all(c("x", "y") %in% colnames(value))) value <- value[, c("x", "y")]
  xy <- as.matrix(value)
  if (!is.numeric(xy) || anyNA(xy)) {
    rlang::abort("Node positions must be numeric, without missing values.")
  }
  storage.mode(xy) <- "double"
  n <- nrow(x@nodes)
  if (nrow(xy) != n) {
    rlang::abort(sprintf("Node positions must have one row per node (%d).", n))
  }
  if (!is.null(rownames(xy))) {
    idx <- match(x@nodes$name, rownames(xy))
    if (anyNA(idx)) {
      rlang::abort("Row names of node positions must match the node names.")
    }
    xy <- xy[idx, , drop = FALSE]
  }
  xy
}

#' @rdname GraphSpace-coords
#' @export
setMethod("gs_scale_factor", "GraphSpaceInterface", function(x) {
  x@pars$scale.factor %||% 1
})

#' @rdname GraphSpace-coords
#' @export
setReplaceMethod("gs_scale_factor", "GraphSpaceInterface", function(x, value) {
  .validate_gs_args("singleNumber", "value", value)
  if (!is.finite(value) || value <= 0) {
    rlang::abort("`value` must be a single positive number.")
  }
  ratio <- value / gs_scale_factor(x)
  x@pars$scale.factor <- value
  o <- gs_image_origin(x)
  x@coords$x <- (igraph::V(x@graph)$x - o[["x"]]) * value
  x@coords$y <- (igraph::V(x@graph)$y - o[["y"]]) * value
  # pristine geometries live in the same raw frame as the coordinates
  for (col in .gs_geometry_cols(x@coords)) {
    x@coords[[col]] <- .fast_affine_sfc(x@coords[[col]], 
      diag(ratio, 2), c(0, 0))
  }
  x <- .denormalize_graph_space(x, verbose = .is_normalized(x))
  x
})

#' @rdname GraphSpace-coords
#' @export
setMethod("gs_image_origin", "GraphSpaceInterface", function(x) {
  x@pars$image.origin %||% c(x = 0, y = 0)
})

#' @rdname GraphSpace-coords
#' @export
setReplaceMethod("gs_image_origin", "GraphSpaceInterface", function(x, value) {
  if (!is.numeric(value) || length(value) != 2L || !all(is.finite(value))) {
    rlang::abort("`value` must be two finite numbers (x, y).")
  }
  if (all(c("x", "y") %in% names(value))) value <- value[c("x", "y")]
  value <- c(x = value[[1]], y = value[[2]])
  sf <- gs_scale_factor(x)
  shift <- (gs_image_origin(x) - value) * sf
  x@pars$image.origin <- value
  x@coords$x <- (igraph::V(x@graph)$x - value[["x"]]) * sf
  x@coords$y <- (igraph::V(x@graph)$y - value[["y"]]) * sf
  # pristine geometries live in the same raw frame as the coordinates
  for (col in .gs_geometry_cols(x@coords)) {
    x@coords[[col]] <- .shift_sfc(x@coords[[col]], shift)
  }
  x <- .denormalize_graph_space(x, verbose = .is_normalized(x))
  x
})

################################################################################
### Extraction operators: `[[` and `$`
################################################################################

#-------------------------------------------------------------------------------
#' Extraction operators for node attributes and payloads
#'
#' @description
#' The \code{'[['} and \code{'$'} operators get and set node fields of a
#' \linkS4class{GraphSpace} object: graph attributes, payloads, nested
#' tables and their columns. The \code{gs_payload()} accessor works with
#' payloads only.
#'
#' @param x A \linkS4class{GraphSpace} object.
#' @param i A field name; or, with \code{j}, a node (name or position).
#' @param j A field name, to access the value of node \code{i}.
#' @param name Name of a node field (a single string).
#' @param value Replacement value; \code{NULL} removes the field. With
#' \code{j}, a single value for node \code{i}.
#' @param ... Not used.
#'
#' @details
#' \code{gs[[name]]} and \code{gs$name} are equivalent; \code{'[['} also
#' accepts a name stored in a variable.
#' \itemize{
#'   \item Graph attributes are set on the graph; other names are stored
#'   as payloads, in the node table only.
#'   \item A data frame or matrix is stored as one nested table. Its columns
#'   can be read directly by name (\code{gs[["var1"]]}), the same names used
#'   in plots and filters, so they must be unique across tables. Update a
#'   column through its table: \code{gs[["df1"]][["var1"]] <- value}.
#'   \item \code{gs[[node, name]]} reads or sets the value of one node, as
#'   for a data-frame cell. For a nested table, it reads the node's row;
#'   values are set through the table's columns.
#'   \item Absent names return \code{NULL}.
#' }
#' Fields are selected by name only. Unlike data-frame columns, field
#' positions are not stable: the node table is rebuilt when graph attributes
#' change, which can reorder fields. Nodes keep their order, so in
#' \code{gs[[node, name]]} the node can also be given by position.
#'
#' \code{gs_payload()} only accepts payloads. With \code{name}, a data frame
#' is stored as one nested table; without it, its columns are added as
#' separate payloads.
#'
#' Structural components are accessed with dedicated functions, such as
#' \code{\link{gs_nodes}}, \code{\link{gs_edges}}, \code{\link{gs_graph}}
#' and \code{\link{getGraphSpace}}.
#'
#' @return
#' The getters return the field (a vector, list or data frame), the value of
#' one node, or \code{NULL}. The replacement forms return the updated
#' \linkS4class{GraphSpace} object.
#'
#' @seealso
#' \code{\link{gs_payload}}, \code{\link{gs_geometry}},
#' \code{\link{gs_vertex_attr}}
#'
#' @examples
#' library(RGraphSpace)
#' library(igraph)
#'
#' g <- make_ring(5)
#' gs <- GraphSpace(g)
#'
#' # Vectors
#' gs$score <- 1:5
#' gs[["score"]]
#'
#' # The value of one node, by name or position
#' gs[["n3", "score"]]
#' gs[[3, "score"]]
#' gs[["n2", "nodeColor"]] <- "red"
#'
#' # A data frame is stored as one nested table
#' gs[["tab"]] <- data.frame(var1 = 1:5, var2 = letters[1:5])
#' gs[["tab"]]
#' gs[["var1"]]                      # a column, by its plot name
#' gs[["tab"]][["var1"]] <- 5:1      # update a column through its table
#' gs[["n4", "var1"]] <- 40L         # update one node's value in the table
#'
#' # Payloads only
#' gs_payload(gs)
#' gs_payload(gs, name = "tab2", prefix = "s") <- data.frame(var1 = 1:5)
#'
#' # Remove
#' gs[["score"]] <- NULL
#' 
#' @aliases [[,GraphSpace-method [[<-,GraphSpace-method
#' @name GraphSpace-extraction
NULL

#' @rdname GraphSpace-extraction
#' @export
setMethod("[[", "GraphSpace", function(x, i, j, ...) {
  if (missing(j)) {
    .gs_check_field_name(i)
    out <- .gs_get_field(x, i)
    # former interface: `[[` returned GraphSpace slots
    if (is.null(out) && i %in% methods::slotNames("GraphSpace")) {
      rlang::warn(c(
        x = sprintf("`gs[[\"%s\"]]` no longer returns the '%s' slot.", i, i),
        i = sprintf("Use `getGraphSpace(gs, \"%s\")` instead.", i)))
    }
    return(out)
  }
  # gs[[node, field]]: the value of one node
  .gs_check_field_name(j)
  v <- .gs_get_field(x, j)
  if (is.null(v)) return(NULL)
  k <- .gs_node_index(x, i)
  if (length(dim(v)) == 2L) v[k, , drop = FALSE] else v[[k]]
})

# The S4 alias roxygen writes for this method follows the `[[<-` signature 
# of the R and roxygen2 versions in use, so man/GraphSpace-extraction.Rd 
# may change with them (e.g. GraphSpace,ANY,ANY vs GraphSpace,ANY,ANY,ANY); 
# expected and harmless.
#' @rdname GraphSpace-extraction
#' @export
setReplaceMethod("[[", "GraphSpace", function(x, i, j, ..., value) {
  if (missing(j)) {
    .gs_check_field_name(i)
    return(.gs_set_field(x, i, value))
  }
  # gs[[node, field]] <- value: set the value of one node
  .gs_check_field_name(j)
  if (length(value) != 1L) rlang::abort("Assign one value to one node.")
  v <- .gs_get_field(x, j)
  # default graph attributes not set yet start from their default value
  defaults <- .get_default_vatt()
  if (is.null(v) && j %in% names(defaults)) {
    v <- rep(defaults[[j]], nrow(x@nodes))
  }
  if (is.null(v)) {
    rlang::abort(sprintf(
      "'%s' is not a node field; create it with `gs[[\"%s\"]] <- value`.", j, j))
  }
  if (length(dim(v)) == 2L) {
    rlang::abort(sprintf("'%s' is a table; assign to one of its columns.", j))
  }
  if (.is_geometry(v)) {
    rlang::abort("Use `gs_geometry()<-` to change node geometry.")
  }
  k <- .gs_node_index(x, i)
  if (is.factor(v)) {
    # factors keep their type: a new value becomes a new level
    vals <- as.character(v)
    vals[k] <- as.character(value)
    v <- .gs_extend_factor(v, vals)
  } else {
    v[k] <- value
  }
  # a column of a nested table is written through its table
  if (!(j %in% names(x@nodes))) {
    tab <- .gs_table_of(x, j)
    if (!is.null(tab)) {
      t <- x@nodes[[tab]]
      t[[j]] <- v
      return(.gs_set_field(x, tab, t))
    }
  }
  .gs_set_field(x, j, v)
})

#' @rdname GraphSpace-extraction
#' @export
setMethod("$", "GraphSpace", function(x, name) .gs_get_field(x, name))

#' @rdname GraphSpace-extraction
#' @export
setReplaceMethod("$", "GraphSpace", function(x, name, value) {
  .gs_set_field(x, name, value)
})

#-------------------------------------------------------------------------------
# Fields are selected by a single name: their positions change when the
# node table is rebuilt, so positions are not accepted
.gs_check_field_name <- function(name) {
  if (!is.character(name) || length(name) != 1L || is.na(name)) {
    rlang::abort(c(
      x = "Fields are selected by a single name.",
      i = "Field positions change as the graph is edited; see `colnames(gs)`."))
  }
  invisible(NULL)
}

#-------------------------------------------------------------------------------
# Position of one node, given by name or position
.gs_node_index <- function(x, i) {
  ok <- (is.character(i) || (is.numeric(i) && is.finite(i))) &&
    length(i) == 1L && !is.na(i)
  if (!ok) rlang::abort("The node must be a single name or position.")
  k <- if (is.character(i)) match(i, x@nodes$name) else as.integer(i)
  if (is.numeric(i) && i != round(i)) {
    rlang::abort("A node position must be a whole number.")
  }
  if (is.na(k) || k < 1L || k > nrow(x@nodes)) {
    rlang::abort(sprintf("Node '%s' not found.", i))
  }
  k
}

#-------------------------------------------------------------------------------
# Name of the nested table holding a column `name`, or NULL
.gs_table_of <- function(x, name) {
  hit <- names(Filter(function(v) length(dim(v)) == 2L && name %in%
      colnames(v), x@nodes))
  if (length(hit)) hit[1] else NULL
}

#-------------------------------------------------------------------------------
# Node fields, as used by `$`, `[[` and in plots: a node attribute by name,
# or a column of a nested table (names are unique across both)
.gs_get_field <- function(x, name) {
  nodes <- x@nodes
  if (name %in% names(nodes)) return(nodes[[name]])
  for (v in nodes) {
    if (length(dim(v)) == 2L && name %in% colnames(v)) return(v[[name]])
  }
  NULL
}

#-------------------------------------------------------------------------------
# Set one node field by name (used by `$<-` and `[[<-`)
.gs_set_field <- function(x, name, value) {
  
  # Node names: renamed wherever they are used, by position in the graph;
  # use a dedicated accessor to allow interface with GraphSpaceExperiment
  if (name == "name") return(.gs_rename_nodes(x, value))
  
  # Check protected attributes
  if (name %in% .gs_protected_node_cols()) {
    rlang::abort(c(
      x = sprintf("'%s' is a read-only node attribute.", name),
      i = "It is maintained internally and cannot be set directly."
    ))
  }
  if (length(dim(value)) == 2L) return(.gs_set_nested(x, name, value))
  
  # existing geometry: removing or replacing it updates @nodes and @coords
  geoms <- setdiff(colnames(x@coords), c("x", "y"))
  if (name %in% geoms && !.is_geometry(value)) {
    if (!is.null(value)) {
      rlang::warn(sprintf(
        "'%s' was node geometry; it was removed and replaced.", name))
    }
    x <- .gs_delete_v_attr(x, name)
    if (is.null(value)) return(x)
  }
  
  # Transformed coordinates: `$` and `[[` edit @nodes only; raw coordinates
  # are edited with the graph accessor `gs_vertex_attr()`
  if (name %in% c("x", "y")) {
    n <- nrow(x@nodes)
    if (is.null(value)) {
      rlang::abort(sprintf("Node coordinate '%s' can't be removed.", name))
    }
    if (!is.numeric(value) || anyNA(value) || !(length(value) %in% c(1L, n))) {
      rlang::abort(sprintf(
        "'%s' must be numeric, with one value or one per node.", name))
    }
    x@nodes[[name]] <- rep_len(as.numeric(value), n)
    return(x)
  }
  
  if (!is.null(value)) .gs_check_nested_clash(x, name)
  
  # like data frames, `$` recycles values whose length divides the number of
  # nodes; gs_vertex_attr() takes one value or one per node
  if (!is.null(value) && !.is_geometry(value)) {
    value <- .gs_recycle_nodes(x, name, value)
  }
  
  is.vatt <- (name %in% igraph::vertex_attr_names(x@graph)) || 
    (name %in% names(.get_default_vatt()) && !name %in% .gs_payload_names(x))
  
  if (is.vatt) {
    # default and existing graph attributes: keep graph and @nodes in sync
    gs_vertex_attr(x, name) <- value
  } else if (.is_geometry(value)) {
    .gs_require_sf()
    x <- .add_node_geometry(x, name, value, scale = TRUE)
  } else {
    # Payloads are new or table-only attributes and are written only to @nodes
    x@nodes[[name]] <- value
  }
  x
  
}

#-------------------------------------------------------------------------------
# Values for one node field: recycled, as data frames do, when their number 
# divides the number of nodes; otherwise, one value or one per node
.gs_recycle_nodes <- function(x, name, value) {
  n <- nrow(x@nodes)
  len <- length(value)
  if (len > 1L && n %% len == 0L) return(rep(value, length.out = n))
  if (!len %in% c(1L, n)) {
    rlang::abort(sprintf(paste("'%s' must have one value per node (%d),",
      "or a number of values that divides it."), name, n))
  }
  value
}

#-------------------------------------------------------------------------------
# A node column can't reuse a column name of a nested table: plots and
# filters use those columns by name
.gs_check_nested_clash <- function(x, name) {
  owner <- .gs_table_of(x, name)
  if (!is.null(owner)) {
    rlang::abort(c(
      x = sprintf("'%s' is already used by a nested payload.", name),
      i = "Choose another name or update the table instead.",
      i = sprintf("e.g. `gs$%s$%s <- value` or `gs[[\"%s\"]][[\"%s\"]] <- value`",
        owner, name, owner, name)))
  }
  invisible(NULL)
}


################################################################################
### Internal for GraphSpace objects
################################################################################
#' Internal methods for GraphSpace
#' 
#' @description 
#' Exported solely to enable RStudio auto-completion 
#' and should not be called directly by the user.
#' 
#' @param x,pattern Internal arguments.
#' @keywords internal
#' @name GraphSpace-internal
NULL

#' @rdname GraphSpace-internal
#' @importFrom utils .DollarNames
#' @method .DollarNames GraphSpace
#' @keywords internal
#' @export
.DollarNames.GraphSpace <- function(x, pattern = "") {
  grep(pattern, colnames(x), value = TRUE)
}


################################################################################
### Other accessors
################################################################################

#-------------------------------------------------------------------------------
#' Apply igraph functions to the graph inside a GraphSpace
#'
#' @description
#' `gs_compute()` runs any \pkg{igraph} function on the graph carried by a
#' `GraphSpace`, without needing a dedicated `gs_*` wrapper for each one. It
#' extracts the underlying igraph via [as.igraph()], applies `.f`, and returns
#' the result unchanged. This is the read-only lane onto the whole igraph
#' ecosystem: measures such as `degree()`, `betweenness()`, `coreness()`,
#' community detection, and distances all work through this one entry point.
#'
#' It is deliberately *not* a graph-modification path. If `.f` returns a graph
#' (e.g. `simplify()`, `induced_subgraph()`), this cannot be reintegrated as 
#' a modified graph must go through the graph-modification checks.
#'
#' @param gs A `GraphSpace` object.
#' @param .f An \pkg{igraph} function, or the name of one as a string.
#' @param ... Further arguments passed on to `.f`.
#'
#' @return Whatever `.f` returns (typically a named vector, matrix, or
#' summary), aligned to the graph's vertex order.
#'
#' @examples
#' library(RGraphSpace)
#' library(igraph)
#' 
#' # Load a demo igraph
#' data('gtoy1', package = 'RGraphSpace')
#' 
#' # Create a new GraphSpace object
#' gs <- GraphSpace(gtoy1)
#' 
#' # Apply igraph functions
#' gs_compute(gs, igraph::degree)
#' gs_compute(gs, "betweenness", directed = FALSE)
#'
#' # Fold a per-vertex result back as a node attribute
#' gs$degree <- gs_compute(gs, igraph::degree)
#'
#' @name gs_compute
#' @importFrom igraph as.igraph is_igraph
#' @export
gs_compute <- function(gs, .f, ...) {
  
  if (!methods::is(gs, "GraphSpaceInterface")) {
    rlang::abort(c(
      "`gs` must be a <GraphSpace> object.",
      x = sprintf("Got an object of class <%s>.", class(gs)[1])
    ))
  }
  
  f   <- .gs_resolve_fun(.f)
  g   <- igraph::as.igraph(gs)  # the read seam: the bare @graph
  out <- f(g, ...)
  
  out
}

#' @keywords internal
.gs_resolve_fun <- function(.f) {
  if (is.function(.f)) return(.f)
  if (is.character(.f) && length(.f) == 1L) {
    # prefer igraph's own function, so `gs_compute(gs, "degree")` works
    # even when igraph is imported but not attached.
    if (exists(.f, envir = asNamespace("igraph"), inherits = FALSE)) {
      return(get(.f, envir = asNamespace("igraph")))
    }
    return(match.fun(.f))
  }
  rlang::abort(c(
    "`.f` must be a function or the name of a function.",
    x = sprintf("Got an object of class <%s>.", class(.f)[1])
  ))
}

