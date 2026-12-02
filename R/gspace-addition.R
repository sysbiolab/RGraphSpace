
################################################################################
### Addition methods for GraphSpace objects
################################################################################

#-------------------------------------------------------------------------------
#' @title Add nodes to a GraphSpace object
#'
#' @description
#' \code{gs_add_nodes()} and \code{gs_add_nodes<-} add one or more nodes to a
#' \code{\link{GraphSpace}} object. The \code{@graph}, \code{@nodes}, and
#' \code{@fdata} slots are updated consistently. Because new nodes introduce
#' coordinates into the existing layout, the normalized state is invalidated
#' and \code{\link{normalizeGraphSpace}} must be re-run afterwards.
#'
#' \code{gs_add_nodes(x, value)} is the pipe-friendly functional form and
#' returns the modified object. \code{gs_add_nodes(x) <- value} is the
#' in-place replacement form and modifies \code{x} by reference in the
#' calling environment. Both forms are equivalent.
#'
#' @param x A \code{\link{GraphSpace}} object.
#' @param value A data frame with, at minimum, a \code{name} column giving
#'   the node identifier (character). The \code{x} and \code{y} columns, if
#'   not provided, are assigned random values within the range of the graph
#'   space. Any additional columns are treated as node attributes. Standard
#'   visual attributes (\code{nodeSize}, \code{nodeColor}, \code{nodeShape},
#'   etc.) are filled from package defaults when omitted. The \code{vertex}
#'   column is reserved and is stripped automatically if present.
#'   Alternatively, a character vector of node names can be supplied; it
#'   will be converted internally to a data frame with a single \code{name}
#'   column.
#' @param ... Additional arguments (currently unused; reserved for future use).
#'
#' @details
#' Adding nodes always invalidates the normalized layout. The \code{@pars}
#' normalization flags are cleared, \code{@canvas} is reset, and
#' \code{normalizeGraphSpace} must be re-run to restore a renderable state.
#' The \code{@edges} slot is not affected. Existing node coordinates in
#' \code{@nodes} revert to raw graph-space values if the object was previously
#' normalized, since normalization is cleared before \code{@nodes} is rebuilt.
#'
#' Standard node attributes (\code{nodeSize}, \code{nodeColor}, etc.) are
#' kept consistent across old and new nodes: attributes present on existing
#' nodes but absent from \code{value} are filled from package defaults for
#' the new rows, and vice versa.
#'
#' \code{nodeLabel} defaults to the node \code{name} when not supplied,
#' consistent with the behaviour of the \code{\link{GraphSpace}} constructor.
#'
#' If \code{@fdata} is non-empty, new nodes are appended as \code{NA} columns
#' so the feature matrix remains aligned with \code{@nodes}.
#'
#' @return A \code{\link{GraphSpace}} object with the new nodes appended and
#' the normalized state cleared.
#'
#' @seealso
#' \code{\link{gs_add_edges}}, \code{\link{gs_vertex_attr}},
#' \code{\link{gs_subset_nodes}}, \code{\link{gs_nodes}}
#'
#' @examples
#' library(RGraphSpace)
#' library(igraph)
#'
#' g <- make_star(5, mode = "out")
#' gs <- GraphSpace(g)
#'
#' # Functional form (pipe-friendly): returns a modified copy
#' gs <- gs_add_nodes(gs, data.frame(name = "n6", x = 0.5, y = 0.5))
#'
#' # Assignment form: modifies gs in place
#' gs_add_nodes(gs) <- data.frame(name = "n7", x = 0.5, y = 0.5)
#'
#' # Add two nodes; x and y are assigned random values
#' gs_add_nodes(gs) <- c("new_node1", "new_node2")
#' 
#' # Add multiple nodes with visual attributes
#' gs <- gs_add_nodes(gs, data.frame(
#'   name      = c("n8", "n9"),
#'   x         = c(0.5, 0.8),
#'   y         = c(0.5, 0.2),
#'   nodeSize  = c(8, 5),
#'   nodeColor = c("steelblue", "tomato")
#' ))
#'
#' @name gs_add_nodes
#' @aliases gs_add_nodes<-
NULL

#-------------------------------------------------------------------------------
#' @rdname gs_add_nodes
#' @export
setMethod("gs_add_nodes", "GraphSpaceInterface", function(x, value, ...) {
  `gs_add_nodes<-`(x, value = value)
})

#-------------------------------------------------------------------------------
#' @rdname gs_add_nodes
#' @export
setReplaceMethod("gs_add_nodes", "GraphSpaceInterface", function(x, value) {
  
  #--- validate and normalize value
  if (!is.data.frame(value)) {
    if(is.character(value)){
      if (length(value) == 0) {
        rlang::abort("'value' must not be an empty character vector.")
      }
      if (anyNA(value)) {
        rlang::abort("'value' must not contain missing (NA) names.")
      }
      value <- data.frame(name = value)
    } else {
      rlang::abort(c(
        x = "'value' must be a data frame or character vector.",
        i = "If a data frame, required columns: 'name', 'x' and 'y' (coordinates)."
      ))
    }
  }
  
  # Strip protected columns: vertex (auto-assigned) and away_angle (render-only)
  value <- value[, setdiff(colnames(value), .gs_protected_node_cols()), drop = FALSE]
  
  if (!"name" %in% colnames(value)) {
    rlang::abort(c(
      x = "Missing required column in 'value': name.",
      i = "Provide 'name' (character), 'x' and 'y' (numeric coordinates)."
    ))
  }
  
  if (!"x" %in% colnames(value)){
    if(gs_vcount(x) > 0){
      rg <- range(igraph::V(x@graph)$x, na.rm = TRUE)
    } else {
      rg <- c(0, 1)
    }
    value$x <- stats::runif(nrow(value), min = rg[1], max = rg[2])
  }
  
  if (!"y" %in% colnames(value)){
    if(gs_vcount(x) > 0){
      rg <- range(igraph::V(x@graph)$y, na.rm = TRUE)
    } else {
      rg <- c(0, 1)
    }
    value$y <- stats::runif(nrow(value), min = rg[1], max = rg[2])
  }
  
  # Coerce required columns to their expected types
  value$name <- as.character(value$name)
  value$x <- as.numeric(value$x)
  value$y <- as.numeric(value$y)
  
  #--- NA check on required columns
  na_rows <- is.na(value$name) | value$name == "" | is.na(value$x) | is.na(value$y)
  if (any(na_rows)) {
    rlang::abort(c(
      x = sprintf(
        "%d row(s) in 'value' have a missing or empty 'name', or missing 'x' or 'y'.",
        sum(na_rows)
      ),
      i = "All three required columns must be non-missing."
    ))
  }
  
  # Empty value: return x silently -- a legitimate outcome in pipelines
  if (nrow(value) == 0L) return(x)
  
  #--- duplicate names within value
  is_dup <- duplicated(value$name)
  if (any(is_dup)) {
    rlang::warn(c(
      "!" = sprintf(
        "%d duplicate node name(s) ignored: each name is kept only once.",
        sum(is_dup)
      ),
      "i" = sprintf(
        "Affected names (showing %d of %d): %s",
        min(sum(is_dup), 3L),
        sum(is_dup),
        .gs_preview(value$name[is_dup])
      )
    ))
    value <- value[!is_dup, , drop = FALSE]
    rownames(value) <- NULL
  }
  
  if (nrow(value) == 0L) return(x)
  
  #--- name conflicts with existing nodes
  existing_names <- igraph::V(x@graph)$name
  conflicts <- intersect(value$name, existing_names)
  if (length(conflicts) > 0L) {
    rlang::abort(c(
      x = "Node names must be unique in a GraphSpace object.",
      i = sprintf("%d name(s) already exist: %s",
        length(conflicts), .gs_preview(conflicts)
      )
    ))
  }
  
  #--- payload and geometry columns: kept out of the graph
  geoms <- setdiff(colnames(x@coords), c("x", "y"))
  payload <- setdiff(.gs_payload_names(x), geoms)
  is_tab <- vapply(x@nodes[payload], function(v) length(dim(v)) == 2L, logical(1))
  nested <- payload[is_tab]
  nested_cols <- c(nested, .gs_flat_names(x@nodes[nested]))
  bad <- intersect(colnames(value), nested_cols)
  if (length(bad) || any(vapply(value, function(v) length(dim(v)) == 2L, 
    logical(1)))) {
    if (length(bad)) {
      msg <- sprintf("Column(s) %s refer to nested payload tables.", 
        paste(bad, collapse = ", "))
    } else {
      msg <- "'value' can't contain nested tables."
    }
    rlang::abort(c(x = msg,
      i = "Add the nodes first, then update the tables with `gs_payload()`."))
  }
  bad_geom <- intersect(colnames(value), geoms)
  if (length(bad_geom)) {
    rlang::abort(c(
      x = sprintf("Column(s) %s are node geometry.", paste(bad_geom, collapse = ", ")),
      i = "Add the nodes first, then set geometry with `gs_geometry()<-`."))
  }
  
  # flat payloads: extended for the new nodes after the graph is updated
  pay_cols <- intersect(colnames(value), payload[!is_tab])
  pay_vals <- value[pay_cols]
  value <- value[setdiff(colnames(value), pay_cols)]
  
  #--- normalization warning
  # image-space always implies normalization, so a single message covers both.
  if (.is_normalized(x) || .is_image_space(x)) {
    msg <- if (.is_image_space(x)) {
      "Adding nodes to an image-space object invalidates the image normalized layout."
    } else {
      "Adding nodes invalidates the normalized layout."
    }
    rlang::warn(c(
      "!" = msg,
      "i" = "Re-run normalizeGraphSpace() after adding nodes to restore it."
    ))
  }
  
  #--- synchronize standard node attributes
  # igraph backfills NA for any attribute that exists on only one side of an
  # add_vertices() call. Ensure every standard attribute is either present on
  # both sides or absent from both before the call:
  #--old nodes have it, new nodes don't -> fill default into value
  #--new nodes have it, old nodes don't -> backfill default onto existing nodes
  #--present on both / absent from both -> no action needed
  #
  # nodeLabel is handled first: its default is the node name, not a fixed
  # value, matching the constructor behavior.
  g <- x@graph
  existing_vatt <- igraph::vertex_attr_names(g)
  defaults <- .get_default_vatt()
  
  if (!"nodeLabel" %in% colnames(value) && "nodeLabel" %in% existing_vatt) {
    value$nodeLabel <- value$name
  } else if ("nodeLabel" %in% colnames(value) && !"nodeLabel" %in% existing_vatt) {
    igraph::vertex_attr(g, "nodeLabel") <- as.character(igraph::V(g)$name)
  }
  
  for (att in setdiff(names(defaults), "nodeLabel")) {
    in_graph <- att %in% existing_vatt
    in_value <- att %in% colnames(value)
    if (in_graph && !in_value) {
      value[[att]] <- defaults[[att]]
    } else if (!in_graph && in_value) {
      igraph::vertex_attr(g, att) <- defaults[[att]]
    }
  }
  
  #--- add vertices to the igraph object
  # add_vertices() drops the factor class (existing values come back as
  # integer codes): keep the factors, rebuilt from the labels saved here
  fct <- Filter(is.factor, 
    lapply(stats::setNames(nm = igraph::vertex_attr_names(g)),
      function(a) igraph::vertex_attr(g, a)))
  g <- igraph::add_vertices(g, nv = nrow(value), attr = as.list(value))
  for (att in names(fct)) {
    # new vertices are appended after the existing ones
    new_vals <- if (att %in% names(value)) value[[att]] else rep(NA, nrow(value))
    vals <- c(as.character(fct[[att]]), as.character(new_vals))
    igraph::vertex_attr(g, att) <- .gs_extend_factor(fct[[att]], vals)
  }
  
  # Denormalize first so .updateNodeSpace() rebuilds @nodes
  # in raw coordinates rather than restoring normalized ones.
  edited <- !isTRUE(all.equal(x@nodes[, c("x", "y")], x@coords[, c("x", "y")],
    check.attributes = FALSE))
  x <- .denormalize_graph_space(x, verbose = .is_normalized(x) || edited)
  x <- .updateNodeSpace(x, g)
  
  # write flat payload values for the new nodes (existing ones keep theirs)
  if (length(pay_cols)) {
    rows <- match(value$name, x@nodes$name)
    for (col in pay_cols) {
      old <- x@nodes[[col]]
      if (is.factor(old)) {
        vals <- as.character(old)
        vals[rows] <- as.character(pay_vals[[col]])
        x@nodes[[col]] <- .gs_extend_factor(old, vals)
      } else {
        x@nodes[[col]][rows] <- pay_vals[[col]]
      }
    }
  }
  
  #--- extend @fdata with NA columns for new nodes -----------------------------
  # Appended at the end, matching the order in which igraph::add_vertices()
  # places new vertices and .get_nodes() reads them back.
  if (.has_fdata(x)) {
    .gs_abort_fixed_fdata(x)
    new_cols <- Matrix::Matrix(
      NA_real_, nrow = nrow(x@fdata), ncol = nrow(value),
      sparse = TRUE,
      dimnames = list(rownames(x@fdata), value$name)
    )
    x@fdata <- cbind(x@fdata, new_cols)
  }
  
  .gs_validate(x)
  x
  
})

#-------------------------------------------------------------------------------
# Factor node columns keep their type when new nodes add values: unseen
# values become new levels (existing levels and their order are kept)
.gs_extend_factor <- function(old, vals) {
  vals <- as.character(vals)
  factor(vals, levels = union(levels(old), unique(vals[!is.na(vals)])),
    ordered = is.ordered(old))
}

#-------------------------------------------------------------------------------
#' @title Add edges to a GraphSpace object
#'
#' @description
#' \code{gs_add_edges()} and \code{gs_add_edges<-} add one or more edges to a
#' \code{\link{GraphSpace}} object. Both endpoints of every new edge must
#' already exist in the node set. The \code{@graph}, \code{@edges}, and
#' all derived edge quantities are updated consistently; the node set and
#' the normalized coordinate state are not affected.
#'
#' \code{gs_add_edges(x, value)} is the pipe-friendly functional form and
#' returns the modified object. \code{gs_add_edges(x) <- value} is the
#' in-place replacement form and modifies \code{x} by reference in the
#' calling environment. Both forms are equivalent.
#'
#' @param x A \code{\link{GraphSpace}} object.
#' @param value Edges to add, given as a data frame or a vertex sequence:
#' \itemize{
#'   \item \strong{Data frame}: at least two columns identifying the edge
#'     endpoints, using one of two accepted naming conventions:
#'     \itemize{
#'       \item \code{from} / \code{to} — the tidygraph / igraph convention.
#'       \item \code{name1} / \code{name2} — the \code{@edges} slot
#'         convention, useful when constructing \code{value} directly from
#'         \code{gs_edges()}.
#'     }
#'     If both conventions are present, \code{from}/\code{to} takes
#'     priority. Any additional columns are treated as edge attributes and
#'     passed through to \code{@edges}. Standard visual attributes
#'     (\code{edgeColor}, \code{arrowType}, etc.) are filled from package
#'     defaults when omitted; analytical attributes such as \code{weight}
#'     are stored as-is.
#'   \item \strong{Vertex sequence}: an even number of vertices, taken
#'     pairwise (1st–2nd, 3rd–4th, ...) as the \code{from}/\code{to}
#'     endpoints of each edge.
#' }
#' @param ... Additional arguments (currently unused; reserved for future use).
#'
#' @details
#' Adding edges does not invalidate the normalized layout. Node coordinates
#' in \code{@nodes} are left untouched and \code{normalizeGraphSpace} does
#' not need to be re-run.
#'
#' For objects built with \code{simplify = TRUE} (the default), loop edges
#' (\code{from == to}), parallel edges, and duplicate rows within
#' \code{value} are dropped with a warning. Admissible edges in
#' the same call are still added. To allow loops or parallel edges, rebuild
#' the object with \code{GraphSpace(g, simplify = FALSE)}.
#'
#' Because adding an edge to a group of parallel edges changes the derived
#' attributes \code{curve_weight}, \code{is_multiple}, and \code{is_loop}
#' for all members of that group, the full edge table is recomputed from
#' \code{@graph} after each assignment.
#'
#' @return A \code{\link{GraphSpace}} object with the new edges appended.
#'
#' @seealso
#' \code{\link{gs_add_nodes}}, \code{\link{gs_edge_attr}},
#' \code{\link{gs_subset_edges}}, \code{\link{gs_edges}}
#'
#' @examples
#' library(RGraphSpace)
#' library(igraph)
#'
#' g <- make_star(6, mode = "out")
#' gs <- GraphSpace(g, simplify = FALSE)
#' gs <- normalizeGraphSpace(gs)
#'
#' # Functional form (pipe-friendly): returns a modified copy
#' gs <- gs_add_edges(gs, data.frame(from = "n2", to = "n3"))
#'
#' # Assignment form: modifies gs in place
#' gs_add_edges(gs) <- data.frame(from = "n3", to = "n4")
#'
#' # Add multiple edges with a numeric attribute
#' gs <- gs_add_edges(gs, data.frame(
#'   from   = c("n4", "n5"),
#'   to     = c("n5", "n6"),
#'   weight = c(0.8, 0.4)
#' ))
#' 
#' # Add multiple edges as a vertex sequence
#' # (pairs: 1-2, 1-3, 1-4)
#' gs <- gs_add_edges(gs, c(1,2, 1,3, 1,4) )
#' 
#' @importFrom igraph get_edge_ids
#' @name gs_add_edges
#' @aliases gs_add_edges<-
NULL

#-------------------------------------------------------------------------------
#' @rdname gs_add_edges
#' @export
setMethod("gs_add_edges", "GraphSpaceInterface", function(x, value, ...) {
  `gs_add_edges<-`(x, value = value)
})

#-------------------------------------------------------------------------------
#' @rdname gs_add_edges
#' @export
setReplaceMethod("gs_add_edges", "GraphSpaceInterface", function(x, value) {

  #--- validate and normalize 'value'
  if (is.vector(value) && is.numeric(value)){
    value <- .validate_adde_seq(value)
  } else if (is.data.frame(value)) {
    value <- .validate_adde_df(value)
  } else {
    rlang::abort(c(
      x = "'value' must be a numeric vector or a data frame.",
      i = "Numeric vector: vertex indices, taken pairwise as edges.",
      i = "Data frame: columns `from`/`to` or `name1`/`name2` (vertex names)."
    ))
  }
  
  # Empty value: return x silently — a legitimate outcome in pipelines
  if (nrow(value) == 0L) return(x)

  g <- gs_graph(x)
  
  #--- validate endpoints
  value <- .validate_adde_endpoints(g, value)

  #--- check simplification constraints
  # Returns value with inadmissible edges dropped and warnings issued
  value <- .validate_adde_simpl(g, value, .is_simplified(x))
  if (nrow(value) == 0L) return(x)

  #--- add edges to the igraph object
  vp <- as.vector(rbind(value$from, value$to))

  #--- synchronise standard edge attributes across old and new edges
  # igraph backfills NA for any attribute that exists on only one side of an
  # add_edges() call. Because the validator rejects NA in standard attributes,
  # we must ensure every standard attribute is either present on both sides or
  # absent from both before the call:
  #-- old edges have it, new edges don't -> fill default into value (new edges)
  #-- new edges have it, old edges don't -> backfill default onto existing edges
  #-- present on both / absent from both -> no action needed
  existing_eatt <- igraph::edge_attr_names(g)
  defaults <- .get_default_eatt(igraph::is_directed(g))
  for (att in names(defaults)) {
    in_graph <- att %in% existing_eatt
    in_value <- att %in% colnames(value)
    if (in_graph && !in_value) {
      value[[att]] <- defaults[[att]]
    } else if (!in_graph && in_value) {
      igraph::edge_attr(g, att) <- defaults[[att]]
    }
  }

  # add_edges() drops the factor class, as add_vertices() does for nodes:
  # keep the factors, rebuilt from the labels saved here
  fct <- Filter(is.factor,
    lapply(stats::setNames(nm = igraph::edge_attr_names(g)),
      function(a) igraph::edge_attr(g, a)))

  extra_cols <- setdiff(colnames(value), c("from", "to"))

  if (length(extra_cols) > 0L) {
    attr_list <- as.list(value[, extra_cols, drop = FALSE])
    g <- do.call(igraph::add_edges, c(list(graph = g, edges = vp), attr_list))
  } else {
    g <- igraph::add_edges(g, vp)
  }

  # restore the factors; new edges are appended after the existing ones
  for (att in names(fct)) {
    new_vals <- if (att %in% names(value)) value[[att]] else rep(NA, nrow(value))
    vals <- c(as.character(fct[[att]]), as.character(new_vals))
    igraph::edge_attr(g, att) <- .gs_extend_factor(fct[[att]], vals)
  }

  #--- rebuild @edges via the authoritative update path
  # .updateEdgeSpace() re-validates the igraph object
  x <- .updateEdgeSpace(x, g)

  .gs_validate(x)
  x

})

#-------------------------------------------------------------------------------
#' @title Set the edges of a GraphSpace object
#'
#' @description
#' \code{gs_set_edges()} and \code{gs_set_edges<-} replace all edges of a
#' \code{\link{GraphSpace}} object. The nodes, coordinates, normalization,
#' image and geometries are not affected.
#'
#' @param x A \code{\link{GraphSpace}} object.
#' @param value Edges that replace the current ones, in any form accepted by
#' \code{\link{gs_add_edges}}; \code{NULL} removes all edges.
#' @param directed A single logical value setting whether the graph is
#' directed. If \code{NULL} (default), the graph keeps its current type.
#' @param simplify A single logical value setting whether the graph is
#' simplified, i.e. without loops or parallel edges. If \code{NULL}
#' (default), the graph keeps its current setting.
#' @param ... Additional arguments (currently unused).
#'
#' @details
#' In a directed graph, the edges \code{A -> B} and \code{B -> A} are
#' distinct; in an undirected graph, they are parallel edges. In simplified
#' objects, loops and parallel edges are dropped with a warning; use
#' \code{simplify = FALSE} to keep them.
#'
#' @return A \code{\link{GraphSpace}} object with the new edges.
#'
#' @seealso
#' \code{\link{gs_add_edges}}, \code{\link{gs_subset_edges}}, 
#' \code{\link{gs_edges}}
#'
#' @examples
#' library(RGraphSpace)
#' data(gtoy1, package = "RGraphSpace")
#' gs <- GraphSpace(gtoy1)
#'
#' # Replace all edges, as a directed graph
#' gs <- gs_set_edges(gs, data.frame(from = c("n1", "n2"), 
#'   to = c("n2", "n1")), directed = TRUE)
#'
#' # Remove all edges
#' gs_set_edges(gs) <- NULL
#'
#' @name gs_set_edges
#' @aliases gs_set_edges<-
NULL

#-------------------------------------------------------------------------------
#' @rdname gs_set_edges
#' @export
setMethod("gs_set_edges", "GraphSpaceInterface",
  function(x, value, directed = NULL, simplify = NULL, ...) {
    `gs_set_edges<-`(x, directed = directed, simplify = simplify,
      value = value)
  })

#-------------------------------------------------------------------------------
#' @rdname gs_set_edges
#' @export
setReplaceMethod("gs_set_edges", "GraphSpaceInterface", 
  function(x, directed = NULL, simplify = NULL, ..., value) {
    if (!is.null(directed)) {
      .validate_gs_args("singleLogical", "directed", directed)
    }
    if (!is.null(simplify)) {
      .validate_gs_args("singleLogical", "simplify", simplify)
      x@pars$is.simplified <- simplify
    }
    # Remove all edges and their attributes
    g <- gs_graph(x)
    g <- igraph::delete_edges(g, igraph::E(g))
    for (att in igraph::edge_attr_names(g)) {
      g <- igraph::delete_edge_attr(g, att)
    }
    # Set the graph type; with no edges, nothing needs converting
    if (!is.null(directed) && directed != igraph::is_directed(g)) {
      g <- if (directed) igraph::as_directed(g, mode = "arbitrary") else
        igraph::as_undirected(g)
      x@pars$is.directed <- directed
    }
    x <- .updateEdgeSpace(x, g)
    if (!is.null(value)) gs_add_edges(x) <- value
    .gs_validate(x)
    x
  })

################################################################################
### Internal validation
################################################################################

#-------------------------------------------------------------------------------
.validate_adde_seq <- function(value){
  
  n <- length(value)
  if (n %% 2 != 0) {
    rlang::abort("'value' must have an even number of vertices.")
  }
  
  odd  <- seq(1, n, by = 2)
  even <- seq(2, n, by = 2)
  
  data.frame(
    from = value[odd], 
    to = value[even], 
    stringsAsFactors = FALSE)
}

#-------------------------------------------------------------------------------
.validate_adde_df <- function(value){
  
  # Accept name1/name2 as aliases for from/to; from/to takes priority
  if (!"from" %in% colnames(value) && "name1" %in% colnames(value)) {
    value$from <- value$name1
  }
  
  if (!"to" %in% colnames(value) && "name2" %in% colnames(value)) {
    value$to <- value$name2
  }
  
  # Strip protected and derived edge columns that originate from @edges but
  # are not user-editable attributes: passing them to igraph::add_edges()
  # would store stale values and corrupt the reconstructed @edges.
  value <- value[, setdiff(colnames(value), .gs_protected_edge_cols()), 
    drop = FALSE]
  
  missing_cols <- setdiff(c("from", "to"), colnames(value))
  if (length(missing_cols) > 0L) {
    rlang::abort(c(
      x = sprintf(
        "Missing required column(s) in 'value': %s.",
        paste(paste0("'", missing_cols, "'"), collapse = ", ")),
      i = "Provide 'from'/'to' or 'name1'/'name2' columns containing node names."
    ))
  }
  
  value
  
}

#-------------------------------------------------------------------------------
.validate_adde_endpoints <- function(g, value){
  
  na_endpoints <- is.na(value$from) | is.na(value$to)
  if (any(na_endpoints)) {
    rlang::abort(c(
      x = sprintf("%d row(s) in 'value' contain NA in 'from' or 'to'.",
        sum(na_endpoints) ),
      i = "Both endpoints must be non-NA node names."
    ))
  }
  
  nn <- igraph::vcount(g)
  node_names <- igraph::V(g)$name
  
  if(is.numeric(value$from)){
    if(!.is_integerVector(value$from)){
      rlang::abort(c(x = "Endpoints with non-integer values.",
        i = "When provided as vertex indices, all endpoints must be integers."))
    }
    if(any(value$from < 1) || any(value$from > nn) ){
      rlang::abort(c(
        x = sprintf("Endpoints must be between 1 and %d.", nn),
        i = "Use vcount(g) to check the valid range."
      ))
    }
    value$from <- node_names[value$from]
  }
  if(is.numeric(value$to)){
    if(!.is_integerVector(value$to)){
      rlang::abort(c(x = "Endpoints with non-integer values.",
        i = "When provided as vertex indices, all endpoints must be integers."))
    }
    if(any(value$to < 1) || any(value$to > nn) ){
      rlang::abort(c(
        x = sprintf("Endpoints must be between 1 and %d.", nn),
        i = "Use vcount(g) to check the valid range."
      ))
    }
    value$to <- node_names[value$to]
  }
  
  missing_ids <- setdiff(union(value$from, value$to), node_names)
  
  if (length(missing_ids) > 0L) {
    rlang::abort(c(
      x = "All edge endpoints must already exist in the node set.",
      i = sprintf("%d unknown name(s): %s",
        length(missing_ids), .gs_preview(missing_ids) ),
      "*" = "Modify the underlying igraph object to add nodes before connecting them."
    ))
  }
  
  value
  
}

#-------------------------------------------------------------------------------
# Check new edges against simplification constraints.
# For simplified objects, loops, parallel edges, and duplicate rows within
# value are inadmissible. Rather than aborting, inadmissible rows are dropped
# and a warning is issued. Returns the filtered value (may have 0 rows).
.validate_adde_simpl <- function(g, value, simplified) {
  
  if (!simplified) return(value)
  
  is_dir <- igraph::is_directed(g)
  
  #--- loops
  is_loop <- value$from == value$to
  if (any(is_loop)) {
    ms <- .gs_preview(paste0(value$from[is_loop], " -> ", value$to[is_loop]))
    rlang::warn(c(
      sprintf("%d loop edge(s) ignored: %s", sum(is_loop), ms ),
      "i" = "Simplified graphs do not allow loop edges.",
      "*" = "Use `gs_set_edges(x, simplify = FALSE) <- value` to allow them."
    ))
    value <- value[!is_loop, , drop = FALSE]
    rownames(value) <- NULL
  }
  
  if (nrow(value) == 0L) return(value)
  
  #--- duplicates within value
  if (is_dir) {
    pair_keys <- paste(value$from, value$to, sep = "\x01")
  } else {
    lo <- pmin(value$from, value$to)
    hi <- pmax(value$from, value$to)
    pair_keys <- paste(lo, hi, sep = "\x01")
  }
  is_dup <- duplicated(pair_keys)
  if (any(is_dup)) {
    ms <- .gs_preview(paste0(value$from[is_dup], " -> ", value$to[is_dup]))
    rlang::warn(c(
      sprintf("%d duplicate edge(s) ignored: %s", sum(is_dup), ms ),
      "!" = "Each (from, to) pair is kept only once.",
      "i" = "Simplified graphs do not allow duplicate edges.",
      "*" = "Use `gs_set_edges(x, simplify = FALSE) <- value` to allow them."
    ))
    value <- value[!is_dup, , drop = FALSE]
    rownames(value) <- NULL
  }
  
  if (nrow(value) == 0L) return(value)
  
  #--- parallel edges (against existing graph)
  is_parallel <- vapply(seq_len(nrow(value)), function(i) {
    n1 <- value$from[i]
    n2 <- value$to[i]
    if (is_dir) {
      igraph::get_edge_ids(g, vp = c(n1, n2), error = FALSE) > 0L
    } else {
      igraph::get_edge_ids(
        g, vp = c(n1, n2), directed = FALSE, error = FALSE) > 0L
    }
  }, logical(1L))
  
  if (any(is_parallel)) {
    ms <- .gs_preview(paste0(value$from[is_parallel], " -> ", value$to[is_parallel]))
    rlang::warn(c(
      sprintf("%d parallel edge(s) ignored: %s", sum(is_parallel), ms ),
      "!" = "Only the first occurrence of each is kept.",
      "i" = "Simplified graphs do not allow parallel edges.",
      "*" = "Use `gs_set_edges(x, simplify = FALSE) <- value` to allow them."
    ))
    value <- value[!is_parallel, , drop = FALSE]
    rownames(value) <- NULL
  }
  
  value
  
}
