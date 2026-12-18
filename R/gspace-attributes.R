
#-------------------------------------------------------------------------------
#' @title Attribute utilities for GraphSpace objects
#' 
#' @description Access and modify individual components of a
#' \linkS4class{GraphSpace} object. Selected \pkg{igraph} methods are
#' applied to the internal graph representation and propagated to
#' downstream components.
#' 
#' @param x A \linkS4class{GraphSpace} class object
#' @param name Name of the attribute.
#' @param value Replacement value for the selected slot or attribute.
#' @details Setting the \code{"name"} vertex attribute renames the nodes, by
#' position, wherever node names are used (graph, edges, coordinates, feature
#' data); names must be unique and non-missing.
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
#' #--- Usage of GraphSpace attribute accessors:
#' 
#' # Access all vertex attributes
#' gs_vertex_attr(gs)
#' 
#' # Access a specific vertex attribute
#' gs_vertex_attr(gs, "nodeLabel")
#' 
#' # Modify a single value within a vertex attribute
#' gs_vertex_attr(gs, "nodeSize")["n1"] <- 10
#' 
#' # Replace an entire vertex attribute
#' gs_vertex_attr(gs, "nodeSize") <- 10
#' 
#' # Add a new vertex attribute
#' gs_vertex_attr(gs, "node_var1") <- rnorm(gs_vcount(gs))
#' 
#' # Delete a vertex attribute
#' gs_vertex_attr(gs, "node_var1") <- NULL
#' 
#' # Rename nodes
#' gs_vertex_attr(gs, "name") <- toupper(gs_vertex_attr(gs, "name"))
#' 
#' # Access a specific edge attribute
#' gs_edge_attr(gs, "edgeColor")
#' 
#' # Replace an entire edge attribute
#' gs_edge_attr(gs, "edgeLineWidth") <- 1
#' 
#' # Add a new edge attribute
#' gs_edge_attr(gs, "edge_var1") <- rnorm(gs_ecount(gs))
#' 
#' # Delete an edge attribute
#' gs_edge_attr(gs, "edge_var1") <- NULL
#' 
#' @name GraphSpace-attributes
#' @aliases gs_vertex_attr
#' @aliases gs_vertex_attr<-
#' @aliases gs_edge_attr
#' @aliases gs_edge_attr<-
NULL

#' @rdname GraphSpace-attributes
#' @export
setMethod("gs_vertex_attr", "GraphSpaceInterface", function(x, name, value) {
  if(missing(value)){
    g <- x@graph
    if(missing(name)){
      att <- igraph::vertex_attr(graph = g)
    } else {
      .validate_gs_args("singleString", "name", name)
      if(name %in% igraph::vertex_attr_names(g)){
        att <- igraph::vertex_attr(graph = g, name = name)
        if(name!="name") names(att) <- V(g)$name
      } else {
        att <- NULL
      }
    }
    att
  } else {
    gs_vertex_attr(x, name) <- value
    x
  }

})

#' @rdname GraphSpace-attributes
#' @export
setMethod("gs_vertex_attr<-", "GraphSpaceInterface", function(x, name, value) {
  
  .validate_gs_args("singleString", "name", name)
  
  # Node names: renamed wherever they are used, by position in the graph;
  # use a dedicated accessor to allow interface with GraphSpaceExperiment
  if (name == "name") return(.gs_rename_nodes(x, value))
  
  # Check protected attributes
  if (name %in% .gs_protected_node_cols()) {
    rlang::abort(c(
      x = sprintf("'%s' is a read-only node attribute.", name),
      i = "It is maintained internally and cannot be set directly.",
      "*" = "To change the graph structure, recreate the underlying igraph object."
    ))
  }
  
  # Assigning NULL deletes the attribute
  if (is.null(value)) {
    if (name %in% igraph::vertex_attr_names(x@graph)) {
      x <- .gs_delete_v_attr(x, name)
    } else if (name %in% .gs_geometry_cols(x@coords)) {
      rlang::inform(c(
        sprintf("'%s' is node geometry, not a vertex attribute; not removed.", name),
        i = sprintf("Use `gs_geometry(gs, name = \"%s\") <- NULL`.", name)))
    } else if (name %in% .gs_payload_names(x)) {
      rlang::inform(c(
        sprintf("'%s' is a node payload, not a vertex attribute; not removed.", name),
        i = sprintf("Use `gs_payload(gs, name = \"%s\") <- NULL`.", name)))
    }
    return(x)
  }
  
  # Check geometry
  if( .is_geometry(value) ){
    gs_geometry(x, name = name) <- value
    rlang::inform(
      message = c(
        "Geometry detected in a vertex-attribute assignment.",
        'i' = "Redirected to the `gs_geometry()<-` accessor.",
        'v' = "Stored as node payload."
      ) )
    return(x)
  }
  
  # Check tables: data frames and matrices can't be vertex attributes
  if (length(dim(value)) == 2L) {
    gs_payload(x, name = name) <- value
    rlang::inform(
      message = c(
        "Table detected in a vertex-attribute assignment.",
        'i' = "Redirected to the `gs_payload()<-` accessor.",
        'v' = "Stored as a nested node payload."
      ) )
    return(x)
  }
  
  # a name used by a nested table is refused, as with `$<-`
  .gs_check_nested_clash(x, name)
  
  # a geometry with the same name is replaced, as with `$<-`
  if (name %in% .gs_geometry_cols(x@coords)) {
    rlang::warn(sprintf(
      "'%s' was node geometry; it was removed and replaced.", name))
    x <- .gs_delete_v_attr(x, name)
  }
  
  g <- x@graph
  if(length(value)==1){
    value <- if(.is_replicable(value)) value else list(value)
  }
  igraph::vertex_attr(graph = g, name = name) <- value
  
  x <- .updateNodeSpace(x, g, keep_xy = !(name %in% c("x", "y")))
  
  x
  
})

# Used to handle possible function replication
.is_replicable <- function(x) {
  tryCatch({
    rep(x, 2)
    TRUE
  }, error = function(e) FALSE)
}

#' @rdname GraphSpace-attributes
#' @export
setMethod("gs_edge_attr", "GraphSpaceInterface", function(x, name, value) {
  if (missing(value)) {
    g <- x@graph
    if(missing(name)){
      att <- igraph::edge_attr(graph = g)
    } else {
      .validate_gs_args("singleString", "name", name)
      att <- igraph::edge_attr(graph = g, name = name)
    }
    att
  } else {
    .validate_gs_args("singleString", "name", name)
    gs_edge_attr(x, name) <- value
    x
  }
})

#' @rdname GraphSpace-attributes
#' @export
setMethod("gs_edge_attr<-", "GraphSpaceInterface", function(x, name, value) {
  
  .validate_gs_args("singleString", "name", name)
  
  # Assigning NULL deletes the attribute
  if (is.null(value)) {
    x <- .gs_delete_e_attr(x, name)
    return(x)
  }
  
  # Check protected attributes
  if (name %in% .gs_protected_edge_cols()) {
    rlang::abort(c(
      x = sprintf("'%s' is a read-only edge attribute.", name),
      i = "It is maintained internally and cannot be set directly.",
      "*" = "To change the graph structure, recreate the underlying igraph object."
    ))
  }
  
  g <- x@graph
  if(length(value)==1){
    value <- if(.is_replicable(value)) value else list(value)
  }
  igraph::edge_attr(graph = g, name = name) <- value
  x <- .updateEdgeSpace(x, g)
  
  x
  
})

#' @keywords internal
.gs_delete_v_attr <-  function(x, name) {
  
  .validate_gs_args("singleString", "name", name)
  
  if (name %in% .gs_protected_node_cols(ext=TRUE)) {
    rlang::abort(c(
      x = sprintf("'%s' is a protected node attribute.", name),
      i = "It is maintained internally and cannot be deleted."
    ))
  }
  
  g <- x@graph
  vnames <- igraph::vertex_attr_names(g)
  cnames <- c(colnames(x@nodes), colnames(x@coords))
  if(!name %in% c(vnames, cnames)){
    rlang::warn(c(x = sprintf("'%s' attribute not found.", name)))
    return(x)
  }
  
  if(name %in% vnames){
    g <- igraph::delete_vertex_attr(graph = g, name = name)
  }
  x@nodes <- x@nodes[ , colnames(x@nodes)!=name, drop = FALSE]
  x@coords <- x@coords[ , colnames(x@coords)!=name, drop = FALSE]
  x <- .updateNodeSpace(x, g)
  
  x
}

#' @keywords internal
.gs_delete_e_attr <- function(x, name) {
  
  .validate_gs_args("singleString", "name", name)
  
  if (name %in% .gs_protected_edge_cols(ext=TRUE)) {
    rlang::abort(c(
      x = sprintf("'%s' is a protected edge attribute.", name),
      i = "It is maintained internally and cannot be deleted."
    ))
  }
  
  g <- x@graph
  enames <- igraph::edge_attr_names(g)
  cnames <- colnames(x@edges)
  if(!name %in% c(enames, cnames)){
    rlang::warn(c(x = sprintf("'%s' attribute not found.", name)))
    return(x)
  }
  if(name %in% enames){
    g <- igraph::delete_edge_attr(graph = g, name = name)
  }
  x@edges <- x@edges[ , colnames(x@edges)!=name, drop = FALSE]
  x <- .updateEdgeSpace(x, g)
  x
}

.updateEdgeSpace <- function(x, g){
  x@graph <- .validate_igraph(g, simplify = .is_simplified(x))
  x@edges <- .build_edges(x@graph)
  x
}

.updateNodeSpace <- function(x, g, keep_xy = TRUE) {
  
  # Update the reference @graph object
  x@graph <- .validate_igraph(g, simplify = .is_simplified(x))
  
  # Rebuild @nodes
  # Reindex node-only columns to the rebuilt @nodes, in node order
  # Tables (nested data frames, matrices) are indexed by row
  .reindex_column <- function(v, i) {
    if (length(dim(v)) != 2L) return(v[i])
    out <- v[i, , drop = FALSE]
    rownames(out) <- NULL
    out
  }
  nodes <- .build_nodes(x@graph)
  keep <- setdiff(colnames(x@nodes), colnames(nodes))
  idx <- match(nodes$name, x@nodes$name)
  for (col in keep) nodes[[col]] <- .reindex_column(x@nodes[[col]], idx)
  
  # Apply the image origin and the scale_factor to raw coordinates
  o <- gs_image_origin(x)
  nodes$x <- (nodes$x - o[["x"]]) * gs_scale_factor(x)
  nodes$y <- (nodes$y - o[["y"]]) * gs_scale_factor(x)
  
  # Rebuild @coords from scaled raw coordinates
  # Preserve raw geometries when available
  coords <- nodes[ , c("x", "y")]
  for (col in .gs_geometry_cols(x@coords)) {
    coords[[col]] <- x@coords[[col]][match(rownames(coords), 
      rownames(x@coords))]
  }
  
  # For final @nodes keep the transformed coordinates of
  # existing nodes (normalized or edited via `$`/`[[`);
  # Raw x/y edits pass keep_xy = FALSE
  if (keep_xy) {
    nodes[x@nodes$name, c("x","y")] <- x@nodes[, c("x","y")]
  } else if(.is_normalized(x)){
    # Raw x/y edits invalidate the normalized coordinates
    # Note: similar to .denormalize_graph_space(), but not identical: here,
    # raw x/y come from the edited graph (just rebuilt into `coords`);
    # there, they are copied from the existing pristine copy in @coords.
    # In both cases, node geometry is restored from the pristine copy.
    rlang::inform(c(i = paste("Updated raw node positions",
      "trigger coordinate denormalization.")))
    x@pars$is.normalized <- FALSE
    x@pars$image.space   <- FALSE
    x@canvas <- as.raster(matrix())
    x <- .frame_reset_view(x)
    # node geometry back to raw, consistent with the raw x/y
    for (col in .gs_geometry_cols(coords)) nodes[[col]] <- coords[[col]]
  }
  
  x@nodes <- nodes
  x@coords <- coords
  
  x
  
}
