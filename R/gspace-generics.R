
setGeneric("GraphSpace", function(g, ...) 
  standardGeneric("GraphSpace"),
  package = "RGraphSpace"
)

setGeneric("plotGraphSpace", function(gs, ...)
  standardGeneric("plotGraphSpace"),
  package = "RGraphSpace"
)

setGeneric("getGraphSpace", function(gs, ...) 
  standardGeneric("getGraphSpace"), 
  package = "RGraphSpace"
)

setGeneric("normalizeGraphSpace", function(gs, ...) 
  standardGeneric("normalizeGraphSpace"),
  package = "RGraphSpace"
)

setGeneric("denormalizeGraphSpace", function(gs, ...) 
  standardGeneric("denormalizeGraphSpace"),
  package = "RGraphSpace"
)

setGeneric("cropGraphSpace", function(gs, ...) 
  standardGeneric("cropGraphSpace"),
  package = "RGraphSpace"
)

setGeneric("rotateGraphSpace", function(gs, ...)
  standardGeneric("rotateGraphSpace"),
  package = "RGraphSpace"
)

setGeneric("flipGraphSpace", function(gs, ...)
  standardGeneric("flipGraphSpace"),
  package = "RGraphSpace"
)

setGeneric("transposeGraphSpace", function(gs, ...)
  standardGeneric("transposeGraphSpace"),
  package = "RGraphSpace"
)

setGeneric("normalizeGeometry", function(gs, ...)
  standardGeneric("normalizeGeometry"),
  package = "RGraphSpace"
)

setGeneric("fitGeometry", function(gs, ...)
  standardGeneric("fitGeometry"),
  package = "RGraphSpace"
)

setGeneric("gs_graph", function(x) 
  standardGeneric("gs_graph"),
  package = "RGraphSpace"
)

setGeneric("gs_names", function(x) 
  standardGeneric("gs_names"),
  package = "RGraphSpace"
)

setGeneric("gs_scale_factor", function(x) 
  standardGeneric("gs_scale_factor"),
  package = "RGraphSpace"
)

setGeneric("gs_scale_factor<-", function(x, value) 
  standardGeneric("gs_scale_factor<-"),
  package = "RGraphSpace"
)

setGeneric("gs_coords_unit", function(x, ...)
  standardGeneric("gs_coords_unit"),
  package = "RGraphSpace"
)

setGeneric("gs_coords_unit<-", function(x, ..., value)
  standardGeneric("gs_coords_unit<-"),
  package = "RGraphSpace"
)

setGeneric("gs_coords_extent", function(x, ...)
  standardGeneric("gs_coords_extent"),
  package = "RGraphSpace"
)

setGeneric("gs_nodes", function(x, ...) 
  standardGeneric("gs_nodes"),
  package = "RGraphSpace"
)

setGeneric("gs_edges", function(x, ...) 
  standardGeneric("gs_edges"),
  package = "RGraphSpace"
)

setGeneric("gs_image", function(x, ...) 
  standardGeneric("gs_image"),
  package = "RGraphSpace"
)

setGeneric("gs_image<-", function(x, value) 
  standardGeneric("gs_image<-"),
  package = "RGraphSpace"
)

setGeneric("gs_image_maxpixels", function(x) 
  standardGeneric("gs_image_maxpixels"),
  package = "RGraphSpace"
)

setGeneric("gs_image_maxpixels<-", function(x, value) 
  standardGeneric("gs_image_maxpixels<-"),
  package = "RGraphSpace"
)

setGeneric("gs_add_edges",  function(x, value, ...) 
  standardGeneric("gs_add_edges"),  
  package = "RGraphSpace"
)

setGeneric("gs_add_edges<-", function(x, value)
  standardGeneric("gs_add_edges<-"),
  package = "RGraphSpace"
)

setGeneric("gs_add_nodes",  function(x, value, ...) 
  standardGeneric("gs_add_nodes"),  
  package = "RGraphSpace"
)

setGeneric("gs_add_nodes<-", function(x, value)
  standardGeneric("gs_add_nodes<-"),
  package = "RGraphSpace"
)

setGeneric("gs_payload",  function(x, ...) 
  standardGeneric("gs_payload"),  
  package = "RGraphSpace"
)

setGeneric("gs_payload<-", function(x, ..., value)
  standardGeneric("gs_payload<-"),
  package = "RGraphSpace"
)

setGeneric("gs_fdata", function(x) 
  standardGeneric("gs_fdata"),
  package = "RGraphSpace"
)

setGeneric("gs_fdata<-", function(x, value)
  standardGeneric("gs_fdata<-"),
  package = "RGraphSpace"
)

setGeneric("gs_nfeatures", function(x) 
  standardGeneric("gs_nfeatures"),
  package = "RGraphSpace"
)

setGeneric("gs_features", function(x) 
  standardGeneric("gs_features"),
  package = "RGraphSpace"
)

setGeneric("gs_vcount", function(x) 
  standardGeneric("gs_vcount"),
  package = "RGraphSpace"
)

setGeneric("gs_coords", function(x, ...) 
  standardGeneric("gs_coords"),
  package = "RGraphSpace"
)

setGeneric("gs_coords<-", function(x, ..., value)
  standardGeneric("gs_coords<-"),
  package = "RGraphSpace"
)

setGeneric("gs_ecount", function(x) 
  standardGeneric("gs_ecount"),
  package = "RGraphSpace"
)

setGeneric("gs_vertex_attr", function(x, ...) 
  standardGeneric("gs_vertex_attr"),
  package = "RGraphSpace"
)

setGeneric("gs_vertex_attr<-", function(x, ..., value) 
  standardGeneric("gs_vertex_attr<-"),
  package = "RGraphSpace"
)

setGeneric("gs_edge_attr", function(x, ...) 
  standardGeneric("gs_edge_attr"),
  package = "RGraphSpace"
)

setGeneric("gs_edge_attr<-", function(x, ..., value) 
  standardGeneric("gs_edge_attr<-"),
  package = "RGraphSpace"
)

setGeneric("gs_geometry", function(x, ...) 
  standardGeneric("gs_geometry"),
  package = "RGraphSpace"
)

setGeneric("gs_geometry<-", function(x, ..., value) 
  standardGeneric("gs_geometry<-"),
  package = "RGraphSpace"
)

setGeneric("gs_fdata_type", function(x) 
  standardGeneric("gs_fdata_type"),
  package = "RGraphSpace"
)

setGeneric("gs_fdata_type<-", function(x, value)
  standardGeneric("gs_fdata_type<-"),
  package = "RGraphSpace"
)

setGeneric("gs_set_edges",  function(x, value, ...) 
  standardGeneric("gs_set_edges"),  
  package = "RGraphSpace"
)

setGeneric("gs_set_edges<-", function(x, ..., value)
  standardGeneric("gs_set_edges<-"),
  package = "RGraphSpace"
)

setGeneric("gs_frame_map", function(x, coords, ...)
  standardGeneric("gs_frame_map"),
  package = "RGraphSpace"
)

setGeneric("gs_frame", function(x, ...)
  standardGeneric("gs_frame"),
  package = "RGraphSpace"
)

setGeneric("gs_in_image", function(x, ...)
  standardGeneric("gs_in_image"),
  package = "RGraphSpace"
)

setGeneric("gs_image_origin", function(x) 
  standardGeneric("gs_image_origin"),
  package = "RGraphSpace"
)

setGeneric("gs_image_origin<-", function(x, value) 
  standardGeneric("gs_image_origin<-"),
  package = "RGraphSpace"
)

setGeneric("saveGraphSpace", function(gs, file, ...) 
  standardGeneric("saveGraphSpace"),
  package = "RGraphSpace"
)

setGeneric("gs_consolidate", function(x, ...) 
  standardGeneric("gs_consolidate"),
  package = "RGraphSpace"
)

setGeneric("gs_on_disk", function(x, ...) 
  standardGeneric("gs_on_disk"),
  package = "RGraphSpace"
)

#-------------------------------------------------------------------------------
#' Trimming hook
#'
#' Called after nodes are removed from a \code{GraphSpace} object (e.g. by
#' \code{cropGraphSpace()}, \code{gs_subset_nodes()} or \code{[}). Does nothing
#' for a \code{GraphSpace}; extending classes can add a method to keep
#' their own data aligned with the remaining nodes.
#'
#' @param x A \code{GraphSpace} object, after trimming.
#' @param ... Not used.
#' @return The object \code{x}.
#' @keywords internal
#' @export
setGeneric("gs_after_trim", function(x, ...) 
  standardGeneric("gs_after_trim"),
  package = "RGraphSpace"
)

#' @rdname gs_after_trim
#' @export
setMethod("gs_after_trim", "GraphSpaceInterface", function(x, ...) x)


#-------------------------------------------------------------------------------
#' Node data hook
#'
#' Returns node data held by a class that extends \code{GraphSpaceInterface} 
#' (e.g. cell data), as a data frame with one row per node and node names 
#' as row names. Its atomic columns are available in \code{aes()} and become 
#' node payloads in \code{as.GraphSpace()}; node attributes take
#' precedence over columns with the same name. Returns \code{NULL} for a 
#' \code{GraphSpace}.
#'
#' @param x An object extending \code{GraphSpaceInterface}.
#' @param ... Not used.
#' @return A data frame, or \code{NULL}.
#' @keywords internal
#' @export
setGeneric("gs_node_data", function(x, ...) 
  standardGeneric("gs_node_data"),
  package = "RGraphSpace"
)

#' @rdname gs_node_data
#' @export
setMethod("gs_node_data", "GraphSpaceInterface", function(x, ...) NULL)

