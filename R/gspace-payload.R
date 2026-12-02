
#-------------------------------------------------------------------------------
#' Get or set node payloads
#'
#' @description
#' Payloads are node fields stored in the node table only: not graph
#' (vertex) attributes, and not the structural columns \code{vertex} and
#' \code{name}. \code{gs_payload()} returns them, and \code{gs_payload<-}
#' adds, replaces or removes them.
#'
#' @param x A \linkS4class{GraphSpace} object.
#' @param name Name of a payload (a single string). If \code{NULL}
#' (default), \code{gs_payload()} returns all payloads, and
#' \code{gs_payload<-} adds the columns of \code{value} as separate payloads.
#' @param prefix Optional prefix for the column names of a data frame or
#' matrix (e.g. \code{prefix = "s"} gives \code{s.score}).
#' @param value With \code{name}: a vector or list with one value per node,
#' a data frame or matrix (stored as one nested table), or \code{NULL} to
#' remove the payload. Without \code{name}: a data frame or matrix with one
#' row per node.
#'
#' @details
#' With \code{name}, a vector or list is stored as one payload, and a data
#' frame or matrix as one \strong{nested table}, whose columns can be read
#' by name (\code{gs$score}) and used in plots and filters. Without
#' \code{name}, the columns of a data frame or matrix are added as
#' \strong{separate payloads}; nested tables and geometry columns in it are
#' skipped, with a warning.
#'
#' Rows are matched to nodes by row names when these are node names, and
#' otherwise taken in node order. Names of graph attributes, structural
#' columns and geometry can't be used for payloads; use \code{$}, \code{[[},
#' \code{\link{gs_vertex_attr}} or \code{\link{gs_geometry}} instead. Column
#' names exposed to plots must be unique across nested tables;
#' \code{prefix} resolves clashes.
#'
#' @return
#' \code{gs_payload()} returns a data frame with all payloads, or a single
#' payload when \code{name} is given (\code{NULL} if absent).
#' \code{gs_payload<-} returns the updated \linkS4class{GraphSpace} object.
#'
#' @seealso
#' \code{\link{GraphSpace-extraction}}, \code{\link{GraphSpace-accessors}}
#'
#' @examples
#' library(RGraphSpace)
#' data("gtoy1", package = "RGraphSpace")
#' gs <- GraphSpace(gtoy1)
#' n <- gs_vcount(gs)
#'
#' # Add the columns of a data frame as separate payloads
#' df <- data.frame(score = seq_len(n), group = "A")
#' gs_payload(gs) <- df
#'
#' # The same columns, with a prefix: s.score, s.group
#' gs_payload(gs, prefix = "s") <- df
#'
#' # A data frame under a name is stored as one nested table
#' gs_payload(gs, name = "tab") <- data.frame(level = rev(seq_len(n)))
#'
#' # A vector payload
#' gs_payload(gs, name = "note") <- letters[seq_len(n)]
#'
#' # All payloads, or one by name
#' gs_payload(gs)
#' gs_payload(gs, name = "tab")
#'
#' # Remove a payload
#' gs_payload(gs, name = "note") <- NULL
#'
#' @aliases gs_payload 
#' @aliases gs_payload<-
#' @name GraphSpace-payload
NULL

#-------------------------------------------------------------------------------
#' @rdname GraphSpace-payload
#' @export
setMethod("gs_payload", "GraphSpaceInterface", function(x, name = NULL) {
  
  payload_names <- .gs_payload_names(x)
  
  if (is.null(name)) return(x@nodes[payload_names])
  
  .validate_gs_args("singleString", "name", name)
  
  if (name %in% payload_names) return(x@nodes[[name]])
  
  if (name %in% names(x@nodes)) {
    fn <- if (name %in% .gs_geometry_cols(x@coords)) "gs_geometry" else 
      "gs_vertex_attr"
    rlang::abort(c(
      x = sprintf("'%s' is not a payload.", name),
      i = sprintf("Payloads are node-only columns; use `%s(gs, \"%s\")`.",
        fn, name)))
  }
  NULL
  
})

#' @rdname GraphSpace-payload
#' @export
setReplaceMethod("gs_payload", "GraphSpaceInterface", 
  function(x, name = NULL, prefix = NULL, value) {
    if (!is.null(prefix)) .validate_gs_args("singleString", "prefix", prefix)
    if (is.null(name)) return(.gs_add_table(x, value, prefix))
    .validate_gs_args("singleString", "name", name)
    
    # any listed payload can be removed, including misplaced attributes
    if (is.null(value) && name %in% .gs_payload_names(x)) {
      x@nodes[[name]] <- NULL
      return(x)
    }
    
    # columns of nested tables are removed through their table
    owner <- .gs_table_of(x, name)
    if (is.null(value) && !is.null(owner)) {
      rlang::abort(c(
        x = sprintf("'%s' is a column of the nested table '%s'.", name, owner),
        i = sprintf("Remove it with `gs$%s$%s <- NULL`.", owner, name)))
    }
    if (is.null(value)) return(x)
    
    # payloads only: names used by the graph or by geometry are not available
    if (name %in% c(.gs_protected_node_cols(ext = TRUE),
      .gs_graph_attr_names(x), colnames(x@coords))) {
      rlang::abort(c(
        x = sprintf("'%s' is not available for payloads.", name),
        i = "Use `gs_vertex_attr()<-` or `gs_geometry()<-`."))
    }
    
    if (length(dim(value)) == 2L) return(.gs_set_nested(x, name, value, prefix))
    if (!is.null(prefix)) {
      rlang::abort("`prefix` only applies to data frames and matrices.")
    }
    if (.is_geometry(value)) {
      rlang::abort("Use `gs_geometry()<-` to add node geometry.")
    }
    .gs_check_nested_clash(x, name)
    x@nodes[[name]] <- .gs_recycle_nodes(x, name, value)
    x
  })

#-------------------------------------------------------------------------------
# Add a table's columns as node-only payloads (used by `gs_payload<-`
# without `name`): the table is flattened, never nested
.gs_add_table <- function(x, value, prefix = NULL) {
  if (is.matrix(value)) value <- as.data.frame(value)
  if (!is.data.frame(value)) {
    rlang::abort(c(
      x = "'value' must be a data frame or a base matrix.",
      i = "For numeric feature matrices, use `gs_add_features()`."))
  }
  if (ncol(value) == 0L) return(x) 
  cols <- names(value)
  if (length(cols) != ncol(value) || anyNA(cols) || any(cols == "") || 
      anyDuplicated(cols)) {
    rlang::abort("'value' needs unique, non-empty column names.")
  }
  if (!is.null(prefix)) {
    cols <- paste(prefix, cols, sep = ".")
    names(value) <- cols
  }
  protected <- intersect(cols, .gs_protected_node_cols())
  if (length(protected)) {
    rlang::abort(sprintf("Column(s) %s are read-only node attributes.",
      paste(protected, collapse = ", ")))
  }
  # payloads only: graph attributes are set with `gs_vertex_attr()<-`
  graph_cols <- intersect(cols, .gs_graph_attr_names(x))
  if (length(graph_cols)) {
    rlang::abort(c(
      x = sprintf("Column(s) %s are graph attributes, not payloads.",
        paste(graph_cols, collapse = ", ")),
      i = "Set them with `gs_vertex_attr()<-`."))
  }
  is_nested <- vapply(value, function(v) length(dim(v)) == 2L, logical(1))
  is_geom <- vapply(value, .is_geometry, logical(1))
  
  geom_cols <- intersect(cols[!is_geom], .gs_geometry_cols(x@coords))
  if (length(geom_cols)) {
    rlang::abort(c(
      x = sprintf("Column(s) %s are node geometry, not payloads.",
        paste(geom_cols, collapse = ", ")),
      i = "Use `gs_geometry()<-` to replace node geometry."))
  }
  
  # plots expose the columns of nested tables by name: keep them unique
  inner <- unlist(lapply(x@nodes, function(v)
    if (length(dim(v)) == 2L) colnames(v)), use.names = FALSE)
  clash <- intersect(cols[!is_nested], inner)
  if (length(clash)) {
    rlang::abort(c(
      x = sprintf("Column(s) %s are already used by a nested table.",
        paste(clash, collapse = ", ")),
      i = "Add a prefix: `gs_payload(gs, prefix = ) <- value`."))
  }
  value <- .align_node_payload(x, value)
  
  # geometry and nested tables are not flattened: skip them, warning only
  # when they differ from what is stored (not a round trip of gs_payload())
  .warn_skipped <- function(sel, what, hint) {
    if (!length(sel)) return(invisible(NULL))
    stored <- vapply(sel, function(col)
      identical(value[[col]], x@nodes[[col]]), logical(1))
    if (!all(stored)) {
      rlang::warn(c(sprintf("Skipped %s: %s.", what,
        paste(sel[!stored], collapse = ", ")), i = hint))
    }
  }
  .warn_skipped(cols[is_geom], "geometry column(s)",
    "Use `gs_geometry()<-` to add or replace node geometry.")
  .warn_skipped(cols[is_nested], "nested table(s)",
    "Use `gs_payload(gs, name = ) <- value` to add a nested table.")
  
  # node-only payload: one assignment, columns shared, not copied
  pay <- cols[!is_geom & !is_nested]
  if (length(pay)) x@nodes[pay] <- value[pay]
  x
}

.align_node_payload <- function(x, value, label = "value") {
  ids <- x@nodes$name
  # align by node names only when the table has real row names
  if (.row_names_info(value) > 0L && !identical(rownames(value), ids)) {
    if (all(ids %in% rownames(value))) {
      value <- value[ids, , drop = FALSE]   # copies only when reordering
    } else if (any(ids %in% rownames(value))) {
      rlang::warn(sprintf(
        "Row names of '%s' match only some nodes; assigned by position.", label))
    }
  }
  if (nrow(value) != nrow(x@nodes)) {
    rlang::abort(sprintf("'%s' must have one row per node.", label))
  }
  rownames(value) <- NULL   # rows are in node order from here on
  value
}

#-------------------------------------------------------------------------------
# Attach a table as one nested column of @nodes
# (used by `$<-`, `[[<-` and `gs_payload<-` with a name)
.gs_set_nested <- function(x, name, value, prefix = NULL) {
  if (is.matrix(value)) value <- as.data.frame(value)
  if (!is.data.frame(value)) {
    rlang::abort(c(
      x = sprintf("'%s' must be a data frame or a base matrix.", name),
      i = "For numeric feature matrices, use `gs_add_features()`."))
  }
  # names maintained internally or mapped by node layers can't hold a table
  reserved <- c(.gs_protected_node_cols(ext = TRUE),
    names(.get_default_vatt()), names(.mapping_nodespace(NULL)))
  if (name %in% reserved) {
    rlang::abort(sprintf(
      "'%s' is a reserved node attribute; a table can't replace it.", name))
  }
  if (ncol(value) == 0L) {
    rlang::abort(sprintf("'%s' has no columns.", name))
  }
  cols <- names(value)
  if (length(cols) != ncol(value) || anyNA(cols) || any(cols == "") ||
      anyDuplicated(cols)) {
    rlang::abort(sprintf("'%s' needs unique, non-empty column names.", name))
  }
  if (any(vapply(value, function(v) length(dim(v)) == 2L || .is_geometry(v),
    logical(1)))) {
    rlang::abort(sprintf(
      "'%s' can't contain nested tables or geometry columns.", name))
  }
  if (!is.null(prefix)) {
    cols <- paste(prefix, cols, sep = ".")
    names(value) <- cols
  }
  # plots expose the table's columns by name: they must not clash with
  # reserved names, other node columns, or the columns of other tables
  clash <- intersect(cols, c(reserved, .gs_flat_names(x@nodes, exclude = name)))
  if (length(clash)) {
    rlang::abort(c(
      x = sprintf("Column(s) %s of '%s' clash with existing node columns.",
        paste(clash, collapse = ", "), name),
      i = "Add a prefix: `gs_payload(gs, name = , prefix = ) <- value`."))
  }
  value <- .align_node_payload(x, value, name)
  # all checks passed: the table replaces an existing attribute of that name
  # (reachable from `$<-` and `[[<-`; `gs_payload<-` rejects such names earlier)
  if (name %in% c(igraph::vertex_attr_names(x@graph), colnames(x@coords))) {
    rlang::warn(sprintf(
      "'%s' was a node attribute; it was removed and replaced by a table.", name))
    x <- .gs_delete_v_attr(x, name)
  }
  # stored by reference: the data frame is not copied
  x@nodes[[name]] <- value
  x
}

#-------------------------------------------------------------------------------
# Column names the node table exposes to plots: nested tables contribute
# their own columns instead of their name
.gs_flat_names <- function(nodes, exclude = NULL) {
  nms <- setdiff(names(nodes), exclude)
  unlist(lapply(nms, function(nm) {
    v <- nodes[[nm]]
    if (length(dim(v)) == 2L) colnames(v) else nm
  }), use.names = FALSE)
}

#-------------------------------------------------------------------------------
# Graph attributes: set through the graph (`$<-`, `gs_vertex_attr()`)
.gs_graph_attr_names <- function(x) {
  unique(c(igraph::vertex_attr_names(x@graph), names(.get_default_vatt())))
}
# Payloads: node-only columns, stored in @nodes only
.gs_payload_names <- function(x) {
  setdiff(names(x@nodes), c(igraph::vertex_attr_names(x@graph),
    .gs_protected_node_cols(), .gs_geometry_cols(x@coords)))
}

