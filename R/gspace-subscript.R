
################################################################################
### Subscript methods for GraphSpace objects
################################################################################

#-------------------------------------------------------------------------------
#' @title Subscript operator for GraphSpace objects
#'
#' @description
#' The \code{'['} operator subsets a \code{\link{GraphSpace}} object along two
#' independent dimensions: the first index (\code{i}) selects nodes; the
#' second (\code{j}) selects edges.
#'
#' @param x A \code{\link{GraphSpace}} object.
#' @param i A node selection. Accepted forms:
#' \itemize{
#'   \item A \strong{character} vector of node names.
#'   \item An \strong{integer} vector of positional indices into \code{@nodes}.
#'   \item A \strong{logical} vector whose length matches the number of nodes.
#'   \item A predicate wrapped in \code{quote()}, such as
#'   \code{quote(nodeSize > 5)}.
#' }
#' If omitted, all nodes are retained.
#'
#' @param j An edge selection. Accepted forms:
#' \itemize{
#'   \item An \strong{integer} vector of positional indices into \code{@edges}.
#'   \item A \strong{logical} vector whose length matches the number of edges.
#'   \item A predicate wrapped in \code{quote()}, such as
#'   \code{quote(name1 == "n1")}.
#' }
#' If omitted, all edges are retained (subject to node-filter cascade).
#'
#' @param ... Currently unused.
#' @param drop Ignored; accepted for S4 method compatibility only.
#'
#' @details
#' \strong{Mental model:} unlike a data frame, where \code{[i, j]} means rows
#' and columns of the same table, for \code{GraphSpace} the two indices
#' address the two primary components of the graph: nodes (\code{i}) and
#' edges (\code{j}). Neither index subsets columns, they select graph
#' entities.
#'
#' \strong{Synchronization rules:}
#' \itemize{
#'   \item \code{x[i, ]} — node-induced subgraph, as
#'   \code{gs_subset_nodes(x, i)}. After selecting nodes, edges are
#'   automatically pruned to those whose both endpoints survived.
#'   Normalized coordinates are preserved.
#'
#'   \item \code{x[, j]} — edge selection, as \code{gs_subset_edges(x, j)}.
#'   The node set is not modified; no node pruning occurs.
#'
#'   \item \code{x[i, j]} — combined selection. Edges are selected first,
#'   against the edge table of \code{x}; nodes are then selected, and edges
#'   that lose an endpoint are removed.
#' }
#'
#' Predicates are evaluated as in \code{\link{gs_subset_nodes}} and
#' \code{\link{gs_subset_edges}}, which also accept them unquoted.
#'
#' @return
#' The \code{'['} operator returns a \code{\link{GraphSpace}} object.
#'
#' @seealso
#' \code{\link{gs_subset_nodes}}, \code{\link{gs_subset_edges}},
#' \code{\link{getGraphSpace}}, \code{\link{cropGraphSpace}}
#'
#' @examples
#' library(RGraphSpace)
#' library(igraph)
#'
#' g <- make_star(10, mode = "out")
#' V(g)$nodeSize <- seq(10, 1, length.out = vcount(g))
#' E(g)$weight   <- seq(0.9, 0.1, length.out = ecount(g))
#' gs <- GraphSpace(g)
#' gs <- normalizeGraphSpace(gs)
#'
#' # Node-induced subgraph: keep named nodes, prune dangling edges
#' gs[c("n1", "n2", "n3"), ]
#'
#' # Node-induced subgraph by integer position
#' gs[1:4, ]
#'
#' # Node-induced subgraph by logical mask or quoted predicate
#' gs[gs$nodeSize > 5, ]
#' gs[quote(nodeSize > 5), ]
#'
#' # Edge selection only: keep all nodes
#' gs[, 1:3]
#' gs[, gs_edges(gs)$weight > 0.5]
#'
#' # Edge selection by endpoint, pre-evaluated or quoted
#' gs[, gs_edges(gs)$name1 == "n1"]
#' gs[, quote(name1 == "n1" & name2 == "n2")]
#'
#' # Combined: edges first, then nodes
#' gs[c("n1", "n2", "n3"), gs_edges(gs)$weight > 0.5]
#' gs[c("n1", "n2", "n3"), quote(name1 == "n1")]
#'
#' @name GraphSpace-subscript
#' @aliases [,GraphSpace-method
NULL

#-------------------------------------------------------------------------------
#' @rdname GraphSpace-subscript
#' @export
setMethod("[", "GraphSpace", function(x, i, j, ..., drop = TRUE) {
  # Edges first: 'j' refers to the edges of 'x', before node pruning;
  # nodes then prune edges that lost an endpoint. Indices are injected
  # (!!) as values, so that fields named 'i' or 'j' can't mask them, and
  # quoted predicates are evaluated as in gs_subset_nodes/edges()
  if (!missing(j)) x <- gs_subset_edges(x, !!j)
  if (!missing(i)) x <- gs_subset_nodes(x, !!i)
  x
})
