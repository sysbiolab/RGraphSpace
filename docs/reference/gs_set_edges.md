# Set the edges of a GraphSpace object

`gs_set_edges()` and `gs_set_edges<-` replace all edges of a
[`GraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-methods.md)
object. The nodes, coordinates, normalization, image and geometries are
not affected.

## Usage

``` r
# S4 method for class 'GraphSpaceInterface'
gs_set_edges(x, value, directed = NULL, ...)

# S4 method for class 'GraphSpaceInterface'
gs_set_edges(x, directed = NULL, ...) <- value
```

## Arguments

- x:

  A
  [`GraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-methods.md)
  object.

- value:

  Edges that replace the current ones, in any form accepted by
  [`gs_add_edges`](https://sysbiolab.github.io/RGraphSpace/reference/gs_add_edges.md);
  `NULL` removes all edges.

- directed:

  A single logical value setting whether the graph is directed. If
  `NULL` (default), the graph keeps its current type.

- ...:

  Additional arguments (currently unused).

## Value

A
[`GraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-methods.md)
object with the new edges.

## Details

In a directed graph, the edges `A -> B` and `B -> A` are distinct; in an
undirected graph, they are parallel edges, which are dropped with a
warning in simplified objects.

## See also

[`gs_add_edges`](https://sysbiolab.github.io/RGraphSpace/reference/gs_add_edges.md),
[`gs_subset_edges`](https://sysbiolab.github.io/RGraphSpace/reference/gs_subset.md),
[`gs_edges`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-accessors.md)

## Examples

``` r
library(RGraphSpace)
data(gtoy1, package = "RGraphSpace")
gs <- GraphSpace(gtoy1)
#> Validating the 'igraph' object...
#> Ignoring graph-level attributes: 'name', 'mode', 'center'
#> Creating a 'GraphSpace' object...

# Replace all edges, as a directed graph
gs <- gs_set_edges(gs, data.frame(from = c("n1", "n2"), 
  to = c("n2", "n1")), directed = TRUE)

# Remove all edges
gs_set_edges(gs) <- NULL
```
