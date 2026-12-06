# Subscript operator for GraphSpace objects

The `'['` operator subsets a
[`GraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-methods.md)
object along two independent dimensions: the first index (`i`) selects
nodes; the second (`j`) selects edges.

## Usage

``` r
# S4 method for class 'GraphSpace,ANY,ANY,ANY'
x[i, j, ..., drop = TRUE]
```

## Arguments

- x:

  A
  [`GraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-methods.md)
  object.

- i:

  A node selection. Accepted forms:

  - A **character** vector of node names.

  - An **integer** vector of positional indices into `@nodes`.

  - A **logical** vector whose length matches the number of nodes.

  - A predicate wrapped in
    [`quote()`](https://rdrr.io/r/base/substitute.html), such as
    `quote(nodeSize > 5)`.

  If omitted, all nodes are retained.

- j:

  An edge selection. Accepted forms:

  - An **integer** vector of positional indices into `@edges`.

  - A **logical** vector whose length matches the number of edges.

  - A predicate wrapped in
    [`quote()`](https://rdrr.io/r/base/substitute.html), such as
    `quote(name1 == "n1")`.

  If omitted, all edges are retained (subject to node-filter cascade).

- ...:

  Currently unused.

- drop:

  Ignored; accepted for S4 method compatibility only.

## Value

The `'['` operator returns a
[`GraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-methods.md)
object.

## Details

**Mental model:** unlike a data frame, where `[i, j]` means rows and
columns of the same table, for `GraphSpace` the two indices address the
two primary components of the graph: nodes (`i`) and edges (`j`).
Neither index subsets columns, they select graph entities.

**Synchronization rules:**

- `x[i, ]` — node-induced subgraph, as `gs_subset_nodes(x, i)`. After
  selecting nodes, edges are automatically pruned to those whose both
  endpoints survived. Normalized coordinates are preserved.

- `x[, j]` — edge selection, as `gs_subset_edges(x, j)`. The node set is
  not modified; no node pruning occurs.

- `x[i, j]` — combined selection. Edges are selected first, against the
  edge table of `x`; nodes are then selected, and edges that lose an
  endpoint are removed.

Predicates are evaluated as in
[`gs_subset_nodes`](https://sysbiolab.github.io/RGraphSpace/reference/gs_subset.md)
and
[`gs_subset_edges`](https://sysbiolab.github.io/RGraphSpace/reference/gs_subset.md),
which also accept them unquoted.

## See also

[`gs_subset_nodes`](https://sysbiolab.github.io/RGraphSpace/reference/gs_subset.md),
[`gs_subset_edges`](https://sysbiolab.github.io/RGraphSpace/reference/gs_subset.md),
[`getGraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/getGraphSpace-methods.md),
[`cropGraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-transform.md)

## Examples

``` r
library(RGraphSpace)
library(igraph)

g <- make_star(10, mode = "out")
V(g)$nodeSize <- seq(10, 1, length.out = vcount(g))
E(g)$weight   <- seq(0.9, 0.1, length.out = ecount(g))
gs <- GraphSpace(g)
#> Validating the 'igraph' object...
#> Vertex attributes 'x' and 'y' missing; computing layout...
#> Vertex attribute 'name' missing; assigning names... 
#> Ignoring graph-level attributes: 'name', 'mode', 'center'
#> Creating a 'GraphSpace' object...
gs <- normalizeGraphSpace(gs)
#> Normalizing node coordinates to graph space...

# Node-induced subgraph: keep named nodes, prune dangling edges
gs[c("n1", "n2", "n3"), ]
#> A GraphSpace-class object for:
#> IGRAPH b2ced29 DNW- 3 2 -- 
#> + attr: x (v/n), y (v/n), name (v/c), nodeLabel (v/c), nodeSize (v/n),
#> | arrowType (e/c), weight (e/n)
#> + node spatial boundaries: normalized to graph space
#> | x: [-2, 2] -> [0, 1] (cols)
#> | y: [-1, 1] -> [0, 1] (rows)

# Node-induced subgraph by integer position
gs[1:4, ]
#> A GraphSpace-class object for:
#> IGRAPH 1874010 DNW- 4 3 -- 
#> + attr: x (v/n), y (v/n), name (v/c), nodeLabel (v/c), nodeSize (v/n),
#> | arrowType (e/c), weight (e/n)
#> + node spatial boundaries: normalized to graph space
#> | x: [-2, 2] -> [0, 1] (cols)
#> | y: [-1, 1] -> [0, 1] (rows)

# Node-induced subgraph by logical mask or quoted predicate
gs[gs$nodeSize > 5, ]
#> A GraphSpace-class object for:
#> IGRAPH 6b48130 DNW- 5 4 -- 
#> + attr: x (v/n), y (v/n), name (v/c), nodeLabel (v/c), nodeSize (v/n),
#> | arrowType (e/c), weight (e/n)
#> + node spatial boundaries: normalized to graph space
#> | x: [-2, 2] -> [0, 1] (cols)
#> | y: [-1, 2] -> [0, 1] (rows)
gs[quote(nodeSize > 5), ]
#> A GraphSpace-class object for:
#> IGRAPH 79f1b52 DNW- 5 4 -- 
#> + attr: x (v/n), y (v/n), name (v/c), nodeLabel (v/c), nodeSize (v/n),
#> | arrowType (e/c), weight (e/n)
#> + node spatial boundaries: normalized to graph space
#> | x: [-2, 2] -> [0, 1] (cols)
#> | y: [-1, 2] -> [0, 1] (rows)

# Edge selection only: keep all nodes
gs[, 1:3]
#> A GraphSpace-class object for:
#> IGRAPH 79ed479 DNW- 10 3 -- 
#> + attr: x (v/n), y (v/n), name (v/c), nodeLabel (v/c), nodeSize (v/n),
#> | arrowType (e/c), weight (e/n)
#> + node spatial boundaries: normalized to graph space
#> | x: [-5, 3] -> [0, 1] (cols)
#> | y: [-3, 3] -> [0, 1] (rows)
gs[, gs_edges(gs)$weight > 0.5]
#> A GraphSpace-class object for:
#> IGRAPH 397c6c0 DNW- 10 4 -- 
#> + attr: x (v/n), y (v/n), name (v/c), nodeLabel (v/c), nodeSize (v/n),
#> | arrowType (e/c), weight (e/n)
#> + node spatial boundaries: normalized to graph space
#> | x: [-5, 3] -> [0, 1] (cols)
#> | y: [-3, 3] -> [0, 1] (rows)

# Edge selection by endpoint, pre-evaluated or quoted
gs[, gs_edges(gs)$name1 == "n1"]
#> A GraphSpace-class object for:
#> IGRAPH 0941b5a DNW- 10 9 -- 
#> + attr: x (v/n), y (v/n), name (v/c), nodeLabel (v/c), nodeSize (v/n),
#> | arrowType (e/c), weight (e/n)
#> + node spatial boundaries: normalized to graph space
#> | x: [-5, 3] -> [0, 1] (cols)
#> | y: [-3, 3] -> [0, 1] (rows)
gs[, quote(name1 == "n1" & name2 == "n2")]
#> A GraphSpace-class object for:
#> IGRAPH c5e5750 DNW- 10 1 -- 
#> + attr: x (v/n), y (v/n), name (v/c), nodeLabel (v/c), nodeSize (v/n),
#> | arrowType (e/c), weight (e/n)
#> + node spatial boundaries: normalized to graph space
#> | x: [-5, 3] -> [0, 1] (cols)
#> | y: [-3, 3] -> [0, 1] (rows)

# Combined: edges first, then nodes
gs[c("n1", "n2", "n3"), gs_edges(gs)$weight > 0.5]
#> A GraphSpace-class object for:
#> IGRAPH a68eee8 DNW- 3 2 -- 
#> + attr: x (v/n), y (v/n), name (v/c), nodeLabel (v/c), nodeSize (v/n),
#> | arrowType (e/c), weight (e/n)
#> + node spatial boundaries: normalized to graph space
#> | x: [-2, 2] -> [0, 1] (cols)
#> | y: [-1, 1] -> [0, 1] (rows)
gs[c("n1", "n2", "n3"), quote(name1 == "n1")]
#> A GraphSpace-class object for:
#> IGRAPH 38bc5e6 DNW- 3 2 -- 
#> + attr: x (v/n), y (v/n), name (v/c), nodeLabel (v/c), nodeSize (v/n),
#> | arrowType (e/c), weight (e/n)
#> + node spatial boundaries: normalized to graph space
#> | x: [-2, 2] -> [0, 1] (cols)
#> | y: [-1, 1] -> [0, 1] (rows)
```
