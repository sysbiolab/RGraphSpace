# Extraction operators for node attributes and payloads

The `'[['` and `'$'` operators get and set node fields of a
[GraphSpace](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-class.md)
object: graph attributes, payloads, nested tables and their columns. The
[`gs_payload()`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-payload.md)
accessor works with payloads only.

## Usage

``` r
# S4 method for class 'GraphSpace,ANY,ANY'
x[[i, j, ...]]

# S4 method for class 'GraphSpace,ANY,ANY,ANY'
x[[i, j, ...]] <- value

# S4 method for class 'GraphSpace'
x$name

# S4 method for class 'GraphSpace'
x$name <- value
```

## Arguments

- x:

  A
  [GraphSpace](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-class.md)
  object.

- i:

  A field name; or, with `j`, a node (name or position).

- j:

  A field name, to access the value of node `i`.

- ...:

  Not used.

- value:

  Replacement value; `NULL` removes the field. With `j`, a single value
  for node `i`.

- name:

  Name of a node field (a single string).

## Value

The getters return the field (a vector, list or data frame), the value
of one node, or `NULL`. The replacement forms return the updated
[GraphSpace](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-class.md)
object.

## Details

`gs[[name]]` and `gs$name` are equivalent; `'[['` also accepts a name
stored in a variable.

- Graph attributes are set on the graph; other names are stored as
  payloads, in the node table only.

- A data frame or matrix is stored as one nested table. Its columns can
  be read directly by name (`gs[["var1"]]`), the same names used in
  plots and filters, so they must be unique across tables. Update a
  column through its table: `gs[["df1"]][["var1"]] <- value`.

- `gs[[node, name]]` reads or sets the value of one node, as for a
  data-frame cell. For a nested table, it reads the node's row; values
  are set through the table's columns.

- Absent names return `NULL`.

Fields are selected by name only. Unlike data-frame columns, field
positions are not stable: the node table is rebuilt when graph
attributes change, which can reorder fields. Nodes keep their order, so
in `gs[[node, name]]` the node can also be given by position.

[`gs_payload()`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-payload.md)
only accepts payloads. With `name`, a data frame is stored as one nested
table; without it, its columns are added as separate payloads.

Structural components are accessed with dedicated functions, such as
[`gs_nodes`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-accessors.md),
[`gs_edges`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-accessors.md),
[`gs_graph`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-accessors.md)
and
[`getGraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/getGraphSpace-methods.md).

## See also

[`gs_payload`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-payload.md),
[`gs_geometry`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-geometry.md),
[`gs_vertex_attr`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-attributes.md)

## Examples

``` r
library(RGraphSpace)
library(igraph)

g <- make_ring(5)
gs <- GraphSpace(g)
#> Validating the 'igraph' object...
#> Vertex attributes 'x' and 'y' missing; computing layout...
#> Vertex attribute 'name' missing; assigning names... 
#> Ignoring graph-level attributes: 'name', 'mutual', 'circular'
#> Creating a 'GraphSpace' object...

# Vectors
gs$score <- 1:5
gs[["score"]]
#> [1] 1 2 3 4 5

# The value of one node, by name or position
gs[["n3", "score"]]
#> [1] 3
gs[[3, "score"]]
#> [1] 3
gs[["n2", "nodeColor"]] <- "red"

# A data frame is stored as one nested table
gs[["tab"]] <- data.frame(var1 = 1:5, var2 = letters[1:5])
gs[["tab"]]
#>   var1 var2
#> 1    1    a
#> 2    2    b
#> 3    3    c
#> 4    4    d
#> 5    5    e
gs[["var1"]]                      # a column, by its plot name
#> [1] 1 2 3 4 5
gs[["tab"]][["var1"]] <- 5:1      # update a column through its table
gs[["n4", "var1"]] <- 40L         # update one node's value in the table

# Payloads only
gs_payload(gs)
#>    score tab.var1 tab.var2
#> n1     1        5        a
#> n2     2        4        b
#> n3     3        3        c
#> n4     4       40        d
#> n5     5        1        e
gs_payload(gs, name = "tab2", prefix = "s") <- data.frame(var1 = 1:5)

# Remove
gs[["score"]] <- NULL
```
