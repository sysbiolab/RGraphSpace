# Get or set node payloads

Payloads are node fields stored in the node table only: not graph
(vertex) attributes, and not the structural columns `vertex` and `name`.
`gs_payload()` returns them, and `gs_payload<-` adds, replaces or
removes them.

## Usage

``` r
# S4 method for class 'GraphSpaceInterface'
gs_payload(x, name = NULL)

# S4 method for class 'GraphSpaceInterface'
gs_payload(x, name = NULL, prefix = NULL) <- value
```

## Arguments

- x:

  A
  [GraphSpace](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-class.md)
  object.

- name:

  Name of a payload (a single string). If `NULL` (default),
  `gs_payload()` returns all payloads, and `gs_payload<-` adds the
  columns of `value` as separate payloads.

- prefix:

  Optional prefix for the column names of a data frame or matrix (e.g.
  `prefix = "s"` gives `s.score`).

- value:

  With `name`: a vector or list with one value per node, a data frame or
  matrix (stored as one nested table), or `NULL` to remove the payload.
  Without `name`: a data frame or matrix with one row per node.

## Value

`gs_payload()` returns a data frame with all payloads, or a single
payload when `name` is given (`NULL` if absent). `gs_payload<-` returns
the updated
[GraphSpace](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-class.md)
object.

## Details

With `name`, a vector or list is stored as one payload, and a data frame
or matrix as one **nested table**, whose columns can be read by name
(`gs$score`) and used in plots and filters. Without `name`, the columns
of a data frame or matrix are added as **separate payloads**; nested
tables and geometry columns in it are skipped, with a warning.

Rows are matched to nodes by row names when these are node names, and
otherwise taken in node order. Names of graph attributes, structural
columns and geometry can't be used for payloads; use `$`, `[[`,
[`gs_vertex_attr`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-attributes.md)
or
[`gs_geometry`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-geometry.md)
instead. Column names exposed to plots must be unique across nested
tables; `prefix` resolves clashes.

## See also

[`GraphSpace-extraction`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-extraction.md),
[`GraphSpace-accessors`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-accessors.md)

## Examples

``` r
library(RGraphSpace)
data("gtoy1", package = "RGraphSpace")
gs <- GraphSpace(gtoy1)
#> Validating the 'igraph' object...
#> Ignoring graph-level attributes: 'name', 'mode', 'center'
#> Creating a 'GraphSpace' object...
n <- gs_vcount(gs)

# Add the columns of a data frame as separate payloads
df <- data.frame(score = seq_len(n), group = "A")
gs_payload(gs) <- df

# The same columns, with a prefix: s.score, s.group
gs_payload(gs, prefix = "s") <- df

# A data frame under a name is stored as one nested table
gs_payload(gs, name = "tab") <- data.frame(level = rev(seq_len(n)))

# A vector payload
gs_payload(gs, name = "note") <- letters[seq_len(n)]

# All payloads, or one by name
gs_payload(gs)
#>    score group s.score s.group level note
#> n1     1     A       1       A     5    a
#> n2     2     A       2       A     4    b
#> n3     3     A       3       A     3    c
#> n4     4     A       4       A     2    d
#> n5     5     A       5       A     1    e
gs_payload(gs, name = "tab")
#>   level
#> 1     5
#> 2     4
#> 3     3
#> 4     2
#> 5     1

# Remove a payload
gs_payload(gs, name = "note") <- NULL
```
