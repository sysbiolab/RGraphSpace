# Distances between nodes

Computes distances between nodes, either from each node to its nearest
neighbouring nodes or between all pairs of nodes, in coordinate units or
in a physical unit.

## Usage

``` r
gs_distances(
  x,
  k = 1,
  radius = NULL,
  format = c("edge_list", "sparse", "dense"),
  summary = FALSE,
  RANN = FALSE,
  raw = FALSE,
  unit = NULL
)
```

## Arguments

- x:

  A `GraphSpace` object.

- k:

  Number of nearest neighbours per node (default 1); not used with
  `format = "dense"`.

- radius:

  Optional distance threshold. Nearest neighbours farther than `radius`
  are dropped; with `format = "dense"`, distances greater than `radius`
  are set to `NA`.

- format:

  Format of the result: `"edge_list"` (default), `"sparse"` or `"dense"`
  (see Value).

- summary:

  Logical; if `TRUE`, returns a summary of the distances instead of the
  distances themselves (see Value).

- RANN:

  Logical; if `TRUE`, nearest neighbours are found with
  [`RANN::nn2()`](https://jefferislab.github.io/RANN/reference/nn2.html),
  much faster for large data, which requires the RANN package. If
  `FALSE` (default), base R is used. Not used with `format = "dense"`.

- raw, unit:

  Passed to
  [`gs_coords`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-coords.md):
  whether to use the raw coordinates rather than the transformed ones,
  and the unit of the distances (e.g. `"um"`), which requires a
  coordinate unit set with
  [`gs_coords_unit`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-unit.md).
  With `unit = NULL`, distances are in coordinate units.

## Value

With `summary = FALSE`:

- `"edge_list"`: a `data.frame` with one row per node and neighbour, and
  columns `from`, `to`, `distance` and `rank` (1 for the nearest
  neighbour).

- `"sparse"`: a sparse matrix (`dgCMatrix`) with one row and one column
  per node, holding the distance from each node (row) to each of its
  nearest neighbours (column); other entries are empty. Zero distances,
  between nodes at the same position, are stored explicitly.

- `"dense"`: a numeric matrix with the distance between every pair of
  nodes, with rows and columns named by node.

With `summary = TRUE`, a named numeric vector: the smallest (`min`),
median (`median`), mean (`mean`) and largest (`max`) distance among the
pairs in the result (nearest neighbours, or all pairs for `"dense"`),
and the mean nearest-neighbour distance (`mean_nn`), the typical spacing
between nodes. Its `"unit"` attribute gives the unit of the distances
(`unit`, or `"coordinate units"`).

## Details

For nearest neighbours, base R computes distances between all pairs of
nodes in blocks, so the run time grows with the square of the number of
nodes; for large data (e.g. over about 10,000 nodes), use `RANN = TRUE`.
Both give the same distances, though neighbours at exactly the same
distance may be ranked in a different order. Each node is excluded from
its own neighbours, including when other nodes share its position. Pairs
are listed from each node to its neighbours, so mutual nearest
neighbours appear twice, once in each direction. To keep all neighbours
within `radius`, set `k` large enough.

`format = "dense"` holds a distance for every pair of nodes, so its size
grows with the square of the number of nodes (about 100 MB for 3,500
nodes); for large data, use `"sparse"` or `"edge_list"`.

## See also

[`gs_coords`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-coords.md),
[`gs_coords_unit`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-unit.md),
[`gs_add_edges`](https://sysbiolab.github.io/RGraphSpace/reference/gs_add_edges.md)

## Examples

``` r
data('gtoy1', package = 'RGraphSpace')
gs <- GraphSpace(gtoy1)
#> Validating the 'igraph' object...
#> Ignoring graph-level attributes: 'name', 'mode', 'center'
#> Creating a 'GraphSpace' object...

# Nearest neighbour of each node, in coordinate units
gs_distances(gs)
#>   from to distance rank
#> 1   n1 n2 2.000000    1
#> 2   n2 n1 2.000000    1
#> 3   n3 n1 2.828427    1
#> 4   n4 n1 5.656854    1
#> 5   n5 n4 5.656854    1

# Two nearest neighbours within 4 units, and their summary
gs_distances(gs, k = 2, radius = 4)
#>   from to distance rank
#> 1   n1 n2 2.000000    1
#> 2   n1 n3 2.828427    2
#> 3   n2 n1 2.000000    1
#> 4   n3 n1 2.828427    1
gs_distances(gs, k = 2, radius = 4, summary = TRUE)
#>      min   median     mean      max  mean_nn 
#> 2.000000 2.414214 2.414214 2.828427 2.276142 
#> attr(,"unit")
#> [1] "coordinate units"

# In micrometers (one coordinate unit = 0.5 um), as a sparse matrix
gs_coords_unit(gs) <- c(um = 0.5)
gs_distances(gs, k = 2, unit = "um", format = "sparse")
#> 5 x 5 sparse Matrix of class "dgCMatrix"
#>          n1       n2       n3       n4       n5
#> n1 .        1.000000 1.414214 .        .       
#> n2 1.000000 .        2.236068 .        .       
#> n3 1.414214 2.236068 .        .        .       
#> n4 2.828427 .        .        .        2.828427
#> n5 .        .        3.162278 2.828427 .       

# All against all
gs_distances(gs, unit = "um", format = "dense")
#>          n1       n2       n3       n4       n5
#> n1 0.000000 1.000000 1.414214 2.828427 4.000000
#> n2 1.000000 0.000000 2.236068 3.605551 5.000000
#> n3 1.414214 2.236068 0.000000 3.162278 3.162278
#> n4 2.828427 3.605551 3.162278 0.000000 2.828427
#> n5 4.000000 5.000000 3.162278 2.828427 0.000000

# Faster search for large data
if (requireNamespace("RANN", quietly = TRUE)) {
  gs_distances(gs, k = 2, RANN = TRUE)
}
#>    from to distance rank
#> 1    n1 n2 2.000000    1
#> 2    n1 n3 2.828427    2
#> 3    n2 n1 2.000000    1
#> 4    n2 n3 4.472136    2
#> 5    n3 n1 2.828427    1
#> 6    n3 n2 4.472136    2
#> 7    n4 n5 5.656854    1
#> 8    n4 n1 5.656854    2
#> 9    n5 n4 5.656854    1
#> 10   n5 n3 6.324555    2
```
