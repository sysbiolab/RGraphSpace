# Add free glyphs to a GraphSpace plot

`annotation_gspace_glyph()` draws glyphs from the glyph collection (see
[`glyph_list`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_list.md))
at free positions, taken from the nodes of a GraphSpace or from a data
frame, such as the edge table returned by
[`gs_edges`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-accessors.md).

## Usage

``` r
annotation_gspace_glyph(
  x = NULL,
  xy = c("x", "y"),
  glyph = "|07",
  angle = 0,
  size = 1,
  colour = "black",
  linewidth = 0.5
)
```

## Arguments

- x:

  Positions of the glyphs: `NULL` (default) for the nodes of the plotted
  graph, as set by `ggplot(gs)`; a
  [GraphSpace](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-class.md)
  for its nodes (e.g. a subset from
  [`gs_subset_nodes`](https://sysbiolab.github.io/RGraphSpace/reference/gs_subset.md));
  or a data frame, such as an edge table from
  [`gs_edges`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-accessors.md)
  with position columns.

- xy:

  Names of the two columns holding the positions.

- glyph:

  Glyph token(s), as in
  [`glyph_list`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_list.md);
  the default is a star. Glyphs are centred on their positions.

- angle:

  Rotation of the glyphs around their centre, in degrees,
  counterclockwise; at `0`, a glyph points to the right.

- size:

  Size of the glyphs, as `arrow_size` in
  [`geom_edgespace`](https://sysbiolab.github.io/RGraphSpace/reference/geom_edgespace.md).

- colour:

  Colour of the glyphs.

- linewidth:

  Line width of open glyphs.

## Value

A 'ggplot2' layer, to add to a plot.

## Details

`glyph`, `angle`, `size`, `colour` and `linewidth` take a single value,
one value per position, or an expression evaluated in the table of
positions (e.g. a column name), as in
[`gs_subset_nodes`](https://sysbiolab.github.io/RGraphSpace/reference/gs_subset.md).

Positions are in the space of the plotted node coordinates, as given by
[`gs_nodes`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-accessors.md).
Glyphs are free annotations: positions taken from a data frame, such as
edge attributes, are read as they are, and transformations of the
GraphSpace (e.g.
[`normalizeGraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/normalizeGraphSpace-methods.md)
or
[`cropGraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-transform.md))
do not update them.

## See also

[`glyph_list`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_list.md),
[`glyph_legend`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_legend.md),
[`geom_edgespace`](https://sysbiolab.github.io/RGraphSpace/reference/geom_edgespace.md)

## Examples

``` r
library(RGraphSpace)
data("gtoy1", package = "RGraphSpace")
gs <- GraphSpace(gtoy1)
#> Validating the 'igraph' object...
#> Ignoring graph-level attributes: 'name', 'mode', 'center'
#> Creating a 'GraphSpace' object...

# A glyph on each node, rotated 45
ggplot(gs) + geom_edgespace() + geom_nodespace() +
  annotation_gspace_glyph(glyph = "|01", angle = 45, colour = "red")


# Glyphs at free positions carried by the nodes, as node attributes
gs$gx <- runif(5, -2, 2)
gs$gy <- runif(5, -2, 2)
ggplot(gs) + geom_edgespace() + geom_nodespace() +
  annotation_gspace_glyph(xy = c("gx", "gy"))


# Glyphs at free positions carried by the edges, as edge attributes
gs_edge_attr(gs, "gx") <- runif(4, -2, 2)
gs_edge_attr(gs, "gy") <- runif(4, -2, 2)
ggplot(gs) + geom_edgespace() + geom_nodespace() +
  annotation_gspace_glyph(gs_edges(gs), xy = c("gx", "gy"))

  
# Glyphs at positions in a data frame
df <- data.frame(x = c(-2, 1), y = c(1, -1), tk = c(">01", "|07"))
ggplot(gs) + geom_edgespace() + geom_nodespace() +
  annotation_gspace_glyph(df, glyph = tk, size = 3)

  
```
