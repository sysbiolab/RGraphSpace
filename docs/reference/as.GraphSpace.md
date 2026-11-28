# Convert objects to GraphSpace

S3 generic function for coercing objects into a `GraphSpace` object.

## Usage

``` r
as.GraphSpace(x, ...)

# Default S3 method
as.GraphSpace(x, ...)

# S3 method for class 'igraph'
as.GraphSpace(x, ...)

# S3 method for class 'tbl_graph'
as.GraphSpace(x, ...)

# S3 method for class 'data.frame'
as.GraphSpace(x, ...)

# S3 method for class 'DFrame'
as.GraphSpace(x, ...)

# S3 method for class 'matrix'
as.GraphSpace(x, ...)

# S3 method for class 'SummarizedExperiment'
as.GraphSpace(x, assay = "counts", ...)

# S3 method for class 'SingleCellExperiment'
as.GraphSpace(
  x,
  assay = "counts",
  reduction = NULL,
  graph = NULL,
  directed = FALSE,
  simplify = TRUE,
  ...
)

# S3 method for class 'SpatialExperiment'
as.GraphSpace(
  x,
  assay = "counts",
  space = c("spatial", "embedding"),
  reduction = NULL,
  graph = NULL,
  directed = FALSE,
  simplify = TRUE,
  ...
)

# S3 method for class 'SpatialFeatureExperiment'
as.GraphSpace(
  x,
  assay = "counts",
  space = c("spatial", "embedding"),
  reduction = NULL,
  graph = NULL,
  directed = FALSE,
  simplify = TRUE,
  ...
)

# S3 method for class 'Seurat'
as.GraphSpace(
  x,
  layer = NULL,
  space = NULL,
  reduction = NULL,
  fov = NULL,
  graph = NULL,
  directed = FALSE,
  simplify = TRUE,
  ...
)
```

## Arguments

- x:

  An object to be converted.

- ...:

  Additional arguments passed to methods.

- assay:

  Name of the assay in a `SummarizedExperiment`, `SingleCellExperiment`
  or `SpatialExperiment` object to use as feature data (see
  [`assay`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html)).

- reduction:

  Name of the reduction to use as node coordinates, for
  `SingleCellExperiment` objects, `SpatialExperiment` objects with
  `space = "embedding"`, and `Seurat` objects with
  `space = "embedding"`. If `NULL` (default), see details.

- graph:

  Optional name of a cell-cell graph to import as edges: one of
  [`Graphs`](https://satijalab.github.io/seurat-object/reference/ObjectAccess.html)
  for `Seurat` objects (e.g. `"RNA_snn"`), or one of
  [`colPairNames`](https://rdrr.io/pkg/SingleCellExperiment/man/colPairs.html)
  for `SingleCellExperiment` and `SpatialExperiment` objects. Values
  become edge attribute `weight`; to keep the strongest edges, see
  [`gs_subset_edges`](https://sysbiolab.github.io/RGraphSpace/reference/gs_subset.md).
  If `NULL` (default), no edges are imported.

- directed:

  For `graph`: if `FALSE` (default), one undirected edge per pair of
  cells, with the larger value; if `TRUE`, one edge `i -> j` per value.

- simplify:

  For `graph`: if `TRUE` (default), the diagonal (values of a cell to
  itself) is left out; if `FALSE`, it becomes loops. In nearest-neighbor
  graphs, the diagonal is usually an artifact (each cell is its own
  neighbor); a message is shown when it may be genuine.

- space:

  What the node coordinates are: `"embedding"` or `"spatial"` (tissue
  coordinates). The default is `"spatial"` for `SpatialExperiment`
  objects; for `Seurat` objects (`NULL`), `"embedding"` if the object
  has a reduction, else `"spatial"`.

- layer:

  Name of the layer in the
  [`Seurat`](https://satijalab.github.io/seurat-object/reference/Seurat-class.html)
  object from which node data should be retrieved (see
  [`LayerData`](https://satijalab.github.io/seurat-object/reference/Layers.html)).
  If `NULL`, the `data` layer is used when available, else `counts`.

- fov:

  For `Seurat` objects with `space = "spatial"`: name of the field of
  view holding the tissue coordinates. Seurat keeps them in spatial
  image objects
  ([`SpatialImage`](https://satijalab.github.io/seurat-object/reference/SpatialImage-class.html),
  such as
  [`FOV`](https://satijalab.github.io/seurat-object/reference/FOV-class.html)
  or a Visium slice), whose names are listed by
  [`Images`](https://satijalab.github.io/seurat-object/reference/Images.html).
  If `NULL` (default), the first one of the default assay, else the
  first one. Only coordinates are imported, not images.

## Value

A `GraphSpace` object.

## Details

Unified entry point for converting graph, spatial, and high-dimensional
data into a `GraphSpace` object.

Graph objects are imported either through native methods or via
[as_tbl_graph](https://tidygraph.data-imaginist.com/reference/tbl_graph.html)
when available. They keep their direction; loops and multiple edges are
removed unless `simplify = FALSE` is passed on to
[`GraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-methods.md).

For `SummarizedExperiment`, `SingleCellExperiment`, `SpatialExperiment`,
`SpatialFeatureExperiment` and `Seurat` objects, cells become nodes,
cell metadata (`colData()` or `meta.data`) become node attributes, and
an assay or layer becomes the feature data
([`gs_fdata`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-features.md)).
Node coordinates are taken from:

- `SummarizedExperiment`: the `x` and `y` columns of `colData()`.

- `SingleCellExperiment`: the first two dimensions of a reduction in
  `reducedDims()`.

- `SpatialExperiment`: `spatialCoords()` (`space = "spatial"`), or a
  reduction in `reducedDims()` (`space = "embedding"`).

- `SpatialFeatureExperiment`: as for `SpatialExperiment`. With
  `space = "spatial"`, `colGeometries()` (e.g. `cellSeg`, `nucSeg`) also
  become geometry columns under their names (see
  [`gs_geometry`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-geometry.md)),
  except `centroids`, and a `"micron"` unit sets
  `gs_coords_unit(gs) <- c(um = 1)`.

- `Seurat`: the first two dimensions of a reduction
  (`space = "embedding"`, see
  [`Embeddings`](https://satijalab.github.io/seurat-object/reference/Embeddings.html)),
  or tissue coordinates of a field of view (`space = "spatial"`, see
  [`GetTissueCoordinates`](https://satijalab.github.io/seurat-object/reference/GetTissueCoordinates.html)).

When `reduction` is `NULL`, a reduction named UMAP, TSNE or PCA is used,
in that order (ignoring case), else the first one.

Cell metadata are kept as node payloads. Columns named like fields that
GraphSpace reserves (node identifiers `name` and `vertex`, coordinates
`x` and `y`, and styling attributes such as `nodeSize`) are renamed with
a suffix (e.g. `name.1`), with a warning.

Objects of classes that extend
[`GraphSpaceInterface-class`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpaceInterface-class.md)
are converted by copying the interface slots, with their node data
([`gs_node_data`](https://sysbiolab.github.io/RGraphSpace/reference/gs_node_data.md))
as node attributes.

What was read is recorded so that
[`gs_to_spe`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-export.md),
[`gs_to_sfe`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-export.md),
[`gs_to_sce`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-export.md)
and
[`gs_to_seurat`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-export.md)
return it to the same place: the assay or layer read into the feature
data (Seurat's `data` layer as `"logcounts"`), whether the coordinates
are spatial or an embedding, the name of the reduction or field of view
they came from, the name of a Seurat assay, and the name of an imported
graph. Adding or replacing features with
[`gs_add_features`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-features.md)
clears the feature data record. The records are kept in
`getGraphSpace(gs, "pars")$coercion`.

## See also

[`GraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-class.md),
[`gs_to_spe`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-export.md),
[`gs_to_sfe`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-export.md),
[`gs_to_sce`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-export.md),
[`gs_to_seurat`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-export.md)

## Examples

``` r
data('gtoy1', package = 'RGraphSpace')

# From igraph or tidygraph objects
gs <- as.GraphSpace(gtoy1)
#> Validating the 'igraph' object...
#> Ignoring graph-level attributes: 'name', 'mode', 'center'
#> Creating a 'GraphSpace' object...
gs <- as.GraphSpace(tidygraph::as_tbl_graph(gtoy1))
#> Validating the 'igraph' object...
#> Ignoring graph-level attributes: 'name', 'mode', 'center'
#> Creating a 'GraphSpace' object...

# From a data.frame of node coordinates (a graph without edges)
df <- data.frame(x = c(0, 1, 2), y = c(0, 1, 0),
  row.names = c("a", "b", "c"))
gs <- as.GraphSpace(df)
#> Converting input data to an 'igraph' object...
#> Validating the 'igraph' object...
#> Creating a 'GraphSpace' object...
```
