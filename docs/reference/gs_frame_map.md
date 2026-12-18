# Map coordinates into the plotted frame of a GraphSpace

`gs_frame_map()` places points given in the coordinates of the input
data into the current plotted frame of a
[GraphSpace](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-class.md)
object, following every transformation applied to its nodes.

## Usage

``` r
# S4 method for class 'GraphSpaceInterface'
gs_frame_map(x, coords, ...)
```

## Arguments

- x:

  A
  [GraphSpace](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-class.md)
  object.

- coords:

  A numeric matrix or data frame with two columns (x, y), one row per
  point. Columns named `x` and `y` are matched by name; otherwise, the
  first two columns are used.

- ...:

  Not used.

## Value

A numeric matrix with columns `x` and `y`, one row per point, with the
row names of `coords`.

## Details

Each transformation of a
[GraphSpace](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-class.md)
(normalization, cropping, rotation, flipping, transposition, the image
origin and the scale factor) is recorded as a single affine map, from
the coordinates of the input data to the node positions used for
plotting. `gs_frame_map()` applies this map to any points given in the
units of the input data, so that points from the same source as the
nodes, such as molecule positions or annotations, can be drawn in the
same frame.

Coordinates are taken as given when the object was built, in the units
of the graph's `x` and `y` attributes: the image origin, the scale
factor and transformations made with `persist = TRUE` are applied by the
map. Node positions edited by hand (e.g. with `gs_coords<-`) are not
part of the map.

## See also

[`gs_frame`](https://sysbiolab.github.io/RGraphSpace/reference/gs_frame.md),
[`gs_coords`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-coords.md),
[`normalizeGraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/normalizeGraphSpace-methods.md),
[`cropGraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-transform.md),
[`rotateGraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-transform.md)

## Examples

``` r
library(RGraphSpace)

data("gs_image_toy", package = "RGraphSpace")

# Raw coordinates (scale factor 1, so in the units of the input data)
xy <- gs_coords(gs_image_toy, raw = TRUE)

gs <- normalizeGraphSpace(gs_image_toy)
#> Normalizing node coordinates to image space...
#> Flipping y-coordinates over image center...
gs <- rotateGraphSpace(gs)
#> Rotating normalized coordinates 90 degrees clockwise...

# Mapped into the current frame, they match the node positions
all.equal(gs_frame_map(gs, xy), gs_coords(gs))
#> [1] TRUE

# Any other point in the same units, e.g. a molecule position
gs_frame_map(gs, cbind(x = 300, y = 300))
#>              x         y
#> [1,] 0.5651596 0.6156915

# With a scale factor, coordinates stay in the units of the input data
gs <- gs_image_toy
gs_scale_factor(gs) <- 0.5
gs <- normalizeGraphSpace(gs)
#> Normalizing node coordinates to image space...
#> Flipping y-coordinates over image center...
all.equal(gs_frame_map(gs, xy), gs_coords(gs))
#> [1] TRUE
```
