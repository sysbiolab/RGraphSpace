# Get the frame of a GraphSpace

`gs_frame()` returns the current plotted frame of a
[GraphSpace](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-class.md)
object: how coordinates of the input data map to the plot, and back, and
the region shown after crops.

## Usage

``` r
# S4 method for class 'GraphSpaceInterface'
gs_frame(x, ...)
```

## Arguments

- x:

  A
  [GraphSpace](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-class.md)
  object.

- ...:

  Not used.

## Value

A list with:

- affine:

  A 3x3 matrix that maps the input data to the plot. Use it to place
  points in the plot
  ([`gs_frame_map`](https://sysbiolab.github.io/RGraphSpace/reference/gs_frame_map.md)
  applies it), or pass its first two rows, the usual 2x3 form, to other
  frameworks that transform spatial points.

- inverse:

  A 3x3 matrix that maps the plot back to the input data. Use it to find
  where positions picked on the plot lie in the input data. `NULL` if
  all nodes share one position.

- view.window:

  The region shown in the plot, as `c(xmin, xmax, ymin, ymax)` in plot
  coordinates: the whole plot after normalization, narrowed by each
  crop. Use it to keep only mapped points that fall in view. `NULL` if
  the object is not normalized.

- data.window:

  The same region, in units of the input data. Use it to select points
  before mapping or loading them, e.g. to query molecule positions
  stored on disk.

## Details

Each transformation of a
[GraphSpace](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-class.md)
(normalization, cropping, rotation, flipping, transposition, the image
origin and the scale factor) is recorded as a single affine map, a 3x3
matrix on homogeneous column vectors (x, y, 1). Coordinates of the input
data are taken as given when the object was built (see
[`gs_frame_map`](https://sysbiolab.github.io/RGraphSpace/reference/gs_frame_map.md)).
The frame lets data from the same source as the nodes, such as molecule
positions, be selected and drawn in the same plot as the nodes.

## See also

[`gs_frame_map`](https://sysbiolab.github.io/RGraphSpace/reference/gs_frame_map.md),
[`cropGraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-transform.md)

## Examples

``` r
library(RGraphSpace)

data("gs_image_toy", package = "RGraphSpace")

gs <- normalizeGraphSpace(gs_image_toy)
#> Normalizing node coordinates to image space...
#> Flipping y-coordinates over image center...
gs <- cropGraphSpace(gs, xmin = 0.3, xmax = 0.8, ymin = 0.3, ymax = 0.8)
#> Cropping graph space to x in [0.3, 0.8], y in [0.3, 0.8]...
gs <- rotateGraphSpace(gs)
#> Rotating normalized coordinates 90 degrees clockwise...

fr <- gs_frame(gs)
fr
#> $affine
#>              [,1]         [,2]     [,3]
#> [1,]  0.000000000 -0.005291005 2.119048
#> [2,] -0.005291005  0.000000000 2.415344
#> [3,]  0.000000000  0.000000000 1.000000
#> 
#> $inverse
#>      [,1] [,2]  [,3]
#> [1,]    0 -189 456.5
#> [2,] -189    0 400.5
#> [3,]    0    0   1.0
#> 
#> $view.window
#>        xmin        xmax        ymin        ymax 
#> 0.004232804 0.998941799 0.001058201 0.995767196 
#> 
#> $data.window
#>  xmin  xmax  ymin  ymax 
#> 268.3 456.3 211.7 399.7 
#> 

# Nodes of the input data inside the region shown
xy <- gs_coords(gs_image_toy, raw = TRUE)
w <- fr$data.window
xy[xy[, "x"] >= w["xmin"] & xy[, "x"] <= w["xmax"] &
  xy[, "y"] >= w["ymin"] & xy[, "y"] <= w["ymax"], ]
#>      x   y
#> n1 431 350
#> n4 318 237
```
