# Find nodes within the image of a GraphSpace

`gs_in_image()` tells which nodes of a
[GraphSpace](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-class.md)
object fall within its image, in image pixels: their coordinates,
multiplied by the scale factor, must lie within the image columns and
rows. This is what
[`normalizeGraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/normalizeGraphSpace-methods.md)
requires to place nodes on the image; nodes outside it (e.g. beyond the
tissue borders) can be removed with this result.

## Usage

``` r
# S4 method for class 'GraphSpaceInterface'
gs_in_image(x, swap.xy = FALSE)
```

## Arguments

- x:

  A
  [GraphSpace](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-class.md)
  object with an image.

- swap.xy:

  A single logical value; whether x coordinates are compared with image
  rows, and y coordinates with image columns, as with `swap.xy = TRUE`
  in
  [`normalizeGraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/normalizeGraphSpace-methods.md).

## Value

A logical vector, one value per node, named by node.

## See also

[`gs_image`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-image.md),
[`gs_scale_factor`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-coords.md),
[`normalizeGraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/normalizeGraphSpace-methods.md)

## Examples

``` r
library(RGraphSpace)

data("gs_image_toy", package = "RGraphSpace")

# Nodes within the image
gs_in_image(gs_image_toy)
#>   n1   n2   n3   n4   n5 
#> TRUE TRUE TRUE TRUE TRUE 

# Keep only nodes within the image, before normalizing
gs <- gs_image_toy[gs_in_image(gs_image_toy), ]
```
