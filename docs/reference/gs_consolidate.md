# Consolidate a GraphSpace on the view it shows

`gs_consolidate()` makes the current view of a `GraphSpace` its base,
and its image independent of the source file, keeping the same view.
Node coordinates, geometries and the frame record are re-expressed in
the units of the input data, so distances and the coordinate unit (see
[`gs_coords_unit`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-unit.md))
are kept. The object can then be saved with
[`saveGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/saveGraphSpace.md)
without the source image, e.g. after
[`cropGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-transform.md).

## Usage

``` r
# S4 method for class 'GraphSpaceInterface'
gs_consolidate(x, maxpixels = Inf, ...)
```

## Arguments

- x:

  A `GraphSpace`, or another object of the `GraphSpace` family.

- maxpixels:

  A single number: the pixel budget of the new source image, read from a
  `SpatRaster` source image (see
  [`gs_image_maxpixels`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-image.md)).
  The default, `Inf`, keeps its full resolution; a smaller budget
  aggregates its pixels. Not used for a `raster` source image, or for an
  object that is not normalized: its image is kept at full resolution.

- ...:

  Not used.

## Value

The object, with the same view.

## Details

For an object normalized to image space, the new source image is the
region shown, read from the source image and oriented as shown. It also
covers the window that
[`normalizeGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/normalizeGraphSpace-methods.md)
fits to the nodes, so that normalizing the consolidated object again
gives the same view as normalizing the original one.

For an object normalized to graph space, the image, if any, is a
background, not tied to the nodes: it is kept whole, read into memory.

For a normalized object, transforms made after normalizing (e.g.
[`rotateGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-transform.md))
are kept, and positions relative to the original data are not. An object
that is not normalized keeps its coordinates; its image, if any, is read
into memory.

## Examples

``` r
data("gs_image_toy", package = "RGraphSpace")
gs <- normalizeGraphSpace(gs_image_toy)
#> Normalizing node coordinates to image space...
#> Flipping y-coordinates over image center...
gs <- cropGraphSpace(gs, xmin = 0.2, xmax = 0.8)
#> Cropping graph space to x in [0.2, 0.8], y in [0, 1]...
gs <- gs_consolidate(gs)
```
