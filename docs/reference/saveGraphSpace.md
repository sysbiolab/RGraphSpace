# Save and read a GraphSpace

`saveGraphSpace()` saves a `GraphSpace` in one RDS file, and
`readGraphSpace()` reads it back. An image held by `terra` (a
`SpatRaster`) is saved as a reference to its file, which must stay in
place and unchanged, or by value if it has no file (e.g. the canvas
image) or its file is one of `terra`'s temporary files.

## Usage

``` r
# S4 method for class 'GraphSpaceInterface'
saveGraphSpace(gs, file, ...)

readGraphSpace(file)
```

## Arguments

- gs:

  A `GraphSpace`, or another object of the `GraphSpace` family (e.g. a
  `GraphSpaceExperiment`).

- file:

  A file name, as in [`saveRDS`](https://rdrr.io/r/base/readRDS.html).

- ...:

  Further arguments passed to
  [`saveRDS`](https://rdrr.io/r/base/readRDS.html).

## Value

`saveGraphSpace`: `NULL`, invisibly. `readGraphSpace`: the object.

## Examples

``` r
data("gtoy1", package = "RGraphSpace")
gs <- GraphSpace(gtoy1)
#> Validating the 'igraph' object...
#> Ignoring graph-level attributes: 'name', 'mode', 'center'
#> Creating a 'GraphSpace' object...
f <- tempfile(fileext = ".rds")
saveGraphSpace(gs, f)
gs <- readGraphSpace(f)
```
