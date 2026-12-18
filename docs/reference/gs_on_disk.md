# Find the data of a GraphSpace held on disk

`gs_on_disk()` tells which data of an object of the `GraphSpace` family
are read from files on disk, rather than held in memory. These are the
data that
[`saveGraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/saveGraphSpace.md)
saves as references to their files, and that
[`gs_consolidate`](https://sysbiolab.github.io/RGraphSpace/reference/gs_consolidate.md)
brings into memory.

## Usage

``` r
# S4 method for class 'GraphSpaceInterface'
gs_on_disk(x, ...)
```

## Arguments

- x:

  An object of the `GraphSpace` family.

- ...:

  Not used.

## Value

A named logical vector, one value per kind of data the object holds;
`TRUE` when it is read from files on disk.

## Details

For a `GraphSpace`, this is its image, if it has one: a `SpatRaster`
read from a file (other than one of `terra`'s temporary files). Classes
extending `GraphSpaceInterface` add their own data (e.g. molecules and
assays of a `GraphSpaceExperiment`).

## Examples

``` r
data("gs_image_toy", package = "RGraphSpace")
gs_on_disk(gs_image_toy)
#> image 
#> FALSE 
```
