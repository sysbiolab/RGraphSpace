# Working with Large Images on Disk

\

**Package**: RGraphSpace 1.5.9.9000

``` r

# Check required version
if (packageVersion("RGraphSpace") < "1.5.9.9000"){
  message("Need to update 'RGraphSpace' for this vignette")
  remotes::install_github("sysbiolab/RGraphSpace")
}
```

## Overview

Images used as references for graphs are often much larger than a figure
needs: microscopy scans and the morphology images of spatial omics can
reach tens of millions of pixels. *RGraphSpace* handles them by keeping
an image in two forms (see
[`?gs_image`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-image.md)):

- **Source image**: the image as set by `gs_image<-`. A `SpatRaster`
  from the *terra* package is stored as it is, so an image read from a
  file stays on disk.
- **Canvas image**: built from the source image by
  [`normalizeGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/normalizeGraphSpace-methods.md)
  for display. It covers the region around the nodes and is downsampled
  to a pixel budget, ready to plot.

[`normalizeGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/normalizeGraphSpace-methods.md)
reads from the source image, and only the window it needs. Plotting and
the transformations of a normalized graph work on the canvas image.

## A large image on disk

For a reproducible example, we build a large image from the `volcano`
matrix: elevation is interpolated 40 times in each direction, colored by
height, and marked with contour lines every 2 m. The result is written
to a GeoTIFF file.

``` r

library("RGraphSpace")
library("igraph")
library("ggplot2")
library("terra")
library("patchwork")

# Interpolate elevation 40 times in each direction
f <- 40
elev <- terra::disagg(terra::rast(volcano), f, method = "bilinear")

# Color by height, with contour lines every 2 m
z <- terra::values(elev, mat = FALSE)
pal <- grDevices::col2rgb(grDevices::hcl.colors(256, "Terrain"))
k <- findInterval(z, seq(min(z), max(z), length.out = 257), all.inside = TRUE)
rgb_vals <- t(pal[, k])
rgb_vals[((z + 0.5) %% 2) < 0.15, ] <- 40

# Write a 3-channel image to a GeoTIFF file, in pixel coordinates
img_file <- file.path(tempdir(), "volcano_large.tif")
img <- terra::rast(nrows = nrow(elev), ncols = ncol(elev), nlyrs = 3,
  extent = terra::ext(0, ncol(elev), 0, nrow(elev)), crs = "",
  vals = rgb_vals)
terra::writeRaster(img, img_file, datatype = "INT1U", overwrite = TRUE)
```

Opening the file with
[`terra::rast()`](https://rspatial.github.io/terra/reference/rast.html)
reads only its description, not its pixels.

``` r

img <- terra::rast(img_file)
img
#> class       : SpatRaster
#> size        : 3480, 2440, 3  (nrow, ncol, nlyr)
#> resolution  : 1, 1  (x, y)
#> extent      : 0, 2440, 0, 3480  (xmin, xmax, ymin, ymax)
#> coord. ref. : 
#> source      : volcano_large.tif
#> colors rgb  : 1, 2, 3
#> names       : red, green, blue
#> min values  :  38,    40,    5
#> max values  : 254,   241,  241

# Pixels and channels
dim(img)
#> [1] 3480 2440    3

# Values are still on disk
terra::inMemory(img)
#> [1] FALSE
```

## Source and canvas images

As in the introductory tutorial (see [*mapping
images*](https://sysbiolab.github.io/RGraphSpace/articles/mapping-images.md)),
nodes are placed at pixels of a given elevation, here at the centers of
the `volcano` cells in the large image.

``` r

# Nodes at the 85% elevation quantile, in pixels of the large image
coords <- which(volcano == quantile(volcano, 0.85), arr.ind = TRUE)
g <- make_empty_graph(n = nrow(coords))
V(g)$y <- (coords[, 1] - 0.5) * f + 0.5
V(g)$x <- (coords[, 2] - 0.5) * f + 0.5

# Create a GraphSpace and set the source image
gs <- GraphSpace(g)
#> Validating the 'igraph' object...
#> Vertex attribute 'name' missing; assigning names... 
#> Creating a 'GraphSpace' object...
gs_image(gs) <- img
```

[`normalizeGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/normalizeGraphSpace-methods.md)
builds the canvas image from the window around the nodes. With about 8.5
million pixels in the image, it is downsampled to the default budget of
4 million pixels. The source image is kept in the `@image` slot, and the
canvas image in `@canvas`.

``` r

# Normalize graph to the image space
gs_norm <- normalizeGraphSpace(gs)
#> Normalizing node coordinates to image space...
#> Flipping y-coordinates over image center...

# The source image remains on disk
terra::inMemory(gs_norm@image)
#> [1] FALSE
dim(gs_norm@image)
#> [1] 3480 2440    3

# The canvas image is in memory, ready to plot
terra::inMemory(gs_norm@canvas)
#> [1] TRUE
dim(gs_norm@canvas)
#> [1] 2000 2000    3

# gs_image() returns the canvas image after normalization
dim(gs_image(gs_norm))
#> [1] 2000 2000    3

# Default pixel budget, which caps the canvas image size
gs_image_maxpixels(gs_norm)
#> [1] 4e+06
```

By default,
[`annotation_gspace_image()`](https://sysbiolab.github.io/RGraphSpace/reference/annotation_gspace_image.md)
stretches each color channel to increase contrast, which helps with dim
images such as fluorescence. This image already has its final colors, so
the plots below keep them with `stretch = NULL` (see
[`?annotation_gspace_image`](https://sysbiolab.github.io/RGraphSpace/reference/annotation_gspace_image.md)).

``` r

ggplot(gs_norm) +
  annotation_gspace_image(gs_norm, stretch = NULL) +
  geom_nodespace(size = 2) +
  theme_gspace_coords(is_norm = TRUE)
```

![](images-disk_files/figure-html/Large-image-5-1.png)

## The pixel budget

The
[`gs_image_maxpixels()`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-image.md)
function also sets the budget for the canvas image. A smaller budget
makes lighter objects at the cost of detail; `Inf` disables
downsampling, so the whole window is read into memory.

``` r

# Set a smaller pixel budget
gs_small <- gs
gs_image_maxpixels(gs_small) <- 1e4
gs_small <- normalizeGraphSpace(gs_small)
#> Normalizing node coordinates to image space...
#> Flipping y-coordinates over image center...
dim(gs_image(gs_small))
#> [1] 100 100   3
```

``` r

p1 <- ggplot(gs_norm) +
  annotation_gspace_image(gs_norm, stretch = NULL) +
  geom_nodespace(size = 3) +
  labs(title = "default pixel budget (4e6)") + 
  theme_gspace_coords(is_norm = TRUE)

p2 <- ggplot(gs_small) +
  annotation_gspace_image(gs_small, stretch = NULL) +
  geom_nodespace(size = 3) +
  labs(title = "smaller pixel budget (1e4)") + 
  theme_gspace_coords(is_norm = TRUE)

p1 + p2
```

![](images-disk_files/figure-html/Large-image-7-1.png)

The budget limits the canvas image only; the source image keeps its full
resolution on disk. Note that a figure has its own resolution, typically
600 to 700 pixels across: budgets beyond what the figure can show make
no visible difference; the default budget leaves room for larger figures
and exports.

## Zooming in

[`cropGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-transform.md)
works on the canvas image: it is fast, but zooming enlarges the
displayed pixels. Normalizing the cropped graph again rebuilds the
canvas image from the source image, now over the smaller window around
the remaining nodes, and within the same budget.

``` r

# Crop the canvas image, with the default pixel budget
gs_norm_crop <- cropGraphSpace(gs_norm, 
  xmin = 0.3, xmax = 0.7,
  ymin = 0.4, ymax = 0.8)
#> Cropping graph space to x in [0.3, 0.7], y in [0.4, 0.8]...
dim(gs_image(gs_norm_crop))
#> [1] 801 801   3

# Crop the canvas image, with the small pixel budget
gs_small_crop <- cropGraphSpace(gs_small, 
  xmin = 0.3, xmax = 0.7,
  ymin = 0.4, ymax = 0.8)
#> Cropping graph space to x in [0.3, 0.7], y in [0.4, 0.8]...
dim(gs_image(gs_small_crop))
#> [1] 41 41  3
```

``` r

p1 <- ggplot(gs_norm_crop) +
  annotation_gspace_image(gs_norm_crop, stretch = NULL) +
  geom_nodespace(size = 6) +
  labs(title = "crop image, default pixel budget") + 
  theme_gspace_coords(is_norm = TRUE)

p2 <- ggplot(gs_small_crop) +
  annotation_gspace_image(gs_small_crop, stretch = NULL) +
  geom_nodespace(size = 6) +
  labs(title = "crop image, small pixel budget") + 
  theme_gspace_coords(is_norm = TRUE)

p1 + p2
```

![](images-disk_files/figure-html/Large-image-9-1.png)

``` r

# Normalize again: the canvas image is rebuilt from the source image

# With the default pixel budget
gs_norm_crop <- normalizeGraphSpace(gs_norm_crop)
#> Normalizing node coordinates to image space...
#> Flipping y-coordinates over image center...
dim(gs_image(gs_norm_crop))
#> [1] 602 602   3

# With the small pixel budget
gs_small_crop <- normalizeGraphSpace(gs_small_crop)
#> Normalizing node coordinates to image space...
#> Flipping y-coordinates over image center...
dim(gs_image(gs_small_crop))
#> [1] 100 100   3
```

``` r

p1 <- ggplot(gs_norm_crop) +
  annotation_gspace_image(gs_norm_crop, stretch = NULL) +
  geom_nodespace(size = 6) +
  labs(title = "crop image, then normalize\nwith default pixel budget") + 
  theme_gspace_coords(is_norm = TRUE)

p2 <- ggplot(gs_small_crop) +
  annotation_gspace_image(gs_small_crop, stretch = NULL) +
  geom_nodespace(size = 6) +
  labs(title = "crop image, then normalize\nwith small pixel budget") + 
  theme_gspace_coords(is_norm = TRUE)

p1 + p2
```

![](images-disk_files/figure-html/Large-image-11-1.png)

The rebuilt canvas images cover only the cropped region, so the same
budget now gives finer detail, most visibly with the small budget.

## Transformations

After normalization,
[`rotateGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-transform.md),
[`flipGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-transform.md)
and
[`transposeGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-transform.md)
act on the canvas image, so they stay fast for any source image. Before
normalization, or with `persist = TRUE`, they act on the source image
itself and persist through re-normalization; for large images, this
rewrites the whole image, so it is best kept for corrections the source
needs.

``` r

gs_rot <- rotateGraphSpace(gs_norm)
#> Rotating normalized coordinates 90 degrees clockwise...
```

``` r

ggplot(gs_rot) +
  annotation_gspace_image(gs_rot, stretch = NULL) +
  geom_nodespace(size = 3) +
  theme_gspace_coords(is_norm = TRUE)
```

![](images-disk_files/figure-html/Large-image-13-1.png)

The orientation arguments of
[`normalizeGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/normalizeGraphSpace-methods.md)
that act on the image, `flip.v` and `flip.h`, are applied to the window
only, so the source image is never rewritten.

## Image channels

For multichannel images,
[`annotation_gspace_image()`](https://sysbiolab.github.io/RGraphSpace/reference/annotation_gspace_image.md)
selects the channels shown as red, green and blue with `rgb_channels`.
By default, it also stretches the values of each channel to increase
contrast (`stretch = "lin"`); the stretch is computed on the canvas
image, so colors can vary with the budget and the window.

``` r

p1 <- ggplot(gs_norm) +
  annotation_gspace_image(gs_norm, rgb_channels = c(3, 2, 1),
    stretch = NULL) +
  geom_nodespace(size = 1.5) +
  labs(title = "rgb_channels = c(3, 2, 1)") + 
  theme_gspace_coords(is_norm = TRUE)

p2 <- ggplot(gs_norm) +
  annotation_gspace_image(gs_norm, stretch = "lin") +
  geom_nodespace(size = 1.5) +
  labs(title = "stretch = \"lin\"") + 
  theme_gspace_coords(is_norm = TRUE)

p1 + p2
```

![](images-disk_files/figure-html/Large-image-14-1.png)

## Saving and loading

A `SpatRaster` points to data held by the R session, so
[`save()`](https://rdrr.io/r/base/save.html) or
[`saveRDS()`](https://rspatial.github.io/terra/reference/serialize.html)
alone can’t save it: read back, the image is no longer valid. Use
[`saveGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/saveGraphSpace.md)
instead, and
[`readGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/saveGraphSpace.md)
to read the object back: a source image read from a file is saved as a
reference to that file, which must stay in place, and an image in
memory, such as the canvas image, is saved with the object.

``` r

# The source image reads from its file
terra::sources(gs_image(gs_norm_crop, raw = TRUE))
#> [1] "/tmp/Rtmpn1aBx3/volcano_large.tif"
terra::inMemory(gs_image(gs_norm_crop, raw = TRUE))
#> [1] FALSE
```

``` r

# Save the normalized graph; a message lists the data 
# saved as references to their files
saveGraphSpace(gs_norm_crop, file = "gs_norm_crop.rds")
#> Some data were saved as references to their files:
#> • image
#> ℹ Keep these files in place to read the object back.

# Read it back
gs_saved <- readGraphSpace(file = "gs_norm_crop.rds")

# It will still read from disk
terra::inMemory(gs_image(gs_saved, raw = TRUE))
#> [1] FALSE
```

To make the object independent of the source file, run
[`gs_consolidate()`](https://sysbiolab.github.io/RGraphSpace/reference/gs_consolidate.md):
it keeps in memory the part of the source image the object needs, and
consolidates all transformations into a simplified object, with the same
view. Save it with
[`saveGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/saveGraphSpace.md)
as before; reading it back then needs only the saved file, not the
source image file.

``` r

# Accessor to inform data held on disk
gs_on_disk(gs_norm_crop)
#> image
#> TRUE

# Consolidate transformations
gs_norm_crop <- gs_consolidate(gs_norm_crop)

# The object is now independent of the source image file
gs_on_disk(gs_norm_crop)
#> image
#> FALSE

# Now it reads from memory
terra::inMemory(gs_image(gs_norm_crop, raw = TRUE))
#> [1] TRUE

# Save: the source image is saved with the object
saveGraphSpace(gs_norm_crop, file = "gs_norm_crop.rds")
```

This is most useful for a region of interest: only that region of the
source image is kept, here about 600 × 600 of the 3480 × 2440 pixels, at
full resolution.

## Other on-disk formats

[`terra::rast()`](https://rspatial.github.io/terra/reference/rast.html)
opens any raster format supported by GDAL, without reading its pixels,
so any such image can be used as a source image. This includes Zarr
arrays, as used by *SpatialData* for its images: each resolution level
of an image is a Zarr array that
[`terra::rast()`](https://rspatial.github.io/terra/reference/rast.html)
can open.

``` r

# One resolution level of a SpatialData image (Zarr)
img <- terra::rast("path/to/data.zarr/images/<image>/0")
gs_image(gs) <- img

# GDAL reads Zarr rows bottom-up: flip the image to match the nodes
gs <- normalizeGraphSpace(gs, flip.v = TRUE)
```

GDAL reads pixels equal to the Zarr fill value, often `0`, as missing
values; for images where zero means no signal, such as fluorescence or
mass cytometry, show them with
`annotation_gspace_image(gs, na.color = "black")`.

For a lower resolution level, set
[`gs_scale_factor()`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-coords.md)
so node coordinates match its pixels; for example, `0.5` for a level at
half the full resolution, when node coordinates are in pixels of the
full-resolution level.

## Advanced workflows

See the [*nested
geometries*](https://sysbiolab.github.io/RGraphSpace/articles/nested-geometries.md)
tutorial for a real case: a gigapixel-scale Xenium image, read at a
chosen pyramid level as a lazy `SpatRaster`, used as the background for
cell and nucleus geometries.

## Session information

    #> R version 4.6.2 (2026-10-29)
    #> Platform: x86_64-pc-linux-gnu
    #> Running under: Ubuntu 24.04.5 LTS
    #> 
    #> Matrix products: default
    #> BLAS:   /usr/lib/x86_64-linux-gnu/openblas-pthread/libblas.so.3 
    #> LAPACK: /usr/lib/x86_64-linux-gnu/openblas-pthread/libopenblasp-r0.3.26.so;  LAPACK version 3.12.0
    #> 
    #> locale:
    #>  [1] LC_CTYPE=en_US.UTF-8       LC_NUMERIC=C              
    #>  [3] LC_TIME=en_US.UTF-8        LC_COLLATE=en_US.UTF-8    
    #>  [5] LC_MONETARY=en_US.UTF-8    LC_MESSAGES=en_US.UTF-8   
    #>  [7] LC_PAPER=en_US.UTF-8       LC_NAME=C                 
    #>  [9] LC_ADDRESS=C               LC_TELEPHONE=C            
    #> [11] LC_MEASUREMENT=en_US.UTF-8 LC_IDENTIFICATION=C       
    #> 
    #> time zone: America/Sao_Paulo
    #> tzcode source: system (glibc)
    #> 
    #> attached base packages:
    #> [1] stats     graphics  grDevices utils     datasets  methods   base     
    #> 
    #> other attached packages:
    #> [1] patchwork_1.3.2        terra_1.9-60           igraph_2.3.4          
    #> [4] RGraphSpace_1.5.9.9000 ggplot2_4.0.5         
    #> 
    #> loaded via a namespace (and not attached):
    #>  [1] sass_0.5.0         generics_0.1.4     tidyr_1.3.2        class_7.3-24      
    #>  [5] KernSmooth_2.23-27 lattice_0.23-1     digest_0.6.39      magrittr_2.0.5    
    #>  [9] evaluate_1.0.5     grid_4.6.2         RColorBrewer_1.1-3 fastmap_1.2.0     
    #> [13] jsonlite_2.0.0     Matrix_1.7-6       e1071_1.7-17       ggrastr_1.0.3     
    #> [17] DBI_1.4.0          purrr_1.2.2        scales_1.4.0       codetools_0.2-20  
    #> [21] textshaping_1.1.0  jquerylib_0.1.4    cli_3.6.6          rlang_1.3.0       
    #> [25] units_1.0-1        tidygraph_1.3.1    withr_3.0.3        cachem_1.1.0      
    #> [29] yaml_2.3.12        otel_0.3.0         ggbeeswarm_0.7.3   tools_4.6.2       
    #> [33] dplyr_1.2.1        vctrs_0.7.4        R6_2.6.1           proxy_0.4-29      
    #> [37] classInt_0.4-11    lifecycle_1.0.5    fs_2.1.0           htmlwidgets_1.6.4 
    #> [41] vipor_0.4.7        ragg_1.6.0         pkgconfig_2.0.3    beeswarm_0.4.0    
    #> [45] desc_1.4.3         pkgdown_2.2.1      pillar_1.11.1      bslib_0.12.0      
    #> [49] gtable_0.3.6       Rcpp_1.1.2         glue_1.8.1         sf_1.1-4          
    #> [53] systemfonts_1.3.6  xfun_0.63          tibble_3.3.1       tidyselect_1.2.1  
    #> [57] rstudioapi_0.19.0  knitr_1.52         dichromat_2.0-1    farver_2.1.2      
    #> [61] htmltools_0.5.9    rmarkdown_2.32     compiler_4.6.2     S7_1.0.1
