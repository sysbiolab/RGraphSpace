# Working with Nested Geometries and High-Resolution Images

**Packages**: RGraphSpace 1.5.9.9000; RGraphSpaceExperiment 0.1.4

\

## Overview

This tutorial demonstrates how *RGraphSpaceExperiment* and *RGraphSpace*
work with nested geometries and high-resolution images. We will use data
from the same study on human colorectal cancer (CRC) tissue featured in
our
[*spatial-segmentation2*](https://sysbiolab.github.io/RGraphSpace/articles/spatial-segmentation2.md)
vignette, but from the Xenium In Situ dataset (Oliveira et al. 2025).
Although this dataset targets a focused panel of ~420 genes (541 total
features, including controls), it provides higher-resolution single-cell
boundaries for mapping subcellular localization. To handle the large
tissue image, *RGraphSpace* stores it as a lazy `SpatRaster` object and
renders only the region under view, keeping memory manageable even for
multi-gigapixel images. The analysis uses a `GraphSpaceExperiment`, an
extension of the `SingleCellExperiment` class whose cells are the nodes
of a graph in space.

## Before you start

This vignette assumes familiarity with
[*SpatialExperiment*](https://www.bioconductor.org/packages/SpatialExperiment/)
(Righelli et al. 2022), particularly for handling Xenium spatial
transcriptomics data.

![](data:image/svg+xml;base64,PHN2ZyBhcmlhLWhpZGRlbj0idHJ1ZSIgcm9sZT0iaW1nIiB2aWV3Ym94PSIwIDAgNTEyIDUxMiIgc3R5bGU9ImhlaWdodDoxZW07d2lkdGg6MWVtO3ZlcnRpY2FsLWFsaWduOi0wLjEyNWVtO21hcmdpbi1sZWZ0OmF1dG87bWFyZ2luLXJpZ2h0OmF1dG87Zm9udC1zaXplOmluaGVyaXQ7ZmlsbDpvcmFuZ2U7b3ZlcmZsb3c6dmlzaWJsZTtwb3NpdGlvbjpyZWxhdGl2ZTsiPjxwYXRoIGQ9Ik0yNTYgMzJjMTQuMiAwIDI3LjMgNy41IDM0LjUgMTkuOGwyMTYgMzY4YzcuMyAxMi40IDcuMyAyNy43IC4yIDQwLjFTNDg2LjMgNDgwIDQ3MiA0ODBINDBjLTE0LjMgMC0yNy42LTcuNy0zNC43LTIwLjFzLTctMjcuOCAuMi00MC4xbDIxNi0zNjhDMjI4LjcgMzkuNSAyNDEuOCAzMiAyNTYgMzJ6bTAgMTI4Yy0xMy4zIDAtMjQgMTAuNy0yNCAyNFYyOTZjMCAxMy4zIDEwLjcgMjQgMjQgMjRzMjQtMTAuNyAyNC0yNFYxODRjMC0xMy4zLTEwLjctMjQtMjQtMjR6bTMyIDIyNGEzMiAzMiAwIDEgMCAtNjQgMCAzMiAzMiAwIDEgMCA2NCAweiIgLz48L3N2Zz4=)**Note:**
If you are new to *SpatialExperiment*, we recommend reviewing the OSTA’s
[Xenium
Workflow](https://bioconductor.org/books/release/OSTA/pages/img-workflow-xenium.html)
before proceeding.

**Computational requirements:**

- Hardware: Workstation with RAM ≥ 32 GB (≥ 64 GB for higher-resolution
  image levels)

- Software:

  - R (≥4.5); RStudio recommended
  - Java, used by *SpatialFeatureExperiment* to read the OME-TIFF image

## Required packages

![](data:image/svg+xml;base64,PHN2ZyBhcmlhLWhpZGRlbj0idHJ1ZSIgcm9sZT0iaW1nIiB2aWV3Ym94PSIwIDAgNTEyIDUxMiIgc3R5bGU9ImhlaWdodDoxZW07d2lkdGg6MWVtO3ZlcnRpY2FsLWFsaWduOi0wLjEyNWVtO21hcmdpbi1sZWZ0OmF1dG87bWFyZ2luLXJpZ2h0OmF1dG87Zm9udC1zaXplOmluaGVyaXQ7ZmlsbDpvcmFuZ2U7b3ZlcmZsb3c6dmlzaWJsZTtwb3NpdGlvbjpyZWxhdGl2ZTsiPjxwYXRoIGQ9Ik0yNTYgMzJjMTQuMiAwIDI3LjMgNy41IDM0LjUgMTkuOGwyMTYgMzY4YzcuMyAxMi40IDcuMyAyNy43IC4yIDQwLjFTNDg2LjMgNDgwIDQ3MiA0ODBINDBjLTE0LjMgMC0yNy42LTcuNy0zNC43LTIwLjFzLTctMjcuOCAuMi00MC4xbDIxNi0zNjhDMjI4LjcgMzkuNSAyNDEuOCAzMiAyNTYgMzJ6bTAgMTI4Yy0xMy4zIDAtMjQgMTAuNy0yNCAyNFYyOTZjMCAxMy4zIDEwLjcgMjQgMjQgMjRzMjQtMTAuNyAyNC0yNFYxODRjMC0xMy4zLTEwLjctMjQtMjQtMjR6bTMyIDIyNGEzMiAzMiAwIDEgMCAtNjQgMCAzMiAzMiAwIDEgMCA2NCAweiIgLz48L3N2Zz4=)
Before proceeding, ensure that all packages described in the
[*installation
instructions*](https://sysbiolab.github.io/RGraphSpace/articles/install.md)
are installed.

``` r

# Check versions
if (packageVersion("RGraphSpace") < "1.5.9.9000"){
  message("Need to update 'RGraphSpace' for this vignette")
  remotes::install_github("sysbiolab/RGraphSpace")
}
if (!requireNamespace("RGraphSpaceExperiment", quietly = TRUE)){
  remotes::install_github("sysbiolab/RGraphSpaceExperiment")
}
if (packageVersion("RGraphSpaceExperiment") < "0.1.4"){
  message("Need to update 'RGraphSpaceExperiment' for this vignette")
  remotes::install_github("sysbiolab/RGraphSpaceExperiment")
}
```

## Setting input data

``` r

# Load packages
library("RGraphSpaceExperiment")
library("SpatialFeatureExperiment")
library("sf")
library("terra")
library("patchwork")
```

### Download the dataset

The **Xenium In Situ, Sample P2 CRC** dataset (Oliveira et al. 2025) is
available from the [10x
Genomics](https://www.10xgenomics.com/platforms/visium/product-family/dataset-human-crc)
repository. The repository provides a batch download option from the
terminal, using `wget` or `curl`; the `wget` command is reproduced
below, selecting the relevant files for this tutorial.

``` bash
# Download output files in a 'localdir' directory
wget https://cf.10xgenomics.com/samples/xenium/2.0.0/Xenium_V1_Human_Colon_Cancer_P2_CRC_Add_on_FFPE/Xenium_V1_Human_Colon_Cancer_P2_CRC_Add_on_FFPE_outs.zip

# Extract the outputs
unzip Xenium_V1_Human_Colon_Cancer_P2_CRC_Add_on_FFPE_outs.zip
```

### Loading with *SpatialFeatureExperiment*

We load the dataset with
[`readXenium()`](https://pachterlab.github.io/SpatialFeatureExperiment/reference/readXenium.html),
importing both the cell and nucleus segmentations, and assign unique
gene symbols to the row names.

``` r

# Set path to data directory
localdir <- "path/to/data/directory"

# Load data from 'localdir'
sfe <- readXenium(localdir, flip = "none")

# Assign unique symbols to rownames
rownames(sfe) <-  make.unique(rowData(sfe)$Symbol)
```

## Creating a *GraphSpaceExperiment* object

Create a `GraphSpaceExperiment` from the `SpatialFeatureExperiment`. The
object keeps the Bioconductor data (assays,
[`colData()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html))
and adds the spatial graph used by *RGraphSpace*: each cell becomes a
node, and the cell and nucleus outlines become part of the graph. The
tissue image and the molecules are also added from the Xenium output
folder, and are kept on disk.

``` r

# Create a GraphSpaceExperiment from the SpatialFeatureExperiment
gse <- GraphSpaceExperiment(sfe, image_level = 4)
```

The Xenium image is a four-channel fluorescence stack, where each
channel captures a different aspect of tissue morphology: DAPI (nuclei),
membrane markers (cell boundaries), 18S rRNA (cytoplasm), and
αSMA/Vimentin (stroma). It is stored as an OME-TIFF pyramid, with the
same image at several resolutions.
[`GraphSpaceExperiment()`](https://rdrr.io/pkg/RGraphSpaceExperiment/man/GraphSpaceExperiment.html)
reads one level of it (`image_level`) and keeps it on disk as a
*SpatRaster* object, which lets us combine channels into a false-color
RGB image.

``` r

# Xenium 'morphology_focus' is a 4-channel fluorescence image:
# [[1]] DAPI                         (nuclei)
# [[2]] ATP1A1 / E-Cadherin / CD45   (cell boundaries)
# [[3]] 18S rRNA                     (cytoplasm)
# [[4]] alphaSMA / Vimentin          (stroma)

# The downloaded image is an OME-TIFF pyramid consisting of four 
# files, each containing multiple resolution levels
bfi <- SpatialExperiment::getImg(sfe, 
  image_id = "morphology_focus")

# Check resolution levels: 
# Smaller index = finer resolution (1L = full, 4L = coarse)
RBioFormats::read.metadata(imgSource(bfi))
#> series res sizeX sizeY sizeC sizeZ sizeT total
#> 1      1   31395 34224 4     1     1     4    
#> 1      2   15697 17112 4     1     1     4    
#> 1      3   7848  8556  4     1     1     4    
#> 1      4   3924  4278  4     1     1     4 
#> ...

# Data kept on disk, read when needed: the image, molecules and assays
gs_on_disk(gse)
#>  image   molecules    assays
#>   TRUE        TRUE      TRUE 

# The level read by GraphSpaceExperiment(): a SpatRaster on disk
r_spat <- gs_image(gse, raw = TRUE)
r_spat
#> class       : SpatRaster
#> size        : 4278, 3924, 4  (nrow, ncol, nlyr)
#> resolution  : 1.7, 1.7  (x, y)
#> extent      : 0, 6670.8, 0, 7272.6  (xmin, xmax, ymin, ymax)
#> coord. ref. : 
#> source      : morphology_focus_0000_res4.tiff
#> names       : lyr.1, lyr.2, lyr.3, lyr.4
#> min values  :     0,     0,     0,     0
#> max values  :  5264, 10819, 10745,  9458

# Quick visual check, rotated 90° clockwise.
# We down-sample BEFORE rotating: transforming the full-resolution 
# raster can cause a crash or memory overflow.
r_small <- terra::spatSample(r_spat, size = 4e5, 
  method = "regular", as.raster = TRUE)
terra::plotRGB(terra::trans(terra::flip(r_small, "vertical")),
  r = 3, g = 2, b = 1, stretch = "lin")
```

For this RGB image we set the fluorescence channels to show ‘cytoplasm’
in red, ‘cell boundaries’ in green, and ‘nuclei’ in blue.

![](figs_dev/spe2_main.png)

### Scale factor

Unlike datasets with pre-aligned image and coordinates, the tissue image
of this Xenium dataset comes in pixels at several resolutions (the
pyramid levels shown above), while the node coordinates are in
micrometers.
[`GraphSpaceExperiment()`](https://rdrr.io/pkg/RGraphSpaceExperiment/man/GraphSpaceExperiment.html)
sets the scale factor from the extracted level: the image keeps its
physical extent, so the size of a pixel in micrometers is known; two
alternative derivations are shown in [other scale factor
options](#supp-scale-factor).

``` r

# Scale factor: image pixels per coordinate unit (micrometers), 
# set by GraphSpaceExperiment() from the image resolution
gs_scale_factor(gse)
#> [1] 0.5882353

# The same, from the pixel size in micrometers
1 / terra::xres(r_spat)
#> [1] 0.5882353
```

### Physical unit

The physical unit refers to the raw coordinates. Xenium coordinates are
already provided in micrometers ([Xenium output
documentation](https://www.10xgenomics.com/support/software/xenium-onboard-analysis/1.9/analysis/outputs/xoa-output-understanding-outputs)).
The unit is kept through normalization, cropping and other
transformations, and scale bars follow them.

``` r

# For this dataset, one coordinate unit is one micrometer
gs_coords_unit(gse)
#> um 
#>  1 
```

See [defining coordinate
units](https://sysbiolab.github.io/RGraphSpace/articles/physical-scales.html#defining-coordinate-units)
for the general rule.

## Normalize node and geometry coordinates

Next, we examine the spatial boundaries of the nodes relative to the
image. The node coordinates fall within the image dimensions.

``` r

gse
#> class: GraphSpaceExperiment 
#> dim: 541 340837 
#> metadata(1): Samples
#> assays(1): counts
#> rownames(541): ABCC8 ACP5 ... UnassignedCodeword_0330 UnassignedCodeword_0338
#> rowData names(3): ID Symbol Type
#> colnames(340837): aaaadaba-1 aaaadgga-1 ... oikdmkkf-1 oikeebja-1
#> colData names(9): transcript_counts control_probe_counts ... nucleus_area sample_id
#> reducedDimNames(0):
#> mainExpName: NULL
#> altExpNames(0):
#> molecules: on disk (transcripts.parquet)
#> + graph: 340837 nodes, 0 edges, undirected
#> + node attributes(4): x y nodeLabel nodeSize
#> + geometries(2): cellSeg nucSeg
#> + feature source: counts
#> + node spatial boundaries: raw graph
#> | x: [12, 3915] (cols)
#> | y: [11, 4277] (rows)
#> + image spatial boundaries: raw image
#> | x: [1, 3924] (cols)
#> | y: [1, 4278] (rows)
#> + image origin: (-0.85, -0.85)
#> + scale factor: 0.5882
#> + coordinate unit: 1 um
```

We normalize the node coordinates to the image space, with
`norm.geometry = TRUE` so the cell and nucleus polygons are normalized
alongside the nodes. We then rotate the object to match the orientation
of the tissue image shown above.

``` r

# Normalize node coordinates to the image space
# -- this may take a few secs due to the large number of geometries!
gse <- normalizeGraphSpace(gse, mar = 0, norm.geometry = TRUE)

# Rotate to match the tissue image orientation shown above
gse <- rotateGraphSpace(gse, clockwise = TRUE)
```

## Spatial feature visualization

``` r

# Inspect the data range
# log2(range(counts(gse)) + 1)

# Set color palette and data range for use across plots
cpal <- hcl.colors(100, palette = "Spectral", rev = TRUE)
data_range <- c(0, 7)

# Set a reusable theme
my_theme <- theme_gspace_coords(theme = "th3", is_norm = TRUE, 
  xlab = "Tissue coordinates 1", ylab = "Tissue coordinates 2")
```

We now plot the full coordinate space with nodes colored by *PIGR*
expression over the tissue image, and cells showing no expression made
transparent. A box marks a region of interest to crop next. For this
wide view, we set the background image to one channel, with ‘cytoplasm’
in blue.

``` r

# Plot node-level PIGR expression over the tissue image; 
# a box marks the region of interest
p <- ggplot(gse) + 
  annotation_gspace_image(gse, rgb_channels = c(NA, NA, 3)) + 
  geom_nodespace(mapping = aes(colour = log2(PIGR + 1), 
    alpha = as.numeric(PIGR > 0)  ), size = 0.3, pch = 19) +
  scale_colour_continuous(palette = cpal, limits = data_range) +
  scale_alpha_identity() + my_theme +
  annotation_gspace_scalebar(colour = "white") +
  annotate("rect", 
    xmin = 0.5, xmax = 0.8, 
    ymin = 0.3, ymax = 0.65, 
    colour = "white", fill = NA, 
    lty = "21", lwd = 1)

p
```

![](figs_dev/spe2_seg1.png)

As we crop into smaller regions, *RGraphSpace* re-renders the viewed
window into a display canvas whose resolution is capped by `maxpixels`.
Because this fixed pixel budget now covers a smaller area, zooming in
yields progressively finer detail. The default works well in most cases.

``` r

# Current pixel budget for the display canvas (adjustable if needed)
gs_image_maxpixels(gse)
#> [1] 4e+06

# Crop to the marked region and re-normalize coordinates to the new space
gse_crop1 <- cropGraphSpace(gse, 
  xmin = 0.5, xmax = 0.8, 
  ymin = 0.3, ymax = 0.65)
gse_crop1 <- normalizeGraphSpace(gse_crop1, 
  mar = 0, norm.geometry = TRUE)
gse_crop1 <- rotateGraphSpace(gse_crop1, 
  clockwise = TRUE)
```

Zooming further, a second box outlines a smaller region for a closer
view.

``` r

# Plot the cropped region; a second box marks the next crop
p <- ggplot(gse_crop1) + 
  annotation_gspace_image(gse_crop1, rgb_channels = c(NA, NA, 3)) + 
  geom_nodespace(mapping = aes(colour = log2(PIGR + 1), 
    alpha = as.numeric(PIGR > 0)), size = 0.7, pch = 19) +
  scale_colour_continuous(palette = cpal, limits = data_range) +
  scale_alpha_identity() + my_theme +
  annotation_gspace_scalebar(box = TRUE, 
    position = "topright") +
  annotate("rect", 
    xmin = 0.2, xmax = 0.5, 
    ymin = 0.6, ymax = 0.9, 
    fill = NA, colour = "white", 
    lty = "21", lwd = 1)

p
```

![](figs_dev/spe2_seg2.png)

Crop to this smaller region.

``` r

# Crop to the smaller region and re-normalize coordinates
gse_crop2 <- cropGraphSpace(gse_crop1, 
  xmin = 0.2, xmax = 0.5, 
  ymin = 0.6, ymax = 0.9)
gse_crop2 <- normalizeGraphSpace(gse_crop2, 
  mar = 0, norm.geometry = TRUE)
gse_crop2 <- rotateGraphSpace(gse_crop2, 
  clockwise = TRUE)
```

At this resolution, the real cell segmentation boundaries can be drawn
side-by-side with the corresponding tissue image, alongside the node
centroids. In this plot, we can observe the high-definition tissue image
on the left and its correct alignment with cell segmentation on the
right. The RGB image features ‘cytoplasm’ in red, ‘cell boundaries’ in
green, and ‘nuclei’ in blue.

``` r

p1 <- ggplot(gse_crop2) + 
  annotation_gspace_image(gse_crop2, rgb_channels = c(3, 2, 1)) + 
  annotation_gspace_scalebar(box = TRUE, 
    position = "topright") + my_theme

p2 <- ggplot(gse_crop2) + 
  geom_sf( aes(geometry = cellSeg, fill = log2(PIGR + 1) ), 
    colour = adjustcolor("white", 1)) +
  geom_nodespace(colour = "black", size = 0.1, pch = 19) +
  scale_fill_continuous(palette = cpal, limits = data_range) +
  annotation_gspace_scalebar(box = TRUE, 
    position = "topright") + my_theme + 
  annotate("rect", 
    xmin = 0.2, xmax = 0.7, 
    ymin = 0.2, ymax = 0.7, 
    fill = NA, colour = "red4", 
    lty = "21", lwd = 1) 

p1 + p2
```

![](figs_dev/spe2_seg3.png)

``` r

# Crop to the region marked in red and re-normalize coordinates
gse_crop3 <- cropGraphSpace(gse_crop2, 
  xmin = 0.2, xmax = 0.7, 
  ymin = 0.2, ymax = 0.7)

# Increase image resolution by reading
# another level of the OME-TIFF pyramid
gse_crop3 <- switchImageLevel(gse_crop3, level = 1)
#> Reading pyramid level 1 (2166 x 2165 pixels, 4 channel(s))...

# Re-normalize
gse_crop3 <- normalizeGraphSpace(gse_crop3, 
  mar = 0, norm.geometry = TRUE)
gse_crop3 <- rotateGraphSpace(gse_crop3, 
  clockwise = TRUE)
```

Finally, we reach a zoom level that allows us to examine subcellular
structures (left), with cell and nucleus segmentations overlaid as
nested geometries (right). The cell geometries are filled according to
*PIGR* expression levels, while the nucleus outlines are shown in
semi-transparent black.

``` r

p1 <- ggplot(gse_crop3) + 
  annotation_gspace_image(gse_crop3, rgb_channels = c(3, 2, 1)) + 
  annotation_gspace_scalebar(box = TRUE, 
    position = "topright") + my_theme

p2 <- ggplot(gse_crop3) + 
  geom_sf( aes(geometry = cellSeg, 
    fill = log2(PIGR + 1) ), colour = "white") +
  geom_sf( aes(geometry = nucSeg), 
    fill = adjustcolor("black", 0.5), colour = NA) +
  scale_fill_continuous(palette = cpal, limits = data_range) + 
  annotation_gspace_scalebar(position = "topright", 
    box = element_rect(fill = "white")) + my_theme

p1 + p2
```

![](figs_dev/spe2_seg4.png)

## Downstream graph manipulation

The following code selects the five cells with the highest expression of
the *PIGR* gene, adds arbitrary directed edges connecting them, and
renders the resulting subgraph as an additional layer on top of the
original visualization.

``` r

# Subgraph containing the 5 cells with the highest PIGR expression
subg_crop3 <- gse_crop3 |> 
  gs_subset_nodes(order(-PIGR)[1:5]) 
```

``` r

# Create directed edges from the highest-ranked cell to all others
edges <- data.frame(
  from = gs_nodes(subg_crop3)$name[1], 
  to = gs_nodes(subg_crop3)$name[-1], 
  arrowType = 1)

# Add the edges to GraphSpace
subg_crop3 <- gs_set_edges(subg_crop3, value = edges, 
  directed = TRUE)
```

``` r

# Add the subgraph as a new layer with its own graphical representation
p <- ggplot(gse_crop3) + 
  geom_sf(aes(geometry = cellSeg,
    fill = log2(PIGR + 1) ), colour = "white") +
  geom_sf(aes(geometry = nucSeg), alpha = 0.1,
    fill = adjustcolor("black", 0.5), colour = NA) +
  geom_edgespace(data = subg_crop3, colour = "black", 
    curve = 0.3, lwd = 0.8, lty = "21", arrow_size = 1) +
  scale_fill_continuous(palette = adjustcolor(cpal, 0.5), 
    limits = data_range) +
  annotation_gspace_scalebar(box = TRUE, 
    position = "topright") + my_theme

p
```

![](figs_dev/spe2_seg5.png)

This deliberately naive example illustrates one possible approach to
downstream graph manipulation. The edges have no biological meaning and
are included solely to demonstrate how a graph can be modified at this
later stage of the pipeline (see [*GraphSpace
accessors*](https://sysbiolab.github.io/RGraphSpace/articles/graphspace-accessors.md)
for an overview of the available graph transformations). For edges with
a biological meaning, inferred from cell-cell communication, see
[*spatial-roi-analysis*](https://sysbiolab.github.io/RGraphSpace/articles/spatial-roi-analysis.md).

## Save the region of interest

A cropped object still reads its image, molecules and assays from the
files of the full dataset.
[`gs_consolidate()`](https://sysbiolab.github.io/RGraphSpace/reference/gs_consolidate.md)
brings what the region needs into memory, so a saved file no longer
depends on those files. It is then saved with
[`saveGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/saveGraphSpace.md)
for downstream analysis and loaded with
[`readGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/saveGraphSpace.md).

``` r

gs_on_disk(gse_crop3)
#>  image   molecules    assays
#>  FALSE        TRUE     TRUE

# Make the region of interest independent of files on disk
gse_roi3 <- gs_consolidate(gse_crop3)

gs_on_disk(gse_roi3)
#>  image   molecules    assays
#>  FALSE       FALSE     FALSE

# Save the region of interest
saveGraphSpace(gse_roi3, file = "gse_roi3.rds")

# Read it back, e.g. in another session
gse_roi3 <- readGraphSpace("gse_roi3.rds")
```

### Molecules

The
[`GraphSpaceExperiment()`](https://rdrr.io/pkg/RGraphSpaceExperiment/man/GraphSpaceExperiment.html)
constructor added the Xenium molecules as a store: a reference to
`transcripts.parquet`, kept on disk.
[`gs_consolidate()`](https://sysbiolab.github.io/RGraphSpace/reference/gs_consolidate.md)
then brought the molecules of the region into memory, so `gse_roi3` now
holds them. We can use
[`moleculeData()`](https://rdrr.io/pkg/RGraphSpaceExperiment/man/moleculeData.html)
to access the molecules in the current view, with positions in the
normalized space of the nodes. We will use this molecule data in later
tutorials.

``` r

# Molecules in the current view: position, gene, cell and status
mol <- moleculeData(gse_roi3)
head(mol)
#>           x         y   gene       cell   status
#> 1 0.9701508 0.9947909 RNASE1 nlgkgmgm-1 assigned
#> 2 0.6789760 0.9932470  DEPP1 bjoigodo-1 assigned
#> 3 0.6422495 0.9884383  DEPP1 obnoccdd-1 assigned
#> 4 0.6752431 0.9865202  CRYAB bjoigodo-1 assigned
#> 5 0.6693554 0.9865342  TRBC2 bjoigodo-1 assigned
#> 6 0.6728320 0.9822485  MMP12 bjoigodo-1 assigned

# Molecules in a cell and outside any cell
table(mol$status)
#> assigned   no_cell
#>   244726     55882
```

## Other scale factor options

The scale factor (see [scale factor](#scale-factor)) can also be derived
in two other ways, which give the same value.

**From the Xenium manifest**: the `experiment.xenium` file records the
pixel size of the full-resolution image; each pyramid level halves the
resolution, doubling the pixel size.

``` r

# Extract the experiment manifest
xe_manifest <- jsonlite::fromJSON(file.path(localdir, "experiment.xenium"))

# Check the image pixel size (full resolution, in micrometers)
xe_manifest$pixel_size
#> [1] 0.2125

# Set the pyramid level read by GraphSpaceExperiment()
level <- 4

# Pixel size at that level, in micrometers
um_per_px <- xe_manifest$pixel_size * 2^(level - 1)

# Pixels per micrometer
px_per_um <- 1 / um_per_px
px_per_um
#> [1] 0.5882353
```

**From the image area**: the image area can be measured in two ways, in
square micrometers from the image’s physical extent, and in pixels from
its dimensions. Their ratio is the number of pixels per square
micrometer, so its square root gives the number of pixels per
micrometer.

``` r

# Image area in square micrometers, from the physical extent
e <- terra::ext(r_spat)
area_um2 <- (e$xmax - e$xmin) * (e$ymax - e$ymin)

# Image area in pixels, from the dimensions (rows x columns)
d <- dim(r_spat)
area_px <- d[1] * d[2]

# Pixels per micrometer: square root of pixels per square micrometer
px_per_um <- sqrt(area_px / area_um2)
px_per_um
#> [1] 0.5882353
```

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
    #> [1] patchwork_1.3.2                 sf_1.1-4                       
    #> [3] SpatialFeatureExperiment_1.15.1 RGraphSpaceExperiment_0.1.4    
    #> [5] terra_1.9-60                    RGraphSpace_1.5.9.9000         
    #> [7] ggplot2_4.0.5                  
    #> 
    #> loaded via a namespace (and not attached):
    #>   [1] RColorBrewer_1.1-3          rstudioapi_0.19.0          
    #>   [3] jsonlite_2.0.0              wk_0.9.5                   
    #>   [5] magrittr_2.0.5              TH.data_1.1-5              
    #>   [7] ggbeeswarm_0.7.3            magick_2.9.1               
    #>   [9] farver_2.1.2                rmarkdown_2.32             
    #>  [11] fs_2.1.0                    ragg_1.6.0                 
    #>  [13] vctrs_0.7.4                 spdep_1.4-3                
    #>  [15] DelayedMatrixStats_1.36.0   RCurl_1.98-1.20            
    #>  [17] htmltools_0.5.9             S4Arrays_1.14.0            
    #>  [19] BiocNeighbors_2.8.0         Rhdf5lib_2.2.0             
    #>  [21] s2_1.1.13                   SparseArray_1.14.0         
    #>  [23] rhdf5_2.58.1                LearnBayes_2.15.2          
    #>  [25] sass_0.5.0                  spData_2.3.5               
    #>  [27] KernSmooth_2.23-27          bslib_0.12.0               
    #>  [29] htmlwidgets_1.6.4           desc_1.4.3                 
    #>  [31] fontawesome_0.5.3           sandwich_3.1-3             
    #>  [33] zoo_1.9-1                   cachem_1.1.0               
    #>  [35] igraph_2.3.4                lifecycle_1.0.5            
    #>  [37] pkgconfig_2.0.3             Matrix_1.7-6               
    #>  [39] R6_2.6.1                    fastmap_1.2.0              
    #>  [41] MatrixGenerics_1.26.0       digest_0.6.39              
    #>  [43] S4Vectors_0.52.1            dqrng_0.4.1                
    #>  [45] textshaping_1.1.0           GenomicRanges_1.66.0       
    #>  [47] beachmat_2.30.0             spatialreg_1.4-3           
    #>  [49] abind_1.4-8                 compiler_4.6.2             
    #>  [51] proxy_0.4-29                withr_3.0.3                
    #>  [53] backports_1.5.1             S7_1.0.1                   
    #>  [55] tiff_0.1-12                 BiocParallel_1.48.0        
    #>  [57] DBI_1.4.0                   HDF5Array_1.41.6           
    #>  [59] R.utils_2.13.0              MASS_7.3-66                
    #>  [61] DelayedArray_0.40.0         rjson_0.2.23               
    #>  [63] classInt_0.4-11             tools_4.6.2                
    #>  [65] units_1.0-1                 vipor_0.4.7                
    #>  [67] otel_0.3.0                  beeswarm_0.4.0             
    #>  [69] R.oo_1.27.1                 glue_1.8.1                 
    #>  [71] h5mread_1.5.7               nlme_3.1-172               
    #>  [73] EBImage_4.56.0              rhdf5filters_1.26.0        
    #>  [75] grid_4.6.2                  generics_0.1.4             
    #>  [77] gtable_0.3.6                R.methodsS3_1.8.2          
    #>  [79] class_7.3-24                tidyr_1.3.2                
    #>  [81] data.table_1.18.6.1         tidygraph_1.3.1            
    #>  [83] sp_2.2-4                    XVector_0.54.0             
    #>  [85] BiocGenerics_0.60.1         pillar_1.11.1              
    #>  [87] limma_4.0.0                 splines_4.6.2              
    #>  [89] dplyr_1.2.1                 lattice_0.23-1             
    #>  [91] survival_3.8-13             deldir_2.0-4               
    #>  [93] tidyselect_1.2.1            SingleCellExperiment_1.36.0
    #>  [95] locfit_1.5-9.12             scuttle_1.24.0             
    #>  [97] sfheaders_0.4.5             knitr_1.52                 
    #>  [99] IRanges_2.48.0              Seqinfo_1.4.0              
    #> [101] edgeR_5.0.0                 SummarizedExperiment_1.44.0
    #> [103] stats4_4.6.2                xfun_0.63                  
    #> [105] Biobase_2.74.1              statmod_1.5.2              
    #> [107] DropletUtils_1.34.0         matrixStats_1.5.0          
    #> [109] fftwtools_0.9-11            yaml_2.3.12                
    #> [111] boot_1.3-32                 evaluate_1.0.5             
    #> [113] codetools_0.2-20            tibble_3.3.1               
    #> [115] cli_3.6.6                   systemfonts_1.3.6          
    #> [117] jquerylib_0.1.4             dichromat_2.0-1            
    #> [119] Rcpp_1.1.2                  zeallot_0.2.0              
    #> [121] coda_0.19-4.1               png_0.1-9                  
    #> [123] ggrastr_1.0.3               parallel_4.6.2             
    #> [125] pkgdown_2.2.1               jpeg_0.1-11                
    #> [127] marginaleffects_1.0.0       sparseMatrixStats_1.26.0   
    #> [129] bitops_1.1-0                SpatialExperiment_1.24.0   
    #> [131] mvtnorm_1.5-0               scales_1.4.0               
    #> [133] e1071_1.7-17                purrr_1.2.2                
    #> [135] rlang_1.3.0                 multcomp_1.4-32

## References

Oliveira, MF, JP Romero, M Chung, et al. 2025. “High-Definition Spatial
Transcriptomic Profiling of Immune Cell Populations in Colorectal
Cancer.” *Nature Genetics* 57 (6): 1512–23.
<https://doi.org/10.1038/s41588-025-02193-3>.

Righelli, Dario, Lukas M. Weber, Helena L. Crowell, et al. 2022.
“SpatialExperiment: Infrastructure for Spatially-Resolved
Transcriptomics Data in r Using Bioconductor.” *Bioinformatics* 38 (11):
–3. https://doi.org/<https://doi.org/10.1093/bioinformatics/btac299>.
