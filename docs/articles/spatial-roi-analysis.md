# Downstream analysis of a spatial region of interest

**Packages**: RGraphSpace 1.5.8.1; RGraphSpaceExperiment 0.1.0\

## Overview

This vignette continues from [Spatial-segmented data with
SpatialExperiment and
RGraphSpace](https://sysbiolab.github.io/RGraphSpace/articles/spatial-segmentation2.md),
which ends by saving a region of interest (ROI) of a Visium HD spatial
gene expression dataset from formalin-fixed paraffin-embedded (FFPE)
human colorectal cancer (CRC) tissue (Oliveira et al. 2025). Here, we
start with a pre-extracted ROI enriched in tumor cells, provided as a
ready-to-use `GraphSpaceExperiment`, and infer cell-cell communication
within the region with *COMMOT* and the *CellChatDB* ligand-receptor
database. The inferred signals are stored back in the object as directed
edges between cells, which can be drawn over the tissue, counted and
filtered like any graph. Because the object is both a
`SingleCellExperiment` and a `GraphSpaceInterface` (the class behind the
*RGraphSpace* methods), the same data feed Bioconductor tools and
*ggplot2* plots, with no conversion between them.

## Before you start

This vignette assumes familiarity with the [previous
vignette](https://sysbiolab.github.io/RGraphSpace/articles/spatial-segmentation2.md),
where the dataset was prepared: the tissue image, scale factor, physical
unit and cell outlines were set, and the region was selected by
cropping. Familiarity with
[*SpatialExperiment*](https://www.bioconductor.org/packages/SpatialExperiment/)
(Righelli et al. 2022) is also assumed.

**Computational requirements:**

- Hardware: Desktop or laptop with RAM \>= 16 GB

- Software:

  - R (\>= 4.5); RStudio recommended
  - Python 3.10, for the cell-cell communication analysis (installed
    from R, see below)

## Required packages

![](data:image/svg+xml;base64,PHN2ZyBhcmlhLWhpZGRlbj0idHJ1ZSIgcm9sZT0iaW1nIiB2aWV3Ym94PSIwIDAgNTEyIDUxMiIgc3R5bGU9ImhlaWdodDoxZW07d2lkdGg6MWVtO3ZlcnRpY2FsLWFsaWduOi0wLjEyNWVtO21hcmdpbi1sZWZ0OmF1dG87bWFyZ2luLXJpZ2h0OmF1dG87Zm9udC1zaXplOmluaGVyaXQ7ZmlsbDpvcmFuZ2U7b3ZlcmZsb3c6dmlzaWJsZTtwb3NpdGlvbjpyZWxhdGl2ZTsiPjxwYXRoIGQ9Ik0yNTYgMzJjMTQuMiAwIDI3LjMgNy41IDM0LjUgMTkuOGwyMTYgMzY4YzcuMyAxMi40IDcuMyAyNy43IC4yIDQwLjFTNDg2LjMgNDgwIDQ3MiA0ODBINDBjLTE0LjMgMC0yNy42LTcuNy0zNC43LTIwLjFzLTctMjcuOCAuMi00MC4xbDIxNi0zNjhDMjI4LjcgMzkuNSAyNDEuOCAzMiAyNTYgMzJ6bTAgMTI4Yy0xMy4zIDAtMjQgMTAuNy0yNCAyNFYyOTZjMCAxMy4zIDEwLjcgMjQgMjQgMjRzMjQtMTAuNyAyNC0yNFYxODRjMC0xMy4zLTEwLjctMjQtMjQtMjR6bTMyIDIyNGEzMiAzMiAwIDEgMCAtNjQgMCAzMiAzMiAwIDEgMCA2NCAweiIgLz48L3N2Zz4=)
Before proceeding, ensure that all packages described in the
[*Installation
Instructions*](https://sysbiolab.github.io/RGraphSpace/articles/install.md)
are installed.

``` r

# Check versions
if (packageVersion("RGraphSpace") < "1.5.8"){
  message("Need to update 'RGraphSpace' for this vignette")
  remotes::install_github("sysbiolab/RGraphSpace")
}
if (!requireNamespace("RGraphSpaceExperiment", quietly = TRUE)){
  remotes::install_github("sysbiolab/RGraphSpaceExperiment")
}
```

## Setting input data

``` r

# Load packages
library("RGraphSpaceExperiment")
library("SpatialExperiment")
library("patchwork")
library("scater")
library("pheatmap")
```

### Loading the data

The ROI is available from the
[RGraphSpace-data](https://github.com/sysbiolab/RGraphSpace-data)
repository. The file holds `gse_roi2`, a `GraphSpaceExperiment` with its
assays, cell data, outlines, tissue image and coordinates, all aligned.

``` r

# Download the demonstration data
url <- paste0("https://github.com/sysbiolab/RGraphSpace-data/releases/download/",
  "v1/gs_spatial_roi2.RData")
f <- tempfile(fileext = ".RData")
download.file(url, f, mode = "wb")

# Load 'gse_roi2'
load(f)
```

``` r

gse_roi2
#> class: GraphSpaceExperiment 
#> dim: 18132 8771 
#> metadata(6): resouces spatialList ... scalefactors PCA
#> assays(2): counts logcounts
#> rownames(18132): SAMD11 NOC2L ... MT-ND6 MT-CYB
#> rowData names(3): ID Symbol Type
#> colnames(8771): cellid_000004100-1 cellid_000004316-1 ... cellid_000106479-1 cellid_000106522-1
#> colData names(5): map sample_id celltype celltype_detailed clusters
#> reducedDimNames(2): PCA UMAP
#> mainExpName: NULL
#> altExpNames(0):
#> + graph: 8771 nodes, 0 edges
#> + node attributes(4): x y nodeLabel nodeSize
#> + geometries(1): cellseg
#> + feature source: counts
#> + node spatial boundaries: normalized to image space
#> | x: [4511, 4807] -> [0, 1] (cols)
#> | y: [315, 611] -> [0, 1] (rows)
#> + image spatial boundaries: cropped to graph space
#> | x: [1, 6000] -> [1, 297] (cols)
#> | y: [1, 3886] -> [1, 297] (rows)
#> + scale factor: 0.07973
#> + coordinate unit: 0.2737 um
```

### Overview of cell types

The ROI covers about 1 × 1 mm of the tissue section described in the
[previous
vignette](https://sysbiolab.github.io/RGraphSpace/articles/spatial-segmentation2.md),
in an area enriched in tumor cells.

``` r

# Size of the ROI (width and height), in millimeters
gs_coords_extent(gse_roi2, unit = "mm")
#>    width   height
#> 1.019503 1.019503
```

We first plot the cells, each outline filled by its annotated cell type.

``` r

# Set a reusable theme
my_theme <- theme_gspace_coords(theme = "th3", is_norm = TRUE, 
  xlab = "Tissue coordinates 1", ylab = "Tissue coordinates 2")

# Set cell type colors
types <- c("Tumor", "Endothelial", "Fibroblast", "Myeloid", 
  "B cells", "T cells", "Intestinal Epithelial", "Smooth Muscle",
  "Neuronal", "Unassigned")
ct_pal <- c(palette.colors(9, "Paired"), "grey")
ct_pal <- setNames(ct_pal, types)
```

``` r

# Fill each segmented shape by cell type
p <- ggplot(gse_roi2) +
  geom_sf(aes(geometry = cellseg, fill = celltype), colour = "white") +
  geom_nodespace(colour = "grey50", size = 0.1, pch = 19) +
  scale_fill_manual(values = ct_pal, name = "Cell type") +
  annotation_gspace_scalebar(box = TRUE) +
  my_theme

p
```

![](figs_dev/gs_roi1.png)

## Cell-cell communication

Next, we infer cell-cell communication with *COMMOT* (Cang et al. 2023),
using ligand-receptor (LR) pairs from the *CellChatDB* database (Jin et
al. 2021). *COMMOT* uses collective optimal transport: each cell’s
ligand signal is distributed to nearby cells expressing the receptor,
within a set distance. *COMMOT* runs in Python, which we call from R
with *reticulate*; the `GraphSpaceExperiment` provides the
log-expression values and the cell coordinates in micrometers.

We will first set up Python and load the LR database, then select a
pathway and check that its genes are expressed in the ROI. After running
*COMMOT*, we will add the results to the object, as cell data and as
edges of the graph, then visualize them across cells, by cell type and
over the tissue.

``` r

# Load reticulate, the R <-> Python bridge
library("reticulate")
library("anndataR")

# Stop early if Python was already started in this session with another environment
if (py_available(initialize = FALSE)) {
  stop("Python is already running in this session. Restart R and run this chunk first.")
}
```

### Set up the Python environment

![](data:image/svg+xml;base64,PHN2ZyBhcmlhLWhpZGRlbj0idHJ1ZSIgcm9sZT0iaW1nIiB2aWV3Ym94PSIwIDAgNTEyIDUxMiIgc3R5bGU9ImhlaWdodDoxZW07d2lkdGg6MWVtO3ZlcnRpY2FsLWFsaWduOi0wLjEyNWVtO21hcmdpbi1sZWZ0OmF1dG87bWFyZ2luLXJpZ2h0OjAuNWVtO2ZvbnQtc2l6ZTppbmhlcml0O2ZpbGw6I2NjMDBmZmZmO292ZXJmbG93OnZpc2libGU7cG9zaXRpb246cmVsYXRpdmU7Ij48cGF0aCBkPSJNNDQ4IDEyOGwtMTc3LjYgMGMxIDUuMiAxLjYgMTAuNSAxLjYgMTZsMCAxNiAzMiAwIDE0NCAwYzguOCAwIDE2LTcuMiAxNi0xNnMtNy4yLTE2LTE2LTE2ek0yMjQgMTQ0YzAtMTcuNy0xNC4zLTMyLTMyLTMyYzAgMCAwIDAgMCAwbC0yNCAwYy02Ni4zIDAtMTIwIDUzLjctMTIwIDEyMGwwIDQ4YzAgNTIuNSAzMy43IDk3LjEgODAuNyAxMTMuNGMtLjUtMy4xLS43LTYuMi0uNy05LjRjMC0yMCA5LjItMzcuOSAyMy42LTQ5LjdjLTQuOS05LTcuNi0xOS40LTcuNi0zMC4zYzAtMTUuMSA1LjMtMjkgMTQtNDBjLTguOC0xMS0xNC0yNC45LTE0LTQwbDAtNDBjMC0xMy4zIDEwLjctMjQgMjQtMjRzMjQgMTAuNyAyNCAyNGwwIDQwYzAgOC44IDcuMiAxNiAxNiAxNnMxNi03LjIgMTYtMTZsMC00MCAwLTQwek0xOTIgNjRzMCAwIDAgMGMxOCAwIDM0LjYgNiA0OCAxNmwyMDggMGMzNS4zIDAgNjQgMjguNyA2NCA2NHMtMjguNyA2NC02NCA2NGwtODIgMGMxLjMgNS4xIDIgMTAuNSAyIDE2YzAgMjUuMy0xNC43IDQ3LjItMzYgNTcuNmMyLjYgNyA0IDE0LjUgNCAyMi40YzAgMjAtOS4yIDM3LjktMjMuNiA0OS43YzQuOSA5IDcuNiAxOS40IDcuNiAzMC4zYzAgMzUuMy0yOC43IDY0LTY0IDY0bC02NCAwLTI0IDBDNzUuMiA0NDggMCAzNzIuOCAwIDI4MGwwLTQ4QzAgMTM5LjIgNzUuMiA2NCAxNjggNjRsMjQgMHptNjQgMzM2YzguOCAwIDE2LTcuMiAxNi0xNnMtNy4yLTE2LTE2LTE2bC00OCAwLTE2IDBjLTguOCAwLTE2IDcuMi0xNiAxNnM3LjIgMTYgMTYgMTZsNjQgMHptMTYtMTc2YzAgNS41LS43IDEwLjktMiAxNmwyIDAgMzIgMGM4LjggMCAxNi03LjIgMTYtMTZzLTcuMi0xNi0xNi0xNmwtMzIgMCAwIDE2em0tMjQgNjRsLTQwIDBjLTguOCAwLTE2IDcuMi0xNiAxNnM3LjIgMTYgMTYgMTZsNDggMCAxNiAwYzguOCAwIDE2LTcuMiAxNi0xNnMtNy4yLTE2LTE2LTE2bC0yNCAweiIgLz48L3N2Zz4=)**Choose
one of the two options below.**

![](data:image/svg+xml;base64,PHN2ZyBhcmlhLWhpZGRlbj0idHJ1ZSIgcm9sZT0iaW1nIiB2aWV3Ym94PSIwIDAgNTc2IDUxMiIgc3R5bGU9ImhlaWdodDoxZW07d2lkdGg6MS4xMmVtO3ZlcnRpY2FsLWFsaWduOi0wLjEyNWVtO21hcmdpbi1sZWZ0OmF1dG87bWFyZ2luLXJpZ2h0OjAuNWVtO2ZvbnQtc2l6ZTppbmhlcml0O2ZpbGw6I2NjMDBmZmZmO292ZXJmbG93OnZpc2libGU7cG9zaXRpb246cmVsYXRpdmU7Ij48cGF0aCBkPSJNMjM0LjcgNDIuN0wxOTcgNTYuOGMtMyAxLjEtNSA0LTUgNy4yczIgNi4xIDUgNy4ybDM3LjcgMTQuMUwyNDguOCAxMjNjMS4xIDMgNCA1IDcuMiA1czYuMS0yIDcuMi01bDE0LjEtMzcuN0wzMTUgNzEuMmMzLTEuMSA1LTQgNS03LjJzLTItNi4xLTUtNy4yTDI3Ny4zIDQyLjcgMjYzLjIgNWMtMS4xLTMtNC01LTcuMi01cy02LjEgMi03LjIgNUwyMzQuNyA0Mi43ek00Ni4xIDM5NS40Yy0xOC43IDE4LjctMTguNyA0OS4xIDAgNjcuOWwzNC42IDM0LjZjMTguNyAxOC43IDQ5LjEgMTguNyA2Ny45IDBMNTI5LjkgMTE2LjVjMTguNy0xOC43IDE4LjctNDkuMSAwLTY3LjlMNDk1LjMgMTQuMWMtMTguNy0xOC43LTQ5LjEtMTguNy02Ny45IDBMNDYuMSAzOTUuNHpNNDg0LjYgODIuNmwtMTA1IDEwNS0yMy4zLTIzLjMgMTA1LTEwNSAyMy4zIDIzLjN6TTcuNSAxMTcuMkMzIDExOC45IDAgMTIzLjIgMCAxMjhzMyA5LjEgNy41IDEwLjhMNjQgMTYwbDIxLjIgNTYuNWMxLjcgNC41IDYgNy41IDEwLjggNy41czkuMS0zIDEwLjgtNy41TDEyOCAxNjBsNTYuNS0yMS4yYzQuNS0xLjcgNy41LTYgNy41LTEwLjhzLTMtOS4xLTcuNS0xMC44TDEyOCA5NiAxMDYuOCAzOS41QzEwNS4xIDM1IDEwMC44IDMyIDk2IDMycy05LjEgMy0xMC44IDcuNUw2NCA5NiA3LjUgMTE3LjJ6bTM1MiAyNTZjLTQuNSAxLjctNy41IDYtNy41IDEwLjhzMyA5LjEgNy41IDEwLjhMNDE2IDQxNmwyMS4yIDU2LjVjMS43IDQuNSA2IDcuNSAxMC44IDcuNXM5LjEtMyAxMC44LTcuNUw0ODAgNDE2bDU2LjUtMjEuMmM0LjUtMS43IDcuNS02IDcuNS0xMC44cy0zLTkuMS03LjUtMTAuOEw0ODAgMzUybC0yMS4yLTU2LjVjLTEuNy00LjUtNi03LjUtMTAuOC03LjVzLTkuMSAzLTEwLjggNy41TDQxNiAzNTJsLTU2LjUgMjEuMnoiIC8+PC9zdmc+)**Option
1: Automatically managed environment**

- Requires *reticulate* \>= 1.41;
- Restart R before running, so Python isn’t already loaded.

![](data:image/svg+xml;base64,PHN2ZyBhcmlhLWhpZGRlbj0idHJ1ZSIgcm9sZT0iaW1nIiB2aWV3Ym94PSIwIDAgNjQwIDUxMiIgc3R5bGU9ImhlaWdodDoxZW07d2lkdGg6MS4yNWVtO3ZlcnRpY2FsLWFsaWduOi0wLjEyNWVtO21hcmdpbi1sZWZ0OmF1dG87bWFyZ2luLXJpZ2h0OmF1dG87Zm9udC1zaXplOmluaGVyaXQ7ZmlsbDpjdXJyZW50Q29sb3I7b3ZlcmZsb3c6dmlzaWJsZTtwb3NpdGlvbjpyZWxhdGl2ZTsiPjxwYXRoIGQ9Ik0zOTIuOCAxLjJjLTE3LTQuOS0zNC43IDUtMzkuNiAyMmwtMTI4IDQ0OGMtNC45IDE3IDUgMzQuNyAyMiAzOS42czM0LjctNSAzOS42LTIybDEyOC00NDhjNC45LTE3LTUtMzQuNy0yMi0zOS42em04MC42IDEyMC4xYy0xMi41IDEyLjUtMTIuNSAzMi44IDAgNDUuM0w1NjIuNyAyNTZsLTg5LjQgODkuNGMtMTIuNSAxMi41LTEyLjUgMzIuOCAwIDQ1LjNzMzIuOCAxMi41IDQ1LjMgMGwxMTItMTEyYzEyLjUtMTIuNSAxMi41LTMyLjggMC00NS4zbC0xMTItMTEyYy0xMi41LTEyLjUtMzIuOC0xMi41LTQ1LjMgMHptLTMwNi43IDBjLTEyLjUtMTIuNS0zMi44LTEyLjUtNDUuMyAwbC0xMTIgMTEyYy0xMi41IDEyLjUtMTIuNSAzMi44IDAgNDUuM2wxMTIgMTEyYzEyLjUgMTIuNSAzMi44IDEyLjUgNDUuMyAwczEyLjUtMzIuOCAwLTQ1LjNMNzcuMyAyNTZsODkuNC04OS40YzEyLjUtMTIuNSAxMi41LTMyLjggMC00NS4zeiIgLz48L3N2Zz4=)
Show the code

``` r

# Declare Python and packages: COMMOT and NumPy 1.x (COMMOT breaks on NumPy 2)
py_require(c("commot", "numpy<2"), python_version = "3.10")
```

![](data:image/svg+xml;base64,PHN2ZyBhcmlhLWhpZGRlbj0idHJ1ZSIgcm9sZT0iaW1nIiB2aWV3Ym94PSIwIDAgNTc2IDUxMiIgc3R5bGU9ImhlaWdodDoxZW07d2lkdGg6MS4xMmVtO3ZlcnRpY2FsLWFsaWduOi0wLjEyNWVtO21hcmdpbi1sZWZ0OmF1dG87bWFyZ2luLXJpZ2h0OjAuNWVtO2ZvbnQtc2l6ZTppbmhlcml0O2ZpbGw6I2NjMDBmZmZmO292ZXJmbG93OnZpc2libGU7cG9zaXRpb246cmVsYXRpdmU7Ij48cGF0aCBkPSJNMjM0LjcgNDIuN0wxOTcgNTYuOGMtMyAxLjEtNSA0LTUgNy4yczIgNi4xIDUgNy4ybDM3LjcgMTQuMUwyNDguOCAxMjNjMS4xIDMgNCA1IDcuMiA1czYuMS0yIDcuMi01bDE0LjEtMzcuN0wzMTUgNzEuMmMzLTEuMSA1LTQgNS03LjJzLTItNi4xLTUtNy4yTDI3Ny4zIDQyLjcgMjYzLjIgNWMtMS4xLTMtNC01LTcuMi01cy02LjEgMi03LjIgNUwyMzQuNyA0Mi43ek00Ni4xIDM5NS40Yy0xOC43IDE4LjctMTguNyA0OS4xIDAgNjcuOWwzNC42IDM0LjZjMTguNyAxOC43IDQ5LjEgMTguNyA2Ny45IDBMNTI5LjkgMTE2LjVjMTguNy0xOC43IDE4LjctNDkuMSAwLTY3LjlMNDk1LjMgMTQuMWMtMTguNy0xOC43LTQ5LjEtMTguNy02Ny45IDBMNDYuMSAzOTUuNHpNNDg0LjYgODIuNmwtMTA1IDEwNS0yMy4zLTIzLjMgMTA1LTEwNSAyMy4zIDIzLjN6TTcuNSAxMTcuMkMzIDExOC45IDAgMTIzLjIgMCAxMjhzMyA5LjEgNy41IDEwLjhMNjQgMTYwbDIxLjIgNTYuNWMxLjcgNC41IDYgNy41IDEwLjggNy41czkuMS0zIDEwLjgtNy41TDEyOCAxNjBsNTYuNS0yMS4yYzQuNS0xLjcgNy41LTYgNy41LTEwLjhzLTMtOS4xLTcuNS0xMC44TDEyOCA5NiAxMDYuOCAzOS41QzEwNS4xIDM1IDEwMC44IDMyIDk2IDMycy05LjEgMy0xMC44IDcuNUw2NCA5NiA3LjUgMTE3LjJ6bTM1MiAyNTZjLTQuNSAxLjctNy41IDYtNy41IDEwLjhzMyA5LjEgNy41IDEwLjhMNDE2IDQxNmwyMS4yIDU2LjVjMS43IDQuNSA2IDcuNSAxMC44IDcuNXM5LjEtMyAxMC44LTcuNUw0ODAgNDE2bDU2LjUtMjEuMmM0LjUtMS43IDcuNS02IDcuNS0xMC44cy0zLTkuMS03LjUtMTAuOEw0ODAgMzUybC0yMS4yLTU2LjVjLTEuNy00LjUtNi03LjUtMTAuOC03LjVzLTkuMSAzLTEwLjggNy41TDQxNiAzNTJsLTU2LjUgMjEuMnoiIC8+PC9zdmc+)**Option
2: A named virtual environment**

- This should work with any *reticulate* version;
- Restart R before running, so Python isn’t already loaded.

![](data:image/svg+xml;base64,PHN2ZyBhcmlhLWhpZGRlbj0idHJ1ZSIgcm9sZT0iaW1nIiB2aWV3Ym94PSIwIDAgNjQwIDUxMiIgc3R5bGU9ImhlaWdodDoxZW07d2lkdGg6MS4yNWVtO3ZlcnRpY2FsLWFsaWduOi0wLjEyNWVtO21hcmdpbi1sZWZ0OmF1dG87bWFyZ2luLXJpZ2h0OmF1dG87Zm9udC1zaXplOmluaGVyaXQ7ZmlsbDpjdXJyZW50Q29sb3I7b3ZlcmZsb3c6dmlzaWJsZTtwb3NpdGlvbjpyZWxhdGl2ZTsiPjxwYXRoIGQ9Ik0zOTIuOCAxLjJjLTE3LTQuOS0zNC43IDUtMzkuNiAyMmwtMTI4IDQ0OGMtNC45IDE3IDUgMzQuNyAyMiAzOS42czM0LjctNSAzOS42LTIybDEyOC00NDhjNC45LTE3LTUtMzQuNy0yMi0zOS42em04MC42IDEyMC4xYy0xMi41IDEyLjUtMTIuNSAzMi44IDAgNDUuM0w1NjIuNyAyNTZsLTg5LjQgODkuNGMtMTIuNSAxMi41LTEyLjUgMzIuOCAwIDQ1LjNzMzIuOCAxMi41IDQ1LjMgMGwxMTItMTEyYzEyLjUtMTIuNSAxMi41LTMyLjggMC00NS4zbC0xMTItMTEyYy0xMi41LTEyLjUtMzIuOC0xMi41LTQ1LjMgMHptLTMwNi43IDBjLTEyLjUtMTIuNS0zMi44LTEyLjUtNDUuMyAwbC0xMTIgMTEyYy0xMi41IDEyLjUtMTIuNSAzMi44IDAgNDUuM2wxMTIgMTEyYzEyLjUgMTIuNSAzMi44IDEyLjUgNDUuMyAwczEyLjUtMzIuOCAwLTQ1LjNMNzcuMyAyNTZsODkuNC04OS40YzEyLjUtMTIuNSAxMi41LTMyLjggMC00NS4zeiIgLz48L3N2Zz4=)
Show the code

``` r

# Install Python 3.10 (skipped if already installed)
py_path <- install_python(version = "3.10:latest")

# Environment name
env <- "commot_env"

# Start clean: remove any previous environment with this name
if (virtualenv_exists(env)) virtualenv_remove(env, confirm = FALSE)

# Create the environment with NumPy 1.x (COMMOT breaks on NumPy 2)
virtualenv_create(envname = env, python = py_path, packages = "numpy<2")

# Install COMMOT, keeping NumPy 1.x and using a prebuilt POT
virtualenv_install(env, packages = c("numpy<2", "pot", "commot"),
  pip_options = "--only-binary=pot")

# Use the environment in this session
use_virtualenv(env, required = TRUE)
```

### Load the LR database

``` r

# Check Python is in use
py_config()

# Check that commot is importable (should print TRUE)
print(py_module_available("commot"))

# Import COMMOT into R (used to retrieve LR interactions from CellChatDB)
ct <- reticulate::import("commot")

# Retrieve LR interactions from CellChatDB
db <- ct$pp$ligand_receptor_database(
  species = "human", 
  database = "CellChat", 
  signaling_type = NULL)

names(db) <- c("ligand", "receptor", "pathway", "type")

nrow(db)
#> [1] 1939

head(db)
#>   ligand      receptor pathway               type
#> 0  TGFB1 TGFBR1_TGFBR2    TGFb Secreted Signaling
#> 1  TGFB2 TGFBR1_TGFBR2    TGFb Secreted Signaling
#> 2  TGFB3 TGFBR1_TGFBR2    TGFb Secreted Signaling
#> 3  TGFB1 ACVR1B_TGFBR2    TGFb Secreted Signaling
#> 4  TGFB1 ACVR1C_TGFBR2    TGFb Secreted Signaling
#> 5  TGFB2 ACVR1B_TGFBR2    TGFb Secreted Signaling
```

### Select a pathway

We focus on one signaling pathway, TGF-β, and ask which cell types send
and receive it in this ROI.

``` r

# Which cell types produce and receive TGFb signals in this ROI?
pathway <- "TGFb"
db_question <- db[db$pathway==pathway,]
nrow(db_question)
#> [1] 12
```

Before running the analysis, we check that the pathway’s ligands and
receptors are expressed in the ROI. Since the `GraphSpaceExperiment` is
a `SingleCellExperiment`, *scater* functions such as
[`plotDots()`](https://rdrr.io/pkg/scater/man/plotDots.html) work on it
directly.

``` r

# Parse ligand and receptor genes
parse_genes <- function(x, genes) {
  intersect(unique(unlist(strsplit(x, "_"))), genes)
}
ligands <- parse_genes(db_question$ligand, rownames(gse_roi2))
receptors <- parse_genes(db_question$receptor, rownames(gse_roi2))

# Check ligand expression
p1 <- plotDots(gse_roi2, features = ligands, group = "celltype") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Check receptor expression
p2 <- plotDots(gse_roi2, features = receptors, group = "celltype") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

p1 + p2
```

![](figs_dev/gs_roi2.png)

### Infer communication

We pass the log-expression values and the cell coordinates, in
micrometers, to *COMMOT*. The physical unit set in the previous vignette
makes the signaling range a real distance: here, 250 µm.

``` r

# Build AnnData: log-expression and coordinates
ad <- AnnData(
  X = Matrix::t(logcounts(gse_roi2)),
  obsm = list(spatial = gs_coords(gse_roi2, unit = "um"))
)
ad <- ad$as_ReticulateAnnData()

# Signaling range, in the units of the coordinates 
# (here micrometers)
dis_thr <- 250

# Run CCC
ct$tl$spatial_communication(ad,
  database_name = "CellChatDB",
  dis_thr = dis_thr,  
  df_ligrec = db_question,
  heteromeric = TRUE,
  pathway_sum = TRUE,
  heteromeric_rule = "min",
  heteromeric_delimiter = "_")
```

### Add results to GraphSpaceExperiment

*COMMOT* returns, for each cell, a sender and a receiver score for every
LR pair and for the pathway as a whole. We add these tables to
[`colData()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html),
where their columns can be used by name in plots, as with any cell data.

``` r

# Add CCC inference results to colData
gse_roi2$sender <- ad$obsm$`commot-CellChatDB-sum-sender`
gse_roi2$receiver <- ad$obsm$`commot-CellChatDB-sum-receiver`

colnames(gse_roi2$sender)
#>  [1] "s-TGFB3-ACVR1_TGFBR1_TGFBR2" "s-TGFB3-ACVR1C_TGFBR2"       "s-TGFB3-ACVR1B_TGFBR2"      
#>  [4] "s-TGFB3-TGFBR1_TGFBR2"       "s-TGFB2-ACVR1_TGFBR1_TGFBR2" "s-TGFB2-ACVR1C_TGFBR2"      
#>  [7] "s-TGFB2-ACVR1B_TGFBR2"       "s-TGFB2-TGFBR1_TGFBR2"       "s-TGFB1-ACVR1_TGFBR1_TGFBR2"
#> [10] "s-TGFB1-ACVR1C_TGFBR2"       "s-TGFB1-ACVR1B_TGFBR2"       "s-TGFB1-TGFBR1_TGFBR2"      
#> [13] "s-total-total"               "s-TGFb"  
```

*COMMOT* also keeps the signal sent from each cell to each other cell,
as a cell-by-cell matrix. We take the strongest signals and set them as
directed edges of the graph, from sender to receiver, with the cell
types of both cells as edge attributes. The graph of cells now holds the
inferred communication.

``` r

# Signals sent from cell to cell for the pathway: senders (rows) to receivers (columns)
P <- ad$obsp[[paste0("commot-CellChatDB-", pathway)]]
e <- Matrix::summary(P)

# Strongest 5% of signals
e <- e[e$x > quantile(e$x, 0.95), ]

# Set edges from sender to receiver
gs_set_edges(gse_roi2, directed = TRUE, simplify = FALSE) <- data.frame(
  from = colnames(gse_roi2)[e$i],
  to = colnames(gse_roi2)[e$j],
  weight = e$x,
  sender_type = gse_roi2$celltype[e$i],
  receiver_type = gse_roi2$celltype[e$j])

# The graph now holds the signals as directed, weighted edges
gs_graph(gse_roi2)
#> IGRAPH dc1b405 DNW- 8771 2168 -- 
#> + attr: x (v/n), y (v/n), name (v/c), nodeLabel (v/c), nodeSize (v/n), arrowType (e/c), weight (e/n),
#> | sender_type (e/x), receiver_type (e/x)
#> + edges from dc1b405 (vertex names):
#>  [1] cellid_000006823-1->cellid_000007979-1 cellid_000006823-1->cellid_000047132-1
#>  [3] cellid_000006823-1->cellid_000048513-1 cellid_000006823-1->cellid_000049922-1
#>  [5] cellid_000006823-1->cellid_000049976-1 cellid_000006823-1->cellid_000054938-1
#>  [7] cellid_000006823-1->cellid_000054960-1 cellid_000007137-1->cellid_000048212-1
#>  [9] cellid_000007137-1->cellid_000052835-1 cellid_000007137-1->cellid_000054012-1
#> [11] cellid_000007137-1->cellid_000055027-1 cellid_000007781-1->cellid_000007781-1
#> [13] cellid_000007781-1->cellid_000050042-1 cellid_000007781-1->cellid_000050426-1
#> + ... omitted several edges
```

## Exploring the communication

### Signals between cells

The edges can now be drawn over the tissue: each arrow is a signal from
a sending cell to a receiving one, colored by the sender’s cell type.

``` r

# Signals over the cell outlines, colored by sending cell type
p <- ggplot(gse_roi2) +
  geom_sf(aes(geometry = cellseg, fill = celltype),
    colour = "white", lwd = 0.2, alpha = 0.2) +
  geom_edgespace(aes(colour = sender_type), linewidth = 0.3,
    curve = 0.2, arrow_size = 0.5) +
  scale_fill_manual(values = ct_pal, guide = "none") +
  scale_colour_manual(values = ct_pal, name = "Sender type") +
  annotation_gspace_scalebar(box = TRUE) + 
  guides(colour = guide_legend(override.aes = list(linewidth = 2))) +
  my_theme

p
```

![](figs_dev/gs_roi3.png)

### Signals between cell types

The edges are data as well as lines on the plot: each records the cell
types of its sender and receiver. Counting the edges by these two
attributes gives the number of connections between cell types, among the
strongest signals kept as edges.

``` r

# Number of connections between cell types: senders (rows) to receivers (columns)
links <- table(gs_edges(gse_roi2)[, c("sender_type", "receiver_type")])

p <- ggplot(as.data.frame(links), 
  aes(receiver_type, sender_type, fill = Freq)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = Freq), size = 3, colour = "white") +
  scale_fill_viridis_c(option = "H", end = 0.75, name = "Connections") +
  labs(title = paste(pathway, "signaling between cell types"),
    x = "Receiver cell type", y = "Sender cell type") +
  coord_fixed() + theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

p
```

![](figs_dev/gs_roi4.png)

### Signaling by LR pair and cell type

We average the sender and receiver scores per cell type, for each LR
pair and for the pathway as a whole.

``` r

# Cell type
cl <- droplevels(gse_roi2$celltype)

# Mean sender and receiver score per cell type (rows) and LR pair/pathway (columns)
s_score_mean <- rowsum(gse_roi2$sender, cl) / as.vector(table(cl))
r_score_mean <- rowsum(gse_roi2$receiver, cl) / as.vector(table(cl))

# Drop the "total" column: with one pathway, it equals the pathway sum
s_score_mean <- s_score_mean[, colnames(s_score_mean) != "s-total-total"]
r_score_mean <- r_score_mean[, colnames(r_score_mean) != "r-total-total"]

# Heatmap of LR pairs (rows) across cell types (columns)
pheatmap(t(s_score_mean), main = "sender")

# Heatmap of LR pairs (rows) across cell types (columns)
pheatmap(t(r_score_mean), main = "receiver")
```

![](figs_dev/gs_roi5.png)

### Interactions between cell types

Each LR pair links a sending cell type to a receiving one. Unlike the
counts above, which come from individual signals, this view scores each
link from the cell-type means: the mean of the sender’s and the
receiver’s scores. We show the top 5% in a circos plot.

``` r

library("CCPlotR")

# Remove the "s-" / "r-" prefixes so both share column names
colnames(s_score_mean) <- sub("^s-", "", colnames(s_score_mean))
colnames(r_score_mean) <- sub("^r-", "", colnames(r_score_mean))

# LR pairs only (drop pathway)
lr <- grep("-", colnames(s_score_mean), value = TRUE)

# One row per LR pair, source and target cell types
df <- expand.grid(lr = lr,
  source = rownames(s_score_mean),
  target = rownames(r_score_mean),
  stringsAsFactors = FALSE)

# Split LR pair names into ligand and receptor
df$ligand <- sub("-.*", "", df$lr)
df$receptor <- sub("^[^-]*-", "", df$lr)

# Interaction score: average of the source's sender and 
# the target's receiver means
df$score <- s_score_mean[cbind(df$source, df$lr)] + 
  r_score_mean[cbind(df$target, df$lr)]
df$score <- df$score / 2
```

``` r

# Top 5% of interactions
df_top <- df[df$score > quantile(df$score, 0.95), ]

# Circos plot of cell-cell interactions
cc_circos(df_top)
```

![](figs_dev/gs_roi6.png)

### Spatial maps of sending and receiving

Next, we map the pathway’s sender and receiver scores onto the cell
outlines. Cells with no signal are left transparent.

``` r

library("rlang")

# Set color palette for the scores
cpal <- hcl.colors(100, palette = "Spectral", rev = TRUE)

# Set sender/receiver names
sender <- paste("s", pathway, sep="-")
receiver <- paste("r", pathway, sep="-")

p1 <- ggplot(gse_roi2) + 
  geom_sf( aes(geometry = cellseg, fill = !!sym(sender),
    alpha = as.numeric(!!sym(sender) > 0)), 
    colour = "white", lwd = 0.5) +
  geom_nodespace(colour = "grey70", size = 0.1, pch = 19) +
  annotation_gspace_scalebar(box = TRUE) +
  scale_fill_continuous(palette = cpal, 
    limits = c(0, 2), oob = scales::squish, 
    name = paste(pathway, "sender")) +
  scale_alpha_identity() + my_theme

p2 <- ggplot(gse_roi2) + 
  geom_sf( aes(geometry = cellseg, fill = !!sym(receiver),
    alpha = as.numeric(!!sym(receiver) > 0)), 
    colour = "white", lwd = 0.5) +
  geom_nodespace(colour = "grey70", size = 0.1, pch = 19) +
  annotation_gspace_scalebar(box = TRUE) +
  scale_fill_continuous(palette = cpal, 
    limits = c(0, 2), oob = scales::squish, 
    name = paste(pathway, "receiver")) +
  scale_alpha_identity() + my_theme

p1 + p2
```

![](figs_dev/gs_roi7.png)

### Direction of signaling

The cell-to-cell signals also tell where each cell sends its signal. For
each sending cell, we take the center of its signal: the average
position of its receivers, weighted by the signal each one receives. An
arrow pointing from the cell toward this center shows where its signal
goes. *COMMOT* provides a related summary with
`communication_direction()` (Cang et al. 2023), which by default
averages the directions to each cell’s five strongest receivers,
regardless of their distance; it points toward the nearest partners and
varies more from cell to cell. As with the sender and receiver scores,
we store the vectors in
[`colData()`](https://rdrr.io/pkg/SummarizedExperiment/man/SummarizedExperiment-class.html).

``` r

# Signals sent from cell to cell for the pathway: senders (rows) to receivers (columns)
P <- ad$obsp[[paste0("commot-CellChatDB-", pathway)]]

# Signal vector of each cell (dx, dy): an offset from the cell toward its
# receivers, each weighted by the signal it gets, so that the cells
# receiving most of the signal pull the direction more
xy <- gs_coords(gse_roi2)
v <- as.matrix(P %*% xy) - Matrix::rowSums(P) * xy
colnames(v) <- c("dx", "dy")

# Store the signal vectors as cell data
gse_roi2$signal_vector <- v
```

Each arrow points in the direction of the cell’s signal vector. Its
length shows the coherence of the signal: how consistently the receivers
lie in that direction, from balanced around the cell (short) to all on
one side (long). We use the squared coherence, which stresses senders
whose receivers lie mostly on one side.

``` r

# Coherence: 1 = all receivers on one side, 0 = balanced around the cell
#--- One row per signal: sender (i), receiver (j) and signal (x)
s <- Matrix::summary(P)
#--- Distance from each sender to its receiver
d <- sqrt(rowSums((xy[s$j, ] - xy[s$i, ])^2))
#--- Total signal x distance of each cell: the maximum magnitude of its signal vector
reach <- Matrix::rowSums(Matrix::sparseMatrix(s$i, s$j, x = s$x * d, dims = dim(P)))

# Arrows on the sending cells: direction of the signal vector, with
# magnitude stretched over the observed coherence range
#--- Senders only: cells that send nothing, or only to themselves, have reach = 0
ok <- reach > 0
#--- Coherence of each sender (0 to 1): magnitude of v relative to its maximum
coh <- sqrt(rowSums(v[ok, ]^2)) / reach[ok]
#--- Direction vector of each sender: v divided by its magnitude
u <- v[ok, ] / sqrt(rowSums(v[ok, ]^2))
#--- Arrow magnitude, from squared coherence (stresses strongly one-sided senders)
len <- scales::rescale(coh^2, to = c(0.01, 0.04))
#--- Arrows from each cell (x, y): direction u, magnitude len
dir <- data.frame(x = xy[ok, 1], y = xy[ok, 2],
  xend = xy[ok, 1] + len * u[, 1],
  yend = xy[ok, 2] + len * u[, 2])
```

We then draw the arrows over the cell outlines.

``` r

# Direction of signaling from each sending cell
p <- ggplot(gse_roi2) +
  geom_sf(aes(geometry = cellseg, fill = celltype), 
    colour = "white", lwd = 0.2) +
  geom_segment(data = dir, aes(x, y, xend = xend, yend = yend), 
    colour = "black", arrow = arrow(length = unit(0.2, "cm")), 
    linewidth = 0.5, inherit.aes = FALSE) +
  scale_fill_manual(values = ct_pal, name = "Cell type") +
  labs(title = paste("Direction of", pathway, "signaling")) +
  annotation_gspace_scalebar(box = TRUE) +
  my_theme

p
```

![](figs_dev/gs_roi8.png)

Each arrow accounts for all receivers within the signaling range (here
250 µm), so together the arrows show where the signal goes across the
region; long arrows mark senders whose signal goes mostly one way.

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
    #> [1] stats4    stats     graphics  grDevices utils     datasets  methods  
    #> [8] base     
    #> 
    #> other attached packages:
    #>  [1] pheatmap_1.0.13             scater_1.40.2              
    #>  [3] scuttle_1.22.0              patchwork_1.3.2            
    #>  [5] SpatialExperiment_1.24.0    SingleCellExperiment_1.36.0
    #>  [7] SummarizedExperiment_1.44.0 Biobase_2.74.0             
    #>  [9] GenomicRanges_1.66.0        Seqinfo_1.4.0              
    #> [11] IRanges_2.48.0              S4Vectors_0.52.0           
    #> [13] BiocGenerics_0.60.0         generics_0.1.4             
    #> [15] MatrixGenerics_1.26.0       matrixStats_1.5.0          
    #> [17] RGraphSpaceExperiment_0.1.0 RGraphSpace_1.5.8.1        
    #> [19] ggplot2_4.0.4              
    #> 
    #> loaded via a namespace (and not attached):
    #>  [1] tidyselect_1.2.1    viridisLite_0.4.3   dplyr_1.2.1        
    #>  [4] vipor_0.4.7         farver_2.1.2        viridis_0.6.5      
    #>  [7] S7_1.0.0            fastmap_1.2.0       rsvd_2.0.0         
    #> [10] digest_0.6.39       lifecycle_1.0.5     sf_1.1-3           
    #> [13] magrittr_2.0.5      compiler_4.6.2      rlang_1.3.0        
    #> [16] sass_0.5.0          tools_4.6.2         igraph_2.3.4       
    #> [19] yaml_2.3.12         knitr_1.52          S4Arrays_1.14.0    
    #> [22] htmlwidgets_1.6.4   classInt_0.4-11     DelayedArray_0.40.0
    #> [25] RColorBrewer_1.1-3  abind_1.4-8         BiocParallel_1.46.0
    #> [28] KernSmooth_2.23-27  withr_3.0.3         purrr_1.2.2        
    #> [31] desc_1.4.3          grid_4.6.2          beachmat_2.28.0    
    #> [34] e1071_1.7-17        scales_1.4.0        dichromat_2.0-1    
    #> [37] cli_3.6.6           rmarkdown_2.32      ragg_1.5.2         
    #> [40] otel_0.3.0          rstudioapi_0.19.0   rjson_0.2.23       
    #> [43] DBI_1.3.0           ggbeeswarm_0.7.3    cachem_1.1.0       
    #> [46] proxy_0.4-29        parallel_4.6.2      ggrastr_1.0.3      
    #> [49] XVector_0.54.0      vctrs_0.7.3         Matrix_1.7-6       
    #> [52] jsonlite_2.0.0      BiocSingular_1.28.1 BiocNeighbors_2.6.0
    #> [55] ggrepel_0.9.8       irlba_2.4.1         beeswarm_0.4.0     
    #> [58] systemfonts_1.3.4   magick_2.9.1        fontawesome_0.5.3  
    #> [61] tidyr_1.3.2         jquerylib_0.1.4     units_1.0-1        
    #> [64] glue_1.8.1          pkgdown_2.2.1       codetools_0.2-20   
    #> [67] gtable_0.3.6        ScaledMatrix_1.20.0 tibble_3.3.1       
    #> [70] pillar_1.11.1       htmltools_0.5.9     R6_2.6.1           
    #> [73] textshaping_1.1.0   tidygraph_1.3.1     evaluate_1.0.5     
    #> [76] lattice_0.23-1      bslib_0.12.0        class_7.3-24       
    #> [79] Rcpp_1.1.2          gridExtra_2.3.1     SparseArray_1.13.5 
    #> [82] xfun_0.62           fs_2.1.0            pkgconfig_2.0.3

## References

Cang, Zixuan, Yanxiang Zhao, Axel A. Almet, et al. 2023. “Screening
Cell-Cell Communication in Spatial Transcriptomics via Collective
Optimal Transport.” *Nature Methods* 20 (2): 218–28.
<https://doi.org/10.1038/s41592-022-01728-4>.

Jin, Suoqin, Christian F. Guerrero-Juarez, Lihua Zhang, et al. 2021.
“Inference and Analysis of Cell-Cell Communication Using CellChat.”
*Nature Communications* 12: 1088.
<https://doi.org/10.1038/s41467-021-21246-9>.

Oliveira, MF, JP Romero, M Chung, et al. 2025. “High-Definition Spatial
Transcriptomic Profiling of Immune Cell Populations in Colorectal
Cancer.” *Nature Genetics* 57 (6): 1512–23.
<https://doi.org/10.1038/s41588-025-02193-3>.

Righelli, Dario, Lukas M. Weber, Helena L. Crowell, et al. 2022.
“SpatialExperiment: Infrastructure for Spatially-Resolved
Transcriptomics Data in r Using Bioconductor.” *Bioinformatics* 38 (11):
–3. https://doi.org/<https://doi.org/10.1093/bioinformatics/btac299>.
