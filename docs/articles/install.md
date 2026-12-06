# Installation Instructions

To install *RGraphSpace*, R version [4.5](https://www.r-project.org/) or
greater is required.

## Package only

To use *RGraphSpace* alone, the release version from CRAN is enough:

``` r

install.packages("RGraphSpace")
```

## To run the tutorials

The tutorials use the development version of *RGraphSpace*, the packages
it suggests, and a few packages specific to each tutorial. Install them
in this order.

**1. Development version, with the packages it suggests**

``` r

# Installers
install.packages(c("BiocManager", "remotes"))

# Package source, with the packages it suggests
BiocManager::install("sysbiolab/RGraphSpace", dependencies = TRUE)

# Bioconductor extension (GraphSpaceExperiment class)
BiocManager::install("sysbiolab/RGraphSpaceExperiment")
```

**2. Packages used in specific tutorials**

``` r

# Used in the 'additional topics' tutorials
install.packages(c("dplyr", "maps", "geometry"))
BiocManager::install("RedeR")

# Used in the 'advanced workflows' tutorials
install.packages(c("Seurat", "reticulate", "pheatmap"))
BiocManager::install(c("glmGamPoi", "VisiumIO", "OSTA.data", "scrapper",
  "SingleR", "DropletUtils", "scater", "anndataR", "CCPlotR"))
remotes::install_github("satijalab/seurat-data")
```

**System requirements for the tutorials:** on Linux, *sf* and *terra*
require GDAL, GEOS and PROJ; reading Zarr images, as in the [*Large
Images*](https://sysbiolab.github.io/RGraphSpace/articles/large-images.md)
tutorial, requires GDAL 3.4 or later. Java (JDK ≥ 11) is required for
the [*Interactive
Visualization*](https://sysbiolab.github.io/RGraphSpace/articles/interactive.md)
tutorial and for *RBioFormats*. Further specific requirements are
covered in the advanced tutorials.
