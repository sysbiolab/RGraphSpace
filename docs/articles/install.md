# Installation Instructions

To install *RGraphSpace*, R version [4.5](https://www.r-project.org/) or
greater is required.

## Package only

To use *RGraphSpace* alone, the release version from CRAN is enough:

``` r

install.packages("RGraphSpace")
```

## To run the tutorials

The tutorials use the development version of *RGraphSpace*. Start with
the introductory block; the other blocks add the packages their
tutorials need.

**Introductory vignettes**

``` r

# Development version
install.packages("remotes")
remotes::install_github("sysbiolab/RGraphSpace")

# Used for multi-panel plots and separate colour scales
install.packages(c("patchwork", "ggnewscale"))
```

**Interoperability and spatial references**

``` r

install.packages(c("sf", "terra", "units", "ggraph", "dplyr", "maps", 
  "geometry", "BiocManager"))
BiocManager::install("RedeR")
```

**Advanced workflows**

``` r

install.packages(c("BiocManager", "remotes", "Seurat", "reticulate", "pheatmap"))

# Development version, with the packages it suggests
BiocManager::install("sysbiolab/RGraphSpace", dependencies = TRUE, force = TRUE)

# Bioconductor extension (GraphSpaceExperiment class)
BiocManager::install("sysbiolab/RGraphSpaceExperiment")

# Packages used in specific tutorials
BiocManager::install(c("glmGamPoi", "RBioFormats", "VisiumIO", "OSTA.data",
  "scrapper", "SingleR", "DropletUtils", "scater", "anndataR", "CCPlotR"))
remotes::install_github("satijalab/seurat-data")
```

------------------------------------------------------------------------

**System requirements for the tutorials:** on Linux, *sf* and *terra*
require GDAL, GEOS and PROJ; reading Zarr images, as in the [*images on
disk*](https://sysbiolab.github.io/RGraphSpace/articles/images-disk.md)
tutorial, requires GDAL 3.4 or later. Java (JDK ≥ 11) is required for
the [*interactive
layouts*](https://sysbiolab.github.io/RGraphSpace/articles/interactive.md)
tutorial and for *RBioFormats*. Further specific requirements are
covered in the advanced tutorials.
