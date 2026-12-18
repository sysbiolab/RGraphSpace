# Using RGraphSpace with Spatial Feature Data

**Package**: RGraphSpace 1.5.9.9000

\

## Overview

This vignette demonstrates how *RGraphSpace* renders spatial
transcriptomics data. Using spatial data from the *SeuratData* package,
we show how a graph is overlaid on a reference tissue image and
high-dimensional features are mapped to *ggplot2* aesthetics through the
`GraphSpace` interface.

## Before you start

This vignette assumes familiarity with
[*Seurat*](https://satijalab.org/seurat/) (Hao et al. 2024),
particularly for handling spatial transcriptomics data.

![](data:image/svg+xml;base64,PHN2ZyBhcmlhLWhpZGRlbj0idHJ1ZSIgcm9sZT0iaW1nIiB2aWV3Ym94PSIwIDAgNTEyIDUxMiIgc3R5bGU9ImhlaWdodDoxZW07d2lkdGg6MWVtO3ZlcnRpY2FsLWFsaWduOi0wLjEyNWVtO21hcmdpbi1sZWZ0OmF1dG87bWFyZ2luLXJpZ2h0OmF1dG87Zm9udC1zaXplOmluaGVyaXQ7ZmlsbDpvcmFuZ2U7b3ZlcmZsb3c6dmlzaWJsZTtwb3NpdGlvbjpyZWxhdGl2ZTsiPjxwYXRoIGQ9Ik0yNTYgMzJjMTQuMiAwIDI3LjMgNy41IDM0LjUgMTkuOGwyMTYgMzY4YzcuMyAxMi40IDcuMyAyNy43IC4yIDQwLjFTNDg2LjMgNDgwIDQ3MiA0ODBINDBjLTE0LjMgMC0yNy42LTcuNy0zNC43LTIwLjFzLTctMjcuOCAuMi00MC4xbDIxNi0zNjhDMjI4LjcgMzkuNSAyNDEuOCAzMiAyNTYgMzJ6bTAgMTI4Yy0xMy4zIDAtMjQgMTAuNy0yNCAyNFYyOTZjMCAxMy4zIDEwLjcgMjQgMjQgMjRzMjQtMTAuNyAyNC0yNFYxODRjMC0xMy4zLTEwLjctMjQtMjQtMjR6bTMyIDIyNGEzMiAzMiAwIDEgMCAtNjQgMCAzMiAzMiAwIDEgMCA2NCAweiIgLz48L3N2Zz4=)**Note:**
If you are new to *Seurat*, we recommend reviewing its [spatial analysis
tutorials](https://satijalab.org/seurat/articles/spatial_vignette)
before proceeding.

**Computational requirements:**

- Hardware: RAM ≥ 16 GB

- Software: R (≥4.5); RStudio recommended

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
if (packageVersion("Seurat") < "5.5.1"){
  message("Need to update 'Seurat' for this vignette")
  remotes::install_github("satijalab/Seurat")
}
```

## Setting input data

``` r

# Load packages
library("RGraphSpace")
library("Seurat")
library("SeuratObject")
library("SeuratData")
```

### Loading the dataset

We will use the `stxBrain` dataset from the *SeuratData* package,
consisting of spatial transcriptomics data from sagittal mouse brain
sections generated with Visium v1 technology. This dataset is commonly
used to demonstrate *Seurat* spatial workflows (Hao et al. 2024). We
apply
[`as.GraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/as.GraphSpace.md)
to coerce the `Seurat` object into a `GraphSpace` and show how its
spatial features can be mapped to *ggplot2* aesthetics, anchored to the
tissue image from which the data were sampled.

``` r

# Install a Seurat dataset (required only once)
SeuratData::InstallData("stxBrain")
```

``` r

# Check manifest of installed datasets
# SeuratData::InstalledData()

# Load the 'stxBrain' dataset
# Note: LoadData() may print conversion warnings when loading stxBrain.
# These are expected and come from SeuratData's internal v4-to-v5
# object migration — they can be safely ignored.
seurat_obj <- LoadData("stxBrain", type = "anterior1")
```

### Preprocessing

The `stxBrain` dataset is normalized as suggested in *Seurat*’s
[spatial_vignette](https://satijalab.org/seurat/articles/spatial_vignette),
using either
[`SCTransform()`](https://satijalab.org/seurat/reference/SCTransform.html)
or
[`NormalizeData()`](https://satijalab.org/seurat/reference/NormalizeData.html)
functions.

``` r

# NOTE: Seurat recommends using SCTransform() for processing this 
# spatial dataset, which may require more computation time. Here,
# we use log-normalization for demonstration purposes.
seurat_obj <- NormalizeData(seurat_obj)
```

### Creating a GraphSpace object

Next, we create a `GraphSpace` from the `Seurat` object;
[`as.GraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/as.GraphSpace.md)
brings its spatial coordinates and feature data into the `GraphSpace`,
making them available for aesthetic mapping. We then attach the tissue
image and normalize node coordinates to the image space.

``` r

# Create a GraphSpace from 'seurat_obj'
gs <- as.GraphSpace(seurat_obj, space = "spatial", scale = "lowres")
#> Coercing 'Seurat' to 'GraphSpace'...
#> Converting input data to an 'igraph' object...
#> Validating the 'igraph' object...
#> Creating a 'GraphSpace' object...
#> Adding 'layer' data to the 'GraphSpace' object...
```

``` r

# If available, add tissue image 
gs_image(gs) <- SeuratObject::GetImage(seurat_obj, mode = "raster")
```

``` r

# Normalize node coordinates to the image space
gs <- normalizeGraphSpace(gs)
#> Normalizing node coordinates to image space...
#> Flipping y-coordinates...

gs
#> A GraphSpace-class object for:
#> IGRAPH 6fd732c UN-- 2696 0 -- 
#> + attr: x (v/n), y (v/n), name (v/c), nodeLabel (v/c), nodeSize (v/n), cell (v/c),
#> | orig.ident (v/x), nCount_Spatial (v/n), nFeature_Spatial (v/n), slice (v/n), region
#> | (v/c), arrowType (e/n)
#> + features: 31053 (Xkr4, Gm1992, Gm37381, ...) from logcounts
#> + samples: 2696 (AAACAAGTATCTCCCA-1, AAACACCAATAACTGC-1, ...)
#> + node spatial boundaries: normalized to image space
#> | x: [76, 493] -> [0, 1] (cols)
#> | y: [138, 541] -> [0, 1] (rows)
#> + image spatial boundaries: cropped to graph space
#> | x: [1, 600] -> [1, 522] (cols)
#> | y: [1, 599] -> [1, 522] (rows)
```

## Spatial feature visualization

With the `GraphSpace` object ready, we can reproduce a spatial feature
plot of the kind familiar from *Seurat*, using standard *ggplot2*
mappings. Here we map expression of the `Ttr` gene to the `colour`
aesthetic and display the tissue image as a background reference.

``` r

cpal <- hcl.colors(100, palette = "Spectral", rev = TRUE)

# Reproduce a typical Seurat's spatial feature visualization
ggplot(gs) + 
  annotation_gspace_image(gs) +
  geom_nodespace(mapping = aes(colour = Ttr), size = 1, pch = 19) +
  scale_colour_continuous(palette = cpal) +
  theme_gspace_coords(theme = "th3", is_norm = TRUE, 
    xlab = "Tissue coordinates 1", ylab = "Tissue coordinates 2")
```

![](figs_dev/ggplot_seurat_3.png)

**Note on image alignment**: Proper spatial alignment between nodes and
the background image requires consistent coordinate conventions. Spatial
misalignment may occur if the input image and node coordinates differ in
axis orientation (e.g., top-left versus bottom-left origins). To
accommodate these differences,
[`normalizeGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/normalizeGraphSpace-methods.md)
provides orientation controls through the `swap.xy`, `flip.x`, and
`flip.y` arguments. If the nodes appear misaligned with the input image,
try combinations of these parameters to correct the alignment.
Alternatively, try `flip.v` and `flip.h` arguments to apply flipping
directly to the background image.

## Spatial cluster visualization

This section requires additional preprocessing of the `stxBrain`
dataset, including normalization with
[`SCTransform()`](https://satijalab.org/seurat/reference/SCTransform.html)
and Seurat’s clustering workflow. We recommend installing the
*glmGamPoi* package beforehand, as it substantially speeds up the
[`SCTransform()`](https://satijalab.org/seurat/reference/SCTransform.html)
estimation step.

### Preprocessing

``` r

if (!require("glmGamPoi", quietly = TRUE)){
  BiocManager::install("glmGamPoi")
}
# Run vst normalization on counts
seurat_obj <- SCTransform(seurat_obj, assay = "Spatial", verbose = FALSE)
seurat_obj <- RunPCA(seurat_obj, assay = "SCT", verbose = FALSE)
seurat_obj <- FindNeighbors(seurat_obj, reduction = "pca", dims = 1:30)
seurat_obj <- FindClusters(seurat_obj, verbose = FALSE)
```

### Spatial cluster visualization

With clusters assigned, we rebuild the `GraphSpace` object from the
updated `seurat_obj` and reproduce a spatial cluster plot, mapping
cluster identity to the `fill` aesthetic and overlaying the tissue image
as a dimmed background.

``` r

# Re-create a GraphSpace from the updated 'seurat_obj'
gs <- as.GraphSpace(seurat_obj, space = "spatial", scale = "lowres")
gs_image(gs) <- SeuratObject::GetImage(seurat_obj, mode = "raster")
gs <- normalizeGraphSpace(gs)
```

``` r

# Reproduce a typical Seurat cluster visualization
cpal <- DiscretePalette(nlevels(gs$seurat_clusters), palette = "polychrome")
ggplot(gs) + 
  annotation_gspace_image(gs, opacity = 0.5) +
  geom_nodespace(mapping = aes(fill = seurat_clusters),
    size = 1.3, color = "grey90", stroke = 0.3) +
  scale_fill_manual(values = cpal) +
  theme_gspace_coords(theme = "th2", is_norm = TRUE, 
    xlab = "Tissue coordinates 1", ylab = "Tissue coordinates 2") +
  theme_gspace_legend(discrete_fill = TRUE)
```

![](figs_dev/ggplot_seurat_4.png)

\

## Coercing *Seurat* spatial objects

Below, we show how to access the relevant components of a `Seurat`
object and use them to construct a `GraphSpace` manually, without
relying on
[`as.GraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/as.GraphSpace.md).
For another coercion example, see the [*high-dimensional
data*](https://sysbiolab.github.io/RGraphSpace/articles/high-dimensional.html#hd-coercion)
tutorial.

``` r

# Extract tissue coordinates
coords <- SeuratObject::GetTissueCoordinates(object = seurat_obj, scale = "lowres")
coords <- as.data.frame(coords)
all(c("x", "y") %in% colnames(coords))
# [1] TRUE

# Extract cell metadata
metadata <- seurat_obj[[]]

# Merge coordinates and metadata using common cell identifiers
ids <- intersect(rownames(coords), rownames(metadata))
coords <- cbind(coords[ids, ], metadata[ids, ])

# Construct a GraphSpace object
# Metadata become node attributes
gs <- GraphSpace(coords)

# Add high-dimensional feature data
# Stored separately for lazy aesthetic mapping
gs_fdata(gs) <- SeuratObject::LayerData(seurat_obj, layer = "data")

# If available, add tissue image 
gs_image(gs) <- SeuratObject::GetImage(seurat_obj, mode = "raster")

# Normalize node coordinates to the image space
gs <- normalizeGraphSpace(gs)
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
    #> [1] stxBrain.SeuratData_0.1.2 ssHippo.SeuratData_3.1.4 
    #> [3] pbmc3k.SeuratData_3.1.4   SeuratData_0.2.2.9002    
    #> [5] Seurat_6.0.1              SeuratObject_5.4.0       
    #> [7] sp_2.2-4                  RGraphSpace_1.5.9.9000   
    #> [9] ggplot2_4.0.5            
    #> 
    #> loaded via a namespace (and not attached):
    #>   [1] DBI_1.4.0           pbapply_1.7-5       gridExtra_2.3.1    
    #>   [4] rlang_1.3.0         magrittr_2.0.5      RcppAnnoy_0.0.23   
    #>   [7] otel_0.3.0          matrixStats_1.5.0   ggridges_0.5.7     
    #>  [10] e1071_1.7-17        compiler_4.6.2      png_0.1-9          
    #>  [13] systemfonts_1.3.6   vctrs_0.7.4         reshape2_1.4.5     
    #>  [16] stringr_1.6.0       crayon_1.5.3        pkgconfig_2.0.3    
    #>  [19] fastmap_1.2.0       fontawesome_0.5.3   rmarkdown_2.32     
    #>  [22] ggbeeswarm_0.7.3    ragg_1.6.0          purrr_1.2.2        
    #>  [25] xfun_0.63           cachem_1.1.0        jsonlite_2.0.0     
    #>  [28] irlba_2.4.1         parallel_4.6.2      cluster_2.1.8.3    
    #>  [31] R6_2.6.1            ica_1.0-3           bslib_0.12.0       
    #>  [34] stringi_1.8.9       RColorBrewer_1.1-3  parallelly_1.50.0  
    #>  [37] jquerylib_0.1.4     scattermore_1.2     Rcpp_1.1.2         
    #>  [40] knitr_1.52          future.apply_1.21.0 sctransform_0.4.3  
    #>  [43] Matrix_1.7-6        igraph_2.3.4        tidyselect_1.2.1   
    #>  [46] rstudioapi_0.19.0   dichromat_2.0-1     yaml_2.3.12        
    #>  [49] codetools_0.2-20    listenv_1.1.0       lattice_0.23-1     
    #>  [52] tibble_3.3.1        plyr_1.8.9          withr_3.0.3        
    #>  [55] S7_1.0.1            evaluate_1.0.5      ggrastr_1.0.3      
    #>  [58] Rtsne_0.17          future_1.83.0       fastDummies_1.7.6  
    #>  [61] desc_1.4.3          sf_1.1-4            units_1.0-1        
    #>  [64] proxy_0.4-29        pillar_1.11.1       KernSmooth_2.23-27 
    #>  [67] generics_0.1.4      RcppHNSW_0.7.0      scales_1.4.0       
    #>  [70] globals_0.20.0      class_7.3-24        glue_1.8.1         
    #>  [73] tools_4.6.2         RSpectra_0.16-2     RANN_2.6.3         
    #>  [76] fs_2.1.0            dotCall64_1.2       tidygraph_1.3.1    
    #>  [79] cowplot_1.2.0       grid_4.6.2          tidyr_1.3.2        
    #>  [82] patchwork_1.3.2     beeswarm_0.4.0      vipor_0.4.7        
    #>  [85] cli_3.6.6           rappdirs_0.3.4      textshaping_1.1.0  
    #>  [88] spam_2.11-4         dplyr_1.2.1         uwot_0.2.5         
    #>  [91] gtable_0.3.6        pls_2.9-0           sass_0.5.0         
    #>  [94] digest_0.6.39       progressr_1.1.0     classInt_0.4-11    
    #>  [97] ggrepel_0.9.8       htmlwidgets_1.6.4   farver_2.1.2       
    #> [100] htmltools_0.5.9     pkgdown_2.2.1       lifecycle_1.0.5    
    #> [103] httr_1.4.9          MASS_7.3-66

## References

Hao, Yuhan, Tim Stuart, Madeline H Kowalski, et al. 2024. “Dictionary
Learning for Integrative, Multimodal and Scalable Single-Cell Analysis.”
*Nature Biotechnology* 42 (2): 293–304.
<https://doi.org/10.1038/s41587-023-01767-y>.
