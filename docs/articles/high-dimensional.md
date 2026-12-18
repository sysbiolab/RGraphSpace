# Using RGraphSpace with High-Dimensional Data

**Package**: RGraphSpace 1.5.9.9000

\

## Overview

In this vignette, we apply *RGraphSpace* to a complex data container. As
an S4 class, a `GraphSpace` object holds high-dimensional feature data
in a dedicated slot (`@fdata`), kept aligned to nodes without being
merged into the node table, so these features remain available for
aesthetic mapping. We demonstrate this using the *Seurat* package (Hao
et al. 2024). `Seurat` objects encapsulate multiple coordinated
representations of single-cell data, and serve as a representative
example of such containers.

## Before you start

This vignette assumes prior experience with
[*Seurat*](https://satijalab.org/seurat/) (Hao et al. 2024), especially
for handling transcriptomics data.

![](data:image/svg+xml;base64,PHN2ZyBhcmlhLWhpZGRlbj0idHJ1ZSIgcm9sZT0iaW1nIiB2aWV3Ym94PSIwIDAgNTEyIDUxMiIgc3R5bGU9ImhlaWdodDoxZW07d2lkdGg6MWVtO3ZlcnRpY2FsLWFsaWduOi0wLjEyNWVtO21hcmdpbi1sZWZ0OmF1dG87bWFyZ2luLXJpZ2h0OmF1dG87Zm9udC1zaXplOmluaGVyaXQ7ZmlsbDpvcmFuZ2U7b3ZlcmZsb3c6dmlzaWJsZTtwb3NpdGlvbjpyZWxhdGl2ZTsiPjxwYXRoIGQ9Ik0yNTYgMzJjMTQuMiAwIDI3LjMgNy41IDM0LjUgMTkuOGwyMTYgMzY4YzcuMyAxMi40IDcuMyAyNy43IC4yIDQwLjFTNDg2LjMgNDgwIDQ3MiA0ODBINDBjLTE0LjMgMC0yNy42LTcuNy0zNC43LTIwLjFzLTctMjcuOCAuMi00MC4xbDIxNi0zNjhDMjI4LjcgMzkuNSAyNDEuOCAzMiAyNTYgMzJ6bTAgMTI4Yy0xMy4zIDAtMjQgMTAuNy0yNCAyNFYyOTZjMCAxMy4zIDEwLjcgMjQgMjQgMjRzMjQtMTAuNyAyNC0yNFYxODRjMC0xMy4zLTEwLjctMjQtMjQtMjR6bTMyIDIyNGEzMiAzMiAwIDEgMCAtNjQgMCAzMiAzMiAwIDEgMCA2NCAweiIgLz48L3N2Zz4=)**Note:**
If you are new to *Seurat*, we recommend reviewing its [visualization
tutorials](https://satijalab.org/seurat/articles/visualization_vignette)
before proceeding.

**Computational requirements:**

- Hardware: RAM ≥ 16 GB

- Software: R (≥4.5) and RStudio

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
library("patchwork")
```

## Loading the dataset

We will use the `pbmc3k` dataset from the *SeuratData* package,
consisting of single-cell transcriptomics data from peripheral blood
mononuclear cells. This dataset is commonly used to showcase *Seurat*
workflows (Hao et al. 2024).

``` r

# Install a Seurat dataset (required only once)
SeuratData::InstallData("pbmc3k")
```

``` r

# Check manifest of installed datasets
# SeuratData::InstalledData()

# Load the 'pbmc3k' dataset
# Note: LoadData() may print conversion warnings when loading pbmc3k.
# These are expected and come from SeuratData's internal v4-to-v5
# object migration — they can be safely ignored.
seurat_obj <- LoadData("pbmc3k", type = "pbmc3k.final")
```

``` r

## Common Seurat preprocessing workflow.
## Shown for reference only, as the 'pbmc3k' 
## dataset has already been preprocessed.
# seurat_obj <- NormalizeData(seurat_obj)
# seurat_obj <- ScaleData(seurat_obj)
# seurat_obj <- FindVariableFeatures(seurat_obj)
# seurat_obj <- RunPCA(seurat_obj)
# seurat_obj <- RunUMAP(seurat_obj, dims = 1:30)
```

## Cluster and feature visualization

We now apply
[`as.GraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/as.GraphSpace.md)
to coerce the `Seurat` object into a `GraphSpace`, bringing its
components into *RGraphSpace*’s rendering model, with feature data
available for aesthetic mapping (for additional details, see the
[*coercing high-dimensional
data*](https://sysbiolab.github.io/RGraphSpace/articles/high-dimensional.html#hd-coercion)
section).

``` r

# Create a GraphSpace from 'seurat_obj'
gs <- as.GraphSpace(seurat_obj, space = "embedding", reduction = "umap")
#> Coercing 'Seurat' to 'GraphSpace'...
#> Converting input data to an 'igraph' object...
#> Validating the 'igraph' object...
#> Creating a 'GraphSpace' object...
#> Adding 'layer' data to the 'GraphSpace' object...
```

``` r

gs
#> A GraphSpace-class object for:
#> IGRAPH 42d1248 UN-- 2638 0 -- 
#> + attr: x (v/n), y (v/n), name (v/c), nodeLabel (v/c), nodeSize (v/n), orig.ident
#> | (v/x), nCount_RNA (v/n), nFeature_RNA (v/n), seurat_annotations (v/x), percent.mt
#> | (v/n), RNA_snn_res.0.5 (v/x), seurat_clusters (v/x), arrowType (e/n)
#> + features: 13714 (AL627309.1, AP006222.2, RP11-206L10.2, ...) from logcounts
#> + samples: 2638 (AAACATACAACCAC, AAACATTGAGCTAC, ...)
#> + node spatial boundaries: raw graph
#> | x: [-9, 13] (cols)
#> | y: [-9, 14] (rows)
```

With the `GraphSpace` object ready, we generate *ggplot2* plots: a
cluster-level embedding and a feature expression map. Here `LYZ`, a
feature held in `@fdata`, is mapped to `fill` like any standard
aesthetic, without being added to the node table.

``` r

cpal <- DiscretePalette(nlevels(gs$seurat_annotations), 
  palette = "polychrome")

# Left: cluster-level embedding
p1 <- ggplot(gs) + 
  geom_nodespace(mapping = aes(fill = seurat_annotations),
    size = 1.5, color = "grey90", stroke = 0.3) +
  scale_fill_manual(values = cpal) +
  labs(x = "UMAP_1", y = "UMAP_2") +
  theme_minimal() + 
  theme_gspace_legend(discrete_fill = TRUE) +
  theme(aspect.ratio = 1)
p1

# Right: feature expression map
p2 <- ggplot(gs) + 
  geom_nodespace(mapping = aes(fill = LYZ), 
    size = 1.5, color = "lightgrey", stroke = 0.3) +
  scale_fill_continuous(palette = c("lightgrey", "blue")) +
  labs(x = "UMAP_1", y = "UMAP_2")  +
  theme_minimal() + theme(aspect.ratio = 1)
p2

## Plot side-by-side
# p1 + p2 
```

![](figs_dev/ggplot_seurat_1_2.png)

## Coercing *Seurat* objects

The
[`as.GraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/as.GraphSpace.md)
function provides a convenient way to coerce high-dimensional data into
a `GraphSpace` object. However, no coercion method can anticipate every
possible data structure. Below, we show how to access the relevant
components of a `Seurat` object and use them to construct a `GraphSpace`
manually. For another coercion example, see the [*spatial
data*](https://sysbiolab.github.io/RGraphSpace/articles/spatial-data.html#sp-coercion)
tutorial.

``` r

# Extract UMAP embeddings as node coordinates
coords <- Embeddings(seurat_obj, reduction = "umap")
coords <- coords[, seq_len(2)] |> as.data.frame()
colnames(coords) <- c("x", "y")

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

# Optional: normalize node coordinates
gs <- normalizeGraphSpace(gs, mar = 0.01)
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
    #>  [1] patchwork_1.3.2           stxBrain.SeuratData_0.1.2
    #>  [3] ssHippo.SeuratData_3.1.4  pbmc3k.SeuratData_3.1.4  
    #>  [5] SeuratData_0.2.2.9002     Seurat_6.0.1             
    #>  [7] SeuratObject_5.4.0        sp_2.2-4                 
    #>  [9] RGraphSpace_1.5.9.9000    ggplot2_4.0.5            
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
    #>  [82] beeswarm_0.4.0      vipor_0.4.7         cli_3.6.6          
    #>  [85] rappdirs_0.3.4      textshaping_1.1.0   spam_2.11-4        
    #>  [88] dplyr_1.2.1         uwot_0.2.5          gtable_0.3.6       
    #>  [91] pls_2.9-0           sass_0.5.0          digest_0.6.39      
    #>  [94] progressr_1.1.0     classInt_0.4-11     ggrepel_0.9.8      
    #>  [97] htmlwidgets_1.6.4   farver_2.1.2        htmltools_0.5.9    
    #> [100] pkgdown_2.2.1       lifecycle_1.0.5     httr_1.4.9         
    #> [103] MASS_7.3-66

## References

Hao, Yuhan, Tim Stuart, Madeline H Kowalski, et al. 2024. “Dictionary
Learning for Integrative, Multimodal and Scalable Single-Cell Analysis.”
*Nature Biotechnology* 42 (2): 293–304.
<https://doi.org/10.1038/s41587-023-01767-y>.
