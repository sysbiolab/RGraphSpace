# Working with Molecules Inside Cells

**Packages**: RGraphSpace 1.5.9.9000; RGraphSpaceExperiment 0.1.4

\

## Overview

Imaging-based platforms such as Xenium detect each transcript as a
single molecule, with its position in the tissue, its gene and, when it
falls inside a segmented cell, that cell. This tutorial shows how
*RGraphSpaceExperiment* gives access to these molecules and draws them
inside the cells, alongside the cell and nucleus outlines. We use a
region of interest from the Xenium In Situ dataset of human colorectal
cancer (CRC) tissue (Oliveira et al. 2025), prepared in our
[*nested-geometries*](https://sysbiolab.github.io/RGraphSpace/articles/nested-geometries.md)
tutorial and saved with its molecules.

## Before you start

This tutorial continues the
[*nested-geometries*](https://sysbiolab.github.io/RGraphSpace/articles/nested-geometries.md)
tutorial, where the region of interest used here is cropped from the
full Xenium section and saved. Reading that tutorial first is
recommended, but not required: the region is available for download
below.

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
library("SpatialExperiment")
library("sf")
library("patchwork")
```

### Load the region of interest

The region of interest is available from the
[RGraphSpace-data](https://github.com/sysbiolab/RGraphSpace-data/releases/tag/v2)
repository. It was saved with
[`saveGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/saveGraphSpace.md)
after
[`gs_consolidate()`](https://sysbiolab.github.io/RGraphSpace/reference/gs_consolidate.md),
so it holds its image, cell and nucleus outlines, counts and molecules,
and does not depend on the files of the full dataset.

``` r

# Download the region of interest and read it back
url <- paste0("https://github.com/sysbiolab/RGraphSpace-data/releases/download/",
  "v2/gse_roi3.rds")
f <- tempfile(fileext = ".rds")
download.file(url, f, mode = "wb")
gse_roi3 <- readGraphSpace(f)
```

The `molecules(n)` line of
[`show()`](https://rdrr.io/r/methods/show.html) gives the number of
molecules held by the object, now in memory.

``` r

gse_roi3
```

## Accessing the molecules

The molecules are kept as a store, a table with one row per molecule and
the columns of the Xenium file.
[`moleculeData()`](https://rdrr.io/pkg/RGraphSpaceExperiment/man/moleculeData.html)
reads from it the molecules in the current view, with positions in the
same normalized space as the nodes and outlines, and each molecule’s
gene, cell and status: `"assigned"` for molecules in a cell, and
`"no_cell"` for those outside any cell.

``` r

# Molecules in the current view: position, gene, cell and status
mol <- moleculeData(gse_roi3)
head(mol)

# Molecules in a cell and outside any cell
table(mol$status)

# The most frequent genes among the molecules
head(sort(table(mol$gene), decreasing = TRUE))
```

With `all = TRUE`,
[`moleculeData()`](https://rdrr.io/pkg/RGraphSpaceExperiment/man/moleculeData.html)
also returns the other columns of the Xenium file, such as the molecule
ID (`transcript_id`), whether the molecule overlaps the nucleus
(`overlaps_nucleus`), and its quality value (`qv`).

``` r

# Molecules with all columns of the Xenium file
mol <- moleculeData(gse_roi3, all = TRUE)
names(mol)
```

## Molecules inside the cells

We now draw the molecules over the cell outlines. To keep the plot
readable, we show the four most frequent genes, with each molecule
colored by its gene.

``` r

# Set a reusable theme
my_theme <- theme_gspace_coords(theme = "th3", is_norm = TRUE,
  xlab = "Tissue coordinates 1", ylab = "Tissue coordinates 2")

# Molecules of the four most frequent genes
top_genes <- names(sort(table(mol$gene), decreasing = TRUE))[1:4]
mol_top <- mol[mol$gene %in% top_genes, ]

# Cell outlines, with the molecules of the selected genes
p <- ggplot(gse_roi3) +
  geom_sf(aes(geometry = cellSeg), fill = NA, colour = "grey60") +
  geom_point(data = mol_top, aes(x = x, y = y, colour = gene),
    size = 0.3, inherit.aes = FALSE) +
  scale_colour_brewer(palette = "Set1") +
  guides(colour = guide_legend(override.aes = list(size = 2))) +
  annotation_gspace_scalebar(box = TRUE, position = "topright") +
  my_theme

p
```

![](figs_dev/mol_fig1.png)

Each gene concentrates in its own group of cells, and the molecules of a
cell fall within its outline, since positions, outlines and nodes share
the same space.

### A closer view of a few cells

To see the molecules of single cells, we crop a small window in the
center of the region and re-normalize it.
[`moleculeData()`](https://rdrr.io/pkg/RGraphSpaceExperiment/man/moleculeData.html)
then returns only the molecules in the new view.

``` r

# Crop a small window and re-normalize coordinates
gse_zoom <- cropGraphSpace(gse_roi3,
  xmin = 0.45, xmax = 0.6,
  ymin = 0.45, ymax = 0.6)
gse_zoom <- normalizeGraphSpace(gse_zoom,
  mar = 0, norm.geometry = TRUE)

# Molecules in the new view, with all columns
mol_zoom <- moleculeData(gse_zoom, all = TRUE)
nrow(mol_zoom)
```

At this scale, the tissue image, the cell and nucleus outlines, and the
molecules can be drawn together. The molecules of the four genes
selected above are colored by gene, and all other molecules are shown in
grey.

``` r

mol_zoom$label <- ifelse(mol_zoom$gene %in% top_genes,
  mol_zoom$gene, "other")

p1 <- ggplot(gse_zoom) +
  annotation_gspace_image(gse_zoom, rgb_channels = c(3, 2, 1)) +
  annotation_gspace_scalebar(box = TRUE, position = "topright") +
  my_theme

p2 <- ggplot(gse_zoom) +
  geom_sf(aes(geometry = cellSeg), fill = NA, colour = "grey40") +
  geom_sf(aes(geometry = nucSeg), fill = "grey90", colour = NA) +
  geom_point(data = mol_zoom, aes(x = x, y = y, colour = label),
    size = 0.6, inherit.aes = FALSE) +
  scale_colour_manual(values = c(setNames(
    RColorBrewer::brewer.pal(4, "Set1"), top_genes), other = "grey70")) +
  guides(colour = guide_legend(override.aes = list(size = 2))) +
  annotation_gspace_scalebar(box = TRUE, position = "topright") +
  my_theme

p1 + p2
```

![](figs_dev/mol_fig2.png)

### Nucleus and cytoplasm

Xenium records whether each molecule overlaps the nucleus of its cell
(`overlaps_nucleus`). Drawn over the nested cell and nucleus outlines,
molecules inside the nucleus and in the cytoplasm can be told apart.

``` r

# Molecules in a cell, by nuclear overlap
mol_cell <- mol_zoom[mol_zoom$status == "assigned", ]
mol_cell$compartment <- ifelse(mol_cell$overlaps_nucleus == 1,
  "nucleus", "cytoplasm")

p <- ggplot(gse_zoom) +
  geom_sf(aes(geometry = cellSeg), fill = NA, colour = "grey40") +
  geom_sf(aes(geometry = nucSeg), fill = "grey90", colour = "grey60") +
  geom_point(data = mol_cell, aes(x = x, y = y, colour = compartment),
    size = 0.6, inherit.aes = FALSE) +
  scale_colour_manual(values = c(nucleus = "#377EB8",
    cytoplasm = "#E41A1C")) +
  guides(colour = guide_legend(override.aes = list(size = 2))) +
  annotation_gspace_scalebar(box = TRUE, position = "topright") +
  my_theme

p
```

![](figs_dev/mol_fig3.png)

Over the whole region, the fraction of molecules in the nucleus varies
by gene. Genes with high fractions are candidates for nuclear-retained
transcripts, while most transcripts are found mainly in the cytoplasm.

``` r

# Fraction of each gene's molecules in the nucleus, for genes
# with at least 200 molecules in a cell
mol_in <- mol[mol$status == "assigned", ]
n_gene <- table(mol_in$gene)
frac_nuc <- tapply(mol_in$overlaps_nucleus == 1, mol_in$gene, mean)
frac_nuc <- sort(frac_nuc[names(n_gene)[n_gene >= 200]], decreasing = TRUE)

# Most nuclear and most cytoplasmic genes
head(frac_nuc)
tail(frac_nuc)
```

## Molecules and counts

The `counts` assay of a Xenium dataset is built from its molecules: each
count is the number of molecules of a gene assigned to a cell. Only
molecules with a quality value of at least 20 are counted, so the same
filter brings the molecules close to the counts.

``` r

# Molecules per cell: all, and those with quality value >= 20
cells <- colnames(gse_roi3)
n_all <- table(factor(mol$cell, levels = cells))
n_q20 <- table(factor(mol$cell[mol$qv >= 20], levels = cells))

# Counts per cell, from the assay
n_counts <- colSums(assay(gse_roi3, "counts"))

# Agreement of molecules and counts per cell
summary(as.numeric(n_q20) - n_counts)
cor(as.numeric(n_q20), n_counts)
```

``` r

# Molecules (quality value >= 20) against counts, per cell
df <- data.frame(counts = n_counts, molecules = as.numeric(n_q20))
p <- ggplot(df, aes(counts, molecules)) +
  geom_abline(linetype = "dashed", colour = "grey50") +
  geom_point(alpha = 0.3, size = 0.6) +
  labs(x = "Counts per cell (assay)",
    y = "Molecules per cell (quality value >= 20)") +
  theme_bw() + theme(aspect.ratio = 1)

p
```

![](figs_dev/mol_fig4.png)

Cells on the dashed line have as many molecules as counts. Cells below
it are at the edge of the view: part of their molecules fall just
outside it, and
[`moleculeData()`](https://rdrr.io/pkg/RGraphSpaceExperiment/man/moleculeData.html)
returns only those in view. The object keeps all their molecules, so a
wider view (e.g. re-normalizing with a margin, `mar`) shows them too.

## Molecules outside the cells

Molecules with status `"no_cell"` were detected in the tissue but fall
outside every segmented cell. Drawing them with the cell outlines shows
where the segmentation leaves transcripts unassigned, for example in the
spaces between cells.

``` r

p <- ggplot(gse_roi3) +
  geom_sf(aes(geometry = cellSeg), fill = "grey95", colour = "grey60") +
  geom_point(data = mol[mol$status == "no_cell", ],
    aes(x = x, y = y), colour = "#E41A1C", size = 0.1, alpha = 0.3,
    inherit.aes = FALSE) +
  annotation_gspace_scalebar(box = TRUE, position = "topright") +
  my_theme

p
```

![](figs_dev/mol_fig5.png)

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
    #>  [1] patchwork_1.3.2             sf_1.1-4                   
    #>  [3] SpatialExperiment_1.24.0    SingleCellExperiment_1.36.0
    #>  [5] SummarizedExperiment_1.44.0 Biobase_2.74.1             
    #>  [7] GenomicRanges_1.66.0        Seqinfo_1.4.0              
    #>  [9] IRanges_2.48.0              S4Vectors_0.52.1           
    #> [11] BiocGenerics_0.60.1         generics_0.1.4             
    #> [13] MatrixGenerics_1.26.0       matrixStats_1.5.0          
    #> [15] RGraphSpaceExperiment_0.1.4 terra_1.9-60               
    #> [17] RGraphSpace_1.5.9.9000      ggplot2_4.0.5              
    #> 
    #> loaded via a namespace (and not attached):
    #>  [1] gtable_0.3.6        beeswarm_0.4.0      rjson_0.2.23       
    #>  [4] xfun_0.63           bslib_0.12.0        htmlwidgets_1.6.4  
    #>  [7] lattice_0.23-1      vctrs_0.7.4         tools_4.6.2        
    #> [10] tibble_3.3.1        proxy_0.4-29        pkgconfig_2.0.3    
    #> [13] Matrix_1.7-6        KernSmooth_2.23-27  RColorBrewer_1.1-3 
    #> [16] S7_1.0.1            desc_1.4.3          lifecycle_1.0.5    
    #> [19] compiler_4.6.2      farver_2.1.2        textshaping_1.1.0  
    #> [22] fontawesome_0.5.3   codetools_0.2-20    vipor_0.4.7        
    #> [25] htmltools_0.5.9     class_7.3-24        sass_0.5.0         
    #> [28] yaml_2.3.12         pillar_1.11.1       pkgdown_2.2.1      
    #> [31] jquerylib_0.1.4     tidyr_1.3.2         classInt_0.4-11    
    #> [34] DelayedArray_0.40.0 cachem_1.1.0        magick_2.9.1       
    #> [37] abind_1.4-8         tidyselect_1.2.1    digest_0.6.39      
    #> [40] dplyr_1.2.1         purrr_1.2.2         fastmap_1.2.0      
    #> [43] grid_4.6.2          SparseArray_1.14.0  cli_3.6.6          
    #> [46] magrittr_2.0.5      S4Arrays_1.14.0     dichromat_2.0-1    
    #> [49] tidygraph_1.3.1     e1071_1.7-17        withr_3.0.3        
    #> [52] scales_1.4.0        ggbeeswarm_0.7.3    XVector_0.54.0     
    #> [55] rmarkdown_2.32      igraph_2.3.4        otel_0.3.0         
    #> [58] ragg_1.6.0          evaluate_1.0.5      knitr_1.52         
    #> [61] ggrastr_1.0.3       rlang_1.3.0         Rcpp_1.1.2         
    #> [64] glue_1.8.1          DBI_1.4.0           rstudioapi_0.19.0  
    #> [67] jsonlite_2.0.0      R6_2.6.1            systemfonts_1.3.6  
    #> [70] fs_2.1.0            units_1.0-1

## References

Oliveira, MF, JP Romero, M Chung, et al. 2025. “High-Definition Spatial
Transcriptomic Profiling of Immune Cell Populations in Colorectal
Cancer.” *Nature Genetics* 57 (6): 1512–23.
<https://doi.org/10.1038/s41588-025-02193-3>.
