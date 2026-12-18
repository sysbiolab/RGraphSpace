# Changelog

## RGraphSpace 1.5.9.9000

- New image origin, to place images that don’t start at 0
- New method to find nodes within the image
- A new image resets the scale factor and image origin
- Summary shows whether the graph is directed
- Added a method to consolidate external resources

## RGraphSpace 1.5.9

- Faster edge building and validation for large graphs
- Faster large-image handling, with fixes to single-node and crop
  windows
- ‘\[’ selects edges first, fixing selections with parallel edges
- New methods to place external coordinates in the plotted frame
- New glyph annotation function

## RGraphSpace 1.5.8

- New virtual GraphSpaceInterface class, extended by GraphSpace
- Coercion from SingleCellExperiment and SummarizedExperiment
- Reverse to SpatialExperiment, SingleCellExperiment, and Seurat
- Support for physical units in graph coordinates
- Support for nested data frames as node payloads
- Support for extraction operators
- Support for .data\[\[name\]\] in aesthetics
- Transposed ‘fdata’ slot to align with conventions
- Improved graph-related accessors

## RGraphSpace 1.5.7

CRAN release: 2026-10-09

- Archived version following JOSS peer review
- Edge glyphs, offsets, and labels are computed at draw time
- Mutual edges are drawn separately
- Fix edge alignment after reordered node subsets
- Improved npc node and arrow sizes across panel shapes

## RGraphSpace 1.5.6

- Addressed additional issues identified during the JOSS review
- Added support for glyph-based arrow types and expanded unit tests
- Removed unnecessary `\dontrun{}` from examples
- Added runnable examples for all user-facing functions
- Argument validation and all errors are signaled through rlang

## RGraphSpace 1.5.5

- Improved the geometry accessors and interface
- Improved documentation and expanded unit tests

## RGraphSpace 1.5.4

- Addressed issues identified during the JOSS review
- Added a GitHub workflow running ‘R CMD check’
- Improved documentation, codebase, and unit tests

## RGraphSpace 1.5.3

- Implement support for SpatRaster image

## RGraphSpace 1.5.2

CRAN release: 2026-08-24

- Restored compatibility with objects from older package versions
- Improved compatibility with non-linear coordinate systems
- Implement support for sf geometry
- Implement rotate, flip, and transpose helpers
- Improved subset, crop, and coordinate normalization

## RGraphSpace 1.5.0

CRAN release: 2026-07-23

- Improved compatibility with igraph and tidygraph objects
- Added support for graphs with multiple edges and self-loops
- Added replacement and subsetting accessors
- Refactored the internal codebase

## RGraphSpace 1.4.1

CRAN release: 2026-06-24

- Restored compatibility with objects from older package versions

## RGraphSpace 1.4.0

CRAN release: 2026-06-13

- Improved integration with ggplot2 ecosystem
- Added accessors and annotation functions for spatial data analysis

## RGraphSpace 1.3.0

CRAN release: 2026-05-22

- Major updates to package vignettes and online documentation
- Enhanced coordinate mapping functions for ggplot2 geoms
- Improved integration with ggplot2 ecosystem

## RGraphSpace 1.2.0

CRAN release: 2026-04-25

- Major compatibility improvements with ggplot2 geoms

## RGraphSpace 1.1.1

CRAN release: 2026-02-28

- Codebase improvements and maintenance updates

## RGraphSpace 1.1.0

CRAN release: 2025-11-06

- Improved compatibility with ggplot2 geoms

## RGraphSpace 1.0.9

CRAN release: 2025-07-23

- Codebase improvements and maintenance updates

## RGraphSpace 1.0.8

CRAN release: 2025-05-14

- Codebase improvements and maintenance updates

## RGraphSpace 1.0.7

CRAN release: 2024-11-12

- Codebase improvements and maintenance updates

## RGraphSpace 1.0.6

CRAN release: 2024-08-18

- Codebase improvements and maintenance updates

## RGraphSpace 1.0.5

CRAN release: 2024-02-05

- Improved compatibility between igraph and ggplot2 attributes

## RGraphSpace 1.0.3

CRAN release: 2024-02-03

- Codebase improvements and maintenance updates

## RGraphSpace 1.0.0

- 1st release of RGraphSpace (2023-09-08)
