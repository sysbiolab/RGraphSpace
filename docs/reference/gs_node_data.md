# Node data hook

Returns node data held by a class that extends `GraphSpaceInterface`
(e.g. cell data), as a data frame with one row per node and node names
as row names. Its atomic columns are available in
[`aes()`](https://ggplot2.tidyverse.org/reference/aes.html) and become
node payloads in
[`as.GraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/as.GraphSpace.md);
node attributes take precedence over columns with the same name. Returns
`NULL` for a `GraphSpace`.

## Usage

``` r
gs_node_data(x, ...)

# S4 method for class 'GraphSpaceInterface'
gs_node_data(x, ...)
```

## Arguments

- x:

  An object extending `GraphSpaceInterface`.

- ...:

  Not used.

## Value

A data frame, or `NULL`.
