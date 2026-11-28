# Trimming hook

Called after nodes are removed from a `GraphSpace` object (e.g. by
[`cropGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-transform.md),
[`gs_subset_nodes()`](https://sysbiolab.github.io/RGraphSpace/reference/gs_subset.md)
or `[`). Does nothing for a `GraphSpace`; extending classes can add a
method to keep their own data aligned with the remaining nodes.

## Usage

``` r
gs_after_trim(x, ...)

# S4 method for class 'GraphSpaceInterface'
gs_after_trim(x, ...)
```

## Arguments

- x:

  A `GraphSpace` object, after trimming.

- ...:

  Not used.

## Value

The object `x`.
