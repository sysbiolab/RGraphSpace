# Build-time node and edge data for ggplot

Internal class. `fortify.GraphSpaceInterface()` attaches it to the plot
data, holding only the slots read when a plot is built (shared with the
GraphSpace object, not copied).

## Usage

``` r
# S4 method for class 'GraphSpaceRender'
gs_nodes(x, ...)

# S4 method for class 'GraphSpaceRender'
gs_edges(x, ...)

# S4 method for class 'GraphSpaceRender'
gs_fdata(x)
```
