# GraphSpaceInterface: virtual class for graph-space objects

Virtual class defining the slots and methods of the GraphSpace
interface, shared by
[`GraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-methods.md)
and its extensions in other packages. It defines no base R methods (e.g.
`$`, `[`, `names`), leaving them to each subclass. The `fdata` slot
takes any numeric matrix-like object (features x nodes), e.g. a
`Matrix`, a `matrix` or a `DelayedMatrix`.

## Value

A virtual S4 class.

## Slots

- `nodes,edges,graph,image,canvas,fdata,coords,pars,misc,uuid`:

  See
  [`GraphSpace-class`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-class.md).
