# RGraphSpace: Rendering Graphs as Coherent Spatial Objects in 'ggplot2'

An interface for rendering 'igraph' objects as 'ggplot2' graphics within
a normalized coordinate space. 'RGraphSpace' implements new geometries
that treat a graph as a single coherent object, synchronizing node and
edge layers under standard aesthetic mappings. Node features are
resolved on demand, supporting high-dimensional data without expanding
node tables. Spatial alignment is available at the pixel level, with
node coordinates anchored to pixel centers through a half-pixel offset,
enabling precise node positioning over external reference frames such as
images and maps. Core functionality builds on 'igraph', 'ggplot2', and
'tidygraph'; optional geometry and large raster-background images use
'sf' and 'terra' when installed.

## Details

For a hands-on introduction, see the vignette:
[`vignette("RGraphSpace")`](https://sysbiolab.github.io/RGraphSpace/articles/RGraphSpace.md).

The full set of documented topics can also be browsed in HTML by running
[`help.start()`](https://rdrr.io/r/utils/help.start.html) and selecting
the RGraphSpace package from the package list.

## References

Carazza-Kessler et al. RGraphSpace: Rendering graphs as coherent spatial
objects in ggplot2. Journal of Open Source Software 11(126):11209, 2026.
doi: 10.21105/joss.11209

## See also

Useful links:

- <https://github.com/sysbiolab/RGraphSpace>

- <https://sysbiolab.github.io/RGraphSpace/>

- Report bugs at <https://github.com/sysbiolab/RGraphSpace/issues>

## Author

**Maintainer**: Mauro Antônio Alves Castro <mauro.a.castro@gmail.com>
([ORCID](https://orcid.org/0000-0003-4942-8131))

Authors:

- Mauro Antônio Alves Castro <mauro.a.castro@gmail.com>
  ([ORCID](https://orcid.org/0000-0003-4942-8131))

- Flávio Gabriel Carazza-Kessler
  ([ORCID](https://orcid.org/0000-0002-5309-8043))

- Jonathan André Back ([ORCID](https://orcid.org/0009-0008-7338-1197))

- Lana Bazan Peters Querne
  ([ORCID](https://orcid.org/0000-0001-9967-028X))

- Victor Henrique Apolonio dos Santos
  ([ORCID](https://orcid.org/0000-0002-6394-5840))

Other contributors:

- Vinicius Chagas \[contributor\]
