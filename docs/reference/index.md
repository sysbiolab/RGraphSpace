# Package index

## GraphSpace

- [`GraphSpace-class`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-class.md)
  : GraphSpace: An S4 class for igraph objects
- [`GraphSpaceInterface-class`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpaceInterface-class.md)
  : GraphSpaceInterface: virtual class for graph-space objects
- [`GraphSpace(`*`<ANY>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-methods.md)
  [`GraphSpace(`*`<data.frame>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-methods.md)
  : Create a GraphSpace object
- [`getGraphSpace(`*`<GraphSpace>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/getGraphSpace-methods.md)
  : Accessors for fetching slots from a GraphSpace object
- [`updateGraphSpace(`*`<GraphSpace>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/updateGraphSpace.md)
  [`updateGraphSpace(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/updateGraphSpace.md)
  : Update a GraphSpace object
- [`saveGraphSpace(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/saveGraphSpace.md)
  [`readGraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/saveGraphSpace.md)
  : Save and read a GraphSpace
- [`summary(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/summary-GraphSpaceInterface-method.md)
  : Summarise a GraphSpace object

## Node and edge attributes

- [`gs_vertex_attr(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-attributes.md)
  [`` `gs_vertex_attr<-`( ``*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-attributes.md)
  [`gs_edge_attr(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-attributes.md)
  [`` `gs_edge_attr<-`( ``*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-attributes.md)
  : Attribute utilities for GraphSpace objects
- [`gs_add_nodes(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/gs_add_nodes.md)
  [`` `gs_add_nodes<-`( ``*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/gs_add_nodes.md)
  : Add nodes to a GraphSpace object
- [`gs_add_edges(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/gs_add_edges.md)
  [`` `gs_add_edges<-`( ``*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/gs_add_edges.md)
  : Add edges to a GraphSpace object
- [`gs_set_edges(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/gs_set_edges.md)
  [`` `gs_set_edges<-`( ``*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/gs_set_edges.md)
  : Set the edges of a GraphSpace object

## Graph-related accessors

- [`dimnames(`*`<GraphSpace>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-accessors.md)
  [`gs_names(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-accessors.md)
  [`gs_vcount(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-accessors.md)
  [`gs_ecount(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-accessors.md)
  [`gs_graph(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-accessors.md)
  [`as.igraph(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-accessors.md)
  [`gs_nodes(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-accessors.md)
  [`gs_edges(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-accessors.md)
  : Accessors for GraphSpace objects

## Feature-related accessors

- [`gs_fdata(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-features.md)
  [`` `gs_fdata<-`( ``*`<GraphSpace>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-features.md)
  [`gs_nfeatures(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-features.md)
  [`gs_features(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-features.md)
  [`` `gs_fdata<-`( ``*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-features.md)
  [`gs_fdata_type(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-features.md)
  [`` `gs_fdata_type<-`( ``*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-features.md)
  [`gs_fetch_features()`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-features.md)
  [`gs_add_features()`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-features.md)
  : Manipulate node features in a GraphSpace object

## Image-related accessors

- [`gs_image(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-image.md)
  [`` `gs_image<-`( ``*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-image.md)
  [`gs_image_maxpixels(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-image.md)
  [`` `gs_image_maxpixels<-`( ``*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-image.md)
  : Get or set the image of a GraphSpace object
- [`gs_consolidate(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/gs_consolidate.md)
  : Consolidate a GraphSpace on the view it shows
- [`gs_in_image(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/gs_in_image.md)
  : Find nodes within the image of a GraphSpace
- [`gs_on_disk(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/gs_on_disk.md)
  : Find the data of a GraphSpace held on disk

## Payload and geometry accessors

- [`gs_payload(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-payload.md)
  [`` `gs_payload<-`( ``*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-payload.md)
  : Get or set node payloads
- [`gs_geometry(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-geometry.md)
  [`` `gs_geometry<-`( ``*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-geometry.md)
  : Get or set node geometry

## Subscript and extraction operators

- [`` `[`( ``*`<GraphSpace>`*`,`*`<ANY>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-subscript.md)
  : Subscript operator for GraphSpace objects
- [`` `[[`( ``*`<GraphSpace>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-extraction.md)
  [`` `[[<-`( ``*`<GraphSpace>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-extraction.md)
  [`` `$`( ``*`<GraphSpace>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-extraction.md)
  [`` `$<-`( ``*`<GraphSpace>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-extraction.md)
  : Extraction operators for node attributes and payloads
- [`gs_subset_nodes()`](https://sysbiolab.github.io/RGraphSpace/reference/gs_subset.md)
  [`gs_subset_edges()`](https://sysbiolab.github.io/RGraphSpace/reference/gs_subset.md)
  : Filter nodes and edges in a GraphSpace object

## Coordinate transformations

- [`normalizeGraphSpace(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/normalizeGraphSpace-methods.md)
  [`denormalizeGraphSpace(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/normalizeGraphSpace-methods.md)
  : Normalize node coordinates to graph and image spaces
- [`cropGraphSpace(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-transform.md)
  [`flipGraphSpace(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-transform.md)
  [`rotateGraphSpace(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-transform.md)
  [`transposeGraphSpace(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-transform.md)
  : Crop, rotate, flip, and transpose a GraphSpace
- [`normalizeGeometry(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/geometry-methods.md)
  [`fitGeometry(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/geometry-methods.md)
  : Normalize or fit node geometry

## Coordinate scales

- [`gs_coords(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-coords.md)
  [`` `gs_coords<-`( ``*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-coords.md)
  [`gs_scale_factor(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-coords.md)
  [`` `gs_scale_factor<-`( ``*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-coords.md)
  [`gs_image_origin(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-coords.md)
  [`` `gs_image_origin<-`( ``*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-coords.md)
  : Get or set node coordinates
- [`` `gs_coords_unit<-`( ``*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-unit.md)
  [`gs_coords_unit(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-unit.md)
  [`gs_coords_extent(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-unit.md)
  : Get or set the physical unit of a GraphSpace object

## Coordinate frame

- [`gs_frame(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/gs_frame.md)
  : Get the frame of a GraphSpace
- [`gs_frame_map(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/gs_frame_map.md)
  : Map coordinates into the plotted frame of a GraphSpace

## ggplot2 integration

- [`ggplot(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/ggplot-GraphSpace.md)
  [`gs_ggplot()`](https://sysbiolab.github.io/RGraphSpace/reference/ggplot-GraphSpace.md)
  [`gs_fortify()`](https://sysbiolab.github.io/RGraphSpace/reference/ggplot-GraphSpace.md)
  : Using ggplot2 with GraphSpace objects
- [`inject_nodespace()`](https://sysbiolab.github.io/RGraphSpace/reference/inject_nodespace.md)
  : Dynamic Scale Injection for Edge Clipping

## Geoms

- [`geom_nodespace()`](https://sysbiolab.github.io/RGraphSpace/reference/geom_nodespace.md)
  [`nodespace_handler()`](https://sysbiolab.github.io/RGraphSpace/reference/geom_nodespace.md)
  : Draw node elements in a 2D graph layout
- [`geom_edgespace()`](https://sysbiolab.github.io/RGraphSpace/reference/geom_edgespace.md)
  [`edgespace_handler()`](https://sysbiolab.github.io/RGraphSpace/reference/geom_edgespace.md)
  : Draw edge elements in a 2D graph layout
- [`geom_graphspace()`](https://sysbiolab.github.io/RGraphSpace/reference/geom_graphspace.md)
  : Convenience wrapper for node and edge geoms

## Edge glyphs

- [`GlyphArrow`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphBar`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphNone`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphTriangle1`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphTriangle2`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphHarpoon1`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphHarpoon2`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphDiamond1`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphDiamond2`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphChevron1`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphChevron2`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphArrowBar1`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphArrowBar2`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphDoubleArrow1`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphDoubleArrow2`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphBarredArrow1`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphBarredArrow2`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphBlock1`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphBlock2`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphCircle1`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphCircle2`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphSquare1`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphSquare2`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphStar1`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphStar2`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphCross1`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphCross2`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphNotch1`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphNotch2`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphDoubleBar1`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphDoubleBar2`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphReverseArrow1`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  [`GlyphReverseArrow2`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_collection.md)
  : Edge glyph prototypes
- [`glyph_list()`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_list.md)
  [`plot(`*`<gs_glyph_list>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_list.md)
  : List available edge glyphs
- [`glyph_legend()`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_legend.md)
  : Create a standalone legend for edge glyphs
- [`glyph_proto()`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_proto.md)
  [`plot(`*`<gs_glyph>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_proto.md)
  : Build a new glyph prototype
- [`glyph_mode()`](https://sysbiolab.github.io/RGraphSpace/reference/glyph_mode.md)
  : Glyph mode of arrowType codes

## Annotation

- [`annotation_gspace_image()`](https://sysbiolab.github.io/RGraphSpace/reference/annotation_gspace_image.md)
  : Annotate a GraphSpace Plot with an Image
- [`annotation_gspace_scalebar()`](https://sysbiolab.github.io/RGraphSpace/reference/annotation_gspace_scalebar.md)
  : Add a scale bar to a GraphSpace plot
- [`annotation_gspace_glyph()`](https://sysbiolab.github.io/RGraphSpace/reference/annotation_gspace_glyph.md)
  : Add free glyphs to a GraphSpace plot

## Plotting

- [`plotGraphSpace(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/plotGraphSpace-methods.md)
  [`plotGraphSpace(`*`<igraph>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/plotGraphSpace-methods.md)
  [`plotGraphSpace(`*`<tbl_graph>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/plotGraphSpace-methods.md)
  [`plotGraphSpace(`*`<gs_graph>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/plotGraphSpace-methods.md)
  : Wrapper function to plot GraphSpace objects in ggplot2
- [`plot(`*`<GraphSpaceInterface>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/plot.GraphSpaceInterface.md)
  : Plot GraphSpace objects

## Themes

- [`theme_gspace_th0()`](https://sysbiolab.github.io/RGraphSpace/reference/theme_gspace.md)
  [`theme_gspace_th1()`](https://sysbiolab.github.io/RGraphSpace/reference/theme_gspace.md)
  [`theme_gspace_th2()`](https://sysbiolab.github.io/RGraphSpace/reference/theme_gspace.md)
  [`theme_gspace_th3()`](https://sysbiolab.github.io/RGraphSpace/reference/theme_gspace.md)
  [`theme_gspace_coords()`](https://sysbiolab.github.io/RGraphSpace/reference/theme_gspace.md)
  [`theme_gspace_legend()`](https://sysbiolab.github.io/RGraphSpace/reference/theme_gspace.md)
  : RGraphSpace ggplot2 themes

## Utilities

- [`gs_compute()`](https://sysbiolab.github.io/RGraphSpace/reference/gs_compute.md)
  : Apply igraph functions to the graph inside a GraphSpace
- [`gs_distances()`](https://sysbiolab.github.io/RGraphSpace/reference/gs_distances.md)
  : Distances between nodes
- [`as_colorraster()`](https://sysbiolab.github.io/RGraphSpace/reference/as_colorraster.md)
  : Map numeric values to a color raster
- [`sfshape_star()`](https://sysbiolab.github.io/RGraphSpace/reference/sfshape_stars.md)
  [`sfshape_stars()`](https://sysbiolab.github.io/RGraphSpace/reference/sfshape_stars.md)
  : Build star polygons
- [`sfshape_ngon()`](https://sysbiolab.github.io/RGraphSpace/reference/sfshape_ngons.md)
  [`sfshape_ngons()`](https://sysbiolab.github.io/RGraphSpace/reference/sfshape_ngons.md)
  : Build regular polygons

## Import and export

- [`as.GraphSpace()`](https://sysbiolab.github.io/RGraphSpace/reference/as.GraphSpace.md)
  : Convert objects to GraphSpace
- [`gs_to_spe()`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-export.md)
  [`gs_to_sfe()`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-export.md)
  [`gs_to_sce()`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-export.md)
  [`gs_to_seurat()`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-export.md)
  [`as.Seurat(`*`<GraphSpace>`*`)`](https://sysbiolab.github.io/RGraphSpace/reference/GraphSpace-export.md)
  : Convert GraphSpace objects to SpatialExperiment,
  SpatialFeatureExperiment, SingleCellExperiment or Seurat

## Data

- [`gtoy1`](https://sysbiolab.github.io/RGraphSpace/reference/gtoys.md)
  [`gtoy2`](https://sysbiolab.github.io/RGraphSpace/reference/gtoys.md)
  : Toy 'igraph' objects
- [`gs_image_toy`](https://sysbiolab.github.io/RGraphSpace/reference/gs_image_toy.md)
  : Toy 'GraphSpace' object

## Internal

- [`GeomEdgeSpace`](https://sysbiolab.github.io/RGraphSpace/reference/GeomEdgeSpace.md)
  : GeomEdgeSpace: a ggplot2 prototype for GraphSpace-class methods
- [`GeomNodeSpace`](https://sysbiolab.github.io/RGraphSpace/reference/GeomNodeSpace.md)
  : GeomNodeSpace: a ggplot2 prototype for GraphSpace-class methods
- [`StatEdgeSpace`](https://sysbiolab.github.io/RGraphSpace/reference/StatEdgeSpace.md)
  : Attribute Processing for GeomEdgeSpace
- [`StatNodeSpace`](https://sysbiolab.github.io/RGraphSpace/reference/StatNodeSpace.md)
  : Attribute Processing for GeomNodeSpace

## Package

- [`RGraphSpace`](https://sysbiolab.github.io/RGraphSpace/reference/RGraphSpace-package.md)
  [`RGraphSpace-package`](https://sysbiolab.github.io/RGraphSpace/reference/RGraphSpace-package.md)
  : RGraphSpace: Rendering Graphs as Coherent Spatial Objects in
  'ggplot2'
