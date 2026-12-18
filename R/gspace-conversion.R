
#-------------------------------------------------------------------------------
#' Convert objects to GraphSpace
#' 
#' S3 generic function for creating \code{GraphSpace} from other objects.
#' 
#' @details
#' Unified entry point for converting graph, spatial, and high-dimensional 
#' data into a \code{GraphSpace} object.
#' 
#' Graph objects are imported either through native methods or via
#' \link[tidygraph]{as_tbl_graph} when available. They keep their
#' direction; loops and multiple edges are removed unless
#' \code{simplify = FALSE} is passed on to \code{\link{GraphSpace}}.
#'
#' For \code{SummarizedExperiment}, \code{SingleCellExperiment}, 
#' \code{SpatialExperiment}, \code{SpatialFeatureExperiment} and 
#' \code{Seurat} objects, cells become nodes, 
#' cell metadata (\code{colData()} or \code{meta.data}) become node 
#' attributes, and an assay or layer becomes the feature data 
#' (\code{\link{gs_fdata}}). Node coordinates are taken from:
#' \itemize{
#'   \item \code{SummarizedExperiment}: the \code{x} and \code{y} columns of 
#'   \code{colData()}.
#'   \item \code{SingleCellExperiment}: the first two dimensions of a 
#'   reduction in \code{reducedDims()}.
#'   \item \code{SpatialExperiment}: \code{spatialCoords()} 
#'   (\code{space = "spatial"}), or a reduction in \code{reducedDims()} 
#'   (\code{space = "embedding"}).
#'   \item \code{SpatialFeatureExperiment}: as for \code{SpatialExperiment}.
#'   With \code{space = "spatial"}, \code{colGeometries()} (e.g. 
#'   \code{cellSeg}, \code{nucSeg}) also become geometry columns under 
#'   their names (see \code{\link{gs_geometry}}), except \code{centroids}, 
#'   and a \code{"micron"} unit sets \code{gs_coords_unit(gs) <- c(um = 1)}.
#'   \item \code{Seurat}: the first two dimensions of a reduction 
#'   (\code{space = "embedding"}, see \code{\link[SeuratObject]{Embeddings}}),
#'   or tissue coordinates of a field of view (\code{space = "spatial"}, see 
#'   \code{\link[SeuratObject]{GetTissueCoordinates}}).
#' }
#' When \code{reduction} is \code{NULL}, a reduction named UMAP, TSNE or 
#' PCA is used, in that order (ignoring case), else the first one.
#' 
#' Cell metadata are kept as node payloads. Columns named like fields that 
#' GraphSpace reserves (node identifiers \code{name} and \code{vertex}, 
#' coordinates \code{x} and \code{y}, and styling attributes such as 
#' \code{nodeSize}) are renamed with a suffix (e.g. \code{name.1}), with a 
#' warning.
#' 
#' Objects of classes that extend \code{\link{GraphSpaceInterface-class}} 
#' are converted by copying the interface slots, with their node data 
#' (\code{\link{gs_node_data}}) as node attributes.
#'
#' What was read is recorded so that \code{\link{gs_to_spe}}, 
#' \code{\link{gs_to_sfe}}, \code{\link{gs_to_sce}} and 
#' \code{\link{gs_to_seurat}} return it to 
#' the same place: the assay or layer read into the feature data (Seurat's 
#' \code{data} layer as \code{"logcounts"}), whether the coordinates are 
#' spatial or an embedding, the name of the reduction or field of view 
#' they came from, the name of a Seurat assay, and the name of an imported 
#' graph. Adding or replacing features with \code{\link{gs_add_features}} 
#' clears the feature data record. The records are kept in 
#' \code{getGraphSpace(gs, "pars")$coercion}.
#' 
#' @param x An object to be converted.
#' @param ... Additional arguments passed to methods.
#'
#' @return
#' A \code{GraphSpace} object.
#' 
#' @seealso
#' \code{\linkS4class{GraphSpace}}, \code{\link{gs_to_spe}}, 
#' \code{\link{gs_to_sfe}}, \code{\link{gs_to_sce}}, 
#' \code{\link{gs_to_seurat}}
#' 
#' @examples
#' data('gtoy1', package = 'RGraphSpace')
#' 
#' # From igraph or tidygraph objects
#' gs <- as.GraphSpace(gtoy1)
#' gs <- as.GraphSpace(tidygraph::as_tbl_graph(gtoy1))
#' 
#' # From a data.frame of node coordinates (a graph without edges)
#' df <- data.frame(x = c(0, 1, 2), y = c(0, 1, 0),
#'   row.names = c("a", "b", "c"))
#' gs <- as.GraphSpace(df)
#'
#' @export
as.GraphSpace <- function(x, ...) {
  # Extensions of GraphSpaceInterface, whatever other classes they extend
  if (inherits(x, "GraphSpaceInterface") && !inherits(x, "GraphSpace")) {
    return(.gs_from_interface(x))
  }
  UseMethod("as.GraphSpace")
}

# The interface slots, with the node data (gs_node_data()) as node payloads
.gs_from_interface <- function(x) {
  gs <- methods::new("GraphSpace")
  for (s in methods::slotNames("GraphSpaceInterface")) {
    methods::slot(gs, s) <- methods::slot(x, s)
  }
  gs@nodes <- .gs_add_render_data(x)
  validObject(gs)
  gs
}

#-------------------------------------------------------------------------------
#' @rdname as.GraphSpace
#' @importFrom tidygraph as_tbl_graph
#' @export
as.GraphSpace.default <- function(x, ...) {
  
  y <- tryCatch( as_tbl_graph(x),
    error = function(e) NULL
  )
  
  if (!is.null(y)) {
    rlang::inform(paste0(
      "No native 'as.GraphSpace' method for class '", class(x)[1], "'; ",
      "converted via 'as_tbl_graph()'. Verify the resulting graph ",
      "structure if this wasn't the intended input."
    ))
    return(GraphSpace(y, ...))
  } else {
    y <- tryCatch( as.data.frame(x),
      error = function(e) NULL
    )
    if (!is.null(y)){
      rlang::inform(paste0(
        "No native 'as.GraphSpace' method for class '", class(x)[1], "'; ",
        "converted via 'as.data.frame()'. Verify the resulting graph ",
        "structure if this wasn't the intended input."
      ))
      return(GraphSpace(y, ...))
    }
  }
  
  rlang::abort(paste0(
    "No 'as.GraphSpace' method available for class ",
    paste(class(x), collapse = ", "),
    ", and conversion via 'as.data.frame()' failed."
  ))
  
}

#-------------------------------------------------------------------------------
#' @rdname as.GraphSpace
#' @export
as.GraphSpace.igraph <- function(x, ...) {
  GraphSpace(x, ...)
}

#-------------------------------------------------------------------------------
#' @rdname as.GraphSpace
#' @export
as.GraphSpace.tbl_graph <- function(x, ...) {
  GraphSpace(x, ...)
}

#-------------------------------------------------------------------------------
#' @rdname as.GraphSpace
#' @export
as.GraphSpace.data.frame <- function(x, ...) {
  GraphSpace(x, ...)
}

#-------------------------------------------------------------------------------
#' @rdname as.GraphSpace
#' @export
as.GraphSpace.DFrame <- function(x, ...) {
  rlang::inform(
    "Creating 'GraphSpace' from 'DFrame' via 'as.data.frame()'..."
  )
  x <- as.data.frame(x)
  GraphSpace(x, ...)
}

#-------------------------------------------------------------------------------
#' @rdname as.GraphSpace
#' @export
as.GraphSpace.matrix <- function(x, ...) {
  rlang::inform(
    "Creating 'GraphSpace' from 'matrix' via 'as.data.frame()'..."
  )
  x <- as.data.frame(x)
  GraphSpace(x, ...)
}

#-------------------------------------------------------------------------------
#' @rdname as.GraphSpace
#' @param assay Name of the assay in a \code{SummarizedExperiment}, 
#' \code{SingleCellExperiment} or \code{SpatialExperiment} object to use as 
#' feature data (see \code{\link[SummarizedExperiment]{assay}}).
#' @export
as.GraphSpace.SummarizedExperiment <- function(x, assay = "counts", ...) {
  
  rlang::inform("Creating 'GraphSpace' from 'SummarizedExperiment'...")
  
  if (!requireNamespace("SummarizedExperiment", quietly = TRUE)) {
    rlang::abort("Package 'SummarizedExperiment' is required for conversion.")
  }
  .gs_check_se_names(x)
  
  # Coordinates: 'x' and 'y' columns of colData()
  cdata <- .gs_coldata_df(x)
  if (!all(c("x", "y") %in% colnames(cdata))) {
    rlang::abort(c(
      "x" = "No node coordinates found in 'colData(x)'.",
      "i" = "A 'SummarizedExperiment' needs 'x' and 'y' columns in 'colData()'.",
      "*" = paste("Embeddings are read from 'SingleCellExperiment' objects,",
        "and tissue coordinates from 'SpatialExperiment' objects.")
    ))
  }
  coordinates <- cdata[, c("x", "y"), drop = FALSE]
  
  # What x and y represent is unknown here, so nothing is recorded for them;
  # as they are the coordinates, they are not added again as metadata
  .gs_from_se(x, coordinates, assay, skip = c("x", "y"))
  
}

#-------------------------------------------------------------------------------
#' @rdname as.GraphSpace
#' @param reduction Name of the reduction to use as node coordinates, for 
#' \code{SingleCellExperiment} objects, \code{SpatialExperiment} objects 
#' with \code{space = "embedding"}, and \code{Seurat} objects with 
#' \code{space = "embedding"}. If \code{NULL} (default), see details.
#' @param graph Optional name of a cell-cell graph to import as edges: one 
#' of \code{\link[SeuratObject]{Graphs}} for \code{Seurat} objects (e.g. 
#' \code{"RNA_snn"}), or one of \code{\link[SingleCellExperiment]{colPairNames}} 
#' for \code{SingleCellExperiment} and \code{SpatialExperiment} objects. 
#' Values become edge attribute \code{weight}; to keep the strongest edges, 
#' see \code{\link{gs_subset_edges}}. If \code{NULL} (default), no edges 
#' are imported.
#' @param directed For \code{graph}: if \code{FALSE} (default), one 
#' undirected edge per pair of cells, with the larger value; if \code{TRUE}, 
#' one edge \code{i -> j} per value.
#' @param simplify For \code{graph}: if \code{TRUE} (default), the diagonal 
#' (values of a cell to itself) is left out; if \code{FALSE}, it becomes 
#' loops. In nearest-neighbor graphs, the diagonal is usually an artifact 
#' (each cell is its own neighbor); a message is shown when it may be 
#' genuine.
#' @export
as.GraphSpace.SingleCellExperiment <- function(x, assay = "counts", 
  reduction = NULL, graph = NULL, directed = FALSE, simplify = TRUE, ...) {
  
  rlang::inform("Creating 'GraphSpace' from 'SingleCellExperiment'...")
  
  if (!requireNamespace("SingleCellExperiment", quietly = TRUE)) {
    rlang::abort("Package 'SingleCellExperiment' is required for conversion.")
  }
  .gs_check_se_names(x)
  
  # Coordinates: the first two dimensions of a reduction
  emb <- .gs_sce_embedding(x, reduction)
  
  gs <- .gs_from_se(x, emb$coordinates, assay, 
    edges = .gs_sce_graph_edges(x, graph, directed, simplify),
    directed = directed, simplify = simplify)
  
  # Record what the coordinates represent, for the reverse coercion
  .gs_coercion_set(gs, coord.type = "embedding", coord.name = emb$name,
    graph = graph)
  
}

#-------------------------------------------------------------------------------
#' @rdname as.GraphSpace
#' @export
as.GraphSpace.SpatialExperiment <- function(x, assay = "counts", 
  space = c("spatial", "embedding"), reduction = NULL, graph = NULL, 
  directed = FALSE, simplify = TRUE, ...) {
  
  space <- rlang::arg_match(space)
  
  rlang::inform(sprintf("Creating 'GraphSpace' from '%s'...", class(x)[1]))
  
  if (!requireNamespace("SpatialExperiment", quietly = TRUE)) {
    rlang::abort("Package 'SpatialExperiment' is required for conversion.")
  }
  
  # One sample first: repeated cell names often come from several samples 
  # (e.g. Visium sections sharing barcodes)
  if (space == "spatial") .gs_check_one_sample(x)
  .gs_check_se_names(x)
  
  # Embedding: the first two dimensions of a reduction, as for a
  # SingleCellExperiment
  if (space == "embedding") {
    emb <- .gs_sce_embedding(x, reduction)
    gs <- .gs_from_se(x, emb$coordinates, assay, 
      edges = .gs_sce_graph_edges(x, graph, directed, simplify),
      directed = directed, simplify = simplify)
    return(.gs_coercion_set(gs, coord.type = "embedding", 
      coord.name = emb$name, graph = graph))
  }
  
  # Spatial: tissue coordinates of one sample. spatialCoords are stored 
  # column-aligned in int_colData, so position is authoritative (row 
  # names, when present, may be left over from the reader)
  coordinates <- SpatialExperiment::spatialCoords(x)
  rownames(coordinates) <- colnames(x)
  coordinates <- .gs_spatial_xy(coordinates)
  
  gs <- .gs_from_se(x, coordinates, assay, 
    edges = .gs_sce_graph_edges(x, graph, directed, simplify),
    directed = directed, simplify = simplify)
  
  # Record what the coordinates represent, for the reverse coercion
  .gs_coercion_set(gs, coord.type = "spatial", graph = graph)
  
}

#-------------------------------------------------------------------------------
#' @rdname as.GraphSpace
#' @export
as.GraphSpace.SpatialFeatureExperiment <- function(x, assay = "counts", 
  space = c("spatial", "embedding"), reduction = NULL, graph = NULL, 
  directed = FALSE, simplify = TRUE, ...) {
  
  space <- rlang::arg_match(space)
  
  gs <- as.GraphSpace.SpatialExperiment(x, assay = assay, space = space, 
    reduction = reduction, graph = graph, directed = directed, 
    simplify = simplify, ...)
  
  # Geometries and unit belong to the tissue coordinates
  if (space == "embedding") return(gs)
  
  # colGeometries, as geometry columns under their names; point centroids 
  # are the node coordinates themselves
  for (nm in SpatialFeatureExperiment::colGeometryNames(x)) {
    g <- sf::st_geometry(SpatialFeatureExperiment::colGeometry(x, nm))
    if (nm == "centroids" && all(sf::st_geometry_type(g) == "POINT")) next
    rlang::inform(
      sprintf("Adding geometry '%s' from 'colGeometries()'...", nm))
    gs_geometry(gs, nm) <- g
  }
  
  # Coordinates in microns: one coordinate unit is 1 um
  if (identical(SpatialFeatureExperiment::unit(x), "micron")) {
    gs_coords_unit(gs) <- c(um = 1)
  }
  
  gs
  
}

#-------------------------------------------------------------------------------
#' @rdname as.GraphSpace
#'
#' @param layer Name of the layer in the \code{\link[SeuratObject]{Seurat}} object 
#' from which node data should be retrieved 
#' (see \code{\link[SeuratObject]{LayerData}}). If \code{NULL}, the 
#' \code{data} layer is used when available, else \code{counts}.
#' @param space What the node coordinates are: \code{"embedding"} or 
#' \code{"spatial"} (tissue coordinates).
#' The default is \code{"spatial"} for \code{SpatialExperiment} objects; 
#' for \code{Seurat} objects (\code{NULL}), \code{"embedding"} if the 
#' object has a reduction, else \code{"spatial"}.
#' @param fov For \code{Seurat} objects with \code{space = "spatial"}: 
#' name of the field of view holding the tissue coordinates. Seurat keeps 
#' them in spatial image objects (\code{\link[SeuratObject]{SpatialImage}},
#' such as \code{\link[SeuratObject]{FOV}} or a Visium slice), whose names 
#' are listed by \code{\link[SeuratObject]{Images}}. If \code{NULL} 
#' (default), the first one of the default assay, else the first one. Only 
#' coordinates are imported, not images.
#' 
#' @export
as.GraphSpace.Seurat <- function(x, layer = NULL,
  space = NULL, reduction = NULL, fov = NULL, 
  graph = NULL, directed = FALSE, simplify = TRUE, ...) {
  
  rlang::inform("Creating 'GraphSpace' from 'Seurat'...")
  
  if (!requireNamespace("SeuratObject", quietly = TRUE)) {
    rlang::abort("Package 'SeuratObject' is required for Seurat conversion.")
  }
  
  # Default: a reduction if there is one, else a field of view
  if (is.null(space)) {
    space <- if (length(SeuratObject::Reductions(x)) == 0L && 
        length(SeuratObject::Images(x)) > 0L) "spatial" else "embedding"
  }
  space <- rlang::arg_match(space, c("embedding", "spatial"))
  
  # Get node coordinates
  if (space == "embedding"){
    
    coord.name <- .gs_pick_reduction(SeuratObject::Reductions(x), reduction)
    coordinates <- .gs_embedding_xy(
      SeuratObject::Embeddings(x, reduction = coord.name), coord.name)
    
  } else {
    
    if (length(SeuratObject::Images(x)) == 0){
      rlang::abort("No spatial coordinates found.")
    }
    coord.name <- .gs_seurat_fov(x, fov)
    .gs_check_one_image(x, coord.name)
    
    coordinates <- as.data.frame(SeuratObject::GetTissueCoordinates(
      object = x, image = coord.name, ...))
    
    # Some methods return cell names in a 'cell' column, either with
    # sequential row names (e.g. FOV centroids) or repeating the row names
    # (e.g. VisiumV2); when available, 'cell' takes precedence
    if ("cell" %in% colnames(coordinates)) {
      cells <- as.character(coordinates$cell)
      if (!anyDuplicated(cells) && setequal(cells, colnames(x))) {
        rownames(coordinates) <- cells
        coordinates <- coordinates[colnames(x), , drop = FALSE]
        coordinates$cell <- NULL
      }
    }
    coordinates <- .gs_spatial_xy(coordinates)
    
  }
  
  # Check 'coordinates' alignment; will preserve internal ordering 
  # with with 'x' default identifiers
  .check_id_alignment(
    ids = rownames(coordinates), ref_ids = colnames(x),
    id_label = "coordinate row names", 
    ref_label = "'colnames(x)' identifiers"
  )
  rownames(coordinates) <- colnames(x)
  
  # Edges from a Seurat graph (e.g. 'RNA_snn'), if requested
  edges <- NULL
  if (!is.null(graph)) {
    if (!graph %in% SeuratObject::Graphs(x)) {
      rlang::abort(c("x" = sprintf("Graph '%s' not found.", graph),
        "i" = sprintf("Available graphs: %s.", 
          .gs_preview(SeuratObject::Graphs(x)))))
    }
    edges <- .gs_graph_edges(x[[graph]], colnames(x), directed, simplify)
  }
  
  # Create GraphSpace
  coordinates$nodeSize <- 1
  gs <- .gs_build(coordinates, edges, directed, simplify)
  
  # Add cell metadata
  gs <- .gs_add_cdata(gs, x[[]], ids = colnames(x))
  
  # Add fdata; as in LayerData(), the 'data' layer when available,
  # else 'counts'
  if (is.null(layer)) {
    layer <- if ("data" %in% SeuratObject::Layers(x)) "data" else "counts"
  }
  rlang::inform("Adding 'layer' data to the 'GraphSpace' object...")
  fdata <- SeuratObject::LayerData(x, layer = layer)
  if (is.null(fdata)) {
    rlang::abort(c("x" = "LayerData() returned NULL.",
      "i" = sprintf("Layer '%s' may not exist.", layer)))
  }
  .check_id_alignment(
    ids = colnames(fdata), ref_ids = colnames(x),
    id_label = sprintf("'%s' layer col names", layer),
    ref_label = "'colnames(x)' identifiers"
  )
  colnames(fdata) <- colnames(x)
  gs_fdata(gs) <- fdata
  
  # Record what the feature data hold and what the coordinates represent,
  # for the reverse coercion; Seurat's 'data' layer holds log-normalized
  # values
  gs <- .gs_coercion_set(gs,
    fdata.type = if (layer == "data") "logcounts" else layer,
    coord.type = space, coord.name = coord.name, 
    assay = SeuratObject::DefaultAssay(x), graph = graph)
  
  # Segmentation boundaries of the field of view, as geometries
  if (space == "spatial") gs <- .gs_seurat_geometries_in(gs, x[[coord.name]])
  gs
  
}

################################################################################
### Forward coercion helpers
################################################################################

#-------------------------------------------------------------------------------
# A GraphSpace holds one coordinate space, so tissue coordinates come from 
# one 'sample_id'
.gs_check_one_sample <- function(x) {
  ids <- unique(x$sample_id)
  if (length(ids) > 1L) {
    shown <- if (length(ids) > 3L) c(ids[1:3], "...") else ids
    rlang::abort(c(sprintf(paste("The %s has %d 'sample_id' values (%s),",
      "each with its own tissue coordinates; a GraphSpace holds one",
      "coordinate space."), class(x)[1], length(ids), 
      paste(shown, collapse = ", ")),
      "i" = sprintf("Keep one, e.g. `x[, x$sample_id == \"%s\"]`.", ids[1])))
  }
}

#-------------------------------------------------------------------------------
# Same for Seurat: tissue coordinates come from one image, which must 
# cover all cells
.gs_check_one_image <- function(x, image) {
  images <- SeuratObject::Images(x)
  if (length(images) > 1L && 
      length(SeuratObject::Cells(x[[image]])) < ncol(x)) {
    shown <- if (length(images) > 3L) c(images[1:3], "...") else images
    rlang::abort(c(sprintf(paste("The Seurat object has %d images (%s),",
      "each with its own cells and coordinates; a GraphSpace holds one",
      "coordinate space."), length(images), paste(shown, collapse = ", ")),
      "i" = sprintf(paste("Keep the cells of one, e.g.",
        "`subset(x, cells = Cells(x[[\"%s\"]]))`."), image)))
  }
}

#-------------------------------------------------------------------------------
# Cells must be named, to name the nodes
.gs_check_se_names <- function(x) {
  if (is.null(colnames(x)) || anyNA(colnames(x)) || 
      anyDuplicated(colnames(x))) {
    rlang::abort(c(
      "x" = "Cells must have unique names to become nodes.",
      "i" = "Set them with `colnames(x) <- ...`."
    ))
  }
  invisible(TRUE)
}

#-------------------------------------------------------------------------------
# Shared by the SummarizedExperiment-based methods: aligns 'coordinates' 
# (a data.frame with 'x' and 'y', one row per cell) with the cells, adds 
# colData() as node attributes (except columns in 'skip'), builds the 
# GraphSpace (with 'edges', if given), and adds an assay as feature data, 
# recording what it holds. The caller records what the coordinates 
# represent
.gs_from_se <- function(x, coordinates, assay = "counts", skip = NULL,
  edges = NULL, directed = FALSE, simplify = TRUE) {
  
  .check_id_alignment(
    ids = rownames(coordinates), ref_ids = colnames(x),
    id_label = "coordinate row names", 
    ref_label = "'colnames(x)' identifiers"
  )
  rownames(coordinates) <- colnames(x)
  
  # Create GraphSpace
  coordinates$nodeSize <- 1
  gs <- .gs_build(coordinates, edges, directed, simplify)
  
  # Add colData, keeping column names as they are (no make.names())
  cdata <- .gs_coldata_df(x)
  gs <- .gs_add_cdata(gs, cdata, ids = colnames(x), skip = skip)
  
  # Add fdata
  if (length(SummarizedExperiment::assays(x)) == 0L) {
    rlang::inform(
      "No assay data found; returning a 'GraphSpace' without features.")
    return(gs)
  }
  .validate_gs_args("singleString", "assay", assay)
  anames <- SummarizedExperiment::assayNames(x)
  if (!assay %in% anames) {
    rlang::abort(c("x" = sprintf("Assay '%s' not found.", assay),
      "i" = sprintf("Available assays: %s.", .gs_preview(anames))))
  }
  rlang::inform("Adding 'assay' data to the 'GraphSpace' object...")
  if (nrow(x) > 0 && is.null(rownames(x))) {
    rlang::abort(c("Genes have no names.",
      "*" = "Set `rownames(x)` first (e.g. gene IDs or symbols)."))
  }
  fdata <- as(SummarizedExperiment::assay(x, assay), "dgCMatrix")
  .check_id_alignment(
    ids = colnames(fdata), ref_ids = colnames(x),
    id_label = sprintf("'%s' assay col names", assay), 
    ref_label = "'colnames(x)' identifiers"
  )
  colnames(fdata) <- colnames(x)
  gs_fdata(gs) <- fdata
  
  # Record what the feature data hold, for the reverse coercion
  .gs_coercion_set(gs, fdata.type = assay)
  
}

#-------------------------------------------------------------------------------
# Adds cell metadata ('cdata', one row per cell) to 'gs' as node payloads
# (in @nodes only, not in the graph). Columns named like fields GraphSpace 
# reserves (node identifiers, coordinates and styling attributes) are 
# renamed, with a warning, so that they neither replace nor are replaced by 
# those fields; columns in 'skip' are left out
.gs_add_cdata <- function(gs, cdata, ids, skip = NULL) {
  
  cdata <- cdata[, setdiff(colnames(cdata), skip), drop = FALSE]
  if (ncol(cdata) == 0L) return(gs)
  
  .check_id_alignment(
    ids = rownames(cdata), ref_ids = ids,
    id_label = "data row names", 
    ref_label = "'colnames(x)' identifiers"
  )
  rownames(cdata) <- ids
  
  reserved <- unique(c(.gs_protected_node_cols(ext = TRUE),
    names(.get_default_vatt())))
  hits <- intersect(colnames(cdata), reserved)
  if (length(hits) > 0L) {
    # unique, as 'x.1' may also be a column
    renamed <- make.unique(c(colnames(cdata), paste0(hits, ".1")))
    renamed <- renamed[-seq_len(ncol(cdata))]
    colnames(cdata)[match(hits, colnames(cdata))] <- renamed
    rlang::warn(c(
      "!" = sprintf("Metadata column(s) renamed, as GraphSpace reserves %s: %s.",
        "their names", paste0("'", hits, "' -> '", renamed, "'", 
          collapse = ", ")),
      "i" = paste("Reserved: node identifiers ('name', 'vertex'),",
        "coordinates ('x', 'y') and styling attributes (e.g. 'nodeSize').")
    ))
  }
  
  # Columns of nested tables are used by name too (plots, filters): those 
  # that repeat other names are made unique (e.g. 'group' -> 'group.1')
  tabs <- names(cdata)[vapply(cdata, is.data.frame, logical(1))]
  for (nm in tabs) {
    cols <- names(cdata[[nm]])
    taken <- c(reserved, .gs_flat_names(cdata, exclude = nm))
    hits <- cols %in% taken
    if (!any(hits)) next
    renamed <- make.unique(c(taken, cols))[-seq_along(taken)]
    names(cdata[[nm]]) <- renamed
    rlang::warn(sprintf("Columns of table '%s' renamed: %s.", nm, 
      paste0("'", cols[hits], "' -> '", renamed[hits], "'", collapse = ", ")))
  }
  
  # Geometries (sfc columns) are registered as such; the other columns are
  # node payloads, in @nodes only, not in the graph
  cdata <- cdata[rownames(gs@nodes), , drop = FALSE]
  geoms <- .gs_geometry_cols(cdata)
  for (nm in geoms) gs_geometry(gs, nm) <- cdata[[nm]]
  cdata <- cdata[, setdiff(colnames(cdata), geoms), drop = FALSE]
  gs@nodes[colnames(cdata)] <- cdata
  gs
  
}

#-------------------------------------------------------------------------------
# GraphSpace from node data ('coordinates', one row per node, named by node)
# and, optionally, an edge list ('from', 'to', 'weight'). The graph is built 
# with its edges at once, as adding many edges afterwards is slow
.gs_build <- function(coordinates, edges = NULL, directed = FALSE, 
  simplify = TRUE) {
  if (is.null(edges)) {
    gs <- GraphSpace(coordinates, simplify = simplify)
    if (directed) gs <- gs_set_edges(gs, NULL, directed = TRUE)
    return(gs)
  }
  vertices <- cbind(name = rownames(coordinates), coordinates)
  GraphSpace(igraph::graph_from_data_frame(edges, directed = directed, 
    vertices = vertices), simplify = simplify)
}

#-------------------------------------------------------------------------------
# Edge list of a cell x cell graph matrix (e.g. a Seurat SNN graph or an SCE 
# colPair), with the graph values as 'weight'. Undirected (default): one edge 
# per pair of cells, with the larger of its two values; directed: one edge 
# i -> j per value. Simplified (default): the diagonal is left out. Cells are 
# named by the matrix dimnames, else by 'ids' (column-aligned with the cells)
.gs_graph_edges <- function(m, ids, directed = FALSE, simplify = TRUE) {
  .validate_gs_args("singleLogical", "directed", directed)
  .validate_gs_args("singleLogical", "simplify", simplify)
  m <- .gs_as_dgc(m)
  tr <- Matrix::mat2triplet(m)
  a <- tr$i
  b <- tr$j
  w <- as.numeric(tr$x)
  if (simplify) {
    self <- a == b
    .gs_note_self(w[self & w != 0], length(ids))
    a <- a[!self]
    b <- b[!self]
    w <- w[!self]
  }
  if (!directed) {
    .gs_note_asymmetric(m)
    lo <- pmin(a, b)
    hi <- pmax(a, b)
    key <- (lo - 1) * length(ids) + hi
    o <- order(key, -w)
    o <- o[!duplicated(key[o])]
    a <- lo[o]
    b <- hi[o]
    w <- w[o]
  }
  nms <- rownames(m) %||% ids
  data.frame(from = nms[a], to = nms[b], weight = w)
}

# A diagonal left out is noted unless it looks like the self-neighbor 
# convention of nearest-neighbor graphs: one equal value on nearly every cell
.gs_note_self <- function(d, n) {
  if (length(d) == 0L) return(invisible(NULL))
  convention <- length(d) >= 0.9 * n && 
    diff(range(d)) <= sqrt(.Machine$double.eps) * max(abs(d))
  if (!convention) {
    rlang::inform(c(
      sprintf("%d self-association(s) left out; they may be genuine.", 
        length(d)),
      "*" = "Use `simplify = FALSE` to keep them as loops."))
  }
  invisible(NULL)
}

# An asymmetric graph made undirected is noted: its two directions merge
.gs_note_asymmetric <- function(m) {
  if (length(m@x) == 0L) return(invisible(NULL))
  d <- m - Matrix::t(m)
  if (length(d@x) > 0L && 
      max(abs(d@x)) > sqrt(.Machine$double.eps) * max(abs(m@x))) {
    rlang::inform(c(
      "Asymmetric graph: values in both directions of a pair were merged.",
      "i" = "Each pair keeps the larger value.",
      "*" = "Use `directed = TRUE` to keep both directions."))
  }
  invisible(NULL)
}

#-------------------------------------------------------------------------------
# Edge list of a colPair of a SingleCellExperiment (or subclass); NULL when 
# 'graph' is NULL
.gs_sce_graph_edges <- function(x, graph = NULL, directed = FALSE, 
  simplify = TRUE) {
  if (is.null(graph)) return(NULL)
  pairs <- SingleCellExperiment::colPairNames(x)
  if (!graph %in% pairs) {
    rlang::abort(c("x" = sprintf("Graph '%s' not found in `colPairs(x)`.", 
      graph), "i" = sprintf("Available: %s.", .gs_preview(pairs))))
  }
  .gs_graph_edges(SingleCellExperiment::colPair(x, graph, asSparse = TRUE),
    colnames(x), directed, simplify)
}

#-------------------------------------------------------------------------------
# The reduction to use: 'reduction' if given (it must exist), else one 
# named UMAP, TSNE or PCA, in that order (ignoring case), else the first
.gs_pick_reduction <- function(available, reduction = NULL) {
  if (length(available) == 0L) {
    rlang::abort(c(
      "x" = "No dimensional reductions found.",
      "i" = "Compute one (e.g. UMAP or PCA) to use it as node coordinates."
    ))
  }
  if (!is.null(reduction)) {
    .validate_gs_args("singleString", "reduction", reduction)
    if (!reduction %in% available) {
      rlang::abort(c(
        "x" = sprintf("Reduction '%s' not found.", reduction),
        "i" = sprintf("Available reductions: %s.", .gs_preview(available))
      ))
    }
    return(reduction)
  }
  for (pref in c("umap", "tsne", "pca")) {
    hit <- available[tolower(available) == pref]
    if (length(hit) > 0L) {
      reduction <- hit[1L]
      break
    }
  }
  reduction <- reduction %||% available[1L]
  rlang::inform(sprintf("Using reduction '%s'.", reduction))
  reduction
}

#-------------------------------------------------------------------------------
# The first two dimensions of an embedding, as a data.frame with columns 
# 'x' and 'y'
.gs_embedding_xy <- function(emb, name) {
  emb <- as.matrix(emb)
  if (ncol(emb) < 2L) {
    rlang::abort(sprintf(
      "Reduction '%s' must contain at least two dimensions.", name))
  }
  emb <- as.data.frame(emb[, seq_len(2), drop = FALSE])
  colnames(emb) <- c("x", "y")
  emb
}

#-------------------------------------------------------------------------------
# Spatial coordinates as a data.frame with columns 'x' and 'y' (other columns 
# are kept); unnamed columns, occasionally returned by some methods, are removed
.gs_spatial_xy <- function(coordinates) {
  coordinates <- as.data.frame(coordinates)
  coordinates <- coordinates[, nzchar(colnames(coordinates)), drop = FALSE]
  if (nrow(coordinates) == 0L || ncol(coordinates) < 2L) {
    rlang::abort("No valid spatial coordinates found.")
  }
  if (!all(c("x", "y") %in% colnames(coordinates))) {
    # 'X' and 'Y' (any case) are x and y; other columns (e.g. 'Z') stay 
    # as node attributes, not coordinates
    xy <- match(c("x", "y"), tolower(colnames(coordinates)))
    if (!anyNA(xy)) {
      colnames(coordinates)[xy] <- c("x", "y")
    } else if (ncol(coordinates) == 2L) {
      colnames(coordinates) <- c("x", "y")
    } else {
      rlang::abort("Spatial coordinates must contain 'x' and 'y' columns.")
    }
  }
  coordinates
}

#-------------------------------------------------------------------------------
# Embedding of a SingleCellExperiment (or subclass), with the reduction name
.gs_sce_embedding <- function(x, reduction = NULL) {
  name <- .gs_pick_reduction(SingleCellExperiment::reducedDimNames(x), 
    reduction)
  emb <- SingleCellExperiment::reducedDim(x, name)
  list(coordinates = .gs_embedding_xy(emb, name), name = name)
}

#-------------------------------------------------------------------------------
# Field of view of a Seurat object (an entry of Images()): 'fov' if given, 
# else as Seurat's default, the first one of the default assay, else the 
# first one
.gs_seurat_fov <- function(x, fov = NULL) {
  if (!is.null(fov)) return(fov)
  own <- SeuratObject::Images(x, assay = SeuratObject::DefaultAssay(x))
  if (length(own) > 0L) own[[1L]] else SeuratObject::Images(x)[[1L]]
}

#-------------------------------------------------------------------------------
.check_id_alignment <- function(ids, ref_ids,
  id_label = "identifiers",
  ref_label = "reference identifiers") {
  
  if (length(ids) != length(ref_ids)) {
    rlang::abort(c(
      sprintf("Unable to align %s with %s.", id_label, ref_label),
      "x" = sprintf("The number of %s does not match the number of %s.", 
        id_label, ref_label)
    ))
  }
  
  bl <- ids == ref_ids
  if (!all(bl)) {
    n <- sum(!bl)
    pct <- round(100 * n / length(bl))
    rlang::warn(c(
      sprintf("%d of %d (%d%%) %s did not match %s.", n, length(bl), 
        pct, id_label, ref_label),
      "i" = sprintf("%s will be overwritten with %s by position.", 
        id_label, ref_label),
      "!" = "If the two are not already in the same order, values will be misaligned."
    ))
  }
  
  invisible(TRUE)
}

#-------------------------------------------------------------------------------
# Records kept by as.GraphSpace() for the reverse coercion, under
# @pars$coercion: 'fdata.type' (what the feature data hold; cleared by
# gs_add_features()), 'coord.type' (what the coordinates represent),
# 'coord.name' (the reduction or image they came from), 'assay' (the 
# Seurat assay name) and 'graph' (the name of an imported graph). 
# Setting an entry to NULL removes it; an empty record 
# removes @pars$coercion
.gs_coercion_get <- function(x, name) {
  x@pars$coercion[[name]]
}
.gs_coercion_set <- function(x, ...) {
  rec <- utils::modifyList(x@pars$coercion %||% list(), list(...))
  x@pars$coercion <- if (length(rec) > 0L) rec else NULL
  x
}

################################################################################
### Reverse coercion: 
### GraphSpace -> SpatialExperiment / SingleCellExperiment / Seurat
################################################################################

#-------------------------------------------------------------------------------
#' Convert GraphSpace objects to SpatialExperiment, 
#' SpatialFeatureExperiment, SingleCellExperiment or Seurat
#'
#' Coerce a \code{GraphSpace} object into a 
#' \code{\link[SpatialExperiment]{SpatialExperiment}}, a 
#' \code{\link[SpatialFeatureExperiment]{SpatialFeatureExperiment}}, a 
#' \code{\link[SingleCellExperiment]{SingleCellExperiment}} or a 
#' \code{\link[SeuratObject]{Seurat}} object, the reverse of 
#' \code{\link{as.GraphSpace}}.
#'
#' @param x A \code{\linkS4class{GraphSpace}} object.
#' @param fdata.type What the feature data (\code{\link{gs_fdata}}) hold,
#' such as \code{"counts"} or \code{"logcounts"}; it sets where they are
#' stored (see details). If \code{NULL} (default), the type recorded by
#' \code{\link{as.GraphSpace}} is used, or \code{"counts"} if none was 
#' recorded.
#' @param raw A single logical value. If \code{TRUE} (default), use the 
#' raw node coordinates, \code{gs_coords(x, raw = TRUE)}; if \code{FALSE}, 
#' the current node positions, e.g. normalized coordinates. 
#' See \code{\link{gs_coords}}.
#' @param unit Optional length unit, such as \code{"um"} or \code{"mm"}, to 
#' export the coordinates in a physical unit, using the unit set with 
#' \code{\link{gs_coords_unit}}. If \code{NULL} (default), coordinates are 
#' exported in coordinate units. See \code{\link{gs_coords}}. 
#' \code{gs_to_sfe()} exports in microns (SFE unit \code{"micron"}) with 
#' \code{unit = "um"}, or with \code{NULL} when a unit is set; otherwise in 
#' pixels (\code{"full_res_image_pixel"}).
#' @param ... Additional arguments passed to 
#' \code{\link[SpatialExperiment]{SpatialExperiment}} (e.g. 
#' \code{sample_id}), 
#' \code{\link[SpatialFeatureExperiment]{toSpatialFeatureExperiment}}, 
#' \code{\link[SingleCellExperiment]{SingleCellExperiment}}, or 
#' \code{\link[SeuratObject]{CreateSeuratObject}} (e.g. \code{project}).
#'
#' @details
#' A new object is created with the defaults of the target class. Nodes 
#' become cells (columns), and node names become cell names:
#' \itemize{
#'   \item \strong{Features}: stored as features x cells. For 
#'   \code{SpatialExperiment}, \code{SpatialFeatureExperiment} and 
#'   \code{SingleCellExperiment}, the assay named by \code{fdata.type} 
#'   (e.g. \code{"counts"}); for \code{Seurat}, the \code{counts} or 
#'   \code{data} layer (\code{"logcounts"}) of the default assay. Seurat 
#'   requires features.
#'   \item \strong{Coordinates}: \code{spatialCoords()} for 
#'   \code{SpatialExperiment} and \code{SpatialFeatureExperiment}; a 
#'   reduction for \code{SingleCellExperiment}; for \code{Seurat}, a field 
#'   of view if recorded as spatial, else a reduction. Named as recorded by 
#'   \code{\link{as.GraphSpace}}, or \code{"gspace"}; in \code{unit} if 
#'   given.
#'   \item \strong{Node data}: \code{colData()} or \code{meta.data} 
#'   columns, without structural columns, coordinates or styling 
#'   attributes. Payloads go to \code{colData()}; for \code{Seurat}, 
#'   nested tables are unnested into \code{meta.data}, and list-valued 
#'   fields are not exported.
#'   \item \strong{Geometries}: \code{colGeometries()} for 
#'   \code{SpatialFeatureExperiment}, \code{colData()} for 
#'   \code{SpatialExperiment} and \code{SingleCellExperiment}, matching the 
#'   exported coordinates; for \code{Seurat}, boundaries of the field of 
#'   view (one outline per cell: largest part kept, holes removed).
#'   \item \strong{Edges}: a cell-cell graph with \code{weight} as values 
#'   (1 without weights; parallel edges take the largest), in 
#'   \code{\link[SeuratObject]{Graphs}} for \code{Seurat} and 
#'   \code{colPairs()} otherwise, named after the imported graph or 
#'   \code{"gspace"}.
#' }
#' Images are not exported. The coercion serves downstream analysis of the 
#' nodes (e.g. annotation, clustering); to keep every component of the 
#' original object, retain it.
#'
#' \code{gs_to_seurat()} is also available as \code{as.Seurat()}, the 
#' generic of \pkg{SeuratObject}. The target packages are optional and 
#' only needed for the conversion.
#'
#' @return
#' A \code{\link[SpatialExperiment]{SpatialExperiment}}, a 
#' \code{\link[SpatialFeatureExperiment]{SpatialFeatureExperiment}}, a 
#' \code{\link[SingleCellExperiment]{SingleCellExperiment}} or a 
#' \code{\link[SeuratObject]{Seurat}} object.
#'
#' @seealso
#' \code{\link{as.GraphSpace}}, \code{\link{gs_coords}}, 
#' \code{\link{gs_coords_unit}}, \code{\link{gs_fdata}}
#'
#' @examples
#' data('gtoy1', package = 'RGraphSpace')
#' gs <- GraphSpace(gtoy1)
#' 
#' # Add a feature matrix (nodes x features)
#' feats <- matrix(as.numeric(seq_len(gs_vcount(gs) * 3)), ncol = 3,
#'   dimnames = list(rownames(gs), c("geneA", "geneB", "geneC")))
#' gs <- gs_add_features(gs, feats)
#' 
#' \dontrun{
#' 
#' if (requireNamespace("SeuratObject", quietly = TRUE)) {
#'   seu <- gs_to_seurat(gs)
#' }
#' 
#' if (requireNamespace("SingleCellExperiment", quietly = TRUE)) {
#'   sce <- gs_to_sce(gs)
#' }
#' 
#' if (requireNamespace("SpatialExperiment", quietly = TRUE)) {
#'   spe <- gs_to_spe(gs)
#' }
#' 
#' # Coordinates in micrometers, with one coordinate unit = 0.5 um
#' gs_coords_unit(gs) <- c(um = 0.5)
#' seu <- gs_to_seurat(gs, unit = "um")
#' sce <- gs_to_sce(gs, unit = "um")
#' spe <- gs_to_spe(gs, unit = "um")
#' 
#' }
#'
#' @name GraphSpace-export
#' @export
gs_to_spe <- function(x, fdata.type = NULL, raw = TRUE, unit = NULL, ...) {
  
  if (!inherits(x, "GraphSpace")) {
    rlang::abort("'x' must be a GraphSpace object.")
  }
  
  rlang::inform("Creating 'SpatialExperiment' from 'GraphSpace'...")
  
  if (!requireNamespace("SpatialExperiment", quietly = TRUE)) {
    rlang::abort("Package 'SpatialExperiment' is required for conversion.")
  }
  .validate_gs_args("singleLogical", "raw", raw)
  
  # Payloads and geometries go to colData()
  spe <- .gs_spe(x, fdata.type, raw, unit, ...)
  .gs_geometries_to_coldata(spe, x, raw, unit)
  
}

#-------------------------------------------------------------------------------
#' @rdname GraphSpace-export
#' @export
gs_to_sfe <- function(x, fdata.type = NULL, raw = TRUE, unit = NULL, ...) {
  
  if (!inherits(x, "GraphSpace")) {
    rlang::abort("'x' must be a GraphSpace object.")
  }
  
  rlang::inform("Creating 'SpatialFeatureExperiment' from 'GraphSpace'...")
  
  if (!requireNamespace("SpatialFeatureExperiment", quietly = TRUE)) {
    rlang::abort(
      "Package 'SpatialFeatureExperiment' is required for conversion.")
  }
  .validate_gs_args("singleLogical", "raw", raw)
  
  # SFE coordinates are in microns or in full-resolution image pixels; 
  # microns when a unit is set
  if (missing(unit) && !is.null(gs_coords_unit(x))) unit <- "um"
  if (!is.null(unit) && !identical(unit, "um")) {
    rlang::abort(c(
      "x" = "A SpatialFeatureExperiment holds coordinates in microns or pixels.",
      "i" = "Use `unit = \"um\"` for microns, or `unit = NULL` (pixels)."
    ))
  }
  
  # Everything but geometries, as for a SpatialExperiment
  spe <- .gs_spe(x, fdata.type, raw, unit)
  .gs_inform_fields(x, geometries = "colGeometries()")
  
  # Geometries, as colGeometries, in the frame of the exported coordinates
  SpatialFeatureExperiment::toSpatialFeatureExperiment(spe, 
    colGeometries = .gs_export_geometries(x, raw, unit),
    unit = if (is.null(unit)) "full_res_image_pixel" else "micron", ...)
  
}

#-------------------------------------------------------------------------------
#' @rdname GraphSpace-export
#' @export
gs_to_sce <- function(x, fdata.type = NULL, raw = TRUE, unit = NULL, ...) {
  
  if (!inherits(x, "GraphSpace")) {
    rlang::abort("'x' must be a GraphSpace object.")
  }
  
  rlang::inform("Creating 'SingleCellExperiment' from 'GraphSpace'...")
  
  if (!requireNamespace("SingleCellExperiment", quietly = TRUE)) {
    rlang::abort("Package 'SingleCellExperiment' is required for conversion.")
  }
  
  .validate_gs_args("singleLogical", "raw", raw)
  
  if (identical(.gs_coercion_get(x, "coord.type"), "spatial")) {
    rlang::inform(c(
      "i" = "Coordinates recorded as spatial are stored as a reduction.",
      "*" = "`gs_to_spe()` stores them as spatial coordinates."
    ))
  }
  
  # Coordinates, as a reduction named after the recorded one
  coordinates <- .gs_export_coords(x, raw, unit)
  name <- .gs_resolve_coord_name(x)
  colnames(coordinates) <- paste0(name, seq_len(2))
  
  # Node data
  cdata <- .gs_export_node_data(x)
  
  # Features (features x cells), as the assay named after what they hold;
  # an SCE can have no assays
  assays <- .gs_export_assays(x, fdata.type)
  
  sce <- SingleCellExperiment::SingleCellExperiment(assays = assays, 
    colData = cdata, reducedDims = stats::setNames(list(coordinates), name),
    ...)
  
  # Geometries go to colData(), in the frame of the reduction
  sce <- .gs_geometries_to_coldata(sce, x, raw, unit)
  
  # Edges, as a colPair
  .gs_add_colpair(sce, x)
  
}

#-------------------------------------------------------------------------------
#' @rdname GraphSpace-export
#' @export
gs_to_seurat <- function(x, fdata.type = NULL, raw = TRUE, unit = NULL, ...) {
  
  if (!inherits(x, "GraphSpace")) {
    rlang::abort("'x' must be a GraphSpace object.")
  }
  
  rlang::inform("Creating 'Seurat' from 'GraphSpace'...")
  
  if (!requireNamespace("SeuratObject", quietly = TRUE)) {
    rlang::abort("Package 'SeuratObject' is required for Seurat conversion.")
  }
  if (utils::packageVersion("SeuratObject") < "5.0.0") {
    rlang::abort("Seurat conversion requires 'SeuratObject' >= 5.0.0.")
  }
  
  .validate_gs_args("singleLogical", "raw", raw)
  
  # Features (features x cells), required by Seurat; the layer follows 
  # what they hold (checked before any heavy work)
  if (!.has_fdata(x)) {
    rlang::abort(c(
      "x" = "Seurat objects require feature data; none found in 'x'.",
      "i" = "Add features with `gs_add_features()` or `gs_fdata()<-`.",
      "*" = paste("`gs_to_spe()` and `gs_to_sce()`",
        "accept objects without features.")
    ))
  }
  layer <- .gs_seurat_layer(.gs_resolve_fdata_type(x, fdata.type))
  
  # What the coordinates represent, as recorded by as.GraphSpace()
  space <- .gs_resolve_coord_type(x)
  
  coordinates <- .gs_export_coords(x, raw, unit)
  
  fdata <- .gs_export_features(x, sparse = TRUE)
  
  # A new object with Seurat defaults; Seurat replaces '_' and '|' in 
  # feature names itself. A data-only assay has no counts layer to compute 
  # nCount and nFeature from, so Seurat's warnings about it are expected
  args <- list(...)
  args$assay <- args$assay %||% .gs_coercion_get(x, "assay") %||% "RNA"
  if (layer == "counts") {
    args$counts <- SeuratObject::CreateAssay5Object(counts = fdata)
    obj <- do.call(SeuratObject::CreateSeuratObject, args)
  } else {
    args$counts <- SeuratObject::CreateAssay5Object(data = fdata)
    obj <- suppressWarnings(do.call(SeuratObject::CreateSeuratObject, args))
  }
  assay <- SeuratObject::DefaultAssay(obj)
  
  # Node data. With a counts layer, Seurat has just computed nCount and 
  # nFeature for the exported features; imported values may be stale 
  # (e.g. after gs_add_features()), so they are not exported
  cdata <- .gs_export_node_data(x, flatten = TRUE)
  if (layer == "counts") {
    qc <- paste0(c("nCount_", "nFeature_"), assay)
    cdata <- cdata[, setdiff(colnames(cdata), qc), drop = FALSE]
  }
  # Nested tables are unnested above; meta.data holds atomic columns only,
  # so list-valued fields are not exported
  lists <- colnames(cdata)[vapply(cdata, is.list, logical(1))]
  if (length(lists) > 0L) {
    cdata <- cdata[, setdiff(colnames(cdata), lists), drop = FALSE]
    rlang::warn(c(
      "!" = sprintf("List-valued field(s) not exported: %s.", 
        .gs_preview(lists)),
      "i" = "Seurat meta.data holds atomic columns only."))
  }
  if (ncol(cdata) > 0L) {
    obj <- SeuratObject::AddMetaData(obj, metadata = cdata)
  }
  
  # Coordinates, in the object's cell order, named after the recorded 
  # reduction or field of view
  coordinates <- coordinates[SeuratObject::Cells(obj), , drop = FALSE]
  name <- .gs_resolve_coord_name(x)
  key <- SeuratObject::Key(name, quiet = TRUE)
  geoms <- .gs_geometry_cols(x@coords)
  if (space == "embedding") {
    colnames(coordinates) <- paste0(key, seq_len(2))
    obj[[name]] <- SeuratObject::CreateDimReducObject(
      embeddings = coordinates, key = key, assay = assay)
    if (length(geoms) > 0L) {
      rlang::warn(c(
        "!" = sprintf("Geometry column(s) not exported: %s.", 
          .gs_preview(geoms)),
        "i" = "Coordinates are exported as a reduction, not a field of view."
      ))
    }
  } else {
    centroids <- data.frame(x = coordinates[, 1], y = coordinates[, 2],
      cell = rownames(coordinates), stringsAsFactors = FALSE)
    # Geometries, as segmentation boundaries next to the centroids
    bounds <- c(list(centroids = SeuratObject::CreateCentroids(centroids)),
      .gs_seurat_segmentations(x, raw, unit))
    obj[[name]] <- SeuratObject::CreateFOV(coords = bounds, assay = assay, 
      key = key)
    if (length(bounds) > 1L) {
      rlang::inform(sprintf("Geometries exported to field of view '%s': %s.",
        name, .gs_preview(names(bounds)[-1L])))
    }
  }
  
  # Edges, as a Seurat graph
  graph <- .gs_export_graph(x)
  if (!is.null(graph)) {
    graph <- SeuratObject::as.Graph(graph)
    SeuratObject::DefaultAssay(graph) <- assay
    gname <- .gs_coercion_get(x, "graph") %||% paste0(assay, "_gspace")
    # names are shared by reductions, fields of view and graphs
    if (gname %in% names(obj)) gname <- paste0(assay, "_", gname)
    obj[[gname]] <- graph
  }
  
  obj
  
}

#-------------------------------------------------------------------------------
# For the as.Seurat() generic of SeuratObject
#' @rdname GraphSpace-export
#' @exportS3Method SeuratObject::as.Seurat
as.Seurat.GraphSpace <- function(x, ...) {
  gs_to_seurat(x, ...)
}

#-------------------------------------------------------------------------------
# Node coordinates as a base numeric matrix (nodes x 2), named by node,
# optionally in a physical unit (see gs_coords())
.gs_export_coords <- function(x, raw = TRUE, unit = NULL) {
  if (!raw && .is_normalized(x)) {
    rlang::inform(c(
      "i" = "Exporting normalized node positions (`raw = FALSE`).",
      "*" = "Use `raw = TRUE` to export the raw coordinates."
    ))
    bad <- .gs_unaligned_geometries(x)
    if (length(bad) > 0L) {
      rlang::warn(c(
        "!" = sprintf("Geometry not normalized with the nodes: %s.",
          .gs_preview(bad)),
        "i" = "Run `normalizeGeometry()` first, or use `raw = TRUE`."
      ))
    }
  }
  xy <- gs_coords(x, raw = raw, unit = unit)
  storage.mode(xy) <- "double"
  if (!is.null(unit)) {
    rlang::inform(sprintf("Coordinates exported in '%s'.", unit))
  }
  xy
}

#-------------------------------------------------------------------------------
# Geometry columns whose working copy is not in the frame of the node 
# positions (e.g. not normalized with the nodes): their bounding box differs 
# in size (over 5x) or position (over half the extent) from that of the 
# nodes; checked on up to 1000 evenly spaced nodes
.gs_unaligned_geometries <- function(x) {
  geoms <- .gs_geometry_cols(x@coords)
  xy <- as.matrix(x@nodes[, c("x", "y")])
  rx <- range(xy[, 1]); ry <- range(xy[, 2])
  ext <- max(diff(rx), diff(ry))
  if (length(geoms) == 0L || !is.finite(ext) || ext == 0) return(character(0))
  i <- unique(round(seq(1, nrow(xy), length.out = min(nrow(xy), 1000L))))
  Filter(function(nm) {
    g <- x@nodes[[nm]][i]
    g <- g[!sf::st_is_empty(g)]
    if (length(g) == 0L) return(FALSE)
    bb <- sf::st_bbox(g)
    size <- max(bb[["xmax"]] - bb[["xmin"]], bb[["ymax"]] - bb[["ymin"]]) / ext
    off <- sqrt(((bb[["xmin"]] + bb[["xmax"]] - sum(rx)) / 2)^2 + 
      ((bb[["ymin"]] + bb[["ymax"]] - sum(ry)) / 2)^2) / ext
    size > 5 || size < 0.2 || off > 0.5
  }, geoms)
}

#-------------------------------------------------------------------------------
# Node data for colData()/meta.data: one row per node, named by node.
# Nested tables stay nested (colData() holds them as DataFrame columns), or
# are flattened to their plot names for 'flatten = TRUE'; structural columns,
# coordinates, injected defaults and geometry fields (exported separately) 
# are left out; payloads (list-valued fields) are kept
.gs_export_node_data <- function(x, flatten = FALSE) {
  
  nodes <- if (flatten) .flatten_nested(x@nodes) else x@nodes
  
  # dropped as exported elsewhere: name as cell IDs, x/y as coordinates;
  # the other protected columns are internal; styles are GraphSpace-only
  drop <- c(.gs_protected_node_cols(), "name", "x", "y", 
    names(.get_default_vatt()))
  
  geoms <- union(setdiff(colnames(x@coords), c("x", "y")), 
    .gs_geometry_cols(nodes))
  
  keep <- setdiff(names(nodes), c(drop, geoms))
  cdata <- nodes[keep]
  rownames(cdata) <- nodes$name
  if (flatten) return(cdata)
  
  # A DataFrame, with nested tables as DataFrame columns
  cdata <- methods::as(cdata, "DataFrame")
  for (nm in names(cdata)) {
    if (is.data.frame(cdata[[nm]])) {
      cdata[[nm]] <- methods::as(cdata[[nm]], "DataFrame")
    }
  }
  cdata
  
}

#-------------------------------------------------------------------------------
# Feature matrix as features x cells; NULL without features. With
# sparse = TRUE, always a dgCMatrix (as Seurat expects); otherwise sparse
# matrices are kept and dense ones become base matrices
.gs_export_features <- function(x, sparse = FALSE) {
  
  .check_outdated_gs(x, "fdata", type = "abort")
  
  if (!.has_fdata(x)) return(NULL)
  
  fdata <- x@fdata
  
  if (sparse) {
    fdata <- .gs_as_dgc(fdata)
  } else if (!methods::is(fdata, "sparseMatrix")) {
    fdata <- as.matrix(fdata)
  }
  
  fdata
}

#-------------------------------------------------------------------------------
# Any Matrix (or base matrix) to a double, general, column-compressed
# sparse matrix ('dgCMatrix'), using the coercions recommended by Matrix
.gs_as_dgc <- function(m) {
  as(as(as(m, "dMatrix"), "generalMatrix"), "CsparseMatrix")
}

#-------------------------------------------------------------------------------
# Edges as a cell x cell sparse matrix (rows and columns in node order), with 
# edge attribute 'weight' as values (1 without weights); undirected edges are 
# stored in both directions, and parallel edges take the largest weight. 
# NULL without edges
.gs_export_graph <- function(x) {
  if (gs_ecount(x) == 0L) return(NULL)
  e <- gs_edges(x)
  ids <- x@nodes$name
  i <- match(e$name1, ids)
  j <- match(e$name2, ids)
  w <- if ("weight" %in% names(e)) e$weight else rep(1, nrow(e))
  if (!igraph::is_directed(x@graph)) {
    off <- i != j
    i <- c(i, j[off])
    j <- c(j, match(e$name1, ids)[off])
    w <- c(w, w[off])
  }
  # parallel edges: one entry per pair, with the largest weight
  key <- (i - 1) * length(ids) + j
  o <- order(key, -w)
  o <- o[!duplicated(key[o])]
  Matrix::sparseMatrix(i = i[o], j = j[o], x = w[o], 
    dims = rep(length(ids), 2), dimnames = list(ids, ids))
}

#-------------------------------------------------------------------------------
# Adds the edges of 'x' to an SCE (or subclass) as a colPair, named after 
# the graph imported by as.GraphSpace(), else 'gspace'
.gs_add_colpair <- function(sce, x) {
  graph <- .gs_export_graph(x)
  if (is.null(graph)) return(sce)
  gname <- .gs_coercion_get(x, "graph") %||% "gspace"
  SingleCellExperiment::colPair(sce, gname) <- graph
  sce
}

#-------------------------------------------------------------------------------
# What the feature data hold: 'fdata.type' if given, else the type recorded
# by as.GraphSpace(), else "counts"
.gs_resolve_fdata_type <- function(x, fdata.type = NULL) {
  if (!is.null(fdata.type)) {
    .validate_gs_args("singleString", "fdata.type", fdata.type)
    return(fdata.type)
  }
  type <- .gs_coercion_get(x, "fdata.type")
  if (is.null(type)) {
    rlang::inform(c(
      "i" = "Feature data are assumed to hold counts.",
      "*" = "Use `fdata.type` to set what they hold, e.g. \"logcounts\"."
    ))
    type <- "counts"
  }
  type
}

#-------------------------------------------------------------------------------
# What the node coordinates represent: the type recorded by as.GraphSpace()
# ("embedding" or "spatial"), else "embedding"
.gs_resolve_coord_type <- function(x) {
  .gs_coercion_get(x, "coord.type") %||% "embedding"
}

#-------------------------------------------------------------------------------
# Name of the reduction or image holding the coordinates: the one recorded 
# by as.GraphSpace(), else "gspace"
.gs_resolve_coord_name <- function(x) {
  .gs_coercion_get(x, "coord.name") %||% "gspace"
}

#-------------------------------------------------------------------------------
# Polygon geometry columns as Seurat segmentations, in the frame of the 
# exported coordinates. A segmentation holds one outline per cell: 
# multi-part polygons keep their largest part and holes are removed, with a 
# message; cells without a polygon are left out, as empty ones; columns 
# without polygons are dropped with a warning
.gs_seurat_segmentations <- function(x, raw, unit) {
  out <- list()
  ids <- x@nodes$name
  for (nm in .gs_geometry_cols(x@coords)) {
    g <- gs_geometry(x, nm, raw = raw, unit = unit)
    type <- as.character(sf::st_geometry_type(g))
    ok <- type %in% c("POLYGON", "MULTIPOLYGON")
    empty <- sf::st_is_empty(g) | !ok
    if (!any(ok)) {
      rlang::warn(c(
        "!" = sprintf("Geometry column '%s' not exported.", nm),
        "i" = "Seurat segmentations hold polygons only."
      ))
      next
    }
    if (all(empty)) next
    # one outline per cell; empty cells, and cells without a polygon, 
    # are left out
    outlines <- lapply(g[!empty], .gs_outline)
    rings <- lapply(outlines, `[[`, "ring")
    simplified <- sum(vapply(outlines, `[[`, logical(1), "simplified"))
    m <- do.call(rbind, rings)
    # 'centroids' is the boundary holding the coordinates
    bname <- if (nm == "centroids") "centroids.1" else nm
    coords <- data.frame(x = m[, 1], y = m[, 2], 
      cell = rep(ids[!empty], vapply(rings, nrow, integer(1))),
      stringsAsFactors = FALSE)
    out[[bname]] <- SeuratObject::CreateSegmentation(coords, compact = TRUE)
    
    if (simplified > 0L) {
      rlang::inform(c(
        sprintf("Geometry '%s' simplified for %d cell(s).", nm, simplified),
        "i" = paste("Seurat segmentations hold one outline per cell:", 
          "largest part kept, holes removed.")
      ))
    }
    
  }
  out
}

#-------------------------------------------------------------------------------
# One outline for a polygon or multipolygon: the outer ring of its largest 
# part. 'simplified' is TRUE when parts or holes were dropped; a 
# multipolygon with one part is a polygon (columns mixing polygons and 
# multipolygons are stored as multipolygons)
.gs_outline <- function(gi) {
  if (inherits(gi, "MULTIPOLYGON")) {
    if (length(gi) > 1L) {
      parts <- sf::st_cast(sf::st_sfc(gi), "POLYGON")
      gi <- parts[[which.max(sf::st_area(parts))]]
      return(list(ring = gi[[1L]], simplified = TRUE))
    }
    gi <- gi[[1L]]
  }
  list(ring = gi[[1L]], simplified = length(gi) > 1L)
}

#-------------------------------------------------------------------------------
# Segmentation boundaries of a Seurat field of view (other than its default 
# boundary, which gave the coordinates), as geometry columns of 'gs'
.gs_seurat_geometries_in <- function(gs, fov) {
  if (!inherits(fov, "FOV") || !requireNamespace("sf", quietly = TRUE)) {
    return(gs)
  }
  bounds <- setdiff(SeuratObject::Boundaries(fov), 
    SeuratObject::DefaultBoundary(fov))
  ids <- gs@nodes$name
  for (b in bounds) {
    seg <- fov[[b]]
    if (!inherits(seg, "Segmentation")) next
    cells <- SeuratObject::Cells(seg)
    # standard segmentations hold sp polygons, converted as they are; 
    # compact ones (e.g. Visium HD) hold vertices, whose rings may be open
    g <- sf::st_as_sfc(seg)
    if (length(g) < length(cells)) {
      v <- SeuratObject::GetTissueCoordinates(seg)
      m <- cbind(v$x, v$y)
      rows <- split(seq_len(nrow(m)), factor(v$cell, levels = cells))
      g <- sf::st_sfc(lapply(rows, function(r) {
        if (any(m[r[1L], ] != m[r[length(r)], ])) r <- c(r, r[1L])
        sf::st_polygon(list(m[r, , drop = FALSE]))
      }))
    }
    # in node order; nodes without an outline get an empty polygon
    g <- c(g, sf::st_sfc(sf::st_polygon()))
    gs_geometry(gs, b) <- g[match(ids, cells, nomatch = length(g))]
  }
  gs
}

#-------------------------------------------------------------------------------
# Adds the geometry columns of 'x' to colData() of an SPE or SCE, in the frame 
# of the exported coordinates, and tells where payloads and geometries went
.gs_geometries_to_coldata <- function(obj, x, raw, unit) {
  for (nm in .gs_geometry_cols(x@coords)) {
    obj[[nm]] <- gs_geometry(x, nm, raw = raw, unit = unit)
  }
  .gs_inform_fields(x, geometries = "colData()")
  obj
}

#-------------------------------------------------------------------------------
# Tells where payloads (list-valued fields) and geometries are exported: 
# payloads to colData(), geometries to 'geometries'
.gs_inform_fields <- function(x, geometries) {
  nodes <- .flatten_nested(x@nodes)
  payloads <- names(nodes)[vapply(nodes, function(v) {
    is.list(v) && !.is_geometry(v)
  }, logical(1))]
  geoms <- .gs_geometry_cols(x@coords)
  if (length(payloads) > 0L) {
    rlang::inform(sprintf("Payloads exported to colData(): %s.", 
      .gs_preview(payloads)))
  }
  if (length(geoms) > 0L) {
    rlang::inform(sprintf("Geometries exported to %s: %s.", geometries, 
      .gs_preview(geoms)))
  }
  invisible(NULL)
}

#-------------------------------------------------------------------------------
# SpatialExperiment with the coordinates, node data, features and edges of 
# 'x'; shared by gs_to_spe() and gs_to_sfe()
.gs_spe <- function(x, fdata.type, raw, unit, ...) {
  
  # Coordinates: a base numeric matrix with columns 'x' and 'y'
  coordinates <- .gs_export_coords(x, raw, unit)
  
  # The SPE holds one sample, as a GraphSpace holds one coordinate space: a 
  # 'sample_id' payload with one value names it; with several values, they 
  # are exported as 'sample_id.1' and the SPE gets its default sample
  cdata <- .gs_export_node_data(x)
  if (length(unique(cdata$sample_id)) > 1L) {
    new <- make.unique(c(names(cdata), "sample_id.1"))[ncol(cdata) + 1L]
    names(cdata)[names(cdata) == "sample_id"] <- new
    rlang::warn(c(
      "!" = sprintf("Payload 'sample_id' exported as '%s'.", new),
      "i" = paste("In a SpatialExperiment, 'sample_id' identifies samples,",
        "each with its own coordinates.")))
  }
  
  # Features (features x cells), as the assay named after what they hold;
  # an SPE can have no assays
  assays <- .gs_export_assays(x, fdata.type)
  
  spe <- SpatialExperiment::SpatialExperiment(assays = assays, 
    colData = cdata, spatialCoords = coordinates, ...)
  
  # Edges, as a colPair
  .gs_add_colpair(spe, x)
  
}

#-------------------------------------------------------------------------------
# Geometry columns as a named list of sf data frames, one row per node, in 
# the frame of the exported coordinates: the geometry as set (raw = TRUE) 
# or the working copy, scaled to 'unit' if given; NULL without geometries
.gs_export_geometries <- function(x, raw = TRUE, unit = NULL) {
  geoms <- .gs_geometry_cols(x@coords)
  if (length(geoms) == 0L) return(NULL)
  stats::setNames(lapply(geoms, function(nm) {
    sf::st_sf(geometry = gs_geometry(x, nm, raw = raw, unit = unit), 
      row.names = x@nodes$name)
  }), geoms)
}

#-------------------------------------------------------------------------------
# Feature data as a list of one assay (features x cells), named after what 
# they hold; an empty list without features
.gs_export_assays <- function(x, fdata.type = NULL) {
  fdata <- .gs_export_features(x, sparse = FALSE)
  if (is.null(fdata)) return(list())
  stats::setNames(list(fdata), .gs_resolve_fdata_type(x, fdata.type))
}

#-------------------------------------------------------------------------------
# Seurat layer for a feature data type: raw counts go to 'counts', and
# log-normalized values ('logcounts') to 'data', Seurat's normalized layer
.gs_seurat_layer <- function(type) {
  layer <- switch(type, counts = "counts", logcounts = "data", NULL)
  if (is.null(layer)) {
    rlang::abort(sprintf(paste("Feature data of type '%s' have no Seurat",
      "layer; use `fdata.type = \"counts\"` or `\"logcounts\"`."), type))
  }
  layer
}

#-------------------------------------------------------------------------------
# colData() as a data.frame; sfc columns (geometries) need the 'sf' namespace
.gs_coldata_df <- function(x) {
  cd <- SummarizedExperiment::colData(x)
  if (any(vapply(as.list(cd), inherits, logical(1), "sfc"))) {
    .gs_require_sf("geometry columns in 'colData()'")
  }
  .gs_as_nested_df(cd)
}

# A table as a data.frame that keeps nested tables (e.g. DataFrame columns)
# as nested data.frame columns, as node payloads hold them; as.data.frame()
# would flatten them as 'table.column'
.gs_as_nested_df <- function(x) {
  out <- data.frame(row.names = rownames(x))
  for (nm in names(x)) {
    v <- x[[nm]]
    out[[nm]] <- if (length(dim(v)) == 2L) as.data.frame(v, optional = TRUE) else v
  }
  out
}
