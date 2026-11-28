
#-------------------------------------------------------------------------------
#' Manipulate node features in a GraphSpace object
#'
#' Utilities for extracting and adding node-associated features stored in the
#' \code{fdata} container of a \code{GraphSpace} object.
#'
#' @param x A \code{GraphSpace} object.
#'
#' @param value Replacement value for the selected slot or attribute.
#' 
#' @param vars Character vector specifying feature names to extract.
#' If \code{NULL}, all features are returned.
#'
#' @param as_df Logical. If \code{TRUE}, returns a \code{data.frame}.
#' Otherwise returns the original backend representation.
#'
#' @param data A matrix-like or \code{data.frame} object containing node
#' features, with node identifiers in columns (features x nodes) or in rows 
#' (nodes x features); it is stored as features x nodes.
#'
#' @details
#' \code{gs_fdata()} returns the stored matrix, features x nodes. 
#' \code{gs_fetch_features()} returns nodes x features, for the selected 
#' features.
#'
#' \code{gs_fdata<-} replaces the whole feature matrix, while 
#' \code{gs_add_features()} adds features to it, replacing those with the 
#' same names.
#' 
#' \code{gs_fdata_type()} gives what the feature data hold (e.g. 
#' \code{"logcounts"}), as recorded by \code{\link{as.GraphSpace}}, or 
#' \code{NULL}; the reverse coercions (e.g. \code{\link{gs_to_sce}}) use it 
#' by default. \code{gs_fdata_type<-} sets it.
#' 
#' @return
#' \itemize{
#'   \item \code{gs_fetch_features()} returns a matrix-like object or
#'   \code{data.frame} containing the selected node features.
#'
#'   \item \code{gs_add_features()} returns a modified
#'   \code{GraphSpace} object.
#' }
#' 
#' @seealso
#' \code{\link{GraphSpace-accessors}}
#'
#' @examples
#' library(RGraphSpace)
#' 
#' # Load a demo igraph and create a GraphSpace object
#' data('gtoy1', package = 'RGraphSpace')
#' gs <- GraphSpace(gtoy1)
#' 
#' # Add a sparse Matrix aligned to nodes
#' library(Matrix)
#' mtx <- Matrix(0, gs_vcount(gs), 2)
#' rownames(mtx) <- rownames(gs)
#' colnames(mtx) <- c("feature1","feature2")
#' gs_fdata(gs) <- mtx
#' 
#' # Feature names
#' gs_features(gs)
#' 
#' # Feature count
#' gs_nfeatures(gs)
#' 
#' # A feature matrix with node identifiers as row names
#' feats <- matrix(as.numeric(seq_len(gs_vcount(gs) * 3)), ncol = 3,
#'   dimnames = list(rownames(gs), c("geneA", "geneB", "geneC")))
#' 
#' # Add features (rows are matched and reordered to the nodes)
#' gs <- gs_add_features(gs, feats)
#' gs_features(gs)
#' 
#' # Fetch all features, or a subset as a data.frame
#' gs_fetch_features(gs)
#' gs_fetch_features(gs, vars = c("geneA", "geneC"), as_df = TRUE)
#' 
#' @aliases gs_fetch_features
#' @aliases gs_add_features
#' @aliases gs_fdata
#' @aliases gs_fdata<-
#' @aliases gs_fdata_type
#' @aliases gs_fdata_type<-
#' @aliases gs_features
#' @aliases gs_nfeatures
#' @name GraphSpace-features
NULL

################################################################################
### general feature accessors
################################################################################

#' @rdname GraphSpace-features
#' @export
setMethod("gs_fdata", "GraphSpaceInterface", function(x) {
  
  .check_outdated_gs(x, "fdata", type = "abort")
  
  x@fdata
  
})

#' @rdname GraphSpaceRender-internal
setMethod("gs_fdata", "GraphSpaceRender", function(x) x@fdata)

#' @rdname GraphSpace-features
#' @export
setReplaceMethod("gs_fdata", "GraphSpace", function(x, value) {
  
  .check_outdated_gs(x, "fdata", type = "abort")
  
  # Replace the whole feature matrix; gs_add_features() adds to it
  x@fdata <- methods::new("dgeMatrix")
  x <- gs_add_features(x, value)
  
  x
})

#' @rdname GraphSpace-features
#' @export
setMethod("gs_nfeatures", "GraphSpaceInterface", function(x) {
  
  .check_outdated_gs(x, "fdata", type = "abort")
  
  nrow(x@fdata)
  
})

#' @rdname GraphSpace-features
#' @export
setMethod("gs_features", "GraphSpaceInterface", function(x) {
  
  .check_outdated_gs(x, "fdata", type = "abort")
  
  rownames(x@fdata)
  
})

# Feature data of extensions are managed by the extension itself
#' @rdname GraphSpace-features
#' @export
setReplaceMethod("gs_fdata", "GraphSpaceInterface", function(x, value) {
  .gs_abort_extension(x, "Feature data")
})

# What the feature data hold, as recorded by as.GraphSpace()
#' @rdname GraphSpace-features
#' @export
setMethod("gs_fdata_type", "GraphSpaceInterface", function(x) {
  .gs_coercion_get(x, "fdata.type")
})

#' @rdname GraphSpace-features
#' @export
setReplaceMethod("gs_fdata_type", "GraphSpaceInterface", function(x, value) {
  if (!is.null(value)) .validate_gs_args("singleString", "value", value)
  .gs_coercion_set(x, fdata.type = value)
})

################################################################################
### add/fetch features
################################################################################

#' @rdname GraphSpace-features
#' @export
gs_fetch_features <- function(x, vars = NULL, as_df = FALSE) {
  
  if (!inherits(x, c("GraphSpaceInterface", "GraphSpaceRender"))) {
    rlang::abort("'x' must be a GraphSpace object.")
  }
  
  .check_outdated_gs(x, "fdata", type = "abort")
  
  if (!is.null(vars)) {
    .validate_gs_args("allCharacter", "vars", vars)
  }
  .validate_gs_args("singleLogical", "as_df", as_df)
  
  fdata <- gs_fdata(x)
  
  if (!.gs_is_feature_matrix(fdata)) {
    return(NULL)
  }
  
  # Stored as features x nodes; returned as nodes x features
  if (!is.null(vars)) {
    vars <- intersect(vars, rownames(fdata))
    if (length(vars) == 0) {
      return(NULL)
    }
    fdata <- fdata[vars, , drop = FALSE]
  }
  fdata <- Matrix::t(fdata)
  
  if (isTRUE(as_df)) {
    fdata <- as.data.frame(as.matrix(fdata), drop = FALSE)
  }
  
  fdata
}

#' @rdname GraphSpace-features
#' @importFrom utils head
#' @export
gs_add_features <- function(x, data) {
  
  if (inherits(x, "GraphSpaceInterface") && !inherits(x, "GraphSpace")) {
    .gs_abort_extension(x, "Feature data")
  }
  
  if (!inherits(x, "GraphSpace")) {
    rlang::abort("'x' must be a GraphSpace object.")
  }
  
  .check_outdated_gs(x, "fdata", type = "abort")
  .gs_abort_fixed_fdata(x)
  
  if (length(dim(data)) != 2) {
    rlang::abort("'data' must be two-dimensional (e.g. matrix-like object).")
  }
  
  if (is.data.frame(data)) {
    data <- tryCatch(
      Matrix::Matrix(as.matrix(data)),
      error = function(e) {
        rlang::abort("'data' could not be coerced to a Matrix object.")
      }
    )
  } else if (!inherits(data, "Matrix")) {
    data <- tryCatch(
      Matrix::Matrix(data),
      error = function(e){
        rlang::abort("'data' could not be coerced to a Matrix object.")
      }
    )
  }
  
  if (is.null(rownames(data)) || is.null(colnames(data))) {
    rlang::abort(paste("'data' must have row and column names:", 
      "node identifiers and feature names."))
  }
  
  node_ids <- gs_nodes(x)$name
  
  # Stored as features x nodes: transpose if node IDs are more prevalent
  # in rows than columns; on a tie (e.g. a node x node matrix), rows are 
  # nodes
  n_col_hits <- sum(colnames(data) %in% node_ids)
  n_row_hits <- sum(rownames(data) %in% node_ids)
  if (n_row_hits > 0 && n_row_hits >= n_col_hits) {
    data <- Matrix::t(data)
  }
  
  if (!any(colnames(data) %in% node_ids)) {
    rlang::abort("No GraphSpace node identifiers found in 'data'.")
  }
  
  if (anyDuplicated(colnames(data))) {
    rlang::abort("'data' contains duplicated identifiers.")
  }
  
  extra_ids <- setdiff(colnames(data), node_ids)
  if (length(extra_ids) > 0) {
    rlang::warn(sprintf(
      "%d node identifier(s) in 'data' do not match any node and will be dropped.",
      length(extra_ids)
    ))
  }
  
  # Subset and reorder to match node order; when already aligned, 'data'
  # is kept as it is (not copied)
  if (!identical(colnames(data), node_ids)) {
    
    matched_idx <- match(node_ids, colnames(data))
    missing_count <- sum(is.na(matched_idx))
    if (missing_count == 0) {
      
      # safe: matched_idx has no NAs here
      data <- data[, matched_idx, drop = FALSE]
      
    } else {
      
      rlang::warn(sprintf(
        "%d node(s) have no feature data and will be set to NA.", 
        missing_count))
      
      # 'result' is dense (Matrix::Matrix(NA_real_, ...)); 'data' may be
      # sparse; Matrix's S4 dispatch assigns the sparse-derived columns
      # correctly, keeping stored zeros (not NA)
      result <- Matrix::Matrix(
        NA_real_,
        nrow = nrow(data),
        ncol = length(node_ids),
        dimnames = list(rownames(data), node_ids)
      )
      present <- !is.na(matched_idx)
      result[, present] <- data[, matched_idx[present], drop = FALSE]
      data <- result
    }
    
  }
  
  # Merge into existing fdata instead of overwriting it
  if (.has_fdata(x)) {
    old <- gs_fdata(x)
    if (!identical(colnames(old), node_ids)) {
      # setValidity guarantees the alignment on any valid object, 
      # so this only fires if something upstream corrupted the object.
      rlang::abort(
        "Internal error: existing 'fdata' column names do not match node identifiers."
      )
    }
    dup_rows <- intersect(rownames(old), rownames(data))
    if (length(dup_rows) > 0) {
      rlang::inform(sprintf(
        "Replacing %d existing feature(s): %s",
        length(dup_rows), .gs_preview(dup_rows)
      ))
      old <- old[setdiff(rownames(old), dup_rows), , drop = FALSE]
    }
    data <- rbind(old, data)
  }
  
  # Load fdata slot
  x@fdata <- data
  
  .gs_validate(x)
  
  # The feature data changed, so what they hold is no longer known;
  # as.GraphSpace() sets it again after adding imported features
  x <- .gs_coercion_set(x, fdata.type = NULL)
  
  x
  
}

