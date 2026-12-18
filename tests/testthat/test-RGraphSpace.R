#-------------------------------------------------------------------------------
# Test basic constructor
test_that("Check RGraphSpace-class constructor", {
  data("gtoy1", package = "RGraphSpace")
  gs <- GraphSpace(gtoy1)
  expect_true(is(gs, "GraphSpace"))
})

#-------------------------------------------------------------------------------
# Test graph/image alignment (normalizeGraphSpace)
# Each node is built from a burned image pixel; after normalize it must land on
# that pixel in the canvas. Covers x/y pad and even/odd parity.
# LIMITATION: raster arm only -- does NOT exercise the SpatRaster
make_alignment_case <- function(pad = c("row", "col"), 
  parity = c("even", "odd")) {
  pad <- rlang::arg_match(pad); parity <- rlang::arg_match(parity)
  vol <- volcano
  vol[which(volcano == quantile(volcano, 0.85), arr.ind = TRUE)] <- 0
  i <- if (parity == "even") 1L else 2L
  rg <- range(which(vol == 0, arr.ind = TRUE)[, pad])
  win <- seq(rg[1] - 1, rg[2] + i)
  vol <- if (pad == "col") vol[, win] else vol[win, ]
  coords <- which(vol == 0, arr.ind = TRUE)
  image <- as.raster( vol/max(vol) )
  landmark <- "red"
  image[vol==0] <- landmark
  list(image = image, coords = coords, landmark = landmark)
}

test_that("Check normalizeGraphSpace() node/image alignment", {
  for (pad in c("row", "col")) for (parity in c("even", "odd")) {
    
    info <- paste0("pad=", pad, " parity=", parity)
    
    cs <- make_alignment_case(pad, parity)
    
    # single node placed on the sentinel cell (same pixel by construction)
    g <- igraph::make_empty_graph(n = nrow(cs$coords))
    igraph::V(g)$y <- cs$coords[, "row"]
    igraph::V(g)$x <- cs$coords[, "col"]
    # igraph::V(g)$nodeFillColor <- NA
    
    gs <- GraphSpace(g, verbose = FALSE)
    gs_image(gs) <- cs$image
    gs <- suppressMessages(normalizeGraphSpace(gs, verbose = FALSE))
    
    # plotGraphSpace(gs, add.image = TRUE)
    
    # locate the sentinel in the normalized canvas
    r <- as.matrix(gs_image(gs))
    nr <- nrow(r); nc <- ncol(r)
    hits <- which(r == cs$landmark, arr.ind = TRUE)
    
    # convert its canvas position to normalized [0,1] (raster row 1 = top)
    lx <- (hits[, "col"] - 0.5) / nc
    ly <- 1 - (hits[, "row"] - 0.5) / nr
    
    # node must sit on its own landmark, within ~1px
    nodes <- gs_nodes(gs)
    d <- sqrt((lx - nodes$x)^2 + (ly - nodes$y)^2)
    tol <- 1.5 / max(nr, nc)
    expect_lt(max(d), tol, label = paste("node-to-landmark distance,", info))
    
  }
})

#-------------------------------------------------------------------------------
# Test rotate/flip/transpose
# (a) explicit coordinate values on a small asymmetric graph, and
# (b) inverse composition restores the original (nodes AND image);
# flip/transpose are self-inverse; four 90-deg rotations return to start.
xy <- function(gs) cbind(gs@nodes$x, gs@nodes$y)
make_gs_image <- function() {
  g <- igraph::make_empty_graph(n = 3)
  igraph::V(g)$x <- c(1, 5, 2)
  igraph::V(g)$y <- c(1, 2, 8)
  igraph::V(g)$name <- c("a","b","c")
  gs <- GraphSpace(g)
  gs_image(gs) <- as_colorraster(matrix(1:12, nrow = 3))
  gs
}

test_that("flip is self-inverse (nodes and image restored)", {
  gs <- make_gs_image()
  once  <- flipGraphSpace(gs, verbose = FALSE)
  twice <- flipGraphSpace(once, verbose = FALSE)
  expect_identical(xy(twice), xy(gs))
  expect_identical(as.matrix(gs_image(twice)),
    as.matrix(gs_image(gs)))
})

test_that("transpose is self-inverse", {
  gs <- make_gs_image()
  gs_r <- transposeGraphSpace(
    transposeGraphSpace(gs, verbose = FALSE), verbose = FALSE)
  expect_identical(xy(gs_r), xy(gs))
  expect_identical(gs_image(gs_r), gs_image(gs))
})

test_that("four 90-degree rotations return the original", {
  gs <- make_gs_image()
  gs_r <- gs; for (k in 1:4) gs_r <- rotateGraphSpace(gs_r, verbose = FALSE)
  expect_identical(xy(gs_r), xy(gs))
  expect_identical(gs_image(gs_r), gs_image(gs))
})

#-------------------------------------------------------------------------------
# Test edge clipping
# Edge endpoints are clipped to the node boundary, so a segment stops at each
# node's edge rather than its center. The clipped geometry is computed in the
# edge grob at draw time (via .geom_adj_node_offsets1 / .geom_adj_node_offsets2)
# and only materializes in the grob, so this test reads endpoints from the
# rendered edge grob (edges.segments) and compares them to node centers taken
# from gs@nodes. Node size is set per-vertex (V(g)$nodeSize); larger nodes clip
# their end further.
edge_endpoints <- function(p) {
  grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
  ft <- grid::grid.force(ggplot2::ggplotGrob(p))
  grid::grid.newpage(); grid::grid.draw(ft)
  eg <- grid::getGrob(ft, "edges.segments", grep = TRUE, global = TRUE)
  stopifnot(inherits(eg, "segments"))
  c(x0 = grid::convertX(eg$x0, "npc", TRUE),
    x1 = grid::convertX(eg$x1, "npc", TRUE),
    y0 = grid::convertY(eg$y0, "npc", TRUE),
    y1 = grid::convertY(eg$y1, "npc", TRUE))
}

make_gs_clipping <- function(sizes = c(5, 20)) {
  g <- igraph::make_empty_graph(n = 2, directed = FALSE)
  g <- igraph::add_edges(g, c(1, 2))
  igraph::V(g)$x <- c(0.25, 0.75); igraph::V(g)$y <- c(0.5, 0.5)
  igraph::V(g)$name <- c("a", "b")
  igraph::V(g)$nodeSize <- sizes
  igraph::E(g)$arrowType <- 3
  suppressMessages(normalizeGraphSpace(GraphSpace(g, verbose = FALSE), verbose = FALSE))
}

test_that("edge endpoints clip to node boundary and respond to node size", {
  gs <- make_gs_clipping(c(5, 20))
  e  <- edge_endpoints(plotGraphSpace(gs))
  nodes <- gs_nodes(gs)
  nx <- sort(nodes$x) # measured node centers, same frame
  
  # 1. horizontal edge -> y endpoints equal (clip is x-only)
  expect_equal(e[["y0"]], e[["y1"]])
  
  # 2. both ends clipped INWARD: each endpoint sits between the two node centers
  expect_gt(min(e[["x0"]], e[["x1"]]), nx[1])
  expect_lt(max(e[["x0"]], e[["x1"]]), nx[2])
  
  # 3. asymmetry: node b (size 20) clips its end more than node a (size 5)
  gap_a <- min(e[["x0"]], e[["x1"]]) - nx[1]
  gap_b <- nx[2] - max(e[["x0"]], e[["x1"]])
  expect_gt(gap_b, gap_a)
})

test_that("larger nodes clip edges further (size response)", {
  small <- gs_ep <- edge_endpoints(plotGraphSpace(make_gs_clipping(c(5, 5))))
  big <- edge_endpoints(plotGraphSpace(make_gs_clipping(c(20, 20))))
  # both ends pulled further in -> segment shortens from both sides
  expect_gt(min(big[["x0"]], big[["x1"]]), min(small[["x0"]], small[["x1"]]))
  expect_lt(max(big[["x0"]], big[["x1"]]), max(small[["x0"]], small[["x1"]]))
})

#-------------------------------------------------------------------------------
# Test the @uuid layer-compatibility guard (inject_nodespace)
# Same-source layers inject silently; different source but same vertex names
# falls back to vertex-id matching (message).
test_that("same-source layers inject silently (matched UUID)", {
  gs <- make_gs_clipping()
  expect_silent(
    ggplot2::ggplot() +
      geom_edgespace(data = gs) +
      geom_nodespace(ggplot2::aes(size = nodeSize), data = gs) +
      ggplot2::scale_size(range = c(3, 9)) +
      inject_nodespace()
  )
})

test_that("cross-source syncs by vertex id (message)", {
  # different uuid, same vertices
  gs1 <- make_gs_clipping(); gs2 <- make_gs_clipping()
  expect_message(
    ggplot2::ggplot() +
      geom_edgespace(data = gs1) +
      geom_nodespace(ggplot2::aes(size = nodeSize), data = gs2) +
      ggplot2::scale_size(range = c(3, 9)) +
      inject_nodespace(),
    "vertex IDs"
  )
})

#-------------------------------------------------------------------------------
# tests/testthat/test-constructor-edge-cases.R
# Characterization tests: lock in current (correct) constructor behavior for
# structural edge cases. Values captured from live runs, not derived.

test_that("0 vertices", {
  gs <- suppressMessages(GraphSpace(igraph::make_empty_graph(n = 0)))
  expect_s4_class(gs, "GraphSpace")
  nodes <- gs_nodes(gs)
  edges <- gs_edges(gs)
  expect_equal(nrow(nodes), 0L)
  expect_equal(nrow(edges), 0L)
})

test_that("1 vertex, no edges", {
  g <- igraph::make_empty_graph(n = 1)
  gs <- suppressMessages(GraphSpace(g))
  nodes <- gs_nodes(gs)
  edges <- gs_edges(gs)
  expect_equal(nrow(nodes), 1L)
  expect_equal(nrow(edges), 0L)
})

test_that("no vertex names -> auto-assigned", {
  g <- igraph::make_ring(3) # no $name
  gs <- suppressMessages(GraphSpace(g))
  nodes <- gs_nodes(gs)
  expect_true(!is.null(nodes$name))
})

test_that("no layout -> generated", {
  g <- igraph::make_ring(4) # no $x/$y
  gs <- suppressMessages(GraphSpace(g))
  nodes <- gs_nodes(gs)
  expect_true(all(c("x","y") %in% names(nodes)))
  expect_true(all(is.finite(nodes$x))) # a layout was produced
})

test_that("multi-edges kept under simplify = FALSE", {
  g <- igraph::graph_from_edgelist(matrix(c(1,2, 1,2),
    byrow = TRUE, ncol = 2), directed = FALSE)
  gs_keep <- suppressMessages(GraphSpace(g, simplify = FALSE))
  gs_simp <- suppressMessages(GraphSpace(g, simplify = TRUE))
  expect_gt(gs_ecount(gs_keep), gs_ecount(gs_simp))
})

test_that("self-loops kept and flagged under simplify = FALSE", {
  g <- igraph::make_empty_graph(n = 2) |>
    igraph::add_edges(c(1, 1, 1, 2)) # self-loop on v1 + edge v1-v2
  gs <- suppressMessages(GraphSpace(g, simplify = FALSE))
  edges <- gs_edges(gs)
  expect_equal(edges$is_loop, c(TRUE, FALSE)) # loop flagged, normal edge not
  expect_equal(nrow(edges), 2L) # both edges retained
})

#-------------------------------------------------------------------------------
# Regression tests for adding and subsetting edges and nodes

# Helper: a non-simplified graph with four parallel new1/new2
.make_parallel_gs <- function(simplify = FALSE) {
  # Make a GraphSpace with 5 nodes
  g <- igraph::make_empty_graph(5)
  gs <- GraphSpace(g, simplify = FALSE, verbose = FALSE)
  # Add parallel edges and loops
  gs <- gs_add_edges(gs, c(1,2, 1,2, 1,2, 3,3, 5,5))
  # Add new nodes
  gs <- gs |> gs_add_nodes(data.frame(name = c("new1", "new2")))
  # Add new edges
  gs <- gs_add_edges(gs, data.frame(
    from = c("new1", "new1", "new1", "new1"),
    to   = c("new2", "new2", "new2", "new2"),
    edge_var = c(0, 10, 20, 30)))
  gs
}

test_that("removing parallel edges", {
  gs  <- .make_parallel_gs()
  gs2 <- gs_subset_edges(gs, name1 == "new1" & edge_var > 10)
  e <- gs_edges(gs2)
  # Only new1 & edge_var > 10 rows survive
  expect_equal(nrow(e), 2L)
  expect_true(all(e$name1 == "new1"))
  expect_true(all(e$edge_var > 10))
  # '[' selects edges before nodes, by identity among parallel edges
  gs_edge_attr(gs, "eid") <- seq_len(gs_ecount(gs))
  expect_equal(gs_edges(gs[c("n1", "n2"), 1])$eid, 1)
  expect_equal(gs_edges(gs[c("new2", "new1", "n1"), 
    quote(edge_var > 10)])$eid, c(8, 9))
})

test_that("reordered node subsets keep @nodes, @edges and @graph aligned", {
  for (dir in c(TRUE, FALSE)) {
    g <- igraph::make_graph(c("a","b", "b","c", "c","d", "c","c"), directed = dir)
    igraph::V(g)$x <- c(10, 20, 30, 40); igraph::V(g)$y <- c(1, 3, 2, 4)
    igraph::E(g)$arrowType <- if (dir) "-->" else c("-->", "|->", "-->", "-->")
    gs <- GraphSpace(g, simplify = FALSE, verbose = FALSE)
    s <- gs_subset_nodes(gs, c("c", "b", "a"))
    gs_edge_attr(s, "edgeColor") <- "red"
    expect_identical(igraph::V(s@graph)$name, c("c", "b", "a"))
    expect_identical(s@nodes$name, c("c", "b", "a"))
    expect_true(all(s@nodes$name[s@edges$vertex1] == s@edges$name1))
    expect_true(all(s@nodes$name[s@edges$vertex2] == s@edges$name2))
    e <- gs_edges(s, render = TRUE); n <- gs_nodes(s)
    expect_equal(e$x, n[e$name1, "x"])
    expect_equal(e$yend, n[e$name2, "y"])
    expect_equal(nrow(gs[c("c", "b", "a"), 1]@edges), 1L)
    if (!dir) expect_identical(s@edges$arrowType[1:2], c("<--", "<-|"))
  }
})

test_that("gs_subset_nodes() for node ordering and feature subsetting", {
  g <- igraph::make_graph(c("a","b", "b","c", "c","d"), directed = FALSE)
  igraph::V(g)$x <- 1:4; igraph::V(g)$y <- c(1, 3, 2, 4)
  gs <- GraphSpace(g, verbose = FALSE)
  expect_identical(gs_subset_nodes(gs, c("c", "b", "a"))@nodes$name, 
    c("c", "b", "a"))
  expect_identical(gs_subset_nodes(gs, c("d", "c", "b", "a"))@nodes$name, 
    c("d", "c", "b", "a"))
  expect_identical(gs_subset_nodes(gs, c("a", "b", "c", "d")), gs)
  gs <- gs_add_features(gs, matrix(1:4, 4, 1, dimnames = list(letters[1:4], "F1")))
  expect_identical(colnames(gs_subset_nodes(gs, F1 > 1)@nodes), colnames(gs@nodes))
  # '[' evaluates quoted predicates as gs_subset_nodes()
  expect_identical(gs[quote(F1 > 1), ]@nodes$name, 
    gs_subset_nodes(gs, F1 > 1)@nodes$name)
  # '[' indices are not masked by fields named 'i' or 'j'
  gs$i <- 4:1
  gs_edge_attr(gs, "j") <- 3:1
  expect_identical(gs[1:2, ]@nodes$name, c("a", "b"))
  expect_equal(gs_ecount(gs[, 1:2]), 2L)
})

test_that("gs_set_edges replaces all edges and can set the graph type", {
  gs <- normalizeGraphSpace(GraphSpace(gtoy1, verbose = FALSE))
  xy <- gs_coords(gs)
  e <- data.frame(from = c("n1", "n2"), to = c("n2", "n1"), weight = c(1, 2))
  # undirected: the reverse edge is parallel and dropped
  expect_warning(gs1 <- gs_set_edges(gs, e, directed = FALSE))
  expect_equal(gs_ecount(gs1), 1L)
  # directed: both edges kept; nodes and coordinates unchanged
  gs2 <- gs_set_edges(gs, e, directed = TRUE)
  expect_true(igraph::is_directed(gs_graph(gs2)))
  expect_equal(gs_edges(gs2)$weight, c(1, 2))
  expect_identical(gs_coords(gs2), xy)
  # NULL removes all edges
  gs_set_edges(gs2) <- NULL
  expect_equal(gs_ecount(gs2), 0L)
  # simplify = FALSE keeps loops
  gs_set_edges(gs2, simplify = FALSE) <- data.frame(from = "n1", to = "n1")
  expect_true(gs_edges(gs2)$is_loop)
})

#-------------------------------------------------------------------------------
# Regression tests for gs_add_features() and @fdata

make_gs_feat <- function() {
  g <- igraph::make_ring(4)
  igraph::V(g)$name <- c("a", "b", "c", "d")
  suppressMessages(GraphSpace(g, layout = igraph::layout_in_circle(g),
    verbose = FALSE))
}

test_that("gs_add_features() stores features aligned to node order", {
  feats <- matrix(c(1, 2, 3, 4, 10, 20, 30, 40), ncol = 2,
    dimnames = list(c("d", "b", "a", "c"), c("f1", "f2")))
  gs <- gs_add_features(make_gs_feat(), feats)
  fd <- gs_fetch_features(gs)
  expect_identical(rownames(fd), rownames(gs))
  expect_equal(as.vector(fd[, "f1"]), c(3, 2, 4, 1))
  expect_identical(gs_features(gs), c("f1", "f2"))
})

test_that("gs_fetch_features() subsets variables and returns data.frames", {
  feats <- matrix(c(1, 2, 3, 4, 10, 20, 30, 40), ncol = 2,
    dimnames = list(c("a", "b", "c", "d"), c("f1", "f2")))
  gs <- gs_add_features(make_gs_feat(), feats)
  df <- gs_fetch_features(gs, vars = "f2", as_df = TRUE)
  expect_s3_class(df, "data.frame")
  expect_equal(df$f2, c(10, 20, 30, 40))
  expect_null(gs_fetch_features(gs, vars = "unknown"))
})

test_that("features can be named with strings through the .data pronoun", {
  gs <- GraphSpace(data.frame(x = 1:3, y = 1:3, row.names = c("a", "b", "c")),
    verbose = FALSE)
  feats <- matrix(c(1, 5, 9), ncol = 1, 
    dimnames = list(c("a", "b", "c"), "geneA"))
  gs <- suppressMessages(gs_add_features(gs, feats))
  gene <- "geneA"
  fill_of <- function(mapping) {
    ggplot2::layer_data(ggplot2::ggplot(gs) + geom_nodespace(mapping))$fill
  }
  bare <- fill_of(ggplot2::aes(fill = geneA))
  expect_equal(fill_of(ggplot2::aes(fill = .data[["geneA"]])), bare)
  expect_equal(fill_of(ggplot2::aes(fill = .data[[gene]])), bare)
  expect_equal(gs_vcount(gs_subset_nodes(gs, .data[[gene]] > 2)), 2L)
})

test_that("@fdata is stored as features x nodes", {
  g <- make_gs_feat()
  feats <- matrix(1:8, ncol = 2, dimnames = list(c("a", "b", "c", "d"), 
    c("f1", "f2")))
  g <- gs_add_features(g, feats)
  expect_identical(dim(gs_fdata(g)), c(2L, 4L))
  old <- g; old@fdata <- Matrix::t(g@fdata)
  expect_error(gs_fdata(old), "Outdated")
  expect_identical(dim(gs_fdata(updateGraphSpace(old))), c(2L, 4L))
})

test_that("gs_subset_nodes() filters on nested payload columns", {
  g <- igraph::make_graph(c("a","b", "b","c"), directed = FALSE)
  igraph::V(g)$x <- 1:3; igraph::V(g)$y <- 1:3
  gs <- GraphSpace(g, verbose = FALSE)
  gs_payload(gs, "tab") <- data.frame(score = c(1, 5, 9))
  expect_identical(gs_subset_nodes(gs, score > 2)@nodes$name, c("b", "c"))
})

#-------------------------------------------------------------------------------
# Regression tests for annotation_gspace_image()

test_that("annotation_gspace_image() returns a layer for a GraphSpace image", {
  data("gtoy1", package = "RGraphSpace", envir = environment())
  gs <- suppressMessages(GraphSpace(gtoy1, verbose = FALSE))
  gs_image(gs) <- as_colorraster(volcano)
  expect_true(inherits(annotation_gspace_image(gs), "Layer"))
  expect_true(inherits(annotation_gspace_image(gs, opacity = 0.5,
    flip.v = TRUE), "Layer"))
})

test_that("annotation_gspace_image() warns and returns NULL without an image", {
  gs <- suppressMessages(GraphSpace(igraph::make_ring(3), verbose = FALSE))
  expect_warning(res <- annotation_gspace_image(gs))
  expect_null(res)
})

#-------------------------------------------------------------------------------
# Regression tests for theme_*()

test_that("theme_gspace_th*() return a ggplot2 theme", {
  themes <- list(theme_gspace_th0, theme_gspace_th1,
    theme_gspace_th2, theme_gspace_th3)
  for (fn in themes) {
    expect_true(ggplot2::is_theme(fn()[[1]]))
  }
})

test_that("theme_gspace_coords() rejects unknown theme names", {
  expect_error(theme_gspace_coords("th9"), class = "rlang_error")
})

#-------------------------------------------------------------------------------
# Glyph system. Tests go through the public interface (glyph_proto(),
# glyph_list(), glyph_legend(), GraphSpace() and gs_edge_attr()) where it can
# express the behaviour, and use internals only for the collection guardrails
# and the renderer. Expected values are derived from the collection rather
# than hard-coded, so adding a glyph does not break them.

# All gs_glyph objects in the namespace: the glyph collection
.ns_glyphs <- function() {
  ns <- asNamespace("RGraphSpace")
  objs <- mget(ls(ns, all.names = TRUE), envir = ns)
  Filter(function(x) inherits(x, "gs_glyph"), objs)
}

# Assign arrowType codes to an n-edge graph and return what is stored
.store_codes <- function(codes, directed = FALSE) {
  g <- igraph::make_ring(length(codes) + 1L, directed = directed,
    circular = FALSE)
  igraph::E(g)$arrowType <- codes
  gs_edge_attr(GraphSpace(g), "arrowType")
}

#--- Collection guardrails: these turn a broken or clashing contributed glyph
#--- into a failing test, so the package cannot be released until it is fixed

test_that("the glyph collection is valid, exported, and token-unique", {
  glyphs <- .ns_glyphs()
  expect_gt(length(glyphs), 0L)
  for (nm in names(glyphs)) {
    expect_no_error(.validate_gs_glyph(glyphs[[nm]]))
  }
  tokens <- vapply(glyphs, function(g) g$token, character(1))
  expect_false(anyDuplicated(tokens) > 0L)
  expect_true(all(names(glyphs) %in% getNamespaceExports("RGraphSpace")))
  expect_setequal(names(.glyph_vocab()), tokens)
  expect_true(all(c("-", ">", "|") %in% tokens))  # the basic glyphs
})

test_that("token parity matches fill: odd filled, even open", {
  # a filled glyph takes an odd number and is followed by its open form at
  # the next (even) number; an open glyph takes an even number
  df <- glyph_list()
  df <- df[df$group != "basic", ]
  num <- as.integer(substring(df$token, 2L))
  filled <- df$draw %in% c("polygon", "circle")
  
  bad <- df$token[filled != (num %% 2L == 1L)]
  expect_length(bad, 0L)
  
  twin <- sprintf("%s%02d", substr(df$token[filled], 1L, 1L), 
    num[filled] + 1L)
  orphan <- df$token[filled][!twin %in% df$token[!filled]]
  expect_length(orphan, 0L)
})

test_that("glyph offsets end the edge line within the glyph", {
  # an offset is 0 or a point back along the glyph, within its extent
  for (g in .ns_glyphs()) {
    if (nrow(g$shape) == 0L) next
    expect_true(g$offset <= 0 && g$offset >= min(g$shape[, 1]) - 1e-8,
      info = g$token)
  }
  bar <- rbind(c(0, 1), c(0, -1))
  expect_error(glyph_proto(bar, token = "|90", draw = "segments",
    offset = 0.5))                  # not beyond the reference point
  expect_error(glyph_proto(bar, token = "|90", draw = "segments",
    offset = c(-1, -2)))            # a single number
  
  # the renderer stops the line by the offset, scaled by the glyph size
  open <- Filter(function(g) g$offset < 0, .ns_glyphs())[[1]]
  edges <- data.frame(arrowTokenStart = "-", arrowTokenEnd = open$token,
    arrow_size = 0.05, stringsAsFactors = FALSE)
  expect_equal(.glyph_line_trim(edges, "end", 1),
    -open$offset * 0.05)
  expect_equal(.glyph_line_trim(edges, "start", 1), 0)
})

test_that("the primitive table covers exactly the accepted draw types", {
  prim <- names(.draw_primitives)
  choices <- eval(formals(glyph_proto)$draw)
  expect_setequal(prim, choices)
})

#--- Defining glyphs

test_that("glyph_proto() builds glyphs and derives the group from the token", {
  bar <- rbind(c(0, 1), c(0, -1))
  g <- glyph_proto(bar, token = "|90", draw = "segments")
  expect_s3_class(g, "gs_glyph")
  expect_equal(g$group, "tee-like")
  expect_equal(g$name, "|90")  # the name defaults to the token
  expect_equal(glyph_proto(bar, token = ">90", draw = "segments")$group,
    "vee-like")
  expect_equal(glyph_proto(bar, token = "|", draw = "segments")$group,
    "basic")
  # the empty glyph: no points, token "-"
  expect_s3_class(glyph_proto(matrix(numeric(0), 0, 2), token = "-"),
    "gs_glyph")
})

test_that("glyph_proto() rejects malformed geometry, tokens, and names", {
  bar <- rbind(c(0, 1), c(0, -1))
  # geometry
  expect_error(glyph_proto(rbind(c(0, 1), c(0, 0), c(0, -1)),
    token = "|90", draw = "segments"))     # odd number of points
  expect_error(glyph_proto(rbind(c(0, 0), c(1, 1)),
    token = "|91", draw = "circle"))       # a circle takes one point
  expect_error(glyph_proto(rbind(c(0, 1), c(1, 0)),
    token = "|91", draw = "polygon"))      # too few points
  expect_error(glyph_proto("not a matrix", token = "|90"))
  # token
  expect_error(glyph_proto(bar, draw = "segments"))  # missing
  for (tk in c("07", ">1", ">012", ">T", "a-b", "<07", "|00")) {
    expect_error(glyph_proto(bar, token = tk, draw = "segments"), info = tk)
  }
  expect_error(glyph_proto(bar, token = c("|90", "|92"), draw = "segments"))
  # name
  expect_error(glyph_proto(bar, token = "|90", draw = "segments",
    name = c("a", "b")))
})

test_that("the glyph validator rejects hand-edited objects", {
  # checks glyph_proto() cannot reach, since discovery validates objects
  # that could have been edited after construction
  good <- glyph_proto(rbind(c(0, 1), c(0, -1)), token = "|90",
    draw = "segments")
  expect_error(.validate_gs_glyph(unclass(good)))
  bad <- unclass(good); bad$name <- NULL; class(bad) <- "gs_glyph"
  expect_error(.validate_gs_glyph(bad))
  bad <- good; bad$draw <- "spline"
  expect_error(.validate_gs_glyph(bad))
  bad <- good; bad$group <- "vee-like"  # "|90" is a tee-like
  expect_error(.validate_gs_glyph(bad))
})

#--- Listing and drawing glyphs

test_that("glyph_list() lists one row per glyph, in group order", {
  df <- glyph_list()
  expect_s3_class(df, "gs_glyph_list")
  expect_true(all(c("token", "name", "group", "draw") %in% names(df)))
  expect_equal(nrow(df), length(.ns_glyphs()))
  expect_false(is.unsorted(match(df$group, c("basic", "vee-like", "tee-like"))))
})

test_that("glyph plots and legends build", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(plot(GlyphArrow, GlyphTriangle1))
  glyphs <- glyph_list()
  expect_no_error(plot(glyphs))
  expect_s3_class(plot(glyphs, by_group = TRUE), "gspace_legend")
  # all three levels of codes, mixed
  leg <- glyph_legend(c(A = "3", B = "-->", C = "01<->01"))
  expect_s3_class(leg, "gspace_legend")
  expect_error(glyph_legend(c(A = "-->99")))
})

#--- Setting glyphs on edges

test_that("token codes are stored in canonical form", {
  expect_equal(
    .store_codes(c("01<->01", "<01->01", "->01", ">01", 
      "04|-|04", "|-|", "00<->00")),
    c("01<->01", "01<->01", "-->01", "-->01", "04|-|04", 
      "|-|", "<->"))
})

test_that("integer codes are kept, or read as token codes when mixed", {
  expect_equal(.store_codes(c(1, -1, 3)), c(1, -1, 3))
  expect_equal(.store_codes(c(1, "01<->01", "-4")),
    c("-->", "01<->01", "<-|"))
})

test_that("directed graphs keep only the end glyph", {
  expect_warning(out <- .store_codes("01<->01", directed = TRUE))
  expect_equal(out, "-->01")
})

test_that("invalid codes fall back to the default with a warning", {
  expect_warning(out <- .store_codes(c("-->99", "01", "-->")), "-->99")
  expect_equal(out, c("---", "---", "-->"))
  expect_warning(out <- .store_codes(c(7, 1)))
  expect_equal(out, c(0, 1))
})

#--- Rendering

test_that("segments colour/width expand to one value per segment", {
  # a segments glyph with 4 points -> 2 segments per instance. Two edges
  # with distinct colours must not bleed into each other (the per-segment
  # expansion bug).
  seg_glyphs <- Filter(function(g) g$draw == "segments" &&
      nrow(g$shape) == 4L, .ns_glyphs())
  skip_if(length(seg_glyphs) == 0L, "no 4-point segments glyph")
  
  # This avoids occasional Rplots.pdf after running the test
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  
  edges <- data.frame(
    x = c(0.2, 0.6), y = c(0.2, 0.6),
    xend = c(0.4, 0.8), yend = c(0.4, 0.8),
    px0 = 1, py0 = 0, px1 = 1, py1 = 0,
    arrow_size = 0.05, arrowTokenStart = "-", 
    arrowTokenEnd = seg_glyphs[[1]]$token,
    colour = c("#0000FF", "#FF00FF"), linewidth = 1,
    stringsAsFactors = FALSE)
  
  grobs <- .get_glyph_grobs(edges, sz2npc = 1)
  col <- grobs[[1]]$gp$col
  expect_length(col, 4L)         # 2 instances x 2 segments
  expect_equal(col[1], col[2])   # instance 1 solid
  expect_equal(col[3], col[4])   # instance 2 solid
  expect_false(isTRUE(all.equal(col[1], col[3])))  # instances differ
})

#-------------------------------------------------------------------------------
#--- more geometry

test_that("gs_vertex_attr<- redirects sf objects to geometry", {
  skip_if_not_installed("sf")
  data("gtoy1", package = "RGraphSpace")
  gs <- suppressMessages(GraphSpace(gtoy1))
  shapes <- sfshape_ngons(n = gs_vcount(gs))
  gs <- suppressMessages({
    gs_vertex_attr(gs, "shape") <- sf::st_sf(geometry = shapes)
    gs
  })
  expect_s3_class(gs_geometry(gs, "shape"), "sfc")
})

#-------------------------------------------------------------------------------
#--- gs_coords_unit

# Physical unit (gs_coords_unit) and scale bar (annotation_gspace_scalebar)
.unit_gs <- function() {
  set.seed(1)
  n <- 60
  g <- igraph::make_empty_graph(n)
  igraph::V(g)$name <- paste0("v", seq_len(n))
  igraph::V(g)$x <- stats::runif(n, 0, 600)
  igraph::V(g)$y <- stats::runif(n, 0, 400)
  gs <- suppressMessages(GraphSpace(g, verbose = FALSE))
  gs_coords_unit(gs) <- c(um = 0.5)
  gs
}

test_that("gs_coords_unit stores and returns the unit", {
  gs <- .unit_gs()
  expect_identical(gs_coords_unit(gs), c(um = 0.5))
  gs_coords_unit(gs) <- c(mm = 2)
  expect_identical(gs_coords_unit(gs), c(mm = 2))
  gs_coords_unit(gs) <- "um"
  expect_identical(gs_coords_unit(gs), c(um = 1))
  gs_coords_unit(gs) <- NULL
  expect_null(gs_coords_unit(gs))
  expect_error(gs_coords_extent(gs, raw = TRUE, unit = "um"), "No unit")
})

test_that("gs_coords_unit rejects invalid input", {
  gs <- .unit_gs()
  expect_error(gs_coords_unit(gs) <- 0.5, "named number")
  expect_error(gs_coords_unit(gs) <- c(deg = 1), "project them first")
  expect_error(gs_coords_unit(gs) <- c(um = -1), "positive")
})

test_that("gs_coords(unit) keeps physical distances in any state", {
  gs <- .unit_gs()
  ref <- stats::dist(gs_coords(gs, raw = TRUE)) * 0.5   # input units x 0.5 um
  um <- function(z) as.vector(stats::dist(gs_coords(z, unit = "um")))
  n <- suppressMessages(normalizeGraphSpace(gs, verbose = FALSE))
  r <- suppressMessages(rotateGraphSpace(n, verbose = FALSE))
  s <- gs
  suppressMessages(gs_scale_factor(s) <- 0.5)
  for (z in list(gs, n, r, s)) expect_equal(um(z), as.vector(ref))
  cr <- suppressMessages(cropGraphSpace(n, 0.1, 0.9, 0.3, 0.7, verbose = FALSE))
  keep <- rownames(gs_coords(cr))
  expect_equal(um(cr), as.vector(stats::dist(gs_coords(gs, raw = TRUE)[keep, ])) * 0.5)
  # the stored unit never changes
  expect_identical(gs_coords_unit(cr), c(um = 0.5))
})

test_that("gs_coords_unit is compatible with 'units'", {
  skip_if_not_installed("units")
  gs <- .unit_gs()
  gs_coords_unit(gs) <- units::set_units(2, "mm")
  expect_identical(gs_coords_unit(gs), c(mm = 2))
  expect_s3_class(gs_coords_unit(gs, as_units = TRUE), "units")
  gs_coords_unit(gs) <- units::set_units(1, "inch")
  expect_identical(names(gs_coords_unit(gs)), "inch")
  expect_equal(gs_coords(gs, unit = "m"), gs_coords(gs) * 0.0254)
  expect_error(gs_coords_unit(gs) <- units::set_units(5, "s"), "length")
})

#-------------------------------------------------------------------------------
#--- scalebar

test_that("annotation_gspace_scalebar adds a scale bar", {
  gs <- suppressMessages(normalizeGraphSpace(.unit_gs(), verbose = FALSE))
  p <- ggplot2::ggplot(gs) + geom_nodespace() + annotation_gspace_scalebar()
  expect_no_error(ggplot2::ggplotGrob(p))
  p <- plotGraphSpace(gs) + annotation_gspace_scalebar(gs, box = TRUE)
  expect_no_error(ggplot2::ggplotGrob(p))
  gs_coords_unit(gs) <- NULL
  p <- ggplot2::ggplot(gs) + geom_nodespace() + annotation_gspace_scalebar()
  expect_warning(ggplot2::ggplotGrob(p), "physical unit")
})

test_that("gs_coords_unit covers map scales and non-metric units", {
  gs <- .unit_gs()
  gs_coords_unit(gs) <- c(km = 1)
  n <- suppressMessages(normalizeGraphSpace(gs, verbose = FALSE))
  expect_equal(as.vector(stats::dist(gs_coords(n, unit = "km"))),
    as.vector(stats::dist(gs_coords(gs, raw = TRUE))))
  skip_if_not_installed("units")
  gs_coords_unit(gs) <- c(mi = 1)
  expect_identical(gs_coords_unit(gs), c(mi = 1))
  expect_error(gs_coords_unit(gs) <- units::set_units(1, "arc_degree"),
    "project them first")
})

#-------------------------------------------------------------------------------
# Import/export: as.GraphSpace() and its reverse methods

# Toy objects with 3 cells (c1-c3), 4 genes, an annotation column and 
# coordinates: spatial for SpatialExperiment, a UMAP for 
# SingleCellExperiment, a PCA for Seurat
.toy_counts <- function() {
  matrix(1:12, nrow = 4,
    dimnames = list(paste0("g", 1:4), paste0("c", 1:3)))
}
.toy_xy <- function() {
  matrix(c(1, 2, 3, 2, 4, 6), ncol = 2,
    dimnames = list(paste0("c", 1:3), c("x", "y")))
}

make_toy_spe <- function() {
  spe <- SpatialExperiment::SpatialExperiment(
    assays = list(counts = .toy_counts()), spatialCoords = .toy_xy())
  spe$group <- c("a", "b", "a")
  spe
}

make_toy_sce <- function() {
  counts <- .toy_counts()
  sce <- SingleCellExperiment::SingleCellExperiment(
    assays = list(counts = counts, logcounts = log1p(counts)),
    reducedDims = list(UMAP = .toy_xy() * 10))
  sce$`cell type` <- c("a", "b", "a")
  sce
}

make_toy_seurat <- function(assay = "RNA") {
  seu <- suppressWarnings(
    SeuratObject::CreateSeuratObject(counts = .toy_counts(), assay = assay))
  pca <- .toy_xy()
  colnames(pca) <- c("PC_1", "PC_2")
  seu[["pca"]] <- SeuratObject::CreateDimReducObject(
    embeddings = pca, key = "PC_", assay = assay)
  seu$group <- c("a", "b", "a")
  seu
}

test_that("SpatialExperiment round trip keeps coordinates, counts and metadata", {
  skip_if_not_installed("SpatialExperiment")
  spe <- make_toy_spe()
  gs <- suppressMessages(as.GraphSpace(spe))
  expect_equal(gs_coords(gs, raw = TRUE), SpatialExperiment::spatialCoords(spe))
  spe2 <- suppressMessages(gs_to_spe(gs))
  expect_equal(SpatialExperiment::spatialCoords(spe2),
    SpatialExperiment::spatialCoords(spe))
  expect_equal(as.matrix(SummarizedExperiment::assay(spe2, "counts")),
    SummarizedExperiment::assay(spe, "counts"))
  expect_equal(spe2$group, spe$group)
})

test_that("sfc columns of colData are imported as geometries", {
  skip_if_not_installed("SpatialExperiment")
  skip_if_not_installed("sf")
  spe <- make_toy_spe()
  spe$cellseg <- sf::st_buffer(sf::st_sfc(lapply(1:3, function(i)
    sf::st_point(SpatialExperiment::spatialCoords(spe)[i, ]))), 0.1)
  gs <- suppressMessages(as.GraphSpace(spe))
  expect_false(is.null(gs_geometry(gs, "cellseg")))
  expect_false("cellseg" %in% names(gs_payload(gs)))
})

test_that("SingleCellExperiment round trip keeps the reduction, assay and metadata", {
  skip_if_not_installed("SingleCellExperiment")
  sce <- make_toy_sce()
  gs <- suppressMessages(as.GraphSpace(sce, assay = "logcounts"))
  sce2 <- suppressMessages(gs_to_sce(gs))
  expect_equal(SingleCellExperiment::reducedDimNames(sce2), "UMAP")
  expect_equal(unname(SingleCellExperiment::reducedDim(sce2, "UMAP")),
    unname(SingleCellExperiment::reducedDim(sce, "UMAP")))
  expect_equal(SummarizedExperiment::assayNames(sce2), "logcounts")
  expect_equal(as.matrix(SummarizedExperiment::assay(sce2, "logcounts")),
    SummarizedExperiment::assay(sce, "logcounts"))
  expect_equal(sce2$`cell type`, sce$`cell type`)
})

test_that("Seurat round trip keeps the assay, reduction, counts and metadata", {
  skip_if_not_installed("SeuratObject")
  seu <- make_toy_seurat(assay = "Spatial")
  gs <- suppressMessages(as.GraphSpace(seu, layer = "counts"))
  seu2 <- suppressMessages(gs_to_seurat(gs))
  expect_equal(SeuratObject::DefaultAssay(seu2), "Spatial")
  expect_equal(SeuratObject::Reductions(seu2), "pca")
  expect_equal(unname(SeuratObject::Embeddings(seu2, "pca")),
    unname(SeuratObject::Embeddings(seu, "pca")))
  expect_equal(as.matrix(SeuratObject::LayerData(seu2, layer = "counts")),
    as.matrix(SeuratObject::LayerData(seu, layer = "counts")))
  expect_equal(unname(seu2$group), unname(seu$group))
})

test_that("Seurat round trip keeps nested payloads and geometries", {
  skip_if_not_installed("SpatialExperiment")
  skip_if_not_installed("SeuratObject")
  skip_if_not_installed("sf")
  gs <- suppressMessages(as.GraphSpace(make_toy_spe()))
  gs$tab <- data.frame(a = c(1, 2, 3), b = c("u", "v", "w"))
  gs$map <- I(list(1, "a", TRUE))
  boxes <- sf::st_buffer(sf::st_as_sfc(sf::st_as_sf(
    as.data.frame(.toy_xy()), coords = c("x", "y"))), 0.3, nQuadSegs = 1)
  gs_geometry(gs, "cellseg") <- boxes
  expect_warning(so <- suppressMessages(SeuratObject::as.Seurat(gs)), "map")
  gs2 <- suppressMessages(as.GraphSpace(so))
  expect_equal(gs_coords(gs2, raw = TRUE), gs_coords(gs, raw = TRUE))
  expect_equal(gs2$a, gs$tab$a)
  expect_equal(gs2$b, gs$tab$b)
  expect_null(gs2$map)
  expect_equal(sf::st_area(gs_geometry(gs2, "cellseg", raw = TRUE)),
    sf::st_area(boxes))
})

test_that("coordinates are read from a reduction or from colData", {
  skip_if_not_installed("SpatialExperiment")
  spe <- make_toy_spe()
  umap <- SpatialExperiment::spatialCoords(spe) * 10
  SingleCellExperiment::reducedDim(spe, "UMAP") <- umap
  gs <- suppressMessages(as.GraphSpace(spe, space = "embedding"))
  expect_equal(unname(gs_coords(gs, raw = TRUE)), unname(umap))
  se <- SummarizedExperiment::SummarizedExperiment(
    assays = list(counts = .toy_counts()), 
    colData = as.data.frame(.toy_xy()))
  gs <- suppressMessages(as.GraphSpace(se))
  expect_equal(gs_coords(gs, raw = TRUE), .toy_xy())
})

test_that("a cell-cell graph is imported as edges and exported back", {
  skip_if_not_installed("SeuratObject")
  skip_if_not_installed("SingleCellExperiment")
  cells <- paste0("c", 1:3)
  # symmetric, with self-loops, as Seurat's SNN graphs
  snn <- Matrix::sparseMatrix(i = c(1, 2, 2, 3, 1, 2, 3), 
    j = c(2, 1, 3, 2, 1, 2, 3), x = c(0.5, 0.5, 0.9, 0.9, 1, 1, 1),
    dims = c(3, 3), dimnames = list(cells, cells))
  expected <- data.frame(name1 = c("c1", "c2"), name2 = c("c2", "c3"), 
    weight = c(0.5, 0.9))
  seu <- make_toy_seurat()
  seu[["RNA_snn"]] <- SeuratObject::as.Graph(snn)
  gs <- suppressMessages(as.GraphSpace(seu, layer = "counts", 
    graph = "RNA_snn"))
  expect_equal(gs_edges(gs)[, names(expected)], expected, ignore_attr = TRUE)
  # export: the same graph, without self-loops, under the same name
  snn_out <- snn
  diag(snn_out) <- 0
  seu2 <- suppressMessages(gs_to_seurat(gs))
  expect_equal(as.matrix(seu2[["RNA_snn"]]), as.matrix(Matrix::drop0(snn_out)))
  sce2 <- suppressMessages(gs_to_sce(gs))
  expect_equal(SingleCellExperiment::colPairNames(sce2), "RNA_snn")
  # directed = TRUE: one edge per value; simplify = FALSE: the diagonal as
  # loops, exported back unchanged
  gs <- suppressMessages(as.GraphSpace(seu, layer = "counts",
    graph = "RNA_snn", directed = TRUE))
  expect_equal(gs_ecount(gs), 4L)
  gs <- suppressMessages(as.GraphSpace(seu, layer = "counts",
    graph = "RNA_snn", simplify = FALSE))
  expect_equal(sum(gs_edges(gs)$is_loop), 3L)
  seu2 <- suppressMessages(gs_to_seurat(gs))
  expect_equal(as.matrix(seu2[["RNA_snn"]]), as.matrix(snn))
})

test_that("SpatialFeatureExperiment round trip keeps geometries and unit", {
  skip_if_not_installed("SpatialFeatureExperiment")
  skip_if_not_installed("sf")
  xy <- .toy_xy()
  # one square per cell, around its coordinates
  squares <- sf::st_sfc(lapply(seq_len(nrow(xy)), function(i) {
    m <- sweep(cbind(c(-1, 1, 1, -1, -1), c(-1, -1, 1, 1, -1)), 2, xy[i, ], "+")
    sf::st_polygon(list(m))
  }))
  sfe <- suppressWarnings(SpatialFeatureExperiment::SpatialFeatureExperiment(
    assays = list(counts = .toy_counts()), unit = "micron",
    colGeometries = list(cellSeg = sf::st_sf(geometry = squares))))
  gs <- suppressMessages(as.GraphSpace(sfe))
  expect_equal(sf::st_geometry(gs_geometry(gs, "cellSeg")), squares,
    ignore_attr = TRUE)
  sfe2 <- suppressMessages(gs_to_sfe(gs))
  expect_equal(SpatialFeatureExperiment::unit(sfe2), "micron")
  expect_equal(sf::st_geometry(SpatialFeatureExperiment::cellSeg(sfe2)),
    squares, ignore_attr = TRUE)
  expect_equal(as.matrix(SummarizedExperiment::assay(sfe2, "counts")),
    .toy_counts())
})

test_that("geometries stay aligned with coordinates through transformations", {
  skip_if_not_installed("sf")
  xy <- data.frame(x = c(20, 60, 100), y = c(15, 70, 40))
  gs <- GraphSpace(xy, verbose = FALSE)
  gs_geometry(gs, "pt") <- sf::st_as_sfc(sf::st_as_sf(xy, coords = c("x", "y")))
  gs_scale_factor(gs) <- 0.5
  gs_coords_unit(gs) <- c(um = 2)
  gs_image(gs) <- as.raster(matrix("grey", nrow = 60, ncol = 80))
  aligned <- function(g, raw = TRUE) {
    pt <- gs_geometry(g, "pt", raw = raw, unit = "um")
    isTRUE(all.equal(unname(sf::st_coordinates(pt)), 
      unname(gs_coords(g, raw = raw, unit = "um"))))
  }
  for (f in list(rotateGraphSpace, flipGraphSpace, transposeGraphSpace)) {
    expect_true(aligned(suppressMessages(f(gs))))
  }
  gs <- suppressMessages(normalizeGeometry(normalizeGraphSpace(gs), "pt"))
  gs_crop <- suppressMessages(cropGraphSpace(gs, xmax = 0.8))
  expect_true(aligned(gs_crop) && aligned(gs_crop, raw = FALSE))
})

test_that("payloads and geometries go to colData() in SPE and SCE", {
  skip_if_not_installed("SpatialExperiment")
  skip_if_not_installed("sf")
  gs <- suppressMessages(as.GraphSpace(make_toy_spe()))
  gs$map <- I(list(1, "a", TRUE))
  gs_geometry(gs, "pt") <- sf::st_as_sfc(sf::st_as_sf(
    as.data.frame(.toy_xy()), coords = c("x", "y")))
  for (obj in suppressMessages(list(gs_to_spe(gs), gs_to_sce(gs)))) {
    expect_equal(obj$map, gs$map, ignore_attr = TRUE)
    expect_s3_class(obj$pt, "sfc")
  }
})

#-------------------------------------------------------------------------------
# Node renaming

test_that("rownames<- renames nodes in every slot", {
  gs <- gs_add_features(make_gs_feat(), matrix(1:8, ncol = 2, 
    dimnames = list(c("a", "b", "c", "d"), c("f1", "f2"))))
  rownames(gs) <- c("w", "x", "y", "z")
  expect_identical(rownames(gs), c("w", "x", "y", "z"))
  expect_setequal(igraph::V(gs_graph(gs))$name, c("w", "x", "y", "z"))
  expect_true(all(c(gs@edges$name1, gs@edges$name2) %in% rownames(gs)))
  expect_identical(colnames(gs_fdata(gs)), rownames(gs))
  expect_equal(gs_fetch_features(gs, "f2", as_df = TRUE)$f2, 5:8)
  expect_true(validObject(gs))
})

test_that("rownames<- rejects invalid names and field changes", {
  gs <- make_gs_feat()
  expect_error(rownames(gs) <- c("w", "w", "y", "z"), "unique")
  expect_error(rownames(gs) <- c("w", "x"), "one per node")
  expect_error(rownames(gs) <- c("w", NA, "y", "z"), "non-missing")
  expect_error(colnames(gs) <- paste0("f", seq_along(colnames(gs))), 
    "Field names")
})


test_that("gs_vertex_attr(x, 'name') <- renames nodes", {
  gs <- make_gs_feat()
  gs_vertex_attr(gs, "name") <- c("w", "x", "y", "z")
  expect_identical(gs_vertex_attr(gs, "name"), c("w", "x", "y", "z"))
  expect_identical(rownames(gs), c("w", "x", "y", "z"))
  expect_error(gs_vertex_attr(gs, "name") <- c("w", "x"), "one per node")
})

#-------------------------------------------------------------------------------
# GraphSpaceInterface

test_that("GraphSpace extends GraphSpaceInterface", {
  gs <- make_gs_feat()
  expect_true(is(gs, "GraphSpaceInterface"))
  expect_true(isVirtualClass("GraphSpaceInterface"))
  expect_identical(gs_names(gs), colnames(gs))
})

#-------------------------------------------------------------------------------
# Test protected attributes
test_that("protected attributes are rejected or removed", {
  data("gtoy1", package = "RGraphSpace")
  gs <- GraphSpace(gtoy1)
  for (nm in .gs_protected_edge_cols()) expect_error(gs_edge_attr(gs, nm) <- 1)
  for (nm in .gs_protected_node_cols()) expect_error(gs[[nm]] <- 1)
  gs$name <- paste0("v", gs$name)
  expect_true(all(startsWith(gs$name, "v")))
  # igraph input: reserved names removed; the graph still plots
  g <- gtoy1
  for (nm in .gs_protected_edge_cols()) g <- igraph::set_edge_attr(g, nm, value = 1)
  for (nm in .gs_protected_node_cols()) g <- igraph::set_vertex_attr(g, nm, value = 1)
  gs <- suppressWarnings(GraphSpace(g))
  p <- ggplot2::ggplot(gs) + geom_edgespace() + geom_nodespace()
  expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
})

#-------------------------------------------------------------------------------
test_that("gs_frame_map() and gs_frame() follow node transformations", {
  data("gs_image_toy", package = "RGraphSpace", envir = environment())
  xy <- gs_coords(gs_image_toy, raw = TRUE)
  gs <- normalizeGraphSpace(gs_image_toy, verbose = FALSE)
  gs <- cropGraphSpace(gs, 0.3, 0.8, 0.3, 0.8, verbose = FALSE)
  gs <- rotateGraphSpace(gs, verbose = FALSE)
  expect_equal(gs_frame_map(gs, xy[rownames(gs), ]), gs_coords(gs))
  w <- gs_frame(gs)$data.window
  inside <- xy[, "x"] >= w["xmin"] & xy[, "x"] <= w["xmax"] &
    xy[, "y"] >= w["ymin"] & xy[, "y"] <= w["ymax"]
  expect_setequal(rownames(xy)[inside], rownames(gs))
})

#-------------------------------------------------------------------------------
test_that("gs_in_image() finds nodes within the image", {
  data("gs_image_toy", package = "RGraphSpace", envir = environment())
  expect_true(all(gs_in_image(gs_image_toy)))
  gs <- gs_image_toy
  gs_scale_factor(gs) <- 10
  expect_false(all(gs_in_image(gs)))
  expect_named(gs_in_image(gs), rownames(gs))
})

#-------------------------------------------------------------------------------
test_that("gs_image_origin() shifts the image placement", {
  data("gs_image_toy", package = "RGraphSpace", envir = environment())
  gs <- gs_image_toy
  expect_equal(gs_image_origin(gs), c(x = 0, y = 0))
  xy <- gs_coords(gs, raw = TRUE)
  # The origin moves to coordinate 0: raw coordinates shift by it
  gs_image_origin(gs) <- c(100, 50)
  expect_equal(gs_image_origin(gs), c(x = 100, y = 50))
  expect_equal(gs_coords(gs, raw = TRUE), sweep(xy, 2, c(100, 50)))
  # With a scale factor, the shift is in input units
  gs_scale_factor(gs) <- 0.5
  expect_equal(gs_coords(gs, raw = TRUE), sweep(xy, 2, c(100, 50)) * 0.5)
  # Input coordinates still map to the node positions
  gn <- normalizeGraphSpace(gs, verbose = FALSE)
  expect_equal(gs_frame_map(gn, xy), gs_coords(gn))
  # Setting raw coordinates keeps the input coordinates
  gs_coords(gs, raw = TRUE) <- gs_coords(gs, raw = TRUE)
  expect_equal(igraph::V(gs_graph(gs))$x, unname(xy[, "x"]))
  # Flip and flip back with persist = TRUE: nothing moves, even once raw 
  # coordinates are recomputed from the graph
  raw <- gs_coords(gs, raw = TRUE)
  gs <- suppressMessages(flipGraphSpace(gs, persist = TRUE))
  gs <- suppressMessages(flipGraphSpace(gs, persist = TRUE))
  gs_scale_factor(gs) <- 0.5
  expect_equal(gs_coords(gs, raw = TRUE), raw)
  # A new image resets the scale factor and the origin
  suppressMessages(gs_image(gs) <- gs_image(gs)[1:100, 1:100])
  expect_equal(gs_coords(gs, raw = TRUE), xy)
  expect_error(gs_image_origin(gs) <- 1)
  # A geometry given in input units sits on its node
  skip_if_not_installed("sf")
  gs_image_origin(gs) <- c(100, 50)
  pts <- sf::st_as_sfc(sf::st_as_sf(as.data.frame(xy), coords = c("x", "y")))
  gs_geometry(gs, "pt") <- pts
  expect_equal(unname(sf::st_coordinates(gs_geometry(gs, "pt", raw = TRUE))),
    unname(gs_coords(gs, raw = TRUE)))
})

#-------------------------------------------------------------------------------
test_that("saveGraphSpace() keeps an image read from its file", {
  skip_if_not_installed("terra")
  data("gtoy1", package = "RGraphSpace", envir = environment())
  gs <- suppressMessages(GraphSpace(gtoy1, verbose = FALSE))
  tif <- tempfile(fileext = ".tif")
  terra::writeRaster(terra::rast(nrows = 20, ncols = 20, vals = 1:400), tif)
  gs_image(gs) <- terra::rast(tif)
  f <- tempfile(fileext = ".rds")
  suppressMessages(saveGraphSpace(gs, f))
  gs2 <- readGraphSpace(f)
  expect_true(inherits(gs_image(gs2, raw = TRUE), "SpatRaster"))
  expect_equal(terra::sources(gs_image(gs2, raw = TRUE)), tif)
  # saved by saveRDS(): the image is lost, and the accessors stop on it
  saveRDS(gs, f)
  gs2 <- suppressWarnings(readGraphSpace(f))
  expect_error(gs_image(gs2, raw = TRUE), "lost")
})

#-------------------------------------------------------------------------------
test_that("gs_consolidate() keeps the view, with the region as source image", {
  data("gs_image_toy", package = "RGraphSpace", envir = environment())
  gs <- normalizeGraphSpace(gs_image_toy, verbose = FALSE)
  gs <- cropGraphSpace(gs, xmin = 0.2, xmax = 0.8, verbose = FALSE)
  gs2 <- gs_consolidate(gs)
  expect_equal(gs2@nodes[, c("x", "y")], gs@nodes[, c("x", "y")])
  expect_true(all(gs_in_image(gs2)))
  # not normalized: coordinates kept
  expect_equal(gs_coords(gs_consolidate(gs_image_toy), raw = TRUE),
    gs_coords(gs_image_toy, raw = TRUE))
})
