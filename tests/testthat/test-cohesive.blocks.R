# ---- ellipsis migration: argument coverage ----------------------------

test_that("cohesive_blocks() tail arguments and legacy positional recovery", {
  # A triangle with a pendant vertex: the triangle is the only deeper block.
  g <- graph_from_literal(A - B - C - A, C - D)

  # labels = FALSE must not copy the vertex names into the result.
  res <- cohesive_blocks(g, labels = FALSE)
  expect_s3_class(res, "cohesiveBlocks")
  expect_null(res$labels)
  expect_equal(unvs(blocks(res)), list(1:4, 1:3))
  expect_equal(cohesion(res), c(1, 2))

  # The default copies the vertex names.
  expect_identical(cohesive_blocks(g)$labels, c("A", "B", "C", "D"))

  lifecycle::expect_deprecated(res2 <- cohesive_blocks(g, FALSE))
  ref <- cohesive_blocks(g, labels = FALSE)
  expect_null(res2$labels)
  expect_equal(unvs(blocks(res2)), unvs(blocks(ref)))
  expect_identical(cohesion(res2), cohesion(ref))
  expect_identical_graphs(hierarchy(res2), hierarchy(ref))
})

test_that("export_pajek() tail arguments and legacy positional recovery", {
  g <- graph_from_literal(A - B - C - A, C - D)
  blks <- cohesive_blocks(g)
  tmp <- withr::local_tempdir()

  # project.file = FALSE writes separate network, hierarchy and block files.
  base <- file.path(tmp, "cb")
  expect_null(export_pajek(blks, g, file = base, project_file = FALSE))
  expect_true(file.exists(paste0(base, ".net")))
  expect_true(file.exists(paste0(base, "_hierarchy.net")))
  expect_true(all(file.exists(paste0(base, "_block_", 1:2, ".clu"))))

  # The default writes a single Pajek project file.
  pf <- file.path(tmp, "cb.paj")
  export_pajek(blks, g, file = pf)
  expect_identical(
    readLines(pf, warn = FALSE)[1],
    "*Network cohesive_blocks_input.net"
  )

  base2 <- file.path(tmp, "cb2")
  lifecycle::expect_deprecated(res <- export_pajek(blks, g, base2, FALSE))
  expect_null(res)
  expect_identical(
    readLines(paste0(base2, ".net")),
    readLines(paste0(base, ".net"))
  )
})

test_that("export_pajek(project.file = ) is renamed to `project_file`", {
  g <- make_graph("Zachary")
  blocks <- cohesive_blocks(g)
  f1 <- withr::local_tempfile(fileext = ".paj")
  f2 <- withr::local_tempfile(fileext = ".paj")
  rlang::local_options(lifecycle_verbosity = "warning")
  lifecycle::expect_deprecated(export_pajek(blocks, g, f1, project.file = TRUE))
  export_pajek(blocks, g, f2, project_file = TRUE)
  expect_identical(readLines(f1), readLines(f2))
})

test_that("cohesive blocks are printed correctly for any number of vertices", {
  # A triangle with a path attached: the triangle is the only deeper block.
  triangle_with_path <- function(n) {
    graph_from_edgelist(
      rbind(c(1, 3), cbind(1:(n - 1), 2:n)),
      directed = FALSE
    )
  }

  expect_snapshot({
    # Fewer than ten vertices
    cohesive_blocks(triangle_with_path(4))
    # Exactly one group of ten
    cohesive_blocks(triangle_with_path(10))
    # An incomplete second group
    cohesive_blocks(triangle_with_path(12))
  })
})

# ---- block structure ----------------------------------------------------

# The order of sibling blocks is not specified, so blocks are compared as sets.
expect_blocks <- function(blocks, cohesion, vertices) {
  expect_setequal(
    paste0(cohesion(blocks), ": ", lapply(blocks(blocks), format_ids)),
    paste0(cohesion, ": ", lapply(vertices, format_ids))
  )
}

format_ids <- function(x) {
  paste(sort(as.integer(x)), collapse = " ")
}

test_that("cohesive_blocks() finds a block separated by several cut vertices", {
  # A 4-cycle with a pendant vertex attached to two opposite vertices
  g <- make_graph(
    c(1, 2, 2, 3, 3, 4, 4, 1, 1, 5, 3, 6),
    directed = FALSE
  )
  res <- cohesive_blocks(g)

  expect_blocks(res, cohesion = c(1, 2), vertices = list(1:6, 1:4))
  expect_equal(max_cohesion(res), c(2, 2, 2, 2, 1, 1))
})

test_that("cohesive_blocks() finds the maximal blocks of the karate club", {
  g <- make_graph("Zachary")
  res <- cohesive_blocks(g)

  expect_blocks(
    res,
    cohesion = c(1, 2, 2, 3, 3, 4),
    vertices = list(
      1:34,
      setdiff(1:34, c(5, 6, 7, 11, 12, 17)),
      c(1, 5, 6, 7, 11, 17),
      c(1:4, 8, 9, 14, 20, 24:26, 28:34),
      c(1, 5, 6, 7, 11),
      c(1:4, 8, 9, 14, 31, 33, 34)
    )
  )

  # The first block is the root, and parents come before their children.
  expect_equal(parent(res)[1], 0)
  expect_true(all(parent(res) < seq_along(blocks(res))))

  # The graph has cohesion 1, so the children of the root are its biconnected
  # components, except for single edges.
  components <- biconnected_components(g)$components
  components <- components[lengths(components) > 2]
  expect_setequal(
    lapply(blocks(res)[parent(res) == 1], format_ids),
    lapply(components, format_ids)
  )
})
