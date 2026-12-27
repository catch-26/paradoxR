test_that("package names are matched without regard to case", {
  expect_identical(speedups_packages(NULL), speedups_all_packages())
  expect_identical(speedups_packages(c("deseq2", "SVA", "DESeq2")), c("DESeq2", "sva"))
  expect_setequal(speedups_all_packages(), c("clusterProfiler", "GOSemSim", "DOSE", "DESeq2", "sva", "Seurat", "DiffBind", "csaw", "GenomicAlignments", "ChIPseeker", "EnrichedHeatmap", "Signac", "GSVA", "stats", "MASS", "miloR", "scuttle", "scrapper", "bluster", "scater"))
})

test_that("unknown package names are an error", {
  expect_error(reset_speedups("limma"), "no speed-ups for \"limma\"")
  expect_error(use_speedups(c("DESeq2", "edgeR")), "\"edgeR\"")
  expect_error(reset_speedups(1), "character vector")
  expect_error(reset_speedups(NA_character_), "character vector")
})

test_that("reset_speedups(\"clusterProfiler\") keeps the GOSemSim replacements", {
  skip_if_no_upstream_function("clusterProfiler", "get_GO_data")
  skip_if_no_bioc("GOSemSim")
  loadNamespace("clusterProfiler")
  local_all_speedups()
  testthat::skip_if_not(gocache_patched("GOSemSim", "wangMethod"), "Wang port not verified for this GOSemSim version")
  reset_speedups("clusterProfiler")
  expect_false(gocache_patched())
  expect_false(gocache_patched("clusterProfiler", "kegg_rest"))
  expect_true(gocache_patched("GOSemSim", "wangMethod"))
  use_speedups("clusterProfiler")
  expect_true(gocache_patched())
})

test_that("an S4 method can be replaced and restored", {
  skip_if_no_bioc("GSVA")
  loadNamespace("GSVA")
  patch <- list(pkg = "GSVA", name = "gsva,gsvaParam", make = function(original) {
    force(original)
    function(param, ...) "replaced"
  })
  was <- gocache_patched("GSVA", "gsva,gsvaParam")
  reset_speedups("GSVA")
  withr::defer(if (was) use_speedups("GSVA"))
  param <- GSVA::gsvaParam(matrix(1, 2, 2, dimnames = list(c("a", "b"), c("x", "y"))), list(s = c("a", "b")))
  expect_true(gocache_apply(patch))
  expect_true(gocache_patched("GSVA", "gsva,gsvaParam"))
  expect_identical(GSVA::gsva(param), "replaced")
  gocache_revert(patch)
  expect_false(gocache_patched("GSVA", "gsva,gsvaParam"))
})

test_that("a function that the installed package does not have is left alone", {
  patch <- list(pkg = "stats", name = "no_such_function", make = function(original) stop("not called"))
  expect_null(upstream_function("stats", "no_such_function"))
  expect_false(compat_port_applies("bioc322-deseq2-trimmed-cell", NULL))
  expect_false(gocache_apply(patch))
  expect_false(exists("no_such_function", envir = asNamespace("stats"), inherits = FALSE))
})
