sce_data <- function(ngenes = 1500L, ncells = 800L, seed = 1L) {
  withr::local_seed(seed)
  clusters <- factor(sample(5, ncells, TRUE))
  batch <- factor(sample(c("a", "b"), ncells, TRUE))
  means <- matrix(stats::rgamma(ngenes * 5, 0.4, 0.3) * (1 + 4 * (stats::runif(ngenes * 5) < 0.05)), ngenes)
  counts <- matrix(stats::rpois(ngenes * ncells, means[, clusters]), ngenes, dimnames = list(paste0("g", seq_len(ngenes)), paste0("c", seq_len(ncells))))
  counts <- methods::as(counts, "CsparseMatrix")
  sce <- SingleCellExperiment::SingleCellExperiment(list(counts = counts))
  SingleCellExperiment::logcounts(sce) <- log1p(counts)
  list(counts = counts, clusters = clusters, batch = batch, sce = sce)
}

sce_stock <- function(pkg, code, env = parent.frame()) {
  enabled <- union(pkg, setdiff(speedups_all_packages(), gocache$disabled))
  reset_speedups()
  on.exit(use_speedups(enabled), add = TRUE)
  eval(substitute(code), env)
}

expect_cached_like_stock <- function(pkg, call, env = parent.frame()) {
  force(env)
  call <- substitute(call)
  before <- length(stored_results())
  expected <- sce_stock(pkg, eval(call, env))
  first <- eval(call, env)
  expect_identical(length(stored_results()), before + 1L)
  second <- eval(call, env)
  expect_identical(length(stored_results()), before + 1L)
  expect_identical(first, expected)
  expect_identical(second, expected)
  invisible(expected)
}

test_that("in-memory inputs are told apart from file-backed and function-holding ones", {
  expect_true(resultcache_in_memory(matrix(1:4, 2)))
  expect_true(resultcache_in_memory(list(a = 1, b = factor("x"))))
  expect_false(resultcache_in_memory(new.env()))
  expect_false(resultcache_in_memory(list(f = function(x) x)))
  skip_if_no_bioc("DelayedArray")
  m <- Matrix::rsparsematrix(20, 10, 0.3)
  expect_true(resultcache_in_memory(m))
  expect_true(resultcache_in_memory(DelayedArray::DelayedArray(m)[1:5, ]))
  expect_false(resultcache_in_memory(DelayedArray::DelayedArray(m) + stats::runif(1)))
  skip_if_no_bioc("HDF5Array")
  h5 <- HDF5Array::writeHDF5Array(as.matrix(m), filepath = withr::local_tempfile(fileext = ".h5"))
  expect_false(resultcache_in_memory(h5))
  expect_false(resultcache_in_memory(h5[1:3, ]))
})

test_that("pooled size factors are stored and reused on matrices and SingleCellExperiments", {
  skip_if_no_bioc("scuttle")
  skip_if_no_bioc("SingleCellExperiment")
  skip_if_unverified("scuttle-pooledsizefactors", "scuttle-calculatepooledfactors")
  local_result_cache()
  loadNamespace("scuttle")
  use_speedups("scuttle")
  expect_true(gocache_patched("scuttle", "pooledSizeFactors,ANY"))
  expect_true(gocache_patched("scuttle", ".calculate_pooled_factors"))
  d <- sce_data()
  expect_cached_like_stock("scuttle", scuttle::pooledSizeFactors(d$counts, clusters = d$clusters))
  expect_cached_like_stock("scuttle", scuttle::computePooledFactors(d$sce, clusters = d$clusters))
  unrelated <- d$sce
  unrelated$note <- "x"
  SingleCellExperiment::reducedDim(unrelated, "PCA") <- matrix(0, ncol(unrelated), 2)
  runs <- length(stored_results())
  expect_identical(
    scuttle::computePooledFactors(unrelated, clusters = d$clusters),
    sce_stock("scuttle", scuttle::computePooledFactors(unrelated, clusters = d$clusters))
  )
  expect_identical(length(stored_results()), runs)
  changed <- d$counts
  changed[1, 1] <- changed[1, 1] + 1
  expect_cached_like_stock("scuttle", scuttle::pooledSizeFactors(changed, clusters = d$clusters))
  expect_cached_like_stock("scuttle", scuttle::pooledSizeFactors(d$counts, clusters = rev(d$clusters)))
  expect_cached_like_stock("scuttle", scuttle::pooledSizeFactors(d$counts, clusters = d$clusters, sizes = seq(21, 61, 5)))
  renamed <- d$counts
  colnames(renamed)[1] <- "other"
  expect_cached_like_stock("scuttle", scuttle::pooledSizeFactors(renamed, clusters = d$clusters))
})

test_that("pooled size factors of file-backed counts are not stored", {
  skip_if_no_bioc("scuttle")
  skip_if_no_bioc("HDF5Array")
  skip_if_unverified("scuttle-pooledsizefactors")
  local_result_cache()
  loadNamespace("scuttle")
  use_speedups("scuttle")
  d <- sce_data(ngenes = 400L, ncells = 300L)
  h5 <- HDF5Array::writeHDF5Array(as.matrix(d$counts), filepath = withr::local_tempfile(fileext = ".h5"))
  expect_identical(
    scuttle::pooledSizeFactors(h5, clusters = d$clusters),
    sce_stock("scuttle", scuttle::pooledSizeFactors(h5, clusters = d$clusters))
  )
  expect_length(stored_results(), 0L)
})

test_that("scrapper results are stored, reused and independent of the session's random state", {
  skip_if_no_bioc("scrapper")
  skip_if_unverified("scrapper-runpca", "scrapper-runumap", "scrapper-runtsne", "scrapper-correctmnn", "scrapper-scoremarkers")
  local_result_cache()
  loadNamespace("scrapper")
  use_speedups("scrapper")
  for (name in c("runPca", "runUmap", "runTsne", "correctMnn", "scoreMarkers")) {
    expect_true(gocache_patched("scrapper", name))
  }
  d <- sce_data()
  norm <- scrapper::normalizeCounts(d$counts, scrapper::centerSizeFactors(Matrix::colSums(d$counts)))
  pca <- expect_cached_like_stock("scrapper", scrapper::runPca(norm, number = 8))
  pcs <- pca$components
  expect_cached_like_stock("scrapper", scrapper::runPca(norm, number = 8, block = d$batch))
  expect_cached_like_stock("scrapper", scrapper::runUmap(pcs))
  expect_cached_like_stock("scrapper", scrapper::runTsne(pcs))
  expect_cached_like_stock("scrapper", scrapper::correctMnn(pcs, block = d$batch))
  expect_cached_like_stock("scrapper", scrapper::scoreMarkers(norm, groups = d$clusters))
  runs <- length(stored_results())
  set.seed(99)
  seed <- .Random.seed
  expect_identical(scrapper::runUmap(pcs), sce_stock("scrapper", scrapper::runUmap(pcs)))
  expect_identical(.Random.seed, seed)
  rm(".Random.seed", envir = globalenv())
  scrapper::runTsne(pcs)
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
  expect_identical(length(stored_results()), runs)
  expect_cached_like_stock("scrapper", scrapper::runUmap(pcs, optimize.seed = 7))
  expect_cached_like_stock("scrapper", scrapper::runUmap(pcs, num.neighbors = 10))
  moved <- pcs
  moved[1, 1] <- moved[1, 1] + 1e-9
  expect_cached_like_stock("scrapper", scrapper::runUmap(moved))
})

test_that("graph clustering is stored only with clustering methods that draw no random numbers", {
  skip_if_no_bioc("bluster")
  skip_if_unverified("bluster-clusterrows-snn", "bluster-clusterrows-knn")
  local_result_cache()
  loadNamespace("bluster")
  use_speedups("bluster")
  expect_true(gocache_patched("bluster", "clusterRows,ANY#SNNGraphParam"))
  withr::local_seed(3)
  x <- matrix(stats::rnorm(600 * 8), 600) + rep(c(0, 4), each = 300)
  expect_cached_like_stock("bluster", bluster::clusterRows(x, bluster::NNGraphParam()))
  expect_cached_like_stock("bluster", bluster::clusterRows(x, bluster::NNGraphParam(shared = FALSE)))
  expect_cached_like_stock("bluster", bluster::clusterRows(x, bluster::NNGraphParam(k = 15)))
  runs <- length(stored_results())
  set.seed(5)
  louvain <- bluster::clusterRows(x, bluster::NNGraphParam(cluster.fun = "louvain"))
  set.seed(5)
  expect_identical(louvain, sce_stock("bluster", bluster::clusterRows(x, bluster::NNGraphParam(cluster.fun = "louvain"))))
  full <- bluster::clusterRows(x, bluster::NNGraphParam(), full = TRUE)
  expect_identical(full$clusters, bluster::clusterRows(x, bluster::NNGraphParam()))
  expect_identical(length(stored_results()), runs)
})

test_that("exact PCA is stored and the default random PCA is not", {
  skip_if_no_bioc("scater")
  skip_if_no_bioc("BiocSingular")
  skip_if_unverified("scater-calculatepca", "scater-calculatepca-any")
  local_result_cache()
  loadNamespace("scater")
  use_speedups("scater")
  expect_true(gocache_patched("scater", ".calculate_pca"))
  d <- sce_data()
  expect_cached_like_stock("scater", scater::runPCA(d$sce, ncomponents = 5, BSPARAM = BiocSingular::ExactParam()))
  expect_cached_like_stock("scater", scater::calculatePCA(SingleCellExperiment::logcounts(d$sce), ncomponents = 5, BSPARAM = BiocSingular::ExactParam()))
  runs <- length(stored_results())
  set.seed(8)
  random <- scater::calculatePCA(SingleCellExperiment::logcounts(d$sce), ncomponents = 5)
  set.seed(8)
  expect_identical(random, sce_stock("scater", scater::calculatePCA(SingleCellExperiment::logcounts(d$sce), ncomponents = 5)))
  expect_identical(length(stored_results()), runs)
})

test_that("an S4 method already inherited by another class is replaced and restored there too", {
  skip_if_no_bioc("scuttle")
  skip_if_unverified("scuttle-pooledsizefactors")
  local_result_cache()
  loadNamespace("scuttle")
  d <- sce_data(ngenes = 300L, ncells = 200L)
  reset_speedups("scuttle")
  withr::defer(use_speedups("scuttle"))
  scuttle::pooledSizeFactors(d$counts, clusters = d$clusters)
  expect_length(stored_results(), 0L)
  use_speedups("scuttle")
  scuttle::pooledSizeFactors(d$counts, clusters = d$clusters)
  expect_length(stored_results(), 1L)
  reset_speedups("scuttle")
  scuttle::pooledSizeFactors(d$counts, clusters = rev(d$clusters))
  expect_length(stored_results(), 1L)
})
