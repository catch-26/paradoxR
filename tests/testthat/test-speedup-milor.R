milor_original <- function() {
  fun <- get(".calc_distance", envir = asNamespace("miloR"))
  if (gocache_is_replacement(fun)) attr(fun, "paradoxR_original") else fun
}

skip_unless_milor_port <- function() {
  skip_if_no_bioc("miloR")
  testthat::skip_if_not(
    compat_port_applies("bioc324-milor-calc-distance", milor_original()),
    "port not verified for this miloR version"
  )
}

milor_points <- function(n, d, seed, names = TRUE) {
  set.seed(seed)
  x <- matrix(stats::rnorm(n * d, sd = 10), n, d)
  if (names) {
    dimnames(x) <- list(paste0("cell", seq_len(n)), paste0("PC", seq_len(d)))
  }
  x
}

expect_strictly_identical <- function(object, expected, ...) {
  expect_true(identical(object, expected, num.eq = FALSE, single.NA = FALSE), ...)
  expect_identical(object, expected, ...)
}

test_that(".calc_distance() gives identical sparse matrices on eligible input", {
  skip_unless_milor_port()
  original <- milor_original()
  fast <- speedup_make_calc_distance(original)
  cases <- list(
    milor_points(2, 1, 1),
    milor_points(50, 30, 2),
    milor_points(137, 10, 3),
    milor_points(40, 5, 4, names = FALSE),
    milor_points(300, 50, 5)
  )
  for (i in seq_along(cases)) {
    x <- cases[[i]]
    expect_true(speedup_calc_distance_ok(x))
    expect_strictly_identical(fast(x), original(x), info = paste("case", i))
  }
})

test_that("ties, duplicates, zeros and extreme values stay identical", {
  skip_unless_milor_port()
  original <- milor_original()
  fast <- speedup_make_calc_distance(original)
  x <- milor_points(60, 8, 6)
  x[2, ] <- x[1, ]
  x[3, ] <- 0
  x[4, ] <- -0
  x[5, 1] <- 1e100
  x[6, 2] <- -1e100
  x[7, ] <- 1e-300
  x[8, ] <- 5e-324
  x[9, ] <- x[10, ] + 1e-15
  rownames(x)[11:12] <- "dup"
  expect_true(speedup_calc_distance_ok(x))
  expect_strictly_identical(fast(x), original(x))
  set.seed(7)
  y <- matrix(sample(c(-2, -1, 0, 1, 2), 400, TRUE), 80, dimnames = list(paste0("c", 1:80), NULL))
  expect_strictly_identical(fast(y), original(y))
  z <- milor_points(30, 4, 8) * 1e7 + 1e9
  expect_strictly_identical(fast(z), original(z))
})

test_that("randomised inputs stay identical", {
  skip_unless_milor_port()
  original <- milor_original()
  fast <- speedup_make_calc_distance(original)
  for (seed in 1:40) {
    set.seed(seed)
    n <- sample(2:120, 1)
    d <- sample(1:40, 1)
    scale <- 10^stats::runif(1, -6, 6)
    x <- matrix(stats::rnorm(n * d, sd = scale), n, d, dimnames = list(paste0("c", sample(n)), NULL))
    expect_strictly_identical(fast(x), original(x), info = paste("seed", seed))
  }
})

test_that("inputs outside the replacement go to the original", {
  skip_unless_milor_port()
  original <- milor_original()
  fast <- speedup_make_calc_distance(original)
  x <- milor_points(20, 4, 9)
  outcome <- function(f, input) {
    tryCatch(f(input), error = function(e) conditionMessage(e), warning = function(w) conditionMessage(w))
  }
  na <- x
  na[3, 2] <- NA
  inf <- x
  inf[4, 1] <- Inf
  big <- x
  big[1, 1] <- 1e101
  int <- matrix(1:40, 10)
  attributed <- structure(x, extra = TRUE)
  for (input in list(na, inf, big, int, attributed, x[1, , drop = FALSE], x[0, , drop = FALSE], as.data.frame(x))) {
    expect_false(speedup_calc_distance_ok(input))
    expect_identical(outcome(fast, input), outcome(original, input))
  }
})

test_that("the input is not modified", {
  skip_unless_milor_port()
  fast <- speedup_make_calc_distance(milor_original())
  x <- milor_points(30, 6, 10)
  copy <- x + 0
  fast(x)
  expect_identical(x, copy)
})

milor_object <- function(n = 400, seed = 11) {
  withr::local_seed(seed)
  pcs <- matrix(stats::rnorm(n * 10), n, 10, dimnames = list(paste0("cell", seq_len(n)), paste0("PC", 1:10)))
  pcs[1:200, 1] <- pcs[1:200, 1] + 4
  counts <- matrix(stats::rpois(50 * n, 3), 50, n, dimnames = list(paste0("g", 1:50), rownames(pcs)))
  sce <- SingleCellExperiment::SingleCellExperiment(list(counts = counts, logcounts = log1p(counts)), reducedDims = list(PCA = pcs, other = pcs[, 10:1] * 2))
  milo <- miloR::Milo(sce)
  milo <- suppressMessages(miloR::buildGraph(milo, k = 10, d = 10))
  suppressWarnings(suppressMessages(miloR::makeNhoods(milo, prop = 0.1, k = 10, d = 10, refined = TRUE)))
}

test_that("calcNhoodDistance() runs the replacement and gives the same Milo object", {
  skip_unless_milor_port()
  skip_if_no_bioc("SingleCellExperiment")
  withr::local_options(Matrix.warnDeprecatedCoerce = 0L)
  milo <- milor_object()
  was_patched <- gocache_patched("miloR", ".calc_distance")
  on.exit(if (was_patched) speedups_apply("miloR") else speedups_revert("miloR"), add = TRUE)
  speedups_revert("miloR")
  stock <- miloR::calcNhoodDistance(milo, d = 10)
  speedups_apply("miloR")
  expect_true(gocache_patched("miloR", ".calc_distance"))
  calls <- 0L
  real_ok <- speedup_calc_distance_ok
  testthat::local_mocked_bindings(speedup_calc_distance_ok = function(in.x) {
    ok <- real_ok(in.x)
    calls <<- calls + ok
    ok
  })
  patched <- miloR::calcNhoodDistance(milo, d = 10)
  expect_gt(calls, 0L)
  expect_strictly_identical(patched, stock)
  expect_strictly_identical(miloR::nhoodDistances(patched), miloR::nhoodDistances(stock))
})

test_that("calcNhoodDistance() gives the original result, messages and errors for every kind of call", {
  skip_unless_milor_port()
  skip_if_no_bioc("SingleCellExperiment")
  withr::local_options(Matrix.warnDeprecatedCoerce = 0L)
  milo <- milor_object()
  outcome <- function(code) {
    conditions <- list()
    value <- tryCatch(
      withCallingHandlers(code, message = function(m) {
        conditions[[length(conditions) + 1L]] <<- conditionMessage(m)
        invokeRestart("muffleMessage")
      }, warning = function(w) {
        conditions[[length(conditions) + 1L]] <<- conditionMessage(w)
        invokeRestart("muffleWarning")
      }),
      error = function(e) paste("error:", conditionMessage(e))
    )
    list(value = value, conditions = conditions)
  }
  calls <- list(
    quote(miloR::calcNhoodDistance(milo, d = 10)),
    quote(miloR::calcNhoodDistance(milo, d = 4L, reduced.dim = "other")),
    quote(miloR::calcNhoodDistance(milo, d = 1)),
    quote(miloR::calcNhoodDistance(milo, d = 10, reduced.dim = SingleCellExperiment::reducedDim(milo, "PCA"))),
    quote(miloR::calcNhoodDistance(milo, d = 11)),
    quote(miloR::calcNhoodDistance(milo, d = 10, reduced.dim = "missing")),
    quote(miloR::calcNhoodDistance(milo)),
    quote(miloR::calcNhoodDistance(SingleCellExperiment::SingleCellExperiment(), d = 2))
  )
  was_patched <- gocache_patched("miloR", "calcNhoodDistance")
  on.exit(if (was_patched) speedups_apply("miloR") else speedups_revert("miloR"), add = TRUE)
  speedups_revert("miloR")
  stock <- lapply(calls, function(call) outcome(eval(call)))
  speedups_apply("miloR")
  expect_true(gocache_patched("miloR", "calcNhoodDistance"))
  patched <- lapply(calls, function(call) outcome(eval(call)))
  for (i in seq_along(calls)) {
    expect_identical(patched[[i]], stock[[i]], info = deparse1(calls[[i]]))
  }
  empty <- milo
  members <- miloR::nhoods(empty)
  members[, 2] <- 0
  members <- Matrix::drop0(members)
  miloR::nhoods(empty) <- members
  speedups_revert("miloR")
  stock_empty <- outcome(miloR::calcNhoodDistance(empty, d = 10))
  speedups_apply("miloR")
  expect_identical(outcome(miloR::calcNhoodDistance(empty, d = 10)), stock_empty)
})
