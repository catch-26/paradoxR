test_that("compat_discrete_scale() builds a discrete scale on this ggplot2", {
  s <- compat_discrete_scale("colour", sienna_pal())
  expect_s3_class(s, "ScaleDiscrete")
  expect_identical(s$aesthetics, "colour")
})

test_that("the general option names win and the older names still work", {
  withr::local_options(paradoxR.speedups = NULL, paradoxR.go_cache = NULL, paradoxR.cache_dir = NULL, paradoxR.go_cache_dir = NULL)
  expect_true(speedups_enabled())
  withr::local_options(paradoxR.go_cache = FALSE)
  expect_false(speedups_enabled())
  withr::local_options(paradoxR.speedups = TRUE)
  expect_true(speedups_enabled())
  withr::local_options(paradoxR.go_cache_dir = "old")
  expect_identical(gocache_dir(), "old")
  withr::local_options(paradoxR.cache_dir = "new")
  expect_identical(gocache_dir(), "new")
})

test_that("the cache directory option expands ~ and ignores invalid values", {
  default <- tools::R_user_dir("paradoxR", which = "cache")
  withr::local_options(paradoxR.cache_dir = "~/paradoxR-cache", paradoxR.go_cache_dir = NULL)
  expect_identical(gocache_dir(), path.expand("~/paradoxR-cache"))
  withr::local_options(paradoxR.cache_dir = "")
  expect_identical(gocache_dir(), default)
  withr::local_options(paradoxR.cache_dir = NA_character_)
  expect_identical(gocache_dir(), default)
  withr::local_options(paradoxR.cache_dir = c("a", "b"))
  expect_identical(gocache_dir(), default)
})

test_that("fingerprints ignore the environments of functions inside a body", {
  make <- function() {
    local <- function(x) x + 1
    fun <- function(x) NULL
    body(fun) <- call("{", call("<-", quote(.local), local), quote(.local(x)))
    fun
  }
  first <- make()
  second <- make()
  expect_false(identical(environment(body(first)[[2]][[3]]), environment(body(second)[[2]][[3]])))
  expect_identical(compat_fingerprint(first), compat_fingerprint(second))
  changed <- make()
  body(changed)[[2]][[3]] <- function(x) x + 2
  expect_false(identical(compat_fingerprint(changed), compat_fingerprint(first)))
  plain <- function(x, y = 2) x * y
  expect_identical(compat_fingerprint(plain), rlang::hash(list(formals(plain), body(utils::removeSource(plain)))))
})
