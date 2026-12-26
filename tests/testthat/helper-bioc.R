skip_if_no_bioc <- function(pkg) {
  if (identical(Sys.getenv("PARADOXR_REQUIRE_BIOC"), "true")) {
    loadNamespace(pkg)
    return(invisible(TRUE))
  }
  testthat::skip_if_not_installed(pkg)
}

# The package's own version of a function that paradoxR may have replaced, or
# NULL when the installed version of the package has no such function.
upstream_function <- function(pkg, name) {
  fun <- get0(name, envir = asNamespace(pkg), mode = "function", inherits = FALSE)
  if (gocache_is_replacement(fun)) attr(fun, "paradoxR_original") else fun
}

skip_if_no_upstream_function <- function(pkg, name) {
  skip_if_no_bioc(pkg)
  testthat::skip_if(is.null(upstream_function(pkg, name)), paste0("this ", pkg, " has no ", name, "()"))
}
