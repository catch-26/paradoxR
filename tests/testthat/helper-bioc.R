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

local_all_speedups <- function(env = parent.frame()) {
  withr::defer(use_speedups(), envir = env)
  use_speedups()
}

# The entries of the patch registry that are ports.
port_patches <- function() {
  Filter(function(patch) !is.null(patch$port), gocache_patches())
}

# The ports that apply to the installed packages, one entry per function.
active_ports <- function() {
  pkgs <- unique(vapply(port_patches(), `[[`, character(1), "pkg"))
  for (pkg in pkgs) {
    if (rlang::is_installed(pkg)) {
      loadNamespace(pkg)
    }
  }
  Filter(
    function(patch) isNamespaceLoaded(patch$pkg) && compat_port_applies(patch$port, upstream_function(patch$pkg, patch$name)),
    port_patches()
  )
}

ports_of <- function(ports, pkg) {
  Filter(function(patch) patch$pkg == pkg, ports)
}

expect_ports <- function(ports, on) {
  for (patch in ports) {
    label <- paste0(patch$pkg, "::", patch$name)
    current <- get(patch$name, envir = asNamespace(patch$pkg))
    testthat::expect_identical(gocache_is_replacement(current), on, label = label)
    if (!on) {
      testthat::expect_identical(compat_fingerprint(current), compat_ports[[patch$port]]$fingerprint, label = label)
    }
  }
}
