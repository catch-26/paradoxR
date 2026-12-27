test_that("every port has a function in the patch registry", {
  mapped <- vapply(port_patches(), `[[`, character(1), "port")
  sql <- grep("getgodata-sql$", names(compat_ports), value = TRUE)
  expect_setequal(c(mapped, sql), names(compat_ports))
})

test_that("reset_speedups() with a package restores only that package", {
  local_all_speedups()
  ports <- active_ports()
  testthat::skip_if(length(ports) == 0L, "no port is verified for the installed versions")
  use_speedups()
  expect_ports(ports, TRUE)
  for (pkg in unique(vapply(ports, `[[`, character(1), "pkg"))) {
    own <- ports_of(ports, pkg)
    others <- setdiff(ports, own)
    expect_true(reset_speedups(pkg), label = pkg)
    expect_ports(own, FALSE)
    expect_ports(others, TRUE)
    expect_false(reset_speedups(pkg), label = pkg)
    gocache_on_load()
    expect_ports(own, FALSE)
    expect_true(use_speedups(pkg), label = pkg)
    expect_ports(ports, TRUE)
  }
})

test_that("reset_speedups() without packages restores every package until use_speedups()", {
  local_all_speedups()
  ports <- active_ports()
  testthat::skip_if(length(ports) == 0L, "no port is verified for the installed versions")
  use_speedups()
  expect_true(reset_speedups())
  gocache_on_load()
  expect_false(any(speedups_patched(speedups_all_packages())))
  expect_ports(ports, FALSE)
  expect_true(use_speedups())
  expect_ports(ports, TRUE)
})

test_that("the option of a port keeps the original function", {
  local_all_speedups()
  ports <- active_ports()
  options <- unique(unlist(lapply(ports, `[[`, "option")))
  testthat::skip_if(length(options) == 0L, "no port with an option is verified for the installed versions")
  for (option in options) {
    own <- Filter(function(patch) identical(patch$option, option), ports)
    local({
      withr::local_options(stats::setNames(list(FALSE), option))
      reset_speedups()
      use_speedups()
      expect_ports(own, FALSE)
      expect_ports(setdiff(ports, own), TRUE)
    })
    use_speedups()
    expect_ports(ports, TRUE)
  }
})
