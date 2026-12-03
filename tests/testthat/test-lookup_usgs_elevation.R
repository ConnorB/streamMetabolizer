test_that("lookup_usgs_elevation passes coordinates and returns elevation", {
  args <- NULL
  local_mocked_bindings(
    get_elev_point = function(...) {
      args <<- list(...)
      data.frame(elevation = 321.5, elev_units = "meters")
    }
  )

  expect_equal(lookup_usgs_elevation(39.102075, -96.594689), 321.5)
  expect_equal(args[[1]], data.frame(x = -96.594689, y = 39.102075))
  expect_equal(args$prj, 4326)
  expect_equal(args$src, "epqs")
  expect_equal(args$units, "meters")
})

test_that("lookup_usgs_elevation accepts unit aliases", {
  args <- NULL
  local_mocked_bindings(
    get_elev_point = function(...) {
      args <<- c(args, list(list(...)))
      data.frame(elevation = 1)
    }
  )

  for (units in c("m", "METERS", "ft", "Feet")) {
    lookup_usgs_elevation(39, -96, units = units)
  }

  expect_equal(
    vapply(args, \(x) x$units, character(1)),
    c("meters", "meters", "feet", "feet")
  )
})

test_that("lookup_usgs_elevation falls back to aws with a message", {
  calls <- list()
  local_mocked_bindings(
    get_elev_point = function(..., src) {
      calls <<- c(calls, list(list(src = src, ...)))
      if (src == "epqs") {
        stop("HTTP 503")
      }
      data.frame(elevation = 47)
    }
  )
  expect_snapshot(elevation <- lookup_usgs_elevation(48.85, 2.35))
  expect_equal(elevation, 47)
  expect_equal(vapply(calls, \(x) x$src, character(1)), c("epqs", "aws"))
  expect_equal(calls[[2]]$z, 14)

  local_mocked_bindings(
    get_elev_point = function(..., src) {
      data.frame(elevation = if (src == "epqs") -1000000 else 47)
    }
  )
  expect_snapshot(elevation <- lookup_usgs_elevation(48.85, 2.35))
  expect_equal(elevation, 47)
})

test_that("lookup_usgs_elevation skips aws when epqs succeeds", {
  srcs <- character()
  local_mocked_bindings(
    get_elev_point = function(..., src) {
      srcs <<- c(srcs, src)
      data.frame(elevation = 321.5)
    }
  )
  expect_silent(elevation <- lookup_usgs_elevation(39, -96))
  expect_equal(elevation, 321.5)
  expect_equal(srcs, "epqs")
})

test_that("lookup_usgs_elevation errors when no source has an elevation", {
  local_mocked_bindings(
    get_elev_point = function(..., src) {
      stop(if (src == "epqs") "HTTP 503" else "No internet connection.")
    }
  )
  expect_snapshot(error = TRUE, lookup_usgs_elevation(39, -96))

  local_mocked_bindings(
    get_elev_point = function(...) data.frame(elevation = NA_real_)
  )
  expect_snapshot(error = TRUE, lookup_usgs_elevation(39, -96))
})

test_that("lookup_usgs_elevation validates inputs", {
  expect_snapshot(error = TRUE, lookup_usgs_elevation(91, -96))
  expect_snapshot(error = TRUE, lookup_usgs_elevation(39, Inf))
  expect_snapshot(error = TRUE, lookup_usgs_elevation(39, -96, units = "yards"))
  expect_snapshot(error = TRUE, lookup_usgs_elevation(39, -96, units = NA))
})

test_that("lookup_usgs_elevation works with the live service", {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("elevatr")
  elevation_m <- tryCatch(
    lookup_usgs_elevation(39.102075, -96.594689),
    error = \(e) skip("EPQS is unavailable")
  )
  elevation_ft <- lookup_usgs_elevation(39.102075, -96.594689, units = "ft")

  expect_type(elevation_m, "double")
  expect_length(elevation_m, 1L)
  expect_equal(elevation_ft, elevation_m * 3.28084, tolerance = 0.01)
})
