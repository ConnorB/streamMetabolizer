#' Look up approximate local elevation
#'
#' Looks up elevation for a point with [elevatr::get_elev_point()]. The USGS
#' Elevation Point Query Service (EPQS, United States and territories only) is
#' tried first. If it fails or returns no elevation, Amazon Web Services terrain
#' tiles (global, zoom level 14) are used instead and a message says so. This is
#' meant to supply an APPROXIMATE elevation, with no guarantees on precision or
#' on the lifetime of the web services used.
#'
#' @param latitude Degrees latitude (positive for north) of the location to look
#'   up.
#' @param longitude Degrees longitude (positive for east) of the location to
#'   look up.
#' @param units A single string specifying the elevation units. Accepts `"m"`,
#'   `"meters"`, `"ft"`, or `"feet"`, case-insensitively.
#' @returns The numeric elevation in the requested units.
#' @references https://epqs.nationalmap.gov/v1/docs
#' @examplesIf interactive()
#' elevation_m <- lookup_usgs_elevation(
#'   latitude = 39.102075,
#'   longitude = -96.594689
#' )
#' elevation_m
#'
#' elevation_ft <- lookup_usgs_elevation(
#'   latitude = 39.102075,
#'   longitude = -96.594689,
#'   units = "ft"
#' )
#' elevation_ft
#'
#' # outside the United States
#' lookup_usgs_elevation(latitude = 48.85, longitude = 2.35)
#' @export
lookup_usgs_elevation <- function(latitude, longitude, units = "m") {
  rlang::check_installed("elevatr")
  units <- normalize_elevation_units(units)
  check_coordinate(latitude, -90, 90)
  check_coordinate(longitude, -180, 180)

  point <- data.frame(x = longitude, y = latitude)
  epqs <- query_elevation(point, "epqs", units)
  if (is.numeric(epqs)) {
    return(epqs)
  }

  aws <- query_elevation(point, "aws", units, z = 14)
  if (is.numeric(aws)) {
    .cli_inform(c(
      "Used AWS terrain tiles because the USGS Elevation Point Query Service failed.",
      i = "EPQS: {epqs}"
    ))
    return(aws)
  }

  .cli_abort(c(
    "No elevation was returned for latitude {.val {latitude}} and longitude {.val {longitude}}.",
    x = "EPQS: {epqs}",
    x = "AWS terrain tiles: {aws}"
  ))
}

# returns the elevation, or a string saying why there is none
query_elevation <- function(point, src, units, ...) {
  result <- tryCatch(
    suppressMessages(
      get_elev_point(point, prj = 4326, src = src, units = units, ...)
    ),
    error = function(cnd) cnd
  )
  if (inherits(result, "error")) {
    return(conditionMessage(result))
  }
  elevation <- suppressWarnings(as.numeric(result$elevation))

  if (length(elevation) != 1L || is.na(elevation) || elevation <= -999999) {
    return("no elevation for this point")
  }
  elevation
}

get_elev_point <- function(...) {
  elevatr::get_elev_point(...)
}

check_coordinate <- function(x, min, max, arg = rlang::caller_arg(x)) {
  if (
    !is.numeric(x) ||
      length(x) != 1L ||
      !is.finite(x) ||
      x < min ||
      x > max
  ) {
    .cli_abort(
      "{.arg {arg}} must be a single finite number between {min} and {max}.",
      call = rlang::caller_env()
    )
  }

  invisible(x)
}

normalize_elevation_units <- function(units, arg = rlang::caller_arg(units)) {
  if (!is.character(units) || length(units) != 1L || is.na(units)) {
    .cli_abort(
      "{.arg {arg}} must be a single string.",
      call = rlang::caller_env()
    )
  }

  switch(
    tolower(units),
    m = ,
    meters = "meters",
    ft = ,
    feet = "feet",
    .cli_abort(
      "{.arg {arg}} must be one of {.val m}, {.val meters}, {.val ft}, or {.val feet} (case-insensitive), not {.val {units}}.",
      call = rlang::caller_env()
    )
  )
}
