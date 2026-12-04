# Look up approximate local elevation

Looks up elevation for a point with
[`elevatr::get_elev_point()`](https://rdrr.io/pkg/elevatr/man/get_elev_point.html).
The USGS Elevation Point Query Service (EPQS, United States and
territories only) is tried first. If it fails or returns no elevation,
Amazon Web Services terrain tiles (global, zoom level 14) are used
instead and a message says so. This is meant to supply an APPROXIMATE
elevation, with no guarantees on precision or on the lifetime of the web
services used.

## Usage

``` r
lookup_usgs_elevation(latitude, longitude, units = "m")
```

## Arguments

- latitude:

  Degrees latitude (positive for north) of the location to look up.

- longitude:

  Degrees longitude (positive for east) of the location to look up.

- units:

  A single string specifying the elevation units. Accepts `"m"`,
  `"meters"`, `"ft"`, or `"feet"`, case-insensitively.

## Value

The numeric elevation in the requested units.

## References

https://epqs.nationalmap.gov/v1/docs

## Examples

``` r
if (FALSE) { # interactive()
elevation_m <- lookup_usgs_elevation(
  latitude = 39.102075,
  longitude = -96.594689
)
elevation_m

elevation_ft <- lookup_usgs_elevation(
  latitude = 39.102075,
  longitude = -96.594689,
  units = "ft"
)
elevation_ft

# outside the United States
lookup_usgs_elevation(latitude = 48.85, longitude = 2.35)
}
```
