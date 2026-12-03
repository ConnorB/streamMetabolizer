# lookup_usgs_elevation falls back to aws with a message

    Code
      elevation <- lookup_usgs_elevation(48.85, 2.35)
    Message
      Used AWS terrain tiles because the USGS Elevation Point Query Service failed.
      i EPQS: HTTP 503

---

    Code
      elevation <- lookup_usgs_elevation(48.85, 2.35)
    Message
      Used AWS terrain tiles because the USGS Elevation Point Query Service failed.
      i EPQS: no elevation for this point

# lookup_usgs_elevation errors when no source has an elevation

    Code
      lookup_usgs_elevation(39, -96)
    Condition
      Error in `lookup_usgs_elevation()`:
      ! No elevation was returned for latitude 39 and longitude -96.
      x EPQS: HTTP 503
      x AWS terrain tiles: No internet connection.

---

    Code
      lookup_usgs_elevation(39, -96)
    Condition
      Error in `lookup_usgs_elevation()`:
      ! No elevation was returned for latitude 39 and longitude -96.
      x EPQS: no elevation for this point
      x AWS terrain tiles: no elevation for this point

# lookup_usgs_elevation validates inputs

    Code
      lookup_usgs_elevation(91, -96)
    Condition
      Error in `lookup_usgs_elevation()`:
      ! `latitude` must be a single finite number between -90 and 90.

---

    Code
      lookup_usgs_elevation(39, Inf)
    Condition
      Error in `lookup_usgs_elevation()`:
      ! `longitude` must be a single finite number between -180 and 180.

---

    Code
      lookup_usgs_elevation(39, -96, units = "yards")
    Condition
      Error in `lookup_usgs_elevation()`:
      ! `units` must be one of "m", "meters", "ft", or "feet" (case-insensitive), not "yards".

---

    Code
      lookup_usgs_elevation(39, -96, units = NA)
    Condition
      Error in `lookup_usgs_elevation()`:
      ! `units` must be a single string.

