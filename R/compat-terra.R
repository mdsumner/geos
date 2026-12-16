# S4 method for converting geos_geometry to SpatVector
vect_geos_geometry <- function(x) {
  crs <- terra_crs_from_geos(wk::wk_crs(x))

  if (length(x) == 0) {
    out <- terra::vect()
    if (nzchar(crs)) {
      terra::crs(out) <- crs
    }
    return(out)
  }

  # A SpatVector holds a single geometry type. terra's WKB reader takes the
  # type from the first feature and silently coerces the rest (dropping their
  # coordinates), so check here instead of relying on terra to error.
  terra_type <- terra_geometry_type(x)
  is_missing <- is.na(terra_type)
  types <- unique(terra_type[!is_missing])
  if (length(types) > 1) {
    stop(
      "Can't convert geos_geometry with mixed geometry types (",
      paste(types, collapse = ", "),
      ") to a SpatVector: terra supports one geometry type per SpatVector",
      call. = FALSE
    )
  }

  ## needs 'raw' in a list, not 'blob'
  wkb <- unclass(geos_write_wkb(x))

  # terra can't read a NULL feature: use an empty geometry of the same type,
  # which is what the sf conversion does
  if (any(is_missing)) {
    empty_type <- switch(
      if (length(types) == 0) "points" else types,
      points = "point",
      lines = "linestring",
      polygons = "polygon",
      "geometrycollection"
    )
    wkb[is_missing] <- unclass(geos_write_wkb(geos_empty(empty_type)))
  }

  terra::vect(wkb, crs = crs)
}

terra_crs_from_geos <- function(crs) {
  if (is.null(crs) || inherits(crs, "wk_crs_inherit")) {
    ""
  } else if (is.list(crs)) {
    crs$wkt
  } else if (is.numeric(crs)) {
    # terra can't interpret a bare EPSG code
    paste0("EPSG:", crs)
  } else {
    as.character(crs)
  }
}

terra_geometry_type <- function(x) {
  unname(
    c(
      point = "points",
      multipoint = "points",
      linestring = "lines",
      linearring = "lines",
      multilinestring = "lines",
      polygon = "polygons",
      multipolygon = "polygons",
      geometrycollection = "geometrycollection"
    )[geos_type(x)]
  )
}
