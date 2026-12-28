
#' Read an AOI geometry from a GeoJSON file
#'
#' Reads a GeoJSON Polygon or MultiPolygon directly. A GeoJSON Feature is
#' unwrapped to its geometry. A FeatureCollection is supported only when it
#' contains one feature.
#'
#' @param geojson_file Character scalar. Path to a WGS84 GeoJSON file.
#'
#' @return A GeoJSON Polygon or MultiPolygon represented as a list.
read_aoi_json = function(geojson_file) {
  aoi = read_json(geojson_file, simplifyVector = FALSE)

  if (identical(aoi$type, "FeatureCollection")) {
    if (length(aoi$features) != 1) {
      stop(
        "GeoJSON FeatureCollections must contain only one feature.",
        call. = FALSE
      )
    }

    aoi = aoi$features[[1]]
  }

  switch(
    aoi$type,
    Feature = aoi$geometry,
    Polygon = aoi,
    MultiPolygon = aoi,
    stop(
      "AOI must be a GeoJSON Polygon or MultiPolygon.",
      call. = FALSE
    )
  )
}


#' Read a study-area bounding box in the Process API CRS
#'
#' Reads an AOI GeoJSON with sf, transforms it to the configured Process API
#' CRS, and returns its bounding box as xmin, ymin, xmax, and ymax.
#'
#' @param geojson_file Character scalar. Path to the AOI GeoJSON file.
#' @param config Named configuration list containing `process_epsg`.
#'
#' @return Named numeric vector containing xmin, ymin, xmax, and ymax.
read_aoi_bbox = function(geojson_file, config) {
  aoi = st_read(geojson_file, quiet = TRUE)

  if (is.na(st_crs(aoi))) {
    stop("AOI has no coordinate reference system.", call. = FALSE)
  }

  aoi |>
    st_transform(config$process_epsg) |>
    st_bbox()
}
