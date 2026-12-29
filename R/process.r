#' Create an evalscript for Sentinel-2 Level-2A output
#'
#' Requests blue, green, red, and near-infrared Sentinel-2 bands in
#' digital-number units.
#'
#' @return Character scalar containing a Sentinel Hub evalscript.
#' @export
cdse_process_evalscript <- function() {
  paste(
    "//VERSION=3",
    "",
    "function setup() {",
    "  return {",
    '    input: [{ bands: ["B02", "B03", "B04", "B08"], units: "DN" }],',
    "    output: { bands: 4, sampleType: SampleType.UINT16 }",
    "  };",
    "}",
    "",
    "function evaluatePixel(sample) {",
    "  return [sample.B02, sample.B03, sample.B04, sample.B08];",
    "}",
    sep = "\n"
  )
}

#' Create a Sentinel Hub Process API download plan
#'
#' Generates a download plan for AOI-focused, server-generated Sentinel-2
#' GeoTIFFs using a projected bounding box and custom resolution grid.
#'
#' @param stac_responses Single STAC `httr2_response`, list of responses,
#'   or list of extracted STAC feature records.
#' @param aoi Projected `terra::SpatVector` representing the Area of Interest.
#' @param token Character scalar Process API OAuth Bearer access token.
#' @param evalscript Character scalar containing the Sentinel Hub evalscript.
#' @param data_type Character scalar CDSE STAC/Process collection name.
#' @param resolution Numeric resolution grid in meters.
#' @param resampling Character scalar upsampling/downsampling parameter (e.g., `"NEAREST"`).
#' @param output_format Character scalar MIME format type.
#' @param config Configuration object.
#' @param label Optional tracking label.
#'
#' @return A `cdse_download_plan` S3 object with `service = "process"`.
#' @export
cdse_process_plan <- function(
  stac_responses,
  aoi,
  token,
  evalscript = cdse_process_evalscript(),
  data_type = "sentinel-2-l2a",
  resolution = 10,
  resampling = "NEAREST",
  output_format = "image/tiff",
  config = cdse_config(),
  label = NULL
) {
  token <- nonempty_string(token, "token")
  evalscript <- nonempty_string(evalscript, "evalscript")
  data_type <- nonempty_string(data_type, "data_type")
  resolution <- as.numeric(resolution)
  resampling <- nonempty_string(resampling, "resampling")
  output_format <- nonempty_string(output_format, "output_format")

  # Verify and extract coordinate system from SpatVector
  if (!inherits(aoi, "SpatVector")) {
    stop("'aoi' must be a SpatVector object.", call. = FALSE)
  }
  crs_str <- terra::crs(aoi)
  if (crs_str == "") {
    stop("AOI has no coordinate reference system.", call. = FALSE)
  }
  if (terra::is.lonlat(aoi)) {
    stop("Process API requires a projected coordinate reference system (e.g. UTM).", call. = FALSE)
  }

  # Extract EPSG code from SpatVector CRS robustly
  crs_desc <- terra::crs(aoi, describe = TRUE)
  epsg_code <- NULL
  if (is.data.frame(crs_desc)) {
    epsg_code <- crs_desc$code[crs_desc$authority == "EPSG"]
  }
  if (is.null(epsg_code) || length(epsg_code) == 0 || is.na(epsg_code)) {
    match <- regexpr('AUTHORITY\\["EPSG","?([0-9]+)"?\\]', crs_str)
    if (match == -1) {
      match <- regexpr('ID\\["EPSG",?([0-9]+)\\]', crs_str)
    }
    if (match != -1) {
      reg_matches <- regmatches(crs_str, match)
      epsg_code <- gsub("[^0-9]", "", reg_matches)
    }
  }
  if (is.null(epsg_code) || length(epsg_code) == 0 || is.na(epsg_code) || epsg_code == "") {
    stop("Failed to extract EPSG code from AOI coordinate reference system.", call. = FALSE)
  }

  ext_val <- terra::ext(aoi)
  bbox <- c(ext_val$xmin, ext_val$ymin, ext_val$xmax, ext_val$ymax)

  features <- if (inherits(stac_responses, "httr2_response") ||
                  (is.list(stac_responses) && length(stac_responses) > 0 && inherits(stac_responses[[1]], "httr2_response"))) {
    cdse_stac_items(stac_responses)
  } else if (is.list(stac_responses)) {
    stac_responses
  } else {
    stop("Invalid STAC responses or features list.", call. = FALSE)
  }

  if (length(features) == 0L) {
    return(new_cdse_download_plan(service = "process", label = label))
  }

  filenames <- purrr::map_chr(features, function(f) {
    paste0(sub("\\.SAFE$", "", f$id), ".tif")
  })

  if (anyDuplicated(tolower(filenames))) {
    stop("Download filenames collide when compared case-insensitively.", call. = FALSE)
  }

  # Build Process API request payloads
  ready_jobs <- purrr::map2(features, filenames, function(f, fn) {
    datetime <- f$properties$datetime
    if (is.null(datetime)) {
      datetime <- f$properties$acquired # fallback
    }

    body <- list(
      input = list(
        bounds = list(
          bbox = bbox,
          properties = list(
            crs = paste0("http://www.opengis.net/def/crs/EPSG/0/", epsg_code)
          )
        ),
        data = list(
          list(
            type = data_type,
            dataFilter = list(
              timeRange = list(
                from = datetime,
                to = datetime
              )
            ),
            processing = list(
              upsampling = resampling,
              downsampling = resampling
            )
          )
        )
      ),
      output = list(
        resx = resolution,
        resy = resolution,
        responses = list(
          list(
            identifier = "default",
            format = list(
              type = output_format
            )
          )
        )
      ),
      evalscript = evalscript
    )

    req <- cdse_request(config$process_url, config) |>
      httr2::req_headers(Accept = output_format) |>
      httr2::req_body_json(body, auto_unbox = TRUE) |>
      httr2::req_headers_redacted(Authorization = paste("Bearer", token))

    list(
      product_id = f$id,
      request = req,
      path = file.path(config$download_dir, fn)
    )
  })

  new_cdse_download_plan(ready = ready_jobs, service = "process", label = label)
}
