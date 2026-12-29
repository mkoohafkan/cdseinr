#' Assert a nonblank character scalar
#' @noRd
nonempty_string <- function(x, field) {
  if (
    !is.character(x) ||
      length(x) != 1L ||
      is.na(x) ||
      !nzchar(trimws(x))
  ) {
    stop(field, " must be a nonblank character scalar.", call. = FALSE)
  }
  x
}

#' Assert a standard UUID
#' @noRd
is_uuid <- function(x) {
  is.character(x) &&
    length(x) == 1L &&
    grepl("^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$", x)
}

#' Read CDSE Username
#' @noRd
cdse_username <- function() {
  nonempty_string(Sys.getenv("CDSE_USERNAME"), "CDSE_USERNAME")
}

#' Read CDSE Password
#' @noRd
cdse_password <- function() {
  nonempty_string(Sys.getenv("CDSE_PASSWORD"), "CDSE_PASSWORD")
}

#' Check that download paths do not collide case-insensitively
#' @noRd
assert_unique_paths <- function(jobs, msg) {
  paths <- purrr::map_chr(jobs, "path")
  if (anyDuplicated(tolower(paths))) {
    stop(msg, call. = FALSE)
  }
  invisible(paths)
}

#' Convert an AOI input into a STAC spatial geometry
#' @noRd
to_stac_geometry <- function(aoi) {
  if (is.null(aoi)) {
    return(NULL)
  }

  if (is.list(aoi) && "type" %in% names(aoi)) {
    return(aoi)
  }

  if (inherits(aoi, "SpatVector")) {
    if (!terra::is.lonlat(aoi)) {
      aoi <- terra::project(aoi, "EPSG:4326")
    }
    g <- terra::geom(aoi)
    parts <- split(as.data.frame(g), g[, "part"])
    coords_list <- lapply(parts, function(p) {
      unname(lapply(seq_len(nrow(p)), function(i) {
        c(p[i, "x"], p[i, "y"])
      }))
    })
    list(
      type = "Polygon",
      coordinates = unname(coords_list)
    )
  } else {
    stop(
      "'aoi' must be a SpatVector, GeoJSON list, or NULL.",
      call. = FALSE
    )
  }
}

#' Build a validated httr2 request targeting CDSE
#' @noRd
cdse_request <- function(url, config) {
  # Simple host validation
  if (!grepl("^https://[a-z0-9.-]*\\.dataspace\\.copernicus\\.eu/", url, ignore.case = TRUE)) {
    stop("URL must target a CDSE endpoint under *.dataspace.copernicus.eu", call. = FALSE)
  }
  
  httr2::request(url) |>
    httr2::req_user_agent(config$user_agent) |>
    httr2::req_retry(max_tries = config$max_api_tries, max_seconds = config$max_api_wait_seconds) |>
    httr2::req_timeout(config$timeout_seconds)
}

#' Check response status and decode JSON payload
#' @noRd
cdse_data <- function(resp) {
  httr2::resp_check_status(resp)
  jsonlite::fromJSON(httr2::resp_body_string(resp), simplifyVector = FALSE)
}
