#' List available collections from STAC catalog
#'
#' @param config Configuration object from [cdse_config()].
#'
#' @return An [httr2::request()] object.
#' @export
cdse_stac_collections <- function(config = cdse_config()) {
  url <- paste0(sub("/+$", "", config$stac_base), "/collections")
  cdse_request(url, config)
}

#' Search CDSE STAC catalog
#'
#' Builds a paginated query against the STAC API using CQL2 JSON filter.
#'
#' @param aoi Optional Area of Interest. Can be a `terra::SpatVector`, GeoJSON list, or `NULL`.
#' @param collection Character scalar collection name (e.g., `"sentinel-2-l2a"`).
#' @param start_date,end_date Acquisition date bounds formatted as `"YYYY-MM-DD"`.
#' @param max_cloud Optional maximum cloud cover percentage (`0` to `100`).
#' @param page_size Maximum number of scenes per page.
#' @param config Configuration object from [cdse_config()].
#'
#' @return An [httr2::request()] object.
#' @export
cdse_stac_search <- function(
  aoi = NULL,
  collection,
  start_date,
  end_date,
  max_cloud = NULL,
  page_size = 100L,
  config = cdse_config()
) {
  collection <- nonempty_string(collection, "collection")
  start_date <- nonempty_string(start_date, "start_date")
  end_date <- nonempty_string(end_date, "end_date")

  body <- list(
    collections = list(collection),
    datetime = paste0(start_date, "T00:00:00Z/", end_date, "T23:59:59Z"),
    limit = page_size
  )

  geom <- to_stac_geometry(aoi)
  if (!is.null(geom)) {
    body$intersects <- geom
  }

  if (!is.null(max_cloud)) {
    # Use robust CQL2 JSON filter syntax for cloud cover to avoid 400 Bad Request
    body$filter <- list(
      op = "lte",
      args = list(
        list(property = "eo:cloud_cover"),
        as.numeric(max_cloud)
      )
    )
  }

  url <- paste0(sub("/+$", "", config$stac_base), "/search")
  cdse_request(url, config) |>
    httr2::req_body_json(body, auto_unbox = TRUE)
}

#' Resolve next request in STAC pagination
#'
#' Callback passed to [httr2::req_perform_iterative()].
#'
#' @param resp Previous `httr2_response` object.
#' @param req Previous `httr2_request` object.
#'
#' @return An updated [httr2::request()] for the next page, or `NULL` if complete.
#' @export
cdse_stac_next_req <- function(resp, req) {
  httr2::resp_check_status(resp)
  links <- httr2::resp_body_json(resp, simplifyVector = FALSE)$links
  next_link <- purrr::detect(links, function(x) identical(x$rel, "next"))
  
  if (is.null(next_link)) {
    return(NULL)
  }

  next_url <- next_link$href
  if (identical(next_link$method, "POST")) {
    httr2::request(next_url) |>
      httr2::req_user_agent(req$user_agent) |>
      httr2::req_body_json(next_link$body, auto_unbox = TRUE)
  } else {
    httr2::request(next_url) |>
      httr2::req_user_agent(req$user_agent)
  }
}

#' Retrieve single STAC Item
#'
#' @param collection Collection name.
#' @param item_id STAC item identifier.
#' @param config Configuration object.
#'
#' @return An [httr2::request()] object.
#' @export
cdse_stac_item <- function(collection, item_id, config = cdse_config()) {
  collection <- nonempty_string(collection, "collection")
  item_id <- nonempty_string(item_id, "item_id")
  url <- paste0(
    sub("/+$", "", config$stac_base),
    "/collections/", collection,
    "/items/", item_id
  )
  cdse_request(url, config)
}

#' Extract features from STAC responses
#'
#' @param resp A single `httr2_response` or a list of responses from [httr2::req_perform_iterative()].
#'
#' @return A list of STAC feature records.
#' @export
cdse_stac_items <- function(resp) {
  if (inherits(resp, "httr2_response")) {
    resp <- list(resp)
  }

  purrr::map(resp, function(r) {
    httr2::resp_check_status(r)
    body <- jsonlite::fromJSON(httr2::resp_body_string(r), simplifyVector = FALSE)
    if (identical(body$type, "FeatureCollection")) {
      body$features
    } else {
      list(body)
    }
  }) |>
    purrr::list_flatten()
}
