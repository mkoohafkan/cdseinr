library(httr2)
library(jsonlite)
library(purrr)
library(sf)




#' Request a Copernicus Data Space access token
#'
#' Requests an OAuth access token using client credentials stored in
#' `CDSE_CLIENT_ID` and `CDSE_CLIENT_SECRET`.
#'
#' @param config Named configuration list containing `token_url` and
#'   `user_agent`.
#'
#' @return A raw `httr2_response` object.
#'
#' @section Environment variables:
#' - `CDSE_CLIENT_ID`: Copernicus Data Space OAuth client ID.
#' - `CDSE_CLIENT_SECRET`: Copernicus Data Space OAuth client secret.
cdse_token = function(config) {
  client_id = Sys.getenv("CDSE_CLIENT_ID")
  client_secret = Sys.getenv("CDSE_CLIENT_SECRET")

  if (!nzchar(client_id) || !nzchar(client_secret)) {
    stop(
      "Set CDSE_CLIENT_ID and CDSE_CLIENT_SECRET before running.",
      call. = FALSE
    )
  }

  request(config$token_url) |>
    req_user_agent(config$user_agent) |>
    req_body_form(
      grant_type = "client_credentials",
      client_id = client_id,
      client_secret = client_secret
    ) |>
    req_perform()
}


#' Request a CDSE OData access token
#'
#' Requests an access token for CDSE OData product download using the
#' documented `cdse-public` password-grant flow.
#'
#' @param config Named configuration list containing `token_url` and
#'   `user_agent`.
#'
#' @return A raw `httr2_response` object.
#'
#' @section Environment variables:
#' - `CDSE_USERNAME`: Copernicus Data Space username.
#' - `CDSE_PASSWORD`: Copernicus Data Space password.
odata_token = function(config) {
  username = Sys.getenv("CDSE_USERNAME")
  password = Sys.getenv("CDSE_PASSWORD")

  if (!nzchar(username) || !nzchar(password)) {
    stop(
      "Set CDSE_USERNAME and CDSE_PASSWORD before running.",
      call. = FALSE
    )
  }

  request(config$token_url) |>
    req_user_agent(config$user_agent) |>
    req_body_form(
      client_id = "cdse-public",
      username = username,
      password = password,
      grant_type = "password"
    ) |>
    req_perform()
}




#' Submit a JSON request to a Copernicus Data Space API endpoint
#'
#' Sends an authenticated JSON request and returns the raw `httr2` response.
#'
#' @param url Character scalar. Complete API endpoint URL.
#' @param body A list to serialize as the JSON request body.
#' @param token Character scalar. OAuth bearer token.
#' @param config Named configuration list containing `user_agent`.
#'
#' @return A raw `httr2_response` object.
cdse_post = function(url, body, token, config) {
  request(url) |>
    req_user_agent(config$user_agent) |>
    req_headers(
      Authorization = paste("Bearer", token)
    ) |>
    req_body_json(body, auto_unbox = TRUE) |>
    req_perform()
}


#' Search all Sentinel-2 Level-2A scene-result pages
#'
#' Searches the Copernicus Data Space Catalog API and follows the returned
#' pagination token until no additional results page is available.
#'
#' @param token Character scalar. Sentinel Hub OAuth bearer token.
#' @param aoi_geometry GeoJSON Polygon or MultiPolygon from
#'   [read_aoi_json()].
#' @param config Named configuration list containing catalog-search settings
#'   and `page_size`.
#'
#' @return A list of raw `httr2_response` objects, one per results page.
search_scenes = function(token, aoi_geometry, config) {
  request(config$catalog_url) |>
    req_user_agent(config$user_agent) |>
    req_headers(
      Authorization = paste("Bearer", token)
    ) |>
    req_body_json(
      list(
        collections = list(config$data_type),
        intersects = aoi_geometry,
        datetime = paste0(
          config$start_date,
          "T00:00:00Z/",
          config$end_date,
          "T23:59:59Z"
        ),
        filter = paste0(
          "eo:cloud_cover <= ",
          config$max_cloud
        ),
        `filter-lang` = "cql2-text",
        limit = config$page_size
      ),
      auto_unbox = TRUE
    ) |>
    req_perform_iterative(
      next_req = function(resp, req) {
        next_token = resp |>
          resp_body_json(simplifyVector = FALSE) |>
          pluck(
            "context",
            "next",
            .default = NULL
          )

        if (is.null(next_token)) {
          NULL
        } else {
          req_body_json_modify(req, `next` = next_token)
        }
      },
      max_reqs = Inf
    )
}


#' Resolve a STAC scene to its CDSE OData product record
#'
#' Looks up an original Sentinel-2 product in the CDSE OData catalog using the
#' STAC scene identifier. The returned OData record includes the product ID
#' required for the original-product download endpoint.
#'
#' @param scene A Sentinel-2 STAC scene feature.
#' @param token Character scalar. OAuth bearer token.
#' @param config Named configuration list containing `products_url` and
#'   `user_agent`.
#'
#' @return A single CDSE OData product record.
get_odata_product = function(scene, token, config) {
  response = request(config$products_url) |>
    req_user_agent(config$user_agent) |>
    req_headers(
      Authorization = paste("Bearer", token),
      Accept = "application/json"
    ) |>
    req_url_query(
      `$filter` = paste0("Name eq '", scene$id, "'"),
      `$select` = "Id,Name"
    ) |>
    req_perform()

}


#' Download original Sentinel-2 Level-2A products
#'
#' Resolves each selected Sentinel-2 STAC item to an OData product record, then
#' downloads the complete original Level-2A product ZIP file. No server-side
#' processing, resampling, reprojection, mosaicking, or clipping occurs.
#'
#' @param scenes List of Sentinel-2 STAC scene features.
#' @param token Character scalar. OAuth bearer token.
#' @param config Named configuration list containing `products_url`,
#'   `output_dir`, `user_agent`, and `max_active_downloads`.
#'
#' @return Invisibly returns a character vector of downloaded ZIP file paths.
download_odata_scenes = function(scenes, token, config) {
  dir.create(config$output_dir, recursive = TRUE, showWarnings = FALSE)

  products = map(
    scenes,
    function(scene) {
      get_odata_product(
        scene = scene,
        token = token,
        config = config
      )
    }
  )

  paths = map_chr(
    products,
    function(product) {
      file.path(
        config$output_dir,
        paste0(product$Name, ".zip")
      )
    }
  )

  requests = map(
    products,
    function(product) {
      request(
        paste0(
          config$download_url,
          "(",
          product$Id,
          ")/$value"
        )
      ) |>
        req_user_agent(config$user_agent) |>
        req_headers(
          Authorization = paste("Bearer", token)
        )
    }
  )

  req_perform_parallel(
    requests,
    paths = paths,
    max_active = min(
      config$max_active_downloads,
      length(requests)
    ),
    on_error = "stop"
  )

}


#' Download AOI-focused Sentinel-2 Level-2A GeoTIFFs
#'
#' Creates one Sentinel Hub Process API request per selected Sentinel-2 scene.
#' Each request uses a projected bounding box and requests a 10 m output grid.
#'
#' Output bands are ordered as:
#' 1. B02: Blue
#' 2. B03: Green
#' 3. B04: Red
#' 4. B08: Near infrared
#'
#' @param scenes List of Sentinel-2 STAC scene features.
#' @param token Character scalar. Sentinel Hub OAuth bearer token returned by
#'   [cdse_token()].
#' @param process_bbox Named numeric vector returned by [read_aoi_bbox()].
#' @param config Named configuration list containing Process API settings.
#'
#' @return Invisibly returns a character vector of downloaded GeoTIFF paths.
download_processed_scenes = function(
  scenes,
  token,
  process_bbox,
  config
) {
  if (length(scenes) == 0) {
    stop("No scenes supplied.", call. = FALSE)
  }

  dir.create(config$output_dir, recursive = TRUE, showWarnings = FALSE)

  bbox = unname(
    process_bbox[c("xmin", "ymin", "xmax", "ymax")]
  )

  paths = map_chr(
    scenes,
    function(scene) {
      file.path(
        config$output_dir,
        paste0(
          sub("\\.SAFE$", "", scene$id),
          ".tif"
        )
      )
    }
  )

  requests = map(
    scenes,
    function(scene) {
      datetime = scene$properties$datetime

      request(config$process_url) |>
        req_user_agent(config$user_agent) |>
        req_headers(
          Authorization = paste("Bearer", token),
          Accept = config$output_format
        ) |>
        req_body_json(
          list(
            input = list(
              bounds = list(
                bbox = bbox,
                properties = list(
                  crs = paste0(
                    "http://www.opengis.net/def/crs/EPSG/0/",
                    config$process_epsg
                  )
                )
              ),
              data = list(
                list(
                  type = config$data_type,
                  dataFilter = list(
                    timeRange = list(
                      from = datetime,
                      to = datetime
                    ),
                    maxCloudCoverage = config$max_cloud
                  ),
                  processing = list(
                    upsampling = config$resampling,
                    downsampling = config$resampling
                  )
                )
              )
            ),
            output = list(
              resx = config$output_resolution,
              resy = config$output_resolution,
              responses = list(
                list(
                  identifier = "default",
                  format = list(
                    type = config$output_format
                  )
                )
              )
            ),
            evalscript = sentinel_evalscript()
          ),
          auto_unbox = TRUE
        )
    }
  )

  req_perform_parallel(
    requests,
    paths = paths,
    max_active = min(
      config$max_active_downloads,
      length(requests)
    ),
    on_error = "stop"
  )

}
