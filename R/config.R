#' Configure CDSE API requests
#'
#' Constructs a configuration object containing service endpoints,
#' retry parameters, and default download directories for CDSE APIs.
#'
#' @param stac_base Base URL for the STAC API.
#' @param odata_catalog_base Base URL for the OData Catalog API.
#' @param odata_download_base Base URL for the OData Download API.
#' @param token_url Base URL for Keycloak token requests.
#' @param process_url Base URL for Sentinel Hub Process API.
#' @param s3_endpoint S3 storage endpoint.
#' @param download_dir Default destination directory for planned file transfers.
#' @param user_agent User-Agent string sent with API requests.
#' @param max_api_tries Maximum retry attempts.
#' @param max_api_wait_seconds Maximum total retry wait time in seconds.
#' @param timeout_seconds Request timeout in seconds.
#'
#' @return An object of class `cdse_config`.
#' @export
cdse_config <- function(
  stac_base = "https://stac.dataspace.copernicus.eu/v1/",
  odata_catalog_base = "https://catalogue.dataspace.copernicus.eu/odata/v1/",
  odata_download_base = "https://download.dataspace.copernicus.eu/odata/v1/",
  token_url = "https://identity.dataspace.copernicus.eu/auth/realms/CDSE/protocol/openid-connect/token",
  process_url = "https://sh.dataspace.copernicus.eu/api/v1/process",
  s3_endpoint = "eodata.dataspace.copernicus.eu",
  download_dir = ".",
  user_agent = "cdseinr",
  max_api_tries = 5L,
  max_api_wait_seconds = 60,
  timeout_seconds = 60
) {
  structure(
    list(
      stac_base = nonempty_string(stac_base, "stac_base"),
      odata_catalog_base = nonempty_string(odata_catalog_base, "odata_catalog_base"),
      odata_download_base = nonempty_string(odata_download_base, "odata_download_base"),
      token_url = nonempty_string(token_url, "token_url"),
      process_url = nonempty_string(process_url, "process_url"),
      s3_endpoint = nonempty_string(s3_endpoint, "s3_endpoint"),
      download_dir = nonempty_string(download_dir, "download_dir"),
      user_agent = nonempty_string(user_agent, "user_agent"),
      max_api_tries = as.integer(max_api_tries),
      max_api_wait_seconds = as.numeric(max_api_wait_seconds),
      timeout_seconds = as.numeric(timeout_seconds)
    ),
    class = "cdse_config"
  )
}

#' Format a CDSE configuration object
#'
#' @param x An object of class `cdse_config`.
#' @param ... Unused.
#'
#' @return A character vector.
#' @export
format.cdse_config <- function(x, ...) {
  c(
    "<cdse_config>",
    paste0("  STAC base:      ", x$stac_base),
    paste0("  OData catalog:  ", x$odata_catalog_base),
    paste0("  OData download: ", x$odata_download_base),
    paste0("  S3 endpoint:    ", x$s3_endpoint),
    paste0("  Download dir:   ", x$download_dir),
    paste0("  User-Agent:     ", x$user_agent)
  )
}

#' Print a CDSE configuration object
#'
#' @param x An object of class `cdse_config`.
#' @param ... Arguments passed to [format.cdse_config()].
#'
#' @return The input object `x`, invisibly.
#' @export
print.cdse_config <- function(x, ...) {
  cat(format(x, ...), sep = "\n")
  invisible(x)
}
