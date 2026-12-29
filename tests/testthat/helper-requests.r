#' Skip tests if live environment credentials are not present
#' @noRd
skip_if_not_live <- function(env_vars) {
  testthat::skip_on_cran()
  testthat::skip_if_offline()
  missing <- env_vars[!nzchar(Sys.getenv(env_vars))]
  testthat::skip_if(
    length(missing) > 0L,
    paste("Missing env vars:", paste(missing, collapse = ", "))
  )
}

# mock httr2 response object for CDSE endpoints
mock_cdse_resp <- function(
  data = NULL,
  error_code = NULL,
  error_message = NULL,
  status = 200L,
  url = "https://stac.dataspace.copernicus.eu/v1/search"
) {
  payload <- if (!is.null(error_code)) {
    list(
      errorCode = error_code,
      errorMessage = error_message
    )
  } else {
    data
  }

  httr2::response(
    status_code = status,
    headers = list("Content-Type" = "application/json"),
    body = charToRaw(jsonlite::toJSON(
      payload,
      auto_unbox = TRUE,
      null = "null"
    )),
    url = url
  )
}

# Skip live tests if an active network proxy is detected on any platform
skip_if_proxy <- function() {
  # 1. Check standard environment proxy variables (all platforms)
  env_proxies <- c("https_proxy", "HTTPS_PROXY", "all_proxy", "ALL_PROXY", "http_proxy", "HTTP_PROXY")
  env_vals <- Sys.getenv(env_proxies)
  active_env_proxies <- env_proxies[nzchar(env_vals)]
  has_env_proxy <- length(active_env_proxies) > 0L

  system_proxy <- curl::ie_get_proxy_for_url("https://sh.dataspace.copernicus.eu")
  has_system_proxy <- nzchar(system_proxy)

  if (has_env_proxy || has_system_proxy) {
    testthat::skip(paste0("Network proxy detected."))
  }
}
