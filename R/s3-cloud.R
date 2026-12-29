#' Extract S3 cloud asset paths from STAC responses
#'
#' @param stac_responses Single STAC `httr2_response`, list of responses,
#'   or list of extracted STAC features.
#' @param assets Optional character vector of asset keys or regex patterns to select.
#'
#' @return A named list of `/vsis3/eodata/...` paths grouped by parent scene ID.
#' @export
cdse_s3_assets <- function(stac_responses, assets = NULL) {
  features <- if (inherits(stac_responses, "httr2_response") ||
                  (is.list(stac_responses) && length(stac_responses) > 0 && inherits(stac_responses[[1]], "httr2_response"))) {
    cdse_stac_items(stac_responses)
  } else if (is.list(stac_responses)) {
    stac_responses
  } else {
    stop("Invalid STAC responses or features list.", call. = FALSE)
  }

  if (length(features) == 0L) {
    return(list())
  }

  records <- purrr::map(features, function(f) {
    id <- f$id
    assets_map <- f$assets
    if (is.null(assets_map)) {
      return(list())
    }

    keys <- names(assets_map)
    if (!is.null(assets)) {
      pattern <- paste(assets, collapse = "|")
      keys <- keys[grepl(pattern, keys, ignore.case = TRUE)]
    }

    if (length(keys) == 0L) {
      return(list())
    }

    paths <- purrr::map_chr(keys, function(k) {
      item <- assets_map[[k]]
      href <- if (!is.null(item$alternate$s3$href)) {
        item$alternate$s3$href
      } else {
        item$href
      }
      sub("^s3://", "/vsis3/", href)
    })
    names(paths) <- keys
    list(id = id, paths = paths)
  })

  res <- list()
  for (rec in records) {
    if (length(rec) > 0L) {
      res[[rec$id]] <- rec$paths
    }
  }
  res
}

#' Generate explicit GDAL S3 configuration parameters
#'
#' Reads `CDSE_S3_ACCESS_KEY` and `CDSE_S3_SECRET_KEY` env vars
#' and produces parameters for `terra::setGDALconfig()`.
#'
#' @param config Configuration object.
#'
#' @return A named character vector of GDAL config settings.
#' @export
cdse_gdal_s3_config <- function(config = cdse_config()) {
  access_key <- Sys.getenv("CDSE_S3_ACCESS_KEY")
  secret_key <- Sys.getenv("CDSE_S3_SECRET_KEY")

  if (!nzchar(access_key) || !nzchar(secret_key)) {
    stop("Set CDSE_S3_ACCESS_KEY and CDSE_S3_SECRET_KEY before running.", call. = FALSE)
  }

  c(
    AWS_S3_ENDPOINT = config$s3_endpoint,
    AWS_VIRTUAL_HOSTING = "FALSE",
    AWS_HTTPS = "YES",
    AWS_ACCESS_KEY_ID = access_key,
    AWS_SECRET_ACCESS_KEY = secret_key
  )
}
