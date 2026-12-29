#' Look up CDSE products in OData catalog using STAC features
#'
#' Standardizes resolving STAC identifiers to OData Product records.
#' Escapes single quotes and batches queries into chunks of `chunk_size`
#' to maintain safe URL lengths. Handles both raw and .SAFE Name formats.
#'
#' @param stac_responses Single STAC `httr2_response`, list of page responses,
#'   or list of extracted STAC feature records.
#' @param config Configuration object from [cdse_config()].
#' @param chunk_size Number of items to query per batch.
#'
#' @return A list of [httr2::request()] objects.
#' @export
cdse_odata_lookup <- function(
  stac_responses,
  config = cdse_config(),
  chunk_size = 20L
) {
  # Extract names
  names_list <- if (inherits(stac_responses, "httr2_response") ||
                    (is.list(stac_responses) && length(stac_responses) > 0 && inherits(stac_responses[[1]], "httr2_response"))) {
    purrr::map_chr(cdse_stac_items(stac_responses), "id")
  } else if (is.list(stac_responses)) {
    purrr::map_chr(stac_responses, function(x) {
      if (!is.null(x$id)) x$id else stop("Invalid STAC features list.", call. = FALSE)
    })
  } else {
    stop("Invalid STAC responses or feature records.", call. = FALSE)
  }

  if (length(names_list) == 0L) {
    return(list())
  }

  # Escape single quotes and allow both raw and .SAFE matching to be fully robust
  names_escaped <- gsub("'", "''", unique(names_list))
  
  filter_terms <- purrr::map_chr(names_escaped, function(name) {
    if (grepl("\\.SAFE$", name, ignore.case = TRUE)) {
      paste0("Name eq '", name, "'")
    } else {
      paste0("(Name eq '", name, "' or Name eq '", name, ".SAFE')")
    }
  })

  # Chunk filters
  chunks <- split(filter_terms, ceiling(seq_along(filter_terms) / chunk_size))

  purrr::map(chunks, function(chunk) {
    filter_expr <- paste0(chunk, collapse = " or ")
    url <- paste0(sub("/+$", "", config$odata_catalog_base), "/Products")
    
    cdse_request(url, config) |>
      httr2::req_url_query(
        `$filter` = filter_expr,
        `$select` = "Id,Name,S3Path"
      )
  })
}

#' Parse OData catalog lookup responses
#'
#' @param resp Single OData lookup `httr2_response` or list of responses.
#'
#' @return A list of parsed OData product records.
#' @export
cdse_odata_products <- function(resp) {
  if (inherits(resp, "httr2_response")) {
    resp <- list(resp)
  }

  purrr::map(resp, function(r) {
    httr2::resp_check_status(r)
    body <- jsonlite::fromJSON(httr2::resp_body_string(r), simplifyVector = FALSE)
    val <- body[["value"]]
    if (is.null(val)) {
      list()
    } else {
      # Validate Id is UUID
      purrr::map(val, function(item) {
        id <- item[["Id"]]
        if (!is_uuid(id)) {
          stop("OData Product Id is not a valid UUID: ", id, call. = FALSE)
        }
        list(
          Id = id,
          Name = item[["Name"]],
          S3Path = item[["S3Path"]]
        )
      })
    }
  }) |>
    purrr::list_flatten()
}

#' Initialize CDSE download plan from OData responses
#'
#' @param odata_responses Single OData `httr2_response`, list of responses,
#'   or list of OData product records.
#' @param token Character scalar Bearer token.
#' @param config Configuration object.
#' @param label Optional tracking label.
#'
#' @return A `cdse_download_plan` S3 object.
#' @export
cdse_download_plan <- function(
  odata_responses,
  token,
  config = cdse_config(),
  label = NULL
) {
  token <- nonempty_string(token, "token")
  
  products <- if (inherits(odata_responses, "httr2_response") ||
                  (is.list(odata_responses) && length(odata_responses) > 0 && inherits(odata_responses[[1]], "httr2_response"))) {
    cdse_odata_products(odata_responses)
  } else if (is.list(odata_responses)) {
    odata_responses
  } else {
    stop("Invalid OData responses or records.", call. = FALSE)
  }

  if (length(products) == 0L) {
    return(new_cdse_download_plan(service = "odata", label = label))
  }

  # Build unique filenames and paths
  # Safe extensions: keep .nc, .zip, or default to .zip
  filenames <- purrr::map_chr(products, function(p) {
    name <- p$Name
    if (grepl("\\.(nc|zip)$", name, ignore.case = TRUE)) {
      basename(name)
    } else {
      paste0(basename(name), ".zip")
    }
  })

  if (anyDuplicated(tolower(filenames))) {
    stop("Download filenames collide when compared case-insensitively.", call. = FALSE)
  }

  ready_jobs <- purrr::map2(products, filenames, function(p, f) {
    cdse_download_job(
      url = paste0(sub("/+$", "", config$odata_download_base), "/Products(", p$Id, ")/$value"),
      filename = f,
      config = config,
      token = token,
      product_id = p$Id
    )
  })

  new_cdse_download_plan(ready = ready_jobs, service = "odata", label = label)
}
