#' Construct an S3 cdse_download_plan object
#' @noRd
new_cdse_download_plan <- function(
  ready = list(),
  completed = list(),
  service = "odata",
  label = NULL
) {
  plan <- list(
    ready = ready,
    completed = completed,
    service = nonempty_string(service, "service")
  )
  if (!is.null(label)) {
    plan$label <- nonempty_string(label, "label")
  }
  class(plan) <- "cdse_download_plan"
  validate_cdse_download_plan(plan)
}

#' Validate a CDSE download plan structure
#' @noRd
validate_cdse_download_plan <- function(plan) {
  if (!inherits(plan, "cdse_download_plan") || !is.list(plan)) {
    stop("plan must be a 'cdse_download_plan' object.", call. = FALSE)
  }
  required <- c("ready", "completed", "service")
  if (!all(required %in% names(plan))) {
    stop("plan is missing required fields.", call. = FALSE)
  }
  invisible(plan)
}

#' Format CDSE download plan
#' @export
format.cdse_download_plan <- function(x, ...) {
  id_tag <- if (!is.null(x$label)) paste0(" [", x$label, "]") else ""
  sprintf(
    "<cdse_download_plan%s | service: %s | ready: %d | completed: %d>",
    id_tag, x$service, length(x$ready), length(x$completed)
  )
}

#' Print CDSE download plan
#' @export
print.cdse_download_plan <- function(x, ...) {
  cat(format(x, ...), sep = "\n")
  invisible(x)
}

#' Build a validated CDSE download job
#'
#' @param url Download URL.
#' @param filename Destination filename.
#' @param config Configuration object.
#' @param token Redacted Bearer authentication token.
#' @param product_id OData product UUID.
#'
#' @return A job record named list.
#' @export
cdse_download_job <- function(
  url,
  filename,
  config,
  token = NULL,
  product_id = NULL
) {
  url <- nonempty_string(url, "url")
  filename <- nonempty_string(filename, "filename")
  download_dir <- config$download_dir

  if (
    filename %in% c(".", "..") ||
      grepl("/", filename, fixed = TRUE) ||
      grepl("\\", filename, fixed = TRUE) ||
      grepl(":", filename, fixed = TRUE)
  ) {
    stop("Download filenames must be plain filenames.", call. = FALSE)
  }

  req <- httr2::request(url) |>
    httr2::req_user_agent(config$user_agent)

  if (!is.null(token)) {
    req <- httr2::req_headers_redacted(req, "Authorization" = paste("Bearer", token))
  }

  list(
    product_id = product_id,
    request = req,
    path = file.path(download_dir, filename)
  )
}


#' Reconcile download plan against files present on disk
#'
#' Checks the disk for the exact expected target files in the download plan. 
#' Transitions matching jobs to the completed queue if their files are already present.
#'
#' @param plan A `cdse_download_plan` S3 object.
#'
#' @return An updated `cdse_download_plan` S3 object.
#' @export
cdse_plan_reconcile <- function(plan) {
  validate_cdse_download_plan(plan)

  if (length(plan$ready) == 0L) {
    return(plan)
  }

  # Extract the exact expected absolute file paths for all ready jobs
  ready_paths <- purrr::map_chr(plan$ready, function(job) {
    normalizePath(job$path, mustWork = FALSE, winslash = "/")
  })

  # Check which expected files are already present on disk
  exists_on_disk <- file.exists(ready_paths)

  if (!any(exists_on_disk)) {
    return(plan)
  }

  # Transition matched jobs from 'ready' to 'completed'
  completed <- purrr::map(which(exists_on_disk), function(i) {
    job <- plan$ready[[i]]
    job$response <- NULL
    job$reconciled <- TRUE
    job
  })

  plan$completed <- c(plan$completed, completed)
  plan$ready <- plan$ready[!exists_on_disk]
  validate_cdse_download_plan(plan)
}


#' Complete download job transfers and verify files
#'
#' @param plan A `cdse_download_plan` object.
#' @param responses List of `httr2_response` objects.
#'
#' @return An updated `cdse_download_plan` object.
#' @export
cdse_plan_complete <- function(plan, responses) {
  validate_cdse_download_plan(plan)
  jobs <- plan$ready

  if (length(responses) != length(jobs)) {
    stop("Supply one response per ready job.", call. = FALSE)
  }
  if (length(jobs) == 0L) {
    return(plan)
  }

  paths <- purrr::map_chr(jobs, "path")
  files <- file.info(paths)

  succeeded <- purrr::map_lgl(seq_along(jobs), function(i) {
    resp <- responses[[i]]
    inherits(resp, "httr2_response") &&
      httr2::resp_status(resp) == 200L &&
      isFALSE(files$isdir[[i]]) &&
      !is.na(files$size[[i]]) &&
      files$size[[i]] > 0
  })

  completed <- purrr::map(which(succeeded), function(i) {
    job <- jobs[[i]]
    job$response <- responses[[i]]
    job
  })

  plan$completed <- c(plan$completed, completed)
  plan$ready <- jobs[!succeeded]
  validate_cdse_download_plan(plan)
}

#' Refresh authorization Bearer token on plan ready jobs
#'
#' @param plan A `cdse_download_plan` object.
#' @param token Fresh access token.
#'
#' @return An updated `cdse_download_plan` object.
#' @export
cdse_plan_reauth <- function(plan, token) {
  validate_cdse_download_plan(plan)
  token <- nonempty_string(token, "token")

  plan$ready <- purrr::map(plan$ready, function(job) {
    job$request <- httr2::req_headers_redacted(
      job$request,
      "Authorization" = paste("Bearer", token)
    )
    job
  })

  plan
}
