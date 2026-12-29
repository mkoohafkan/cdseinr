#' CDSE Environment Variables and Authentication Tokens
#'
#' @name cdse_token
#' @aliases cdseinr-credentials
#'
#' @description
#' The `cdseinr` package interacts with three distinct backends within the
#' Copernicus Data Space Ecosystem (CDSE). To authenticate these services,
#' you must configure the following six environment variables, typically
#' stored in your local project's \code{.Renviron} file:
#'
#' \strong{OData Catalog & Download Credentials:}
#' \itemize{
#'   \item \code{CDSE_ODATA_USERNAME}: Your CDSE portal login email.
#'   \item \code{CDSE_ODATA_PASSWORD}: Your CDSE portal login password.
#' }
#' Your OData credentials are the same credentials you use to log in to the CDSE Portal.
#'
#' \strong{Process API Credentials:}
#' \itemize{
#'   \item \code{CDSE_PROCESS_CLIENT_ID}: Your Sentinel Hub OAuth client ID.
#'   \item \code{CDSE_PROCESS_CLIENT_SECRET}: Your Sentinel Hub OAuth client secret.
#' }
#' Your Process credentials can be retrieved from the Sentinel Hub Dashboard
#' under "OAuth Clients" in your User Settings.
#'
#' \strong{S3 Object Storage Credentials:}
#' \itemize{
#'   \item \code{CDSE_S3_ACCESS_KEY}: Your CDSE S3 access key.
#'   \item \code{CDSE_S3_SECRET_KEY}: Your CDSE S3 secret key.
#' }
#' Your S3 Credentials can be retrieved from the CDSE Portal under
#' "S3 Settings" in your User Profile.
#'
#' @param config Configuration object from [cdse_config()].
#' @return An [httr2::request()] object targeting the respective Keycloak
#'   token endpoint.
NULL


#' @describeIn cdse_token Request an OData access token.
#' @export
cdse_odata_token <- function(config = cdse_config()) {
  username <- Sys.getenv("CDSE_ODATA_USERNAME")
  password <- Sys.getenv("CDSE_ODATA_PASSWORD")

  if (!nzchar(username) || !nzchar(password)) {
    stop(
      "Set CDSE_ODATA_USERNAME and CDSE_ODATA_PASSWORD before running.",
      call. = FALSE
    )
  }

  cdse_request(config$token_url, config) |>
    httr2::req_body_form(
      grant_type = "password",
      username = username,
      password = password,
      client_id = "cdse-public"
    )
}

#' @describeIn cdse_token Refresh an OData access token using a valid refresh token.
#' @param refresh_token Character scalar OData refresh token.
#'
#' @export
cdse_odata_refresh <- function(refresh_token, config = cdse_config()) {
  refresh_token <- nonempty_string(refresh_token, "refresh_token")

  cdse_request(config$token_url, config) |>
    httr2::req_body_form(
      grant_type = "refresh_token",
      refresh_token = refresh_token,
      client_id = "cdse-public"
    )
}

#' @describeIn cdse_token Request a Process API access token.
#' @export
cdse_process_token <- function(config = cdse_config()) {
  client_id <- Sys.getenv("CDSE_PROCESS_CLIENT_ID")
  client_secret <- Sys.getenv("CDSE_PROCESS_CLIENT_SECRET")

  if (!nzchar(client_id) || !nzchar(client_secret)) {
    stop(
      "Set CDSE_PROCESS_CLIENT_ID and CDSE_PROCESS_CLIENT_SECRET before running.",
      call. = FALSE
    )
  }

  cdse_request(config$token_url, config) |>
    httr2::req_body_form(
      grant_type = "client_credentials",
      client_id = client_id,
      client_secret = client_secret
    )
}


#' @describeIn cdse_token Parse access token fields from response
#'
#' @param resp An `httr2_response` object from a token request.
#'
#' @return A named list containing `access_token`, `expires_in`, and `refresh_token` (if present).
#' @export
cdse_token_data <- function(resp) {
  data <- cdse_data(resp)
  list(
    access_token = nonempty_string(data[["access_token"]], "access_token"),
    expires_in = as.numeric(data[["expires_in"]]),
    refresh_token = if (!is.null(data[["refresh_token"]])) data[["refresh_token"]] else NULL
  )
}
