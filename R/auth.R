#' Request an OData access token
#'
#' Requests an access token using user credentials stored in
#' `CDSE_USERNAME` and `CDSE_PASSWORD` env vars.
#'
#' @param config Configuration object from [cdse_config()].
#'
#' @return An [httr2::request()] object.
#' @export
cdse_odata_token <- function(config = cdse_config()) {
  username <- cdse_username()
  password <- cdse_password()

  cdse_request(config$token_url, config) |>
    httr2::req_body_form(
      grant_type = "password",
      username = username,
      password = password,
      client_id = "cdse-public"
    )
}

#' Refresh an OData access token
#'
#' Requests a new access token using a refresh token.
#'
#' @param refresh_token Character scalar refresh token.
#' @param config Configuration object from [cdse_config()].
#'
#' @return An [httr2::request()] object.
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

#' Request a Process API access token
#'
#' Requests an OAuth access token using client credentials stored in
#' `CDSE_CLIENT_ID` and `CDSE_CLIENT_SECRET`.
#'
#' @param config Configuration object from [cdse_config()].
#'
#' @return An [httr2::request()] object.
#' @export
cdse_process_token <- function(config = cdse_config()) {
  client_id <- Sys.getenv("CDSE_CLIENT_ID")
  client_secret <- Sys.getenv("CDSE_CLIENT_SECRET")

  if (!nzchar(client_id) || !nzchar(client_secret)) {
    stop(
      "Set CDSE_CLIENT_ID and CDSE_CLIENT_SECRET before running.",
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

#' Parse access token fields from response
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
