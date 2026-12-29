test_that("cdse_odata_token builds correct password-grant request", {
  withr::local_envvar(CDSE_ODATA_USERNAME = "test_user", CDSE_ODATA_PASSWORD = "test_password")
  cfg <- cdse_config()
  req <- cdse_odata_token(cfg)

  expect_s3_class(req, "httr2_request")
  expect_identical(req$url, cfg$token_url)
  expect_equal(req$body$type, "form")
  expect_equal(as.character(req$body$data$grant_type), "password")
  expect_equal(as.character(req$body$data$username), "test_user")
  expect_equal(as.character(req$body$data$password), "test_password")
  expect_equal(as.character(req$body$data$client_id), "cdse-public")
})

test_that("cdse_odata_token fails informatively when credentials are unset", {
  withr::local_envvar(CDSE_ODATA_USERNAME = "", CDSE_ODATA_PASSWORD = "")
  expect_error(cdse_odata_token(), "Set CDSE_ODATA_USERNAME")
})

test_that("cdse_odata_refresh builds correct refresh request", {
  cfg <- cdse_config()
  req <- cdse_odata_refresh("refresh_token_123", cfg)

  expect_s3_class(req, "httr2_request")
  expect_identical(req$url, cfg$token_url)
  expect_equal(req$body$type, "form")
  expect_equal(as.character(req$body$data$grant_type), "refresh_token")
  expect_equal(as.character(req$body$data$refresh_token), "refresh_token_123")
  expect_equal(as.character(req$body$data$client_id), "cdse-public")
})


test_that("cdse_odata_refresh executes and decodes refreshed token using mocks", {
  withr::local_envvar(CDSE_ODATA_USERNAME = "test_user", CDSE_ODATA_PASSWORD = "test_password")
  mock_auth_server <- function(req) {
    grant_type <- as.character(req$body$data$grant_type)

    if (identical(grant_type, "password")) {
      mock_cdse_resp(
        data = list(
          access_token = "initial_expired_token",
          expires_in = 600,
          refresh_token = "valid_refresh_token_xyz"
        )
      )
    } else if (identical(grant_type, "refresh_token")) {
      expect_identical(as.character(req$body$data$refresh_token), "valid_refresh_token_xyz")
      expect_identical(as.character(req$body$data$client_id), "cdse-public")

      mock_cdse_resp(
        data = list(
          access_token = "new_refreshed_access_token",
          expires_in = 600,
          refresh_token = "next_refresh_token_abc"
        )
      )
    } else {
      mock_cdse_resp(status = 400L)
    }
  }

  httr2::with_mocked_responses(mock_auth_server, {
    cfg <- cdse_config()
    initial_resp <- cdse_odata_token(cfg) |> httr2::req_perform()
    initial_tokens <- cdse_token_data(initial_resp)
    expect_identical(initial_tokens$access_token, "initial_expired_token")
    expect_identical(initial_tokens$refresh_token, "valid_refresh_token_xyz")

    refresh_req <- cdse_odata_refresh(initial_tokens$refresh_token, cfg)
    refresh_resp <- httr2::req_perform(refresh_req)
    refreshed_tokens <- cdse_token_data(refresh_resp)
    expect_identical(refreshed_tokens$access_token, "new_refreshed_access_token")
    expect_identical(refreshed_tokens$refresh_token, "next_refresh_token_abc")
  })
})
