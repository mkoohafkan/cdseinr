test_that("cdse_odata_token builds correct password-grant request", {
  withr::local_envvar(CDSE_USERNAME = "test_user", CDSE_PASSWORD = "test_password")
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
  withr::local_envvar(CDSE_USERNAME = "", CDSE_PASSWORD = "")
  expect_error(cdse_odata_token(), "CDSE_USERNAME must be a nonblank character scalar")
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
