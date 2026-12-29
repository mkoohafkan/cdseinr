test_that("cdse_config instantiates with correct defaults and class", {
  cfg <- cdse_config()
  expect_s3_class(cfg, "cdse_config")
  expect_identical(cfg$stac_base, "https://stac.dataspace.copernicus.eu/v1/")
  expect_identical(cfg$odata_catalog_base, "https://catalogue.dataspace.copernicus.eu/odata/v1/")
  expect_identical(cfg$odata_download_base, "https://download.dataspace.copernicus.eu/odata/v1/")
  expect_identical(cfg$s3_endpoint, "eodata.dataspace.copernicus.eu")
  expect_identical(cfg$download_dir, ".")
  expect_identical(cfg$user_agent, "cdseinr")
  expect_identical(cfg$max_api_tries, 5L)
  expect_equal(cfg$max_api_wait_seconds, 60)
  expect_equal(cfg$timeout_seconds, 60)
})

test_that("cdse_config format and print output formatted summary", {
  cfg <- cdse_config()
  formatted <- format(cfg)
  expect_type(formatted, "character")
  expect_match(formatted[1], "^<cdse_config>")
  expect_output(print(cfg), "^<cdse_config>")
})

test_that("cdse_config validates string scalar inputs", {
  expect_error(cdse_config(stac_base = NULL), "stac_base must be a nonblank character scalar")
  expect_error(cdse_config(stac_base = ""), "stac_base must be a nonblank character scalar")
  expect_error(cdse_config(stac_base = c("a", "b")), "stac_base must be a nonblank character scalar")
  expect_error(cdse_config(download_dir = "   "), "download_dir must be a nonblank character scalar")
})
