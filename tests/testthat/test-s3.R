test_that("cdse_s3_assets parses STAC items and maps s3 URIs to /vsis3/ paths", {
  stac_features <- list(
    list(
      id = "S2A_MSIL2A_scene_1",
      assets = list(
        B02_10m = list(alternate = list(s3 = list(href = "s3://eodata/Sentinel-2/B02_10m.jp2"))),
        B03_10m = list(href = "s3://eodata/Sentinel-2/B03_10m.jp2"),
        B04_10m = list(href = "s3://eodata/Sentinel-2/B04_10m.jp2")
      )
    ),
    list(
      id = "S2A_MSIL2A_scene_2",
      assets = list(
        B02_10m = list(href = "s3://eodata/Sentinel-2/S2_B02_10m.jp2"),
        B08_10m = list(href = "s3://eodata/Sentinel-2/S2_B08_10m.jp2")
      )
    )
  )

  # Extract without filter (all assets)
  all_assets <- cdse_s3_assets(stac_features)
  expect_length(all_assets, 2L)
  expect_named(all_assets, c("S2A_MSIL2A_scene_1", "S2A_MSIL2A_scene_2"))

  scene1 <- all_assets[["S2A_MSIL2A_scene_1"]]
  expect_length(scene1, 3L)
  expect_identical(scene1[["B02_10m"]], "/vsis3/eodata/Sentinel-2/B02_10m.jp2")
  expect_identical(scene1[["B03_10m"]], "/vsis3/eodata/Sentinel-2/B03_10m.jp2")

  # Extract with regex asset filter (only B02 and B08)
  filtered <- cdse_s3_assets(stac_features, assets = c("B02_10m", "B08_10m"))
  expect_length(filtered, 2L)
  expect_named(filtered[["S2A_MSIL2A_scene_1"]], "B02_10m")
  expect_named(filtered[["S2A_MSIL2A_scene_2"]], c("B02_10m", "B08_10m"))
})

test_that("cdse_gdal_s3_config generates named vector from environment variables", {
  withr::local_envvar(
    CDSE_S3_ACCESS_KEY = "my_s3_access_key",
    CDSE_S3_SECRET_KEY = "my_s3_secret_key"
  )
  cfg <- cdse_config(s3_endpoint = "custom.s3.endpoint.org")

  gdal_opts <- cdse_gdal_s3_config(cfg)
  expect_type(gdal_opts, "character")
  expect_identical(gdal_opts[["AWS_S3_ENDPOINT"]], "custom.s3.endpoint.org")
  expect_identical(gdal_opts[["AWS_VIRTUAL_HOSTING"]], "FALSE")
  expect_identical(gdal_opts[["AWS_HTTPS"]], "YES")
  expect_identical(gdal_opts[["AWS_ACCESS_KEY_ID"]], "my_s3_access_key")
  expect_identical(gdal_opts[["AWS_SECRET_ACCESS_KEY"]], "my_s3_secret_key")
})

test_that("cdse_gdal_s3_config stops if S3 credentials are missing", {
  withr::local_envvar(
    CDSE_S3_ACCESS_KEY = "",
    CDSE_S3_SECRET_KEY = ""
  )

  expect_error(
    cdse_gdal_s3_config(),
    "Set CDSE_S3_ACCESS_KEY and CDSE_S3_SECRET_KEY before running"
  )
})
