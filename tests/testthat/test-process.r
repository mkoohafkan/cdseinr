test_that("cdse_process_evalscript returns valid setup string", {
  eval_str <- cdse_process_evalscript()
  expect_type(eval_str, "character")
  expect_match(eval_str, "SampleType.UINT16")
})

test_that("cdse_process_plan validates input and rejects unprojected AOI", {
  cfg <- cdse_config()
  
  # Unprojected SpatVector (WGS84)
  aoi_wgs84 <- terra::as.polygons(
    terra::ext(-105.1, -104.9, 39.6, 39.8),
    crs = "EPSG:4326"
  )

  stac_features <- list(list(id = "scene_A", properties = list(datetime = "2024-06-01T12:00:00Z")))

  expect_error(
    cdse_process_plan(stac_features, aoi_wgs84, token = "token", config = cfg),
    "Process API requires a projected coordinate reference system"
  )
})

test_that("cdse_process_plan builds correct JSON payloads with correct EPSG string", {
  cfg <- cdse_config(download_dir = "my_process_downloads")
  
  # Projected UTM Zone 13N
  aoi_projected <- terra::as.polygons(
    terra::ext(491000, 509000, 4383000, 4405000),
    crs = "EPSG:32613"
  )

  stac_features <- list(
    list(id = "scene_A.SAFE", properties = list(datetime = "2024-06-01T12:00:00Z"))
  )

  plan <- cdse_process_plan(stac_features, aoi_projected, token = "token_abc", config = cfg)
  expect_s3_class(plan, "cdse_download_plan")
  expect_identical(plan$service, "process")
  expect_length(plan$ready, 1L)

  job <- plan$ready[[1]]
  expect_identical(job$product_id, "scene_A.SAFE")
  expect_identical(job$path, file.path("my_process_downloads", "scene_A.tif"))

  # Validate the request and JSON structure
  req <- job$request
  expect_s3_class(req, "httr2_request")
  expect_identical(req$url, "https://sh.dataspace.copernicus.eu/api/v1/process")

  body <- req$body$data
  expect_identical(body$input$bounds$properties$crs, "http://www.opengis.net/def/crs/EPSG/0/32613")
  expect_equal(body$output$resx, 10)
  expect_equal(body$output$resy, 10)
  expect_identical(body$evalscript, cdse_process_evalscript())
  expect_true("Authorization" %in% names(req$headers))
})
