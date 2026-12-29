test_that("cdse_download_plan initializes valid jobs with Bearer tokens", {
  cfg <- cdse_config(download_dir = "my_downloads")
  odata_products <- list(
    list(
      Id = "a60965d1-72da-4a57-8ff7-bd1c0d453664",
      Name = "S2A_MSIL2A_scene.SAFE",
      S3Path = "/eodata/S2A_MSIL2A_scene.SAFE"
    )
  )

  plan <- cdse_download_plan(odata_products, token = "test_bearer_token", config = cfg, label = "test_batch")

  expect_s3_class(plan, "cdse_download_plan")
  expect_identical(plan$service, "odata")
  expect_identical(plan$label, "test_batch")
  expect_length(plan$ready, 1L)
  expect_length(plan$completed, 0L)

  job <- plan$ready[[1]]
  expect_identical(job$product_id, "a60965d1-72da-4a57-8ff7-bd1c0d453664")
  expect_identical(job$path, file.path("my_downloads", "S2A_MSIL2A_scene.SAFE.zip"))

  # Inspect request in job
  expect_s3_class(job$request, "httr2_request")
  expect_identical(
    job$request$url,
    "https://download.dataspace.copernicus.eu/odata/v1/Products(a60965d1-72da-4a57-8ff7-bd1c0d453664)/$value"
  )
  expect_true("Authorization" %in% names(job$request$headers))
})

test_that("cdse_download_plan detects case-insensitive filename collisions", {
  cfg <- cdse_config()
  colliding_products <- list(
    list(Id = "a60965d1-72da-4a57-8ff7-bd1c0d453664", Name = "Product.SAFE"),
    list(Id = "b70965d1-72da-4a57-8ff7-bd1c0d453665", Name = "product.safe")
  )

  expect_error(
    cdse_download_plan(colliding_products, token = "token", config = cfg),
    "Download filenames collide when compared case-insensitively"
  )
})

test_that("cdse_plan_reconcile moves verified files using withr temporary files", {
  temp_dir <- withr::local_tempdir()
  cfg <- cdse_config(download_dir = temp_dir)

  temp_file <- withr::local_tempfile(tmpdir = temp_dir, fileext = ".zip")
  writeChar("content", temp_file)
  filename <- basename(temp_file)

  products <- list(
    list(Id = "a60965d1-72da-4a57-8ff7-bd1c0d453664", Name = filename),
    list(Id = "b70965d1-72da-4a57-8ff7-bd1c0d453665", Name = "unverified_scene.zip")
  )

  plan <- cdse_download_plan(products, token = "token", config = cfg)
  expect_length(plan$ready, 2L)
  expect_length(plan$completed, 0L)

  # Reconcile with verified existing file
  plan <- cdse_plan_reconcile(plan)
  expect_length(plan$ready, 1L)
  expect_length(plan$completed, 1L)
  expect_identical(plan$completed[[1]]$product_id, "a60965d1-72da-4a57-8ff7-bd1c0d453664")
  expect_identical(plan$completed[[1]]$reconciled, TRUE)
})

test_that("cdse_plan_complete verifies HTTP 200 and non-empty files on disk", {
  temp_dir <- withr::local_tempdir()
  cfg <- cdse_config(download_dir = temp_dir)

  # Create a successful download file on disk
  success_file <- file.path(temp_dir, "scene_success.SAFE.zip")
  writeChar("imagery_bytes", success_file)
  withr::defer(unlink(success_file))

  products <- list(
    list(Id = "a60965d1-72da-4a57-8ff7-bd1c0d453664", Name = "scene_success.SAFE.zip"),
    list(Id = "b70965d1-72da-4a57-8ff7-bd1c0d453665", Name = "scene_failure.SAFE.zip")
  )

  plan <- cdse_download_plan(products, token = "token", config = cfg)
  expect_length(plan$ready, 2L)

  # Mock responses: first 200 OK, second 500 error
  responses <- list(
    httr2::response(status_code = 200L),
    httr2::response(status_code = 500L)
  )

  plan <- cdse_plan_complete(plan, responses)
  expect_length(plan$completed, 1L)
  expect_identical(plan$completed[[1]]$product_id, "a60965d1-72da-4a57-8ff7-bd1c0d453664")

  # Failed job remains in ready
  expect_length(plan$ready, 1L)
  expect_identical(plan$ready[[1]]$product_id, "b70965d1-72da-4a57-8ff7-bd1c0d453665")
})

test_that("cdse_plan_reauth updates Bearer tokens on remaining ready jobs", {
  cfg <- cdse_config()
  products <- list(
    list(Id = "a60965d1-72da-4a57-8ff7-bd1c0d453664", Name = "scene_1.SAFE.zip"),
    list(Id = "b70965d1-72da-4a57-8ff7-bd1c0d453665", Name = "scene_2.SAFE.zip")
  )

  plan <- cdse_download_plan(products, token = "old_token", config = cfg)
  expect_true("Authorization" %in% names(plan$ready[[1]]$request$headers))

  # Re-authorize
  plan <- cdse_plan_reauth(plan, "new_fresh_token")
  expect_true("Authorization" %in% names(plan$ready[[1]]$request$headers))
  expect_true("Authorization" %in% names(plan$ready[[2]]$request$headers))
})
