test_that("live CDSE OData login and token refresh succeed", {
  skip_if_not_live(c("CDSE_USERNAME", "CDSE_PASSWORD"))
  cfg <- cdse_config()

  # 1. Login with password grant
  token_resp <- cdse_odata_token(cfg) |> httr2::req_perform()
  expect_identical(httr2::resp_status(token_resp), 200L)

  token <- cdse_token_data(token_resp)
  expect_type(token$access_token, "character")
  expect_match(token$access_token, "^[A-Za-z0-9._-]+$")
  expect_gt(token$expires_in, 0)

  # 2. Refresh token if present
  if (!is.null(token$refresh_token)) {
    refresh_resp <- cdse_odata_refresh(token$refresh_token, cfg) |> httr2::req_perform()
    expect_identical(httr2::resp_status(refresh_resp), 200L)
    refreshed_token <- cdse_token_data(refresh_resp)
    expect_type(refreshed_token$access_token, "character")
    expect_match(refreshed_token$access_token, "^[A-Za-z0-9._-]+$")
  }
})

test_that("live CDSE STAC search and scene pagination succeed", {
  skip_if_not_live(c("CDSE_USERNAME", "CDSE_PASSWORD"))
  cfg <- cdse_config()
  aoi <- terra::as.polygons(
    terra::ext(-105.01, -104.99, 39.69, 39.71),
    crs = "EPSG:4326"
  )
  resps <- cdse_stac_search(
    aoi = aoi,
    collection = "sentinel-2-l2a",
    start_date = "2024-06-01",
    end_date = "2024-06-05",
    max_cloud = 15,
    page_size = 1L,
    config = cfg
  ) |>
    httr2::req_perform_iterative(
      next_req = cdse_stac_next_req,
      max_reqs = 2L
    )

  expect_equal(length(resps), 2L)

  items <- cdse_stac_items(resps)

  expect_equal(length(items), 2L)
  expect_type(items[[1]]$id, "character")
  expect_type(items[[2]]$id, "character")
})


test_that("live CDSE single STAC item lookup succeeds", {
  skip_if_not_live(c("CDSE_USERNAME", "CDSE_PASSWORD"))
  cfg <- cdse_config()
  aoi <- terra::as.polygons(
    terra::ext(-105.01, -104.99, 39.69, 39.71),
    crs = "EPSG:4326"
  )
  search_resp <- cdse_stac_search(aoi = aoi, collection = "sentinel-2-l2a",
    start_date = "2024-06-01", end_date = "2024-06-02", max_cloud = 15,
    page_size = 1L, config = cfg) |>
    httr2::req_perform()
  items <- cdse_stac_items(search_resp)

  expect_gt(length(items), 0L)

  known_item_id <- items[[1]]$id
  item_resp <- cdse_stac_item(
    collection = "sentinel-2-l2a",
    item_id = known_item_id,
    config = cfg
  ) |>
    httr2::req_perform()

  expect_identical(httr2::resp_status(item_resp), 200L)

  items_extracted <- cdse_stac_items(item_resp)
  
  expect_length(items_extracted, 1L)
  expect_identical(items_extracted[[1]]$id, known_item_id)
})


test_that("live CDSE OData catalog lookup builds valid request", {
  skip_if_not_live(c("CDSE_USERNAME", "CDSE_PASSWORD"))
  cfg <- cdse_config()
  aoi <- terra::as.polygons(
    terra::ext(-105.01, -104.99, 39.69, 39.71),
    crs = "EPSG:4326"
  )
  search_resp <- cdse_stac_search(aoi = aoi, collection = "sentinel-2-l2a",
    start_date = "2024-06-01", end_date = "2024-06-02", max_cloud = 15,
    page_size = 1L, config = cfg) |>
    httr2::req_perform()
  items <- cdse_stac_items(search_resp)

  expect_gt(length(items), 0L)

  lookup_reqs <- cdse_odata_lookup(items, config = cfg)

  expect_length(lookup_reqs, 1L)

  odata_resps <- purrr::map(lookup_reqs, httr2::req_perform)

  expect_identical(httr2::resp_status(odata_resps[[1L]]), 200L)
})


test_that("live CDSE OData product parsing extracts valid records", {
  skip_if_not_live(c("CDSE_USERNAME", "CDSE_PASSWORD"))
  cfg <- cdse_config()
  aoi <- terra::as.polygons(
    terra::ext(-105.01, -104.99, 39.69, 39.71),
    crs = "EPSG:4326"
  )
  search_resp <- cdse_stac_search(aoi = aoi, collection = "sentinel-2-l2a",
    start_date = "2024-06-01", end_date = "2024-06-02", max_cloud = 15,
    page_size = 1L, config = cfg) |>
    httr2::req_perform()
  items <- cdse_stac_items(search_resp)

  expect_gt(length(items), 0L)

  lookup_reqs <- cdse_odata_lookup(items, config = cfg)
  odata_resps <- purrr::map(lookup_reqs, httr2::req_perform)
  products <- cdse_odata_products(odata_resps)

  expect_length(products, 1L)
  expect_match(
    products[[1L]]$Id,
    "^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$"
  )
})

test_that("live CDSE OData download-plan initialization succeeds", {
  skip_if_not_live(c("CDSE_USERNAME", "CDSE_PASSWORD"))
  cfg <- cdse_config()
  token <- cdse_odata_token(cfg) |> httr2::req_perform() |> cdse_token_data()
  aoi <- terra::as.polygons(
    terra::ext(-105.01, -104.99, 39.69, 39.71),
    crs = "EPSG:4326"
  )
  search_resp <- cdse_stac_search(aoi = aoi, collection = "sentinel-2-l2a",
    start_date = "2024-06-01", end_date = "2024-06-02", max_cloud = 15,
    page_size = 1L, config = cfg) |>
    httr2::req_perform()
  items <- cdse_stac_items(search_resp)
  expect_gt(length(items), 0L)

  lookup_reqs <- cdse_odata_lookup(items, config = cfg)
  odata_resps <- purrr::map(lookup_reqs, httr2::req_perform)
  plan <- cdse_download_plan(odata_resps, token = token$access_token,
    config = cfg, label = "live_test_plan")

  expect_s3_class(plan, "cdse_download_plan")
  expect_identical(plan$service, "odata")
  expect_identical(plan$label, "live_test_plan")
  expect_length(plan$ready, 1L)
  expect_length(plan$completed, 0L)
})

test_that("live CDSE cloud-native S3 asset extraction and GDAL S3 configuration succeed", {
  skip_if_not_live(c("CDSE_USERNAME", "CDSE_PASSWORD"))
  cfg <- cdse_config()
  aoi <- terra::as.polygons(
    terra::ext(-105.01, -104.99, 39.69, 39.71),
    crs = "EPSG:4326"
  )
  search_resp <- cdse_stac_search(aoi = aoi, collection = "sentinel-2-l2a",
    start_date = "2024-06-01", end_date = "2024-06-02",
    max_cloud = 15, page_size = 1L, config = cfg) |>
    httr2::req_perform()
  items <- cdse_stac_items(search_resp)

  expect_gt(length(items), 0L)

  known_item_id <- items[[1]]$id
  item_resp <- cdse_stac_item("sentinel-2-l2a", known_item_id, cfg) |>
    httr2::req_perform()

  s3_paths <- cdse_s3_assets(item_resp, assets = c("B02_10m", "B03_10m"))
  expect_length(s3_paths, 1L)

  assets <- s3_paths[[known_item_id]]
  expect_type(assets, "character")
  expect_gte(length(assets), 1L)
  expect_match(assets, "^/vsis3/eodata/")
})

test_that("live CDSE Process API token request succeeds", {
  skip_if_not_live(c("CDSE_CLIENT_ID", "CDSE_CLIENT_SECRET"))
  cfg <- cdse_config()
  token_req <- cdse_process_token(cfg)

  expect_s3_class(token_req, "httr2_request")

  token_resp <- httr2::req_perform(token_req)

  expect_equal(httr2::resp_status(token_resp), 200L)

  token <- cdse_token_data(token_resp)

  expect_type(token$access_token, "character")
  expect_true(nzchar(token$access_token))
})

test_that("live CDSE Process API plan generation builds valid request", {
  skip_if_not_live(c("CDSE_CLIENT_ID", "CDSE_CLIENT_SECRET"))
  cfg <- cdse_config()
  aoi_wgs84 <- terra::as.polygons(
    terra::ext(-105.01, -104.99, 39.69, 39.71),
    crs = "EPSG:4326"
  )
  search_resp <- cdse_stac_search(
    aoi = aoi_wgs84,
    collection = "sentinel-2-l2a",
    start_date = "2024-06-01",
    end_date = "2024-06-02",
    max_cloud = 15,
    page_size = 1L,
    config = cfg
  ) |> httr2::req_perform()
  items <- cdse_stac_items(search_resp)

  expect_gt(length(items), 0L)

  aoi_projected <- terra::project(aoi_wgs84, "EPSG:32613")

  # Generate Process plan
  plan <- cdse_process_plan(
    stac_responses = items,
    aoi = aoi_projected,
    token = "temp_mock_token",
    evalscript = cdse_process_evalscript(),
    config = cfg,
    label = "live_process_test"
  )

  expect_s3_class(plan, "cdse_download_plan")
  expect_identical(plan$service, "process")
  expect_length(plan$ready, 1L)
})

test_that("live CDSE Process API GeoTIFF request succeeds against the server", {
  skip_if_not_live(c("CDSE_CLIENT_ID", "CDSE_CLIENT_SECRET"))
  cfg <- cdse_config()
  token <- cdse_process_token(cfg) |>
    httr2::req_perform() |>
    cdse_token_data()
  aoi_wgs84 <- terra::as.polygons(
    terra::ext(-105.01, -104.99, 39.69, 39.71), 
    crs = "EPSG:4326"
  )
  search_resp <- cdse_stac_search(
    aoi = aoi_wgs84,
    collection = "sentinel-2-l2a",
    start_date = "2024-06-01",
    end_date = "2024-06-02",
    max_cloud = 15,
    page_size = 1L,
    config = cfg
  ) |> httr2::req_perform()
  items <- cdse_stac_items(search_resp)

  expect_gt(length(items), 0L)

  aoi_projected <- terra::project(aoi_wgs84, "EPSG:32613")

  plan <- cdse_process_plan(
    stac_responses = items,
    aoi = aoi_projected,
    token = token$access_token,
    evalscript = cdse_process_evalscript(),
    config = cfg,
    label = "live_process_test"
  )
  job <- plan$ready[[1]]
  resp <- httr2::req_perform(job$request)

  expect_identical(httr2::resp_status(resp), 200L)
  expect_identical(httr2::resp_header(resp, "Content-Type"), "image/tiff")
})
