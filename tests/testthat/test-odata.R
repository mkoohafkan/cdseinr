test_that("cdse_odata_lookup batches multiple STAC scene IDs into chunked queries", {
  cfg <- cdse_config()
  stac_features <- list(
    list(id = "SCENE_A"),
    list(id = "SCENE_B"),
    list(id = "SCENE_C")
  )

  # Chunk size = 2 should produce 2 requests
  reqs <- cdse_odata_lookup(stac_features, config = cfg, chunk_size = 2L)
  expect_length(reqs, 2L)
  expect_s3_class(reqs[[1]], "httr2_request")
  expect_match(reqs[[1]]$url, "Products")

  # Inspect query parameter of chunk 1
  parsed_url_1 <- httr2::url_parse(reqs[[1]]$url)
  expect_identical(parsed_url_1$query[["$filter"]], "(Name eq 'SCENE_A' or Name eq 'SCENE_A.SAFE') or (Name eq 'SCENE_B' or Name eq 'SCENE_B.SAFE')")
  expect_identical(parsed_url_1$query[["$select"]], "Id,Name,S3Path")

  # Inspect query parameter of chunk 2
  parsed_url_2 <- httr2::url_parse(reqs[[2]]$url)
  expect_identical(parsed_url_2$query[["$filter"]], "(Name eq 'SCENE_C' or Name eq 'SCENE_C.SAFE')")
})

test_that("cdse_odata_lookup escapes single quotes in product names", {
  cfg <- cdse_config()
  stac_features <- list(
    list(id = "SCENE_WITH_'QUOTE")
  )

  reqs <- cdse_odata_lookup(stac_features, config = cfg)
  parsed_url <- httr2::url_parse(reqs[[1]]$url)
  expect_identical(parsed_url$query[["$filter"]], "(Name eq 'SCENE_WITH_''QUOTE' or Name eq 'SCENE_WITH_''QUOTE.SAFE')")
})

test_that("cdse_odata_lookup consumes STAC responses directly", {
  mock_stac_resp <- mock_cdse_resp(
    data = list(
      type = "FeatureCollection",
      features = list(list(id = "SCENE_FROM_RESP"))
    )
  )

  reqs <- cdse_odata_lookup(mock_stac_resp)
  expect_length(reqs, 1L)
  parsed_url <- httr2::url_parse(reqs[[1]]$url)
  expect_identical(parsed_url$query[["$filter"]], "(Name eq 'SCENE_FROM_RESP' or Name eq 'SCENE_FROM_RESP.SAFE')")
})

test_that("cdse_odata_products extracts and validates UUID product records", {
  mock_odata_resp <- mock_cdse_resp(
    data = list(
      value = list(
        list(
          Id = "a60965d1-72da-4a57-8ff7-bd1c0d453664",
          Name = "S2A_MSIL2A_20210616",
          S3Path = "/eodata/Sentinel-2/S2A_MSIL2A_20210616"
        )
      )
    )
  )

  products <- cdse_odata_products(mock_odata_resp)
  expect_length(products, 1L)
  expect_identical(products[[1]]$Id, "a60965d1-72da-4a57-8ff7-bd1c0d453664")
  expect_identical(products[[1]]$Name, "S2A_MSIL2A_20210616")
  expect_identical(products[[1]]$S3Path, "/eodata/Sentinel-2/S2A_MSIL2A_20210616")
})

test_that("cdse_odata_products rejects invalid UUIDs", {
  mock_invalid_resp <- mock_cdse_resp(
    data = list(
      value = list(
        list(
          Id = "not-a-valid-uuid",
          Name = "Bad_Product"
        )
      )
    )
  )

  expect_error(
    cdse_odata_products(mock_invalid_resp),
    "OData Product Id is not a valid UUID"
  )
})

test_that("cdse_odata_lookup and cdse_odata_products integrate with mocked responses", {
  cfg <- cdse_config()

  mock_server <- function(req) {
    mock_cdse_resp(
      data = list(
        value = list(
          list(
            Id = "b1234567-89ab-cdef-0123-456789abcdef",
            Name = "S2B_MSIL2A_20240601",
            S3Path = "/eodata/S2B_MSIL2A_20240601"
          )
        )
      )
    )
  }

  reqs <- cdse_odata_lookup(list(list(id = "S2B_MSIL2A_20240601")), config = cfg)

  resps <- httr2::with_mocked_responses(mock_server, {
    purrr::map(reqs, httr2::req_perform)
  })

  products <- cdse_odata_products(resps)
  expect_length(products, 1L)
  expect_identical(products[[1]]$Id, "b1234567-89ab-cdef-0123-456789abcdef")
})
