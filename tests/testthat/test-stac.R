test_that("cdse_stac_collections builds a valid collections request", {
  cfg <- cdse_config()
  req <- cdse_stac_collections(cfg)

  expect_s3_class(req, "httr2_request")
  expect_identical(req$url, "https://stac.dataspace.copernicus.eu/v1/collections")
  expect_null(req$method) # GET is the default and un-set
})

test_that("cdse_stac_search constructs valid request with temporal and cloud filters", {
  cfg <- cdse_config()
  req <- cdse_stac_search(
    collection = "sentinel-2-l2a",
    start_date = "2024-06-01",
    end_date = "2024-06-15",
    max_cloud = 20,
    page_size = 50L,
    config = cfg
  )

  expect_s3_class(req, "httr2_request")
  expect_identical(req$url, "https://stac.dataspace.copernicus.eu/v1/search")
  expect_null(req$method) # POST is inferred from body payload by httr2

  body <- req$body$data
  expect_identical(body$collections, list("sentinel-2-l2a"))
  expect_identical(body$datetime, "2024-06-01T00:00:00Z/2024-06-15T23:59:59Z")
  
  # Validate CQL2 JSON filter structure
  expect_equal(body$filter, list(
    op = "lte",
    args = list(
      list(property = "eo:cloud_cover"),
      20
    )
  ))
  expect_null(body$`filter-lang`)
  expect_identical(body$limit, 50L)
  expect_null(body$intersects)
})

test_that("cdse_stac_search accepts SpatVector and converts to WGS84 coordinates", {
  cfg <- cdse_config()
  poly_utm <- terra::as.polygons(
    terra::ext(491000, 509000, 4383000, 4405000),
    crs = "EPSG:32613"
  )

  req <- cdse_stac_search(
    aoi = poly_utm,
    collection = "sentinel-2-l2a",
    start_date = "2024-06-01",
    end_date = "2024-06-15",
    config = cfg
  )

  body <- req$body$data
  expect_type(body$intersects, "list")
  expect_identical(body$intersects$type, "Polygon")
  expect_type(body$intersects$coordinates, "list")
  
  # Coordinates should be longitude/latitude in degrees
  coords_x <- vapply(body$intersects$coordinates[[1]], function(pt) pt[[1]], numeric(1))
  expect_lt(max(coords_x), -104.0)
  expect_gt(min(coords_x), -106.0)
})

test_that("cdse_stac_next_req extracts next request from STAC link with GET", {
  mock_resp <- mock_cdse_resp(
    data = list(
      type = "FeatureCollection",
      features = list(list(id = "scene_1")),
      links = list(
        list(rel = "self", href = "https://stac.dataspace.copernicus.eu/v1/search"),
        list(rel = "next", href = "https://stac.dataspace.copernicus.eu/v1/search?token=token_pg2", method = "GET")
      )
    )
  )

  req <- cdse_stac_search(collection = "sentinel-2-l2a", start_date = "2024-06-01", end_date = "2024-06-02")
  next_req <- cdse_stac_next_req(mock_resp, req)

  expect_s3_class(next_req, "httr2_request")
  expect_identical(next_req$url, "https://stac.dataspace.copernicus.eu/v1/search?token=token_pg2")
})

test_that("cdse_stac_next_req returns NULL when no next link is present", {
  mock_resp <- mock_cdse_resp(
    data = list(
      type = "FeatureCollection",
      features = list(list(id = "scene_1")),
      links = list(
        list(rel = "self", href = "https://stac.dataspace.copernicus.eu/v1/search")
      )
    )
  )

  req <- cdse_stac_search(collection = "sentinel-2-l2a", start_date = "2024-06-01", end_date = "2024-06-02")
  expect_null(cdse_stac_next_req(mock_resp, req))
})

test_that("cdse_stac_search paginates end-to-end via req_perform_iterative with mocked responses", {
  cfg <- cdse_config()
  call_count <- 0L

  mock_stac_pagination <- function(req) {
    call_count <<- call_count + 1L
    if (call_count == 1L) {
      mock_cdse_resp(
        data = list(
          type = "FeatureCollection",
          features = list(list(id = "S2A_scene_1"), list(id = "S2A_scene_2")),
          links = list(
            list(rel = "next", href = "https://stac.dataspace.copernicus.eu/v1/search?page=2", method = "GET")
          )
        )
      )
    } else {
      mock_cdse_resp(
        data = list(
          type = "FeatureCollection",
          features = list(list(id = "S2A_scene_3")),
          links = list()
        )
      )
    }
  }

  resps <- httr2::with_mocked_responses(mock_stac_pagination, {
    cdse_stac_search(
      collection = "sentinel-2-l2a",
      start_date = "2024-06-01",
      end_date = "2024-06-15",
      config = cfg
    ) |>
      httr2::req_perform_iterative(next_req = cdse_stac_next_req, max_reqs = 3L)
  })

  expect_length(resps, 2L)
  items <- cdse_stac_items(resps)
  expect_length(items, 3L)
  expect_identical(vapply(items, function(x) x$id, character(1)), c("S2A_scene_1", "S2A_scene_2", "S2A_scene_3"))
})

test_that("cdse_stac_item builds request for single scene", {
  cfg <- cdse_config()
  req <- cdse_stac_item("sentinel-2-l2a", "S2A_MSIL2A_20210616T101021", cfg)

  expect_s3_class(req, "httr2_request")
  expect_identical(
    req$url,
    "https://stac.dataspace.copernicus.eu/v1/collections/sentinel-2-l2a/items/S2A_MSIL2A_20210616T101021"
  )
})
