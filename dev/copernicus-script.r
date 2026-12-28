source("copernicus-api-functions.r")


config = list(
  token_url = paste0(
    "https://identity.dataspace.copernicus.eu/auth/",
    "realms/CDSE/protocol/openid-connect/token"
  ),
  catalog_url = "https://sh.dataspace.copernicus.eu/catalog/v1/search",
  products_url = "https://catalogue.dataspace.copernicus.eu/odata/v1/Products",
  download_url = "https://download.dataspace.copernicus.eu/odata/v1/Products",
  user_agent = "R httr2 Copernicus Sentinel-2 downloader",

  output_dir = "sentinel2_l2a_processed",

  data_type = "sentinel-2-l2a",

  start_date = "2006-01-01",
  end_date = "2025-12-31",
  max_cloud = 20,
  page_size  = 100,
  max_active_downloads = 2,

  process_url = "https://sh.dataspace.copernicus.eu/process/v1",
  process_epsg = 32610,
  output_resolution = 10,
  output_format = "image/tiff",
  resampling = "NEAREST"
)


aoi_geojson_file = "studyarea.geojson"

aoi_json = read_aoi_json(aoi_geojson_file)

process_bbox = read_aoi_bbox(aoi_geojson_file, config)

sentinel_token = cdse_token(config) |>
  resp_body_json() |>
  chuck("access_token")

scenes = search_scenes(
  token = sentinel_token,
  aoi_geometry = aoi_json,
  config = config
)


downloads = download_processed_scenes(
  scenes = scenes |>
    resps_data(function(x) list(resp_body_json(x, simplifyVector = FALSE))) |>
    map("features") |>
    list_flatten(),
  token = sentinel_token,
  process_bbox = process_bbox,
  config = config
)

downloads |>
  map_chr("body")
