

#' Create an evalscript for Sentinel-2 Level-2A output
#'
#' Requests blue, green, red, and near-infrared Sentinel-2 bands in
#' digital-number units.
#'
#' @return Character scalar containing a Sentinel Hub evalscript.
sentinel_evalscript = function() {
  paste(
    "//VERSION=3",
    "",
    "function setup() {",
    "  return {",
    '    input: [{ bands: ["B02", "B03", "B04", "B08"], units: "DN" }],',
    "    output: { bands: 4, sampleType: SampleType.UINT16 }",
    "  };",
    "}",
    "",
    "function evaluatePixel(sample) {",
    "  return [sample.B02, sample.B03, sample.B04, sample.B08];",
    "}",
    sep = "\n"
  )
}