devtools::load_all()

withr::with_dir("vignettes", {
  knitr::knit(
    "_scene-discovery.Rmd",
    "scene-discovery.Rmd"
  )
##  knitr::knit(
##    "_other-products.Rmd",
##    "other-products.Rmd"
##  )
##  knitr::knit(
##    "_cloud-streaming-acquisition.Rmd",
##    "cloud-streaming-acquisition.Rmd"
##  )
##
##  knitr::knit(
##    "_scaleable-pipelines.Rmd",
##    "scaleable-pipelines.Rmd"
##  )
})
