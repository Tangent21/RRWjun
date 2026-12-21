## Prepare the example Sentinel-2 image shipped in inst/extdata.
##
## Source: S2_July_Median_2026_Mcmaster.tif, a Sentinel-2 L2A July 2026
## median composite over McMaster University exported from Google Earth
## Engine (bands B2-B8A, B11, B12; reflectance x 10000, UINT16).
##
## Run from the package root: source("data-raw/s2_example.R")

library(terra)

r <- rast("data-raw/S2_July_Median_2026_Mcmaster.tif")
stopifnot(identical(
  names(r), c("B2", "B3", "B4", "B5", "B6", "B7", "B8", "B8A", "B11", "B12")
))

dir.create("inst/extdata", recursive = TRUE, showWarnings = FALSE)
writeRaster(
  r, "inst/extdata/s2_mcmaster_july2026.tif",
  datatype = "INT2U", overwrite = TRUE,
  gdal = c("COMPRESS=DEFLATE", "PREDICTOR=2", "ZLEVEL=9")
)
