test_that("example image reads with friendly band names and reflectance", {
  s2 <- read_s2(s2_example())
  expect_s4_class(s2, "SpatRaster")
  expect_equal(names(s2), c("blue", "green", "red", "re1", "re2", "re3",
                            "nir", "nir08", "swir1", "swir2"))
  expect_lt(terra::global(s2$nir, "max", na.rm = TRUE)$max, 1.5)
})

test_that("read_s2 checks its input", {
  expect_error(read_s2("no_such_file.tif"), "existing file")
  expect_error(read_s2(s2_example(), bands = c("B2", "B3")), "10 layers")
})

test_that("s2_band_names maps codes and keeps unknown names", {
  expect_equal(s2_band_names(c("B02", "B8", "B8A", "B11", "foo")),
               c("blue", "nir", "nir08", "swir1", "foo"))
})

bands <- data.frame(id = 1:2, Blue = c(0.10, 0.08), Green = c(0.25, 0.30),
                    Red = c(0.20, 0.15), NIR = c(0.60, 0.70))

test_that("calc_indices works on data frames", {
  out <- calc_indices(bands)
  expect_named(out, c(names(bands), "ndvi", "evi", "savi", "ndwi"))
  expect_equal(out$ndvi, ndvi(bands$NIR, bands$Red))

  out2 <- calc_indices(bands, "NDVI")
  expect_named(out2, c(names(bands), "ndvi"))
})

test_that("calc_indices works on rasters", {
  s2 <- read_s2(s2_example())
  idx <- calc_indices(s2, c("ndvi", "ndbi"))
  expect_equal(names(idx), c("ndvi", "ndbi"))
  expect_equal(terra::values(idx$ndvi), terra::values(ndvi(s2$nir, s2$red)),
               ignore_attr = TRUE)
  expect_equal(terra::nlyr(calc_indices(s2)), 7)
})

test_that("calc_indices gives helpful errors", {
  expect_error(calc_indices(1:3), "SpatRaster or a data frame")
  expect_error(calc_indices(bands, "foo"), "Unknown index")
  expect_error(calc_indices(bands, "nbr"), "swir2")
  expect_error(calc_indices(data.frame(a = 1)), "none of the bands")
})
