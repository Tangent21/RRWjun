test_that("index formulas give known values", {
  expect_equal(ndvi(nir = 0.8, red = 0.2), 0.6)
  expect_equal(evi(nir = 0.8, red = 0.2, blue = 0.1),
               2.5 * 0.6 / (0.8 + 1.2 - 0.75 + 1))
  expect_equal(savi(nir = 0.8, red = 0.2), 1.5 * 0.6 / 1.5)
  expect_equal(savi(nir = 0.8, red = 0.2, L = 0), ndvi(0.8, 0.2))
  expect_equal(ndwi(green = 0.3, nir = 0.1), 0.5)
  expect_equal(ndmi(nir = 0.6, swir1 = 0.2), 0.5)
  expect_equal(ndbi(swir1 = 0.2, nir = 0.6), -0.5)
  expect_equal(nbr(nir = 0.6, swir2 = 0.2), 0.5)
})

test_that("indices are vectorised", {
  expect_equal(ndvi(c(0.8, 0.5), c(0.2, 0.5)), c(0.6, 0))
  expect_equal(ndvi(c(0.8, 0.6), 0.2), c(0.6, 0.5))
})

test_that("zero denominators and missing values give NA", {
  expect_true(is.na(ndvi(0, 0)))
  expect_equal(ndvi(c(0, 0.8, NA), c(0, 0.2, 0.1)), c(NA, 0.6, NA))
})

test_that("bad input gives clear errors", {
  expect_error(ndvi("a", 0.2), "numeric")
  expect_error(ndvi(c(0.1, 0.2, 0.3), c(0.1, 0.2)), "same length")
  expect_error(savi(0.8, 0.2, L = -1), "non-negative")
  expect_warning(ndvi(8000, 2000), "reflectance range")
})

test_that("indices work on SpatRasters", {
  nir <- terra::rast(matrix(c(0.8, 0.5, 0, 0.6), 2))
  red <- terra::rast(matrix(c(0.2, 0.5, 0, 0.2), 2))
  out <- ndvi(nir, red)
  expect_s4_class(out, "SpatRaster")
  expect_equal(names(out), "ndvi")
  expect_equal(names(evi(nir, red, red)), "evi")
  # terra stores cells row by row
  expect_equal(as.vector(terra::values(out)), c(0.6, NA, 0, 0.5))
  expect_error(ndvi(nir, 0.2), "not a mix")
  expect_error(ndvi(c(nir, nir), red), "single-layer")
})
