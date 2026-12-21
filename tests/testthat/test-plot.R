s2 <- read_s2(s2_example())
idx <- calc_indices(s2, c("ndvi", "evi", "ndwi"))

draws <- function(expr) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expr
}

test_that("plotting functions draw without error and return x", {
  expect_identical(draws(plot_index(idx, "ndvi")), idx)
  expect_identical(draws(plot_indices(idx)), idx)
  expect_identical(draws(plot_rgb(s2)), s2)
  expect_identical(draws(plot_rgb(s2, "false")), s2)
  expect_identical(draws(plot_rgb(s2, "swir")), s2)
  expect_identical(draws(plot_index_hist(idx)), idx)
})

test_that("plotting functions check their input", {
  expect_error(plot_index(1:3), "SpatRaster")
  expect_error(plot_index(idx, "foo"), "No layer")
  expect_error(plot_indices(idx, "foo"), "No layer")
  expect_error(plot_rgb(idx), "lacks band")
  expect_error(plot_index_hist(s2), "no index layers")
})

test_that("index_summary summarises each index", {
  s <- index_summary(idx)
  expect_equal(s$index, c("ndvi", "evi", "ndwi"))
  expect_true(all(s$n > 0))
  expect_equal(s$mean[1], mean(terra::values(idx$ndvi), na.rm = TRUE))
})

test_that("index_palette returns n colours", {
  expect_length(index_palette("ndvi", 5), 5)
  expect_length(index_palette("ndwi", 5), 5)
  expect_length(index_palette("other", 5), 5)
})
