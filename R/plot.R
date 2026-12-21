#' Map a spectral index
#'
#' Draws an index raster with a colour scale suited to that index: brown to
#' green for vegetation indices, brown to blue for water and moisture, and
#' blue to red for built-up areas. The colour scale is fixed to -1 to 1 so
#' maps of different dates or places can be compared.
#'
#' @param x A [terra::SpatRaster], usually from [calc_indices()] or an index
#'   function such as [ndvi()].
#' @param index Name of the layer to draw. If `NULL`, the first layer.
#' @param main Plot title. Defaults to the index name in upper case.
#' @param col Colours. Defaults to [index_palette()] for the index.
#' @param range Limits of the colour scale.
#' @param ... Passed to [terra::plot()].
#' @return `x`, invisibly.
#' @export
#' @examples
#' s2 <- read_s2(s2_example())
#' plot_index(ndvi(s2$nir, s2$red), "ndvi")
plot_index <- function(x, index = NULL, main = NULL, col = NULL,
                       range = c(-1, 1), ...) {
  if (!inherits(x, "SpatRaster")) {
    stop("`x` must be a SpatRaster.", call. = FALSE)
  }
  if (is.null(index)) index <- names(x)[1]
  if (!index %in% names(x)) {
    stop("No layer called '", index, "'. Layers: ",
         paste(names(x), collapse = ", "), ".", call. = FALSE)
  }
  r <- x[[index]]
  if (is.null(main)) main <- toupper(index)
  if (is.null(col)) col <- index_palette(index)
  terra::plot(r, col = col, range = range, main = main, axes = FALSE,
              fill_range = TRUE, ...)
  invisible(x)
}

#' Map several indices side by side
#'
#' @param x A multi-layer [terra::SpatRaster] from [calc_indices()].
#' @param indices Layers to draw. Defaults to all layers.
#' @param ncol Number of panel columns.
#' @param ... Passed to [plot_index()].
#' @return `x`, invisibly.
#' @export
#' @examples
#' s2 <- read_s2(s2_example())
#' idx <- calc_indices(s2, c("ndvi", "ndwi", "ndbi", "nbr"))
#' plot_indices(idx)
plot_indices <- function(x, indices = names(x), ncol = min(length(indices), 3),
                         ...) {
  if (!inherits(x, "SpatRaster")) {
    stop("`x` must be a SpatRaster.", call. = FALSE)
  }
  bad <- setdiff(indices, names(x))
  if (length(bad)) {
    stop("No layer called: ", paste(bad, collapse = ", "), ".", call. = FALSE)
  }
  nrow <- ceiling(length(indices) / ncol)
  op <- graphics::par(mfrow = c(nrow, ncol))
  on.exit(graphics::par(op))
  for (i in indices) plot_index(x, i, ...)
  invisible(x)
}

#' Show a Sentinel-2 image as a colour composite
#'
#' * `"true"`: red, green, blue, as the eye sees it.
#' * `"false"`: NIR, red, green; vegetation shows bright red.
#' * `"swir"`: SWIR2, NIR, red; separates urban, soil, water and vegetation.
#'
#' @param x A [terra::SpatRaster] from [read_s2()].
#' @param type One of `"true"`, `"false"`, `"swir"`.
#' @param stretch Contrast stretch, `"lin"` or `"hist"`
#'   (see [terra::plotRGB()]).
#' @param main Plot title.
#' @param ... Passed to [terra::plotRGB()].
#' @return `x`, invisibly.
#' @export
#' @examples
#' s2 <- read_s2(s2_example())
#' plot_rgb(s2)
#' plot_rgb(s2, "false")
plot_rgb <- function(x, type = c("true", "false", "swir"), stretch = "lin",
                     main = NULL, ...) {
  if (!inherits(x, "SpatRaster")) {
    stop("`x` must be a SpatRaster.", call. = FALSE)
  }
  type <- match.arg(type)
  bands <- switch(type,
    true  = c("red", "green", "blue"),
    false = c("nir", "red", "green"),
    swir  = c("swir2", "nir", "red")
  )
  missing <- setdiff(bands, names(x))
  if (length(missing)) {
    stop("`x` lacks band(s) ", paste(missing, collapse = ", "),
         ". Read the image with read_s2().", call. = FALSE)
  }
  if (is.null(main)) {
    main <- switch(type,
      true  = "True colour (R-G-B)",
      false = "False colour (NIR-R-G)",
      swir  = "SWIR composite (SWIR2-NIR-R)"
    )
  }
  terra::plotRGB(x[[bands]], r = 1, g = 2, b = 3, stretch = stretch,
                 main = main, mar = c(0.5, 0.5, 2, 0.5), ...)
  invisible(x)
}

#' Plot the distribution of index values
#'
#' Histograms of each index, with a dashed line at the mean. Only values
#' between -1 and 1 are drawn (EVI can have extreme values over bright or
#' dark surfaces where its denominator is close to zero).
#'
#' @param x A [terra::SpatRaster] or a data frame from [calc_indices()].
#' @param indices Layers or columns to draw. Defaults to every known index
#'   present in `x`.
#' @param breaks Number of histogram bins between -1 and 1.
#' @return `x`, invisibly.
#' @export
#' @examples
#' s2 <- read_s2(s2_example())
#' plot_index_hist(calc_indices(s2, c("ndvi", "ndwi")))
plot_index_hist <- function(x, indices = NULL, breaks = 50) {
  vals <- index_values(x, indices)
  n <- length(vals)
  ncol <- min(n, 3)
  op <- graphics::par(mfrow = c(ceiling(n / ncol), ncol))
  on.exit(graphics::par(op))
  for (i in names(vals)) {
    # EVI can explode where its denominator nears zero; draw only -1..1
    v <- vals[[i]]
    v <- v[v >= -1 & v <= 1]
    pal <- index_palette(i, 7)
    graphics::hist(v, breaks = seq(-1, 1, length.out = breaks + 1),
                   col = pal[6], border = "white",
                   main = toupper(i), xlab = "Index value")
    graphics::abline(v = mean(v), lty = 2, lwd = 2)
  }
  invisible(x)
}

#' Summarise index values
#'
#' @inheritParams plot_index_hist
#' @return A data frame with one row per index and the mean, standard
#'   deviation, min, median, max and number of valid values.
#' @export
#' @examples
#' s2 <- read_s2(s2_example())
#' index_summary(calc_indices(s2, c("ndvi", "ndwi")))
index_summary <- function(x, indices = NULL) {
  vals <- index_values(x, indices)
  out <- data.frame(
    index  = names(vals),
    mean   = vapply(vals, mean, numeric(1)),
    sd     = vapply(vals, stats::sd, numeric(1)),
    min    = vapply(vals, min, numeric(1)),
    median = vapply(vals, stats::median, numeric(1)),
    max    = vapply(vals, max, numeric(1)),
    n      = vapply(vals, length, integer(1))
  )
  rownames(out) <- NULL
  out
}

#' Colour palette for an index
#'
#' @param index Index name, e.g. `"ndvi"`.
#' @param n Number of colours.
#' @return A character vector of colours, from low to high values.
#' @export
#' @examples
#' index_palette("ndvi", 5)
index_palette <- function(index, n = 100) {
  pal <- switch(tolower(index),
    ndvi = , evi = , savi = , nbr = "BrBG",
    ndwi = , ndmi = "Earth",
    ndbi = "Blue-Red 3",
    "viridis"
  )
  cols <- if (pal == "BrBG") {
    # brown -> yellow -> green, the usual vegetation scale
    grDevices::colorRampPalette(
      c("#8c510a", "#d8b365", "#f6e8c3", "#c7e9b4", "#5aae61", "#1b7837",
        "#00441b")
    )(n)
  } else {
    grDevices::hcl.colors(n, pal)
  }
  cols
}

# Named list of non-NA values for each requested index.
index_values <- function(x, indices = NULL) {
  if (!inherits(x, "SpatRaster") && !is.data.frame(x)) {
    stop("`x` must be a SpatRaster or a data frame.", call. = FALSE)
  }
  if (is.null(indices)) {
    indices <- intersect(names(x), names(index_bands))
    if (length(indices) == 0) {
      stop("`x` has no index layers. Run calc_indices() first.", call. = FALSE)
    }
  }
  bad <- setdiff(indices, names(x))
  if (length(bad)) {
    stop("No layer or column called: ", paste(bad, collapse = ", "), ".",
         call. = FALSE)
  }
  vals <- lapply(indices, function(i) {
    v <- if (inherits(x, "SpatRaster")) terra::values(x[[i]], mat = FALSE)
         else x[[i]]
    v[!is.na(v)]
  })
  names(vals) <- indices
  vals
}
