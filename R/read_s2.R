#' Path to the example Sentinel-2 image
#'
#' A Sentinel-2 Level-2A July 2026 median composite over McMaster University,
#' Hamilton, Ontario (542 x 372 pixels, ~10 m, EPSG:4326). It has 10 bands
#' (B2, B3, B4, B5, B6, B7, B8, B8A, B11, B12) stored as surface reflectance
#' multiplied by 10000.
#'
#' @return The file path of the GeoTIFF.
#' @export
#' @examples
#' s2_example()
s2_example <- function() {
  system.file("extdata", "s2_mcmaster_july2026.tif", package = "RRWjun",
              mustWork = TRUE)
}

#' Read a Sentinel-2 image
#'
#' Reads a multi-band Sentinel-2 GeoTIFF, renames the bands to friendly names
#' (`blue`, `green`, `red`, `re1`, `re2`, `re3`, `nir`, `nir08`, `swir1`,
#' `swir2`) and rescales digital numbers to 0-1 reflectance.
#'
#' Bands are matched by their Sentinel-2 names (`B2`/`B02`, ..., `B12`). If
#' the file has no band names, give them with `bands`.
#'
#' @param path Path to a GeoTIFF (or any file [terra::rast()] can read).
#' @param bands Optional character vector of Sentinel-2 band codes, one per
#'   layer, used when the file does not store band names.
#' @param scale Multiplier that turns stored values into reflectance.
#'   `1e-4` for Sentinel-2 L2A; use `1` if the data are already 0-1.
#' @return A [terra::SpatRaster].
#' @export
#' @examples
#' s2 <- read_s2(s2_example())
#' s2
read_s2 <- function(path, bands = NULL, scale = 1e-4) {
  if (!is.character(path) || length(path) != 1 || !file.exists(path)) {
    stop("`path` must be the path to an existing file.", call. = FALSE)
  }
  r <- terra::rast(path)
  if (!is.null(bands)) {
    if (length(bands) != terra::nlyr(r)) {
      stop("`bands` has ", length(bands), " names but the image has ",
           terra::nlyr(r), " layers.", call. = FALSE)
    }
    names(r) <- bands
  }
  names(r) <- s2_band_names(names(r))
  if (scale != 1) r <- r * scale
  r
}

#' Compute several indices at once
#'
#' Looks up the bands by name in a raster or data frame and computes the
#' requested indices.
#'
#' Band names are matched case-insensitively, so a data frame with columns
#' `NIR`, `Red`, `Blue` works. Rasters should come from [read_s2()] (or have
#' layers named `blue`, `green`, `red`, `nir`, `swir1`, `swir2`).
#'
#' @param x A [terra::SpatRaster] or a data frame of reflectance (0-1).
#' @param indices Character vector of indices to compute, any of
#'   `"ndvi"`, `"evi"`, `"savi"`, `"ndwi"`, `"ndmi"`, `"ndbi"`, `"nbr"`.
#'   The default (`NULL`) computes every index the bands of `x` allow.
#' @return For a raster, a `SpatRaster` with one layer per index. For a data
#'   frame, `x` with one new column per index.
#' @export
#' @examples
#' # data frame
#' bands <- data.frame(Red = c(0.20, 0.05), NIR = c(0.60, 0.40))
#' calc_indices(bands)
#'
#' # raster
#' s2 <- read_s2(s2_example())
#' idx <- calc_indices(s2, c("ndvi", "ndwi", "ndbi"))
#' idx
calc_indices <- function(x, indices = NULL) {
  is_rast <- inherits(x, "SpatRaster")
  if (!is_rast && !is.data.frame(x)) {
    stop("`x` must be a SpatRaster or a data frame.", call. = FALSE)
  }
  have <- tolower(names(x))
  available <- names(index_bands)[vapply(
    index_bands, function(b) all(b %in% have), logical(1)
  )]

  if (is.null(indices)) {
    indices <- available
    if (length(indices) == 0) {
      stop("`x` has none of the bands needed for any index. Expected names ",
           "like blue, green, red, nir, swir1, swir2.", call. = FALSE)
    }
  } else {
    indices <- tolower(indices)
    unknown <- setdiff(indices, names(index_bands))
    if (length(unknown)) {
      stop("Unknown index: ", paste(unknown, collapse = ", "),
           ". Choose from ", paste(names(index_bands), collapse = ", "), ".",
           call. = FALSE)
    }
    missing <- setdiff(indices, available)
    if (length(missing)) {
      need <- unique(unlist(index_bands[missing]))
      stop("`x` lacks the bands for ", paste(missing, collapse = ", "),
           " (needs: ", paste(setdiff(need, have), collapse = ", "), ").",
           call. = FALSE)
    }
  }

  get_band <- function(b) {
    col <- names(x)[match(b, have)]
    if (is_rast) x[[col]] else x[[col]]
  }

  out <- lapply(indices, function(i) {
    args <- lapply(index_bands[[i]], get_band)
    do.call(i, args)
  })
  names(out) <- indices

  if (is_rast) {
    out <- terra::rast(out)
    names(out) <- indices
    out
  } else {
    x[indices] <- out
    x
  }
}

# Map Sentinel-2 band codes to friendly names; leave anything else alone.
s2_band_names <- function(x) {
  lookup <- c(
    B1 = "coastal", B2 = "blue", B3 = "green", B4 = "red", B5 = "re1",
    B6 = "re2", B7 = "re3", B8 = "nir", B8A = "nir08", B9 = "wv",
    B11 = "swir1", B12 = "swir2"
  )
  key <- toupper(sub("^B0", "B", x, ignore.case = TRUE))
  ifelse(key %in% names(lookup), lookup[key], x)
}
