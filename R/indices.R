#' Spectral indices
#'
#' Functions that compute common remote sensing indices from surface
#' reflectance. Every band argument can be a numeric vector or a single-layer
#' [terra::SpatRaster]; the result has the same type as the input.
#'
#' Reflectance is expected on a 0-1 scale (use [read_s2()] to rescale
#' Sentinel-2 digital numbers). Where the denominator is zero the result is
#' `NA`. Normalized-difference indices lie in -1 to 1; EVI usually does too
#' but can take extreme values over very bright or dark surfaces (clouds,
#' snow, water), where its denominator approaches zero.
#'
#' | Index | Formula |
#' |---|---|
#' | NDVI | \eqn{(NIR - Red) / (NIR + Red)} |
#' | EVI  | \eqn{2.5 (NIR - Red) / (NIR + 6 Red - 7.5 Blue + 1)} |
#' | SAVI | \eqn{(1 + L)(NIR - Red) / (NIR + Red + L)} |
#' | NDWI | \eqn{(Green - NIR) / (Green + NIR)} (McFeeters 1996) |
#' | NDMI | \eqn{(NIR - SWIR1) / (NIR + SWIR1)} |
#' | NDBI | \eqn{(SWIR1 - NIR) / (SWIR1 + NIR)} |
#' | NBR  | \eqn{(NIR - SWIR2) / (NIR + SWIR2)} |
#'
#' @param nir,red,blue,green,swir1,swir2 Reflectance of the near-infrared,
#'   red, blue, green, shortwave-infrared 1 (~1.6 um) and shortwave-infrared 2
#'   (~2.2 um) bands.
#' @param L Soil brightness correction factor for SAVI (default 0.5).
#' @return A numeric vector or `SpatRaster` of index values.
#' @seealso [calc_indices()] to compute several indices at once.
#' @name indices
#' @examples
#' ndvi(nir = 0.8, red = 0.2)
#' evi(nir = 0.8, red = 0.2, blue = 0.1)
#' ndwi(green = 0.3, nir = 0.1)
#'
#' # works on rasters too
#' s2 <- read_s2(s2_example())
#' ndvi(s2$nir, s2$red)
NULL

#' @rdname indices
#' @export
ndvi <- function(nir, red) {
  check_bands(nir = nir, red = red)
  norm_diff(nir, red, "ndvi")
}

#' @rdname indices
#' @export
evi <- function(nir, red, blue) {
  check_bands(nir = nir, red = red, blue = blue)
  safe_divide(2.5 * (nir - red), nir + 6 * red - 7.5 * blue + 1, "evi")
}

#' @rdname indices
#' @export
savi <- function(nir, red, L = 0.5) {
  check_bands(nir = nir, red = red)
  if (!is.numeric(L) || length(L) != 1 || is.na(L) || L < 0) {
    stop("`L` must be a single non-negative number.", call. = FALSE)
  }
  safe_divide((1 + L) * (nir - red), nir + red + L, "savi")
}

#' @rdname indices
#' @export
ndwi <- function(green, nir) {
  check_bands(green = green, nir = nir)
  norm_diff(green, nir, "ndwi")
}

#' @rdname indices
#' @export
ndmi <- function(nir, swir1) {
  check_bands(nir = nir, swir1 = swir1)
  norm_diff(nir, swir1, "ndmi")
}

#' @rdname indices
#' @export
ndbi <- function(swir1, nir) {
  check_bands(swir1 = swir1, nir = nir)
  norm_diff(swir1, nir, "ndbi")
}

#' @rdname indices
#' @export
nbr <- function(nir, swir2) {
  check_bands(nir = nir, swir2 = swir2)
  norm_diff(nir, swir2, "nbr")
}

# ---- internal helpers -------------------------------------------------------

# Bands each index needs, in the order of the function's arguments.
index_bands <- list(
  ndvi = c("nir", "red"),
  evi  = c("nir", "red", "blue"),
  savi = c("nir", "red"),
  ndwi = c("green", "nir"),
  ndmi = c("nir", "swir1"),
  ndbi = c("swir1", "nir"),
  nbr  = c("nir", "swir2")
)

norm_diff <- function(a, b, name) {
  safe_divide(a - b, a + b, name)
}

# Divide, turning Inf/NaN into NA. Raster results get a layer named `name`.
safe_divide <- function(num, den, name) {
  out <- num / den
  if (inherits(out, "SpatRaster")) {
    out <- terra::ifel(is.finite(out), out, NA)
    names(out) <- name
    out
  } else {
    out[!is.finite(out)] <- NA_real_
    out
  }
}

check_bands <- function(...) {
  bands <- list(...)
  is_rast <- vapply(bands, inherits, logical(1), what = "SpatRaster")

  if (any(is_rast)) {
    if (!all(is_rast)) {
      stop("Bands must be all numeric or all SpatRaster, not a mix.",
           call. = FALSE)
    }
    nl <- vapply(bands, terra::nlyr, numeric(1))
    if (any(nl != 1)) {
      bad <- names(bands)[nl != 1]
      stop("Each band must be a single-layer SpatRaster: `",
           paste(bad, collapse = "`, `"), "` has more than one layer.",
           call. = FALSE)
    }
    return(invisible(TRUE))
  }

  not_num <- !vapply(bands, is.numeric, logical(1))
  if (any(not_num)) {
    stop("Bands must be numeric: `",
         paste(names(bands)[not_num], collapse = "`, `"), "` is not.",
         call. = FALSE)
  }
  len <- lengths(bands)
  n <- max(len)
  if (any(len != n & len != 1)) {
    stop("Bands must have the same length (or length 1). Got lengths: ",
         paste0(names(bands), "=", len, collapse = ", "), ".", call. = FALSE)
  }
  vals <- unlist(bands, use.names = FALSE)
  if (any(vals > 1.5 | vals < -0.5, na.rm = TRUE)) {
    warning("Some band values are outside the 0-1 reflectance range. ",
            "Are they scaled (e.g. Sentinel-2 values / 10000)?", call. = FALSE)
  }
  invisible(TRUE)
}
