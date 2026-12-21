Mapping spectral indices with RRWjun
================

This vignette walks through a full workflow: read a Sentinel-2 image,
compute indices, map them and compare land cover.

``` r
library(RRWjun)
```

## 1. The image

The example is a cloud-free median composite of Sentinel-2 Level-2A
images from July 2026 over McMaster University, Hamilton, Ontario. It
has 10 bands at about 10 m resolution.

``` r
s2 <- read_s2(s2_example())
names(s2)
#>  [1] "blue"  "green" "red"   "re1"   "re2"   "re3"   "nir"   "nir08" "swir1"
#> [10] "swir2"
```

`read_s2()` multiplied the stored values by `1e-4`, so they are
reflectance:

``` r
terra::global(s2[[c("red", "nir")]], range, na.rm = TRUE)
#>         X1     X2
#> red 0.0058 1.0068
#> nir 0.0100 0.9438
```

Three colour composites show different features:

``` r
par(mfrow = c(1, 3))
plot_rgb(s2, "true")
plot_rgb(s2, "false")
plot_rgb(s2, "swir")
```

![](RRWjun_files/figure-gfm/rgb-1.png)<!-- -->

## 2. One index at a time

Each index function takes bands. With rasters the result is a raster:

``` r
v <- ndvi(s2$nir, s2$red)
plot_index(v, main = "NDVI, July 2026")
```

![](RRWjun_files/figure-gfm/ndvi-1.png)<!-- -->

The colour scale is always -1 to 1, so maps of different images can be
compared directly.

## 3. Many indices at once

`calc_indices()` finds the bands by name. Without `indices` it computes
every index the image allows.

``` r
idx <- calc_indices(s2)
names(idx)
#> [1] "ndvi" "evi"  "savi" "ndwi" "ndmi" "ndbi" "nbr"
plot_indices(idx)
```

![](RRWjun_files/figure-gfm/calc-1.png)<!-- -->

What the maps show:

- **NDVI, EVI, SAVI** are high over the forest north of campus and low
  over roofs, roads and the marsh.
- **NDWI** and **NDMI** pick out Cootes Paradise, the wetland in the
  north.
- **NDBI** is highest on campus buildings and parking lots.

## 4. Distributions

``` r
plot_index_hist(idx, c("ndvi", "ndwi", "ndbi"))
```

![](RRWjun_files/figure-gfm/hist-1.png)<!-- -->

``` r
index_summary(idx)
#>   index       mean        sd           min     median       max      n
#> 1  ndvi  0.5781512 0.3143402    -0.5107914  0.6761240 0.9661724 201624
#> 2   evi  0.4222869 3.8090143 -1206.2500000  0.4607894 4.2765606 201624
#> 3  savi  0.3785249 0.2190206    -0.3481724  0.4122237 0.8084112 201624
#> 4  ndwi -0.5207804 0.2810354    -0.9106977 -0.6173318 0.6482442 201624
#> 5  ndmi  0.2496392 0.2022294    -0.5674891  0.2750263 0.8786967 201624
#> 6  ndbi -0.2496392 0.2022294    -0.8786967 -0.2750263 0.5674891 201624
#> 7   nbr  0.4546090 0.2463141    -0.4445510  0.5147059 0.9084249 201624
```

NDVI has two peaks: one near 0.85 (trees and grass) and a broad one near
0.3 (mixed urban pixels).

## 5. A simple classification

Thresholds on two indices give a quick land-cover map.

``` r
cover <- terra::ifel(idx$ndwi > 0, 1,
         terra::ifel(idx$ndvi > 0.5, 2,
         terra::ifel(idx$ndbi > -0.1, 3, 4)))
levels(cover) <- data.frame(
  id = 1:4, cover = c("Water", "Vegetation", "Built-up", "Other")
)
terra::plot(cover, col = c("#2c7fb8", "#31a354", "#de2d26", "#d9d9d9"),
            axes = FALSE, main = "Land cover from index thresholds")
```

![](RRWjun_files/figure-gfm/classify-1.png)<!-- -->

``` r
terra::freq(cover)
#>   layer      value  count
#> 1     1      Water   9490
#> 2     1 Vegetation 127016
#> 3     1   Built-up  40762
#> 4     1      Other  24356
```

The thresholds are crude. A real classification would use training data.

## 6. Saving results

``` r
terra::writeRaster(idx, "mcmaster_indices.tif")
```
