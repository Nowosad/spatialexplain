# Predict LIME

For each observation in the raster, the function returns an explanation
of the model prediction using selected implementation of the LIME (Local
Interpretable Model-agnostic Explanations) method.

## Usage

``` r
map_lime(explainer, raster_obs, maxcell = 1000, ..., type = "localModel")
```

## Arguments

- explainer:

  a model prepared with
  [`DALEX::explain()`](https://modeloriented.github.io/DALEX/reference/explain.html).
  Its `predict_function` must return one numeric prediction per
  observation. For classification, select the probability of the class
  to explain.

- raster_obs:

  a SpatRaster with one layer per predictor. Layer names must match the
  predictor names in `explainer$data`. Layers can be in any order.

- maxcell:

  approximate target number of cells, by default 1000. If the input has
  more than 110% of this target, a regular sample is placed on a coarser
  grid with the same extent. Use `maxcell = Inf` to keep the input grid.

- ...:

  additional parameters passed to
  [`DALEXtra::predict_surrogate()`](https://ModelOriented.github.io/DALEXtra/reference/predict_surrogate.html)
  or to
  [`lime::explain()`](https://lime.data-imaginist.com/reference/explain.html)
  for `type = "lime"`. For `type = "iml"`, `k` defaults to the smaller
  of four and the number of predictors.

- type:

  the LIME implementation. Use `"localModel"` (default), `"iml"`, or
  `"lime"`. Both `"iml"` and `"lime"` require at least two predictor
  layers.

## Value

A SpatRaster on the grid determined by `maxcell`. The layers depend on
the LIME implementation. Cells where `localModel` returns no fitted
surrogate have `NA` values.

## Examples

``` r
library(terra)
predictors_agg = rast(system.file("raster/predictors_agg.tif", package = "spatialexplain"))
data("regr_exp", package = "spatialexplain")
regr_pss_lm = map_lime(regr_exp, predictors_agg, maxcell = 50, size = 200)
plot(regr_pss_lm)
```
