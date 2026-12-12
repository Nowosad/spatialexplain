# Predict SHAP

This function calculates the attributions of the model (SHAP
explanations) for each observation in the raster. Model predictions are
decomposed into parts that are attributed for particular variables, and
then the attributions are assigned to the corresponding cells in the
raster. See the documentation of the
[`DALEX::predict_parts()`](https://modeloriented.github.io/DALEX/reference/predict_parts.html)
function for more details.

## Usage

``` r
map_shap(explainer, raster_obs, maxcell = 1000, ..., N = NULL, type = "shap")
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
  [`DALEX::predict_parts()`](https://modeloriented.github.io/DALEX/reference/predict_parts.html),
  such as `B`, the number of paths used to calculate SHAP values.

- N:

  maximum number of background observations. A single sample is shared
  across cells. By default `NULL` uses all observations.

- type:

  the type of variable attributions. Only `"shap"` is implemented at the
  moment.

## Value

A SpatRaster on the grid determined by `maxcell`, with one layer per
predictor. Each layer uses the backend's average over the SHAP paths. A
missing path contribution makes the corresponding average `NA`.

## References

Lundberg, S. (2017). A unified approach to interpreting model
predictions. arXiv preprint arXiv:1705.07874.

Staniak, M., & Biecek, P. (2018). Explanations of model predictions with
live and breakDown packages. arXiv preprint arXiv:1804.01955.

Biecek, P., & Burzykowski, T. (2021). Explanatory model analysis:
explore, explain, and examine predictive models. Chapman and Hall/CRC.

## Examples

``` r
library(terra)
predictors_agg = rast(system.file("raster/predictors_agg.tif", package = "spatialexplain"))
data("regr_exp", package = "spatialexplain")
regr_psp_bd = map_shap(regr_exp, predictors_agg, maxcell = 50, B = 5)
plot(regr_psp_bd)
```
