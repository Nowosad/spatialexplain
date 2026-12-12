# Predict oscillations

This function maps how sensitive predictions are to each predictor. For
each cell, it varies one predictor at a time and calculates the mean
absolute change from the original prediction. The result depends on the
values used to vary that predictor. See the documentation of the
[`DALEX::predict_parts()`](https://modeloriented.github.io/DALEX/reference/predict_parts.html)
function for more details.

## Usage

``` r
map_oscillations(
  explainer,
  raster_obs,
  maxcell = 1000,
  ...,
  N = 500,
  type = "oscillations_uni"
)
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
  [`DALEX::predict_parts()`](https://modeloriented.github.io/DALEX/reference/predict_parts.html)

- N:

  maximum number of background observations, by default 500. A single
  sample is shared across cells. Use `NULL` to use all observations.

- type:

  the type of variable attributions. Either `oscillations_uni`
  (default), `oscillations_emp`, `oscillations`

## Value

A SpatRaster on the grid determined by `maxcell`, with one layer per
predictor.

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
regr_psp_bd = map_oscillations(regr_exp, predictors_agg, maxcell = 50)
plot(regr_psp_bd)
```
