# Predict break down

This function calculates the attributions of the model (Break Down
explanations) for each observation in the raster. Break Down starts from
the mean prediction over the reference data. Predictor contributions
explain the difference between this baseline and the prediction for each
cell. See the documentation of the
[`DALEX::predict_parts()`](https://modeloriented.github.io/DALEX/reference/predict_parts.html)
function for more details.

## Usage

``` r
map_breakdown(
  explainer,
  raster_obs,
  maxcell = 1000,
  ...,
  N = NULL,
  type = "break_down"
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

  other parameters that will be passed to
  [`iBreakDown::break_down()`](https://ModelOriented.github.io/iBreakDown/reference/break_down.html)

- N:

  maximum number of background observations. A single sample is shared
  across cells. By default `NULL` uses all observations.

- type:

  the type of variable attributions. Either `break_down` or
  `break_down_interactions`. With one predictor, both use ordinary Break
  Down.

## Value

A SpatRaster on the grid determined by `maxcell`. For `break_down` there
is an intercept layer and one layer per predictor. For
`break_down_interactions`, layers represent the intercept and terms
selected in at least one cell. A term absent from a cell has value `NA`.
With no complete cells, the result has all-`NA` intercept and predictor
layers.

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
regr_psp_bd = map_breakdown(regr_exp, predictors_agg, maxcell = 50)
plot(regr_psp_bd)
```
