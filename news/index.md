# Changelog

## spatialexplain 0.1.0

- [`map_breakdown()`](../reference/map_breakdown.md) can now show the
  joint contribution of pairs of predictors with
  `type = "break_down_interactions"`.
- Raster layers can be supplied in any order. The mapping functions
  match them to model predictors by name. Break Down, SHAP, and
  oscillations also work with single-layer rasters.
- When Break Down, SHAP, or oscillations sample the reference data, they
  use the same sample for every cell in the map.
- `map_lime(type = "lime")` now works with DALEX explainers that return
  a single prediction, including a class probability. The `iml` backend
  preserves categorical effects and works with two or three predictors
  by default.

## spatialexplain 0.0.2

- Improves functions’ names to map_breakdown, map_shap,
  map_oscillations, and map_lime

## spatialexplain 0.0.1

- Initial version of the package
