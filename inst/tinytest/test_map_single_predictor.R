background = data.frame(x = -2:2)
model = stats::lm(I(2 * x) ~ x, data = background)
explainer = DALEX::explain(model, data = background, y = 2 * background$x,
                           verbose = FALSE)

raster = terra::rast(nrows = 1, ncols = 3, names = "x", vals = c(0, 2, NA))
expected = c(0, 4, NA_real_)

breakdown = terra::values(map_breakdown(explainer, raster))
expect_equal(colnames(breakdown), c("intercept", "x"))
expect_equal(breakdown[, "x"], expected)

interactions = map_breakdown(explainer, raster, type = "break_down_interactions")
expect_equal(terra::values(interactions), breakdown)

shap = map_shap(explainer, raster, B = 1)
expect_equal(terra::values(shap)[, "x"], expected)

oscillations = map_oscillations(explainer, raster, type = "oscillations_emp")
expect_equal(terra::values(oscillations)[, "x"], c(2.4, 4, NA_real_))
