background = expand.grid(x = 0:2, z = 0:2)
predict_position = function(model, newdata) {
  drop(as.matrix(newdata) %*% c(2, 7))
}
explainer = DALEX::explain(predict_position, data = background,
                           y = predict_position(NULL, background),
                           predict_function = predict_position, verbose = FALSE)

# The model expects x first, even though z is the first raster layer.
raster = terra::rast(nrows = 1, ncols = 1, nlyrs = 2,
                     names = c("z", "x"), vals = matrix(c(1, 0), nrow = 1))

breakdown = terra::values(map_breakdown(explainer, raster))
expect_equal(breakdown[1, ], c(intercept = 9, z = 0, x = -2))

shap = terra::values(map_shap(explainer, raster, B = 1))
expect_equal(shap[1, ], c(z = 0, x = -2))

oscillations = terra::values(map_oscillations(explainer, raster, type = "oscillations_emp"))
expect_equal(oscillations[1, ], c(z = 14 / 3, x = 2))

expect_error(map_breakdown(explainer, raster[["x"]]), "Raster layer names must match")
names(raster) = c("x", "x")
expect_error(map_breakdown(explainer, raster), "Predictor names must be unique")
