background = datasets::iris[1:4]
model = rpart::rpart(Species ~ ., data = datasets::iris)
explainer = DALEX::explain(model, data = background, y = datasets::iris$Species,
                           verbose = FALSE, precalculate = FALSE)
observation = background[60, , drop = FALSE]
masked = observation
masked[] = NA_real_
raster = terra::rast(nrows = 1, ncols = 2, nlyrs = ncol(background),
                     names = names(background), vals = as.matrix(rbind(masked, observation)))

target_error = "must return one numeric prediction per cell"
expect_error(map_breakdown(explainer, raster), target_error)
expect_error(map_shap(explainer, raster), target_error)
expect_error(map_oscillations(explainer, raster), target_error)
expect_error(map_lime(explainer, raster), target_error)

predict_versicolor = function(model, newdata) {
  stats::predict(model, newdata, type = "prob")[, "versicolor"]
}
target = DALEX::explain(model, data = background, y = datasets::iris$Species == "versicolor",
                        predict_function = predict_versicolor, verbose = FALSE)
breakdown = terra::values(map_breakdown(target, raster))
expect_true(all(is.na(breakdown[1, ])))
expect_equal(sum(breakdown[2, ]), unname(predict_versicolor(model, observation)))

background = expand.grid(x = 0:20, z = 0:20)
predict_linear = function(model, newdata) with(newdata, 2 * x + 7 * z)
explainer = DALEX::explain(predict_linear, data = background,
                           y = predict_linear(NULL, background),
                           predict_function = predict_linear, verbose = FALSE)
cell = terra::rast(nrows = 1, ncols = 1, nlyrs = 2,
                   names = names(background), vals = matrix(c(12, 13), nrow = 1))

oscillations = terra::values(map_oscillations(explainer, cell, type = "oscillations_emp"))
surrogate = terra::values(map_lime(explainer, cell, size = 200))
expect_true(all(is.finite(oscillations)))
expect_true(all(is.finite(surrogate)))

column_predictions = list(
  function(model, newdata) cbind(value = predict_linear(model, newdata)),
  function(model, newdata) matrix(predict_linear(model, newdata), ncol = 1),
  function(model, newdata) data.frame(value = predict_linear(model, newdata))
)
for (predict_column in column_predictions) {
  explainer$predict_function = predict_column
  expect_equal(terra::values(map_oscillations(explainer, cell, type = "oscillations_emp")),
                oscillations)
  expect_equal(terra::values(map_lime(explainer, cell, size = 200)), surrogate)
}
