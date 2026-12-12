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
