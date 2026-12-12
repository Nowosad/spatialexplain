raster_predictor_names = function(explainer, raster_obs) {
  predictors = colnames(explainer$data)
  layers = names(raster_obs)
  if (anyDuplicated(predictors) || anyDuplicated(layers)) {
    stop("Predictor names must be unique in the explainer and raster.", call. = FALSE)
  }
  if (!setequal(predictors, layers)) {
    stop("Raster layer names must match the predictor columns in explainer$data. ",
         "Expected: ", paste(predictors, collapse = ", "), ".", call. = FALSE)
  }
  predictors
}
