check_prediction_target = function(explainer, observation) {
  prediction = unlist(explainer$predict_function(explainer$model, observation),
                      use.names = FALSE)
  if (length(prediction) != 1L || !is.numeric(prediction)) {
    stop("The explainer's predict_function must return one numeric prediction per cell. ",
         "For classification, select a single class probability in DALEX::explain().",
         call. = FALSE)
  }
}

with_vector_predictions = function(explainer) {
  predict_function = explainer$predict_function
  # lime can pass additional arguments that the DALEX callback does not accept.
  explainer$predict_function = function(model, newdata, ...) {
    as.numeric(unlist(predict_function(model, newdata), use.names = FALSE))
  }
  explainer
}
