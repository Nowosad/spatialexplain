check_prediction_target = function(explainer, observation) {
  prediction = unlist(explainer$predict_function(explainer$model, observation),
                      use.names = FALSE)
  if (length(prediction) != 1L || !is.numeric(prediction)) {
    stop("The explainer's predict_function must return one numeric prediction per cell. ",
         "For classification, select a single class probability in DALEX::explain().",
         call. = FALSE)
  }
}
