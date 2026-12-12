#' Predict LIME
#'
#' For each observation in the raster, the function returns an explanation of the model prediction using selected implementation of the LIME (Local Interpretable Model-agnostic Explanations) method.
#'
#' @inheritParams map_breakdown
#' @param ... additional parameters passed to [`DALEXtra::predict_surrogate()`]
#'   or to [`lime::explain()`] for `type = "lime"`. For `type = "iml"`,
#'   `k` defaults to the smaller of four and the number of predictors.
#' @param type the LIME implementation. Use `"localModel"` (default), `"iml"`,
#'   or `"lime"`. Both `"iml"` and `"lime"` require at least two predictor layers.
#'
#' @return A SpatRaster on the grid determined by `maxcell`. The layers depend on
#'   the LIME implementation. Cells where `localModel` returns no fitted
#'   surrogate have `NA` values.
#' @export
#'
#' @examples
#' library(terra)
#' predictors_agg = rast(system.file("raster/predictors_agg.tif", package = "spatialexplain"))
#' data("regr_exp", package = "spatialexplain")
#' regr_pss_lm = map_lime(regr_exp, predictors_agg, maxcell = 50, size = 200)
#' plot(regr_pss_lm)
map_lime = function(explainer, raster_obs, maxcell = 1000, ..., type = "localModel"){
  backend = if (type == "lime") "lime" else "DALEXtra"
  if (!requireNamespace(backend, quietly = TRUE)) {
    stop("Install the '", backend, "' package to use type = '", type, "'.", call. = FALSE)
  }
  predictors = raster_predictor_names(explainer, raster_obs)
  if (terra::ncell(raster_obs) > 1.1 * maxcell) {
    raster_obs = terra::spatSample(raster_obs, maxcell, method = "regular",
                                   as.raster = TRUE, warn = FALSE)
  }
  x_df = as.data.frame(raster_obs, na.rm = FALSE)
  if (type %in% c("localModel")){
    result = cbind(model_mean = NA, intercept = NA, x_df)
  } else if (type %in% c("iml", "lime")) {
    result = x_df
  } else {
    stop("type must be one of 'localModel', 'iml', or 'lime'.", call. = FALSE)
  }
  complete_rows = which(stats::complete.cases(x_df))
  if (length(complete_rows) > 0L) {
    check_prediction_target(explainer, x_df[complete_rows[1L], predictors, drop = FALSE])
    if (type %in% c("iml", "lime") && ncol(x_df) < 2L) {
      stop("type = '", type, "' requires at least two predictor layers.", call. = FALSE)
    }
    if (type == "localModel") {
      explainer = with_vector_predictions(explainer)
    } else if (type == "iml") {
      # DALEXtra passes the model directly to iml. Predict through the explainer.
      explainer$model = explainer
    } else if (type == "lime") {
      lime_explainer = make_lime_explainer(explainer, predictors)
    }
  }
  result[] = NA
  for (i in complete_rows) {
    observation = x_df[i, predictors, drop = FALSE]
    if (type == "lime") {
      ps = explain_lime_cell(lime_explainer, observation, ...)
      result[i, ps$feature] = ps$feature_weight
      next
    }
    if (type == "iml") {
      effects = explain_iml_cell(explainer, observation, ...)$results
      # iml's feature.value contains the original name followed by "=" and the value.
      name_length = nchar(effects$feature.value) - nchar(effects$x.original) - 1L
      terms = substr(effects$feature.value, 1L, name_length)
      result[i, terms] = effects$effect
      next
    }

    ps = DALEXtra::predict_surrogate(explainer, new_observation = observation,
                                    ..., type = "localModel")
    if (all(is.na(ps$estimated))) next
    ps_df = data.frame(contribution = ps$estimated,
                       variable_name = ps$original_variable,
                       label = ps$model)
    ps_df$variable_name[1:2] = c("model_mean", "intercept")
    ps_df = stats::reshape(ps_df, idvar = "label", timevar = "variable_name", direction = "wide")
    ps_df$label = NULL
    names(ps_df) = sub("^contribution\\.", "", names(ps_df))
    terms = intersect(names(result), names(ps_df))
    result[i, terms] = ps_df[, terms]
  }
  r_result = terra::rast(raster_obs, nlyrs = ncol(result)) # should we remove empty layers?
  terra::values(r_result) = result
  names(r_result) = names(result)
  return(r_result)
}

make_lime_explainer = function(explainer, predictors) {
  # Fit the surrogate to the scalar output selected in DALEX.
  model = lime::as_regressor(with_vector_predictions(explainer))
  class(model) = c(class(model), "explainer")
  lime::lime(as.data.frame(explainer$data[, predictors, drop = FALSE]), model)
}

explain_lime_cell = function(explainer, observation, n_features = 4,
                             n_permutations = 1000, ...) {
  lime::explain(observation, explainer, n_features = n_features,
                n_permutations = n_permutations, ...)
}

explain_iml_cell = function(explainer, observation, k = min(4L, ncol(observation)), ...) {
  DALEXtra::predict_surrogate(explainer, new_observation = observation,
                              k = k, ..., type = "iml")
}
