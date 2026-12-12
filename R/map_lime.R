#' Predict LIME
#'
#' For each observation in the raster, the function returns an explanation of the model prediction using selected implementation of the LIME (Local Interpretable Model-agnostic Explanations) method.
#'
#' @param raster_obs a SpatRaster object with the observations to be explained (predictors used in the model)
#' @inheritParams map_breakdown
#' @param ... additional parameters passed to the [`DALEXtra::predict_surrogate()`] function
#' @param type the type of the LIME method implementation. Possible values are: `"localModel"` (default), `"iml"`, and `"lime"`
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
#' regr_pss_lm = map_lime(regr_exp, predictors_agg, maxcell = 20)
#' plot(regr_pss_lm)
map_lime = function(explainer, raster_obs, maxcell = 1000, ..., type = "localModel"){
  if (!requireNamespace("DALEXtra", quietly = TRUE)) {
    stop("The DALEXtra package is required for this function. Please install it and try again.", call. = FALSE)
  }
  if (terra::ncell(raster_obs) > 1.1 * maxcell) {
    raster_obs = terra::spatSample(raster_obs, maxcell, method = "regular",
                                   as.raster = TRUE, warn = FALSE)
  }
  x_df = as.data.frame(raster_obs, na.rm = FALSE)
  if (type %in% c("localModel")){
    result = cbind(model_mean = NA, intercept = NA, x_df)
  } else if (type %in% c("iml")) {
    result = x_df
  } else if (type == "lime"){
    result = x_df
    model_type.dalex_explainer = DALEXtra::model_type.dalex_explainer
    predict_model.dalex_explainer = DALEXtra::predict_model.dalex_explainer
  } else {
    stop("type must be one of 'localModel', 'iml', or 'lime'.", call. = FALSE)
  }
  complete_rows = which(stats::complete.cases(x_df))
  if (length(complete_rows) > 0L) {
    check_prediction_target(explainer, x_df[complete_rows[1L], , drop = FALSE])
    if (type == "iml") {
      # DALEXtra passes the model directly to iml. Predict through the explainer.
      explainer$model = explainer
    }
  }
  result[] = NA
  for (i in complete_rows) {
    ps = DALEXtra::predict_surrogate(explainer, new_observation = x_df[i, , drop = FALSE],
                                     ..., type = type)
    if (type == "localModel"){
      if (all(is.na(ps$estimated))) next
      ps_df = data.frame(contribution = ps$estimated,
                         variable_name = ps$original_variable,
                         label = ps$model)
      ps_df$variable_name[1:2] = c("model_mean", "intercept")
    } else if (type == "iml"){
      ps_df = data.frame(contribution = ps$results$effect,
                         variable_name = ps$results$feature,
                         label = "iml")
    } else if (type == "lime"){
      ps_df = data.frame(contribution = ps$feature_weight,
                         variable_name = ps$feature,
                         label = ps$model_type)
    }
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
