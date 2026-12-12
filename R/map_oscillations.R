#' Predict oscillations
#'
#' This function maps how sensitive predictions are to each predictor.
#' For each cell, it varies one predictor at a time and calculates the mean
#' absolute change from the original prediction. The result depends on the
#' values used to vary that predictor.
#' See the documentation of the [`DALEX::predict_parts()`] function for more details.
#'
#' @inheritParams map_breakdown
#' @param ... additional parameters passed to [`DALEX::predict_parts()`]
#' @param N maximum number of background observations, by default 500.
#'   A single sample is shared across cells. Use `NULL` to use all observations.
#' @param type the type of variable attributions. Either `oscillations_uni` (default), `oscillations_emp`, `oscillations`
#'
#' @return A SpatRaster on the grid determined by `maxcell`, with one layer per predictor.
#' @export
#'
#' @references Lundberg, S. (2017). A unified approach to interpreting model predictions. arXiv preprint arXiv:1705.07874.
#' @references Staniak, M., & Biecek, P. (2018). Explanations of model predictions with live and breakDown packages. arXiv preprint arXiv:1804.01955.
#' @references Biecek, P., & Burzykowski, T. (2021). Explanatory model analysis: explore, explain, and examine predictive models. Chapman and Hall/CRC.
#'
#' @examples
#' library(terra)
#' predictors_agg = rast(system.file("raster/predictors_agg.tif", package = "spatialexplain"))
#' data("regr_exp", package = "spatialexplain")
#' regr_psp_bd = map_oscillations(regr_exp, predictors_agg, maxcell = 50)
#' plot(regr_psp_bd)
map_oscillations = function(explainer, raster_obs, maxcell = 1000, ...,
                            N = 500, type = "oscillations_uni"){
  predictors = raster_predictor_names(explainer, raster_obs)
  if (terra::ncell(raster_obs) > 1.1 * maxcell) {
    raster_obs = terra::spatSample(raster_obs, maxcell, method = "regular",
                                   as.raster = TRUE, warn = FALSE)
  }
  x_df = as.data.frame(raster_obs, na.rm = FALSE)
  complete_rows = which(stats::complete.cases(x_df))
  if (length(complete_rows) > 0L) {
    check_prediction_target(explainer, x_df[complete_rows[1L], predictors, drop = FALSE])
    explainer = sample_explainer_data(explainer, N)
    explainer = with_vector_predictions(explainer)
  }
  result = x_df
  result[] = NA
  for (i in complete_rows) {
    pp = DALEX::predict_parts(explainer, new_observation = x_df[i, predictors, drop = FALSE],
                              ..., N = NULL, type = type)
    result[i, ] = pp$oscillations[match(names(result), pp$`_vname_`)]
  }
  r_result = terra::rast(raster_obs, nlyrs = ncol(result))
  terra::values(r_result) = result
  names(r_result) = names(result)
  return(r_result)
}
