#' Predict SHAP
#'
#' This function calculates the attributions of the model
#' (SHAP explanations) for each observation in the raster.
#' Model predictions are decomposed into parts that are attributed for particular variables,
#' and then the attributions are assigned to the corresponding cells in the raster.
#' See the documentation of the [`DALEX::predict_parts()`] function for more details.
#'
#' @param raster_obs a SpatRaster object with the observations to be explained (predictors used in the model)
#' @inheritParams map_breakdown
#' @param ... additional parameters passed to [`DALEX::predict_parts()`], such as
#'   `B`, the number of paths used to calculate SHAP values.
#' @param type the type of variable attributions. Only `"shap"` is implemented at the moment.
#'
#' @return A SpatRaster on the grid determined by `maxcell`, with one layer per
#'   predictor. Each layer uses the backend's average over the SHAP paths.
#'   A missing path contribution makes the corresponding average `NA`.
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
#' regr_psp_bd = map_shap(regr_exp, predictors_agg, maxcell = 100)
#' plot(regr_psp_bd)
map_shap = function(explainer, raster_obs, maxcell = 1000, ..., N = NULL, type = "shap"){
  if (terra::ncell(raster_obs) > 1.1 * maxcell) {
    raster_obs = terra::spatSample(raster_obs, maxcell, method = "regular",
                                   as.raster = TRUE, warn = FALSE)
  }
  x_df = as.data.frame(raster_obs, na.rm = FALSE)
  complete_rows = which(stats::complete.cases(x_df))
  if (length(complete_rows) > 0L) {
    check_prediction_target(explainer, x_df[complete_rows[1L], , drop = FALSE])
    explainer = sample_explainer_data(explainer, N)
  }
  result = x_df
  result[] = NA
  for (i in complete_rows) {
    pp = DALEX::predict_parts(explainer, new_observation = x_df[i, , drop = FALSE],
                              ..., N = NULL, type = type)
    if (!is.null(pp$B)) {
      # The backend marks the path averages with B = 0.
      pp = pp[pp$B == 0L, ]
    }
    result[i, ] = pp[match(names(result), pp$variable_name), "contribution"]
  }
  r_result = terra::rast(raster_obs, nlyrs = ncol(result))
  terra::values(r_result) = result
  names(r_result) = names(result)
  return(r_result)
}
