#' Predict break down
#'
#' This function calculates the attributions of the model
#' (Break Down explanations) for each observation in the raster.
#' Break Down starts from the mean prediction over the reference data.
#' Predictor contributions explain the difference between this baseline and
#' the prediction for each cell.
#' See the documentation of the [`DALEX::predict_parts()`] function for more details.
#'
#' @param explainer a model prepared with [`DALEX::explain()`]. Its
#'   `predict_function` must return one numeric prediction per observation.
#'   For classification, select the probability of the class to explain.
#' @param raster_obs a SpatRaster object with the observations to be explained (predictors used in the model)
#' @param maxcell approximate target number of cells, by default 1000.
#'   If the input has more than 110% of this target, a regular sample is placed
#'   on a coarser grid with the same extent. Use `maxcell = Inf` to keep the input grid.
#' @param ... other parameters that will be passed to [`iBreakDown::break_down()`]
#' @param N maximum number of background observations. A single sample is shared
#'   across cells. By default `NULL` uses all observations.
#' @param type the type of variable attributions. Either `break_down` or
#'   `break_down_interactions`. With one predictor, both use ordinary Break Down.
#'
#' @return A SpatRaster on the grid determined by `maxcell`. For `break_down`
#'   there is an intercept layer and one layer per predictor.
#'   For `break_down_interactions`, layers represent the intercept and terms
#'   selected in at least one cell. A term absent from a cell has value `NA`.
#'   With no complete cells, the result has all-`NA` intercept and predictor layers.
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
#' regr_psp_bd = map_breakdown(regr_exp, predictors_agg, maxcell = 100)
#' plot(regr_psp_bd)
map_breakdown = function(explainer, raster_obs, maxcell = 1000, ...,
                                 N = NULL, type = "break_down"){
  if (terra::ncell(raster_obs) > 1.1 * maxcell) {
    raster_obs = terra::spatSample(raster_obs, maxcell, method = "regular",
                                   as.raster = TRUE, warn = FALSE)
  }
  x_df = as.data.frame(raster_obs, na.rm = FALSE)
  if (type == "break_down_interactions" && ncol(x_df) == 1L) {
    type = "break_down"
  }
  complete_rows = which(stats::complete.cases(x_df))
  if (length(complete_rows) > 0L) {
    check_prediction_target(explainer, x_df[complete_rows[1L], , drop = FALSE])
    explainer = sample_explainer_data(explainer, N)
  }
  if (type %in% c("break_down")) {
    result = cbind(intercept = NA, x_df)
    result[] = NA
  } else if (type == "break_down_interactions"){
    # iBreakDown's interaction method needs a vector of predictions.
    predict_function = explainer$predict_function
    explainer$predict_function = function(model, newdata) {
      as.numeric(unlist(predict_function(model, newdata), use.names = FALSE))
    }
    var_names = names(x_df)
    # Use raster layer order to name the same interaction consistently across cells.
    normalize_interaction = function(x, vars) {
      vapply(x, function(name) {
        parts = strsplit(name, ":", fixed = TRUE)[[1]]
        if (length(parts) != 2 || !all(parts %in% vars)) return(name)
        parts = parts[order(match(parts, vars))]
        paste(parts, collapse = ":")
      }, character(1))
    }
    result_list = vector("list", nrow(x_df))
  }
  for (i in complete_rows) {
    pp = DALEX::predict_parts(explainer, new_observation = x_df[i, , drop = FALSE],
                              ..., N = NULL, type = type)
    pp_df = data.frame(contribution = pp$contribution,
                       variable_name = pp$variable_name,
                       label = pp$label)
    if (type == "break_down_interactions") {
      pp_df = pp_df[!is.na(pp_df$variable_name) & nzchar(pp_df$variable_name), ]
      pp_df$variable_name = normalize_interaction(pp_df$variable_name, var_names)
    }
    pp_df = stats::reshape(pp_df, idvar = "label", timevar = "variable_name", direction = "wide")
    pp_df$label = NULL
    names(pp_df) = sub("^contribution\\.", "", names(pp_df))
    if (type == "break_down_interactions") {
      result_list[[i]] = unlist(pp_df[1, , drop = FALSE])
    } else {
      result[i, ] = pp_df[, names(result)]
    }
  }
  if (type == "break_down_interactions") {
    result_names = sort(unique(unlist(lapply(result_list, names))))
    if (length(result_names) == 0L) {
      result_names = c("intercept", var_names)
    }
    result = matrix(NA_real_, nrow = nrow(x_df), ncol = length(result_names),
                    dimnames = list(NULL, result_names))
    for (i in complete_rows) {
      contributions = result_list[[i]]
      result[i, names(contributions)] = contributions
    }
  }
  r_result = terra::rast(raster_obs, nlyrs = ncol(result))
  terra::values(r_result) = result
  names(r_result) = colnames(result)
  return(r_result)
}
