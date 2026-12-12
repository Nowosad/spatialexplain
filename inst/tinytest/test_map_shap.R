library(terra)
predictors_agg = rast(system.file("raster/predictors_agg.tif", package = "spatialexplain"))
data("regr_exp", package = "spatialexplain")
my_maxcell = 20

set.seed(2024-11-13)
regr_psp_shap = map_shap(regr_exp, predictors_agg, maxcell = my_maxcell, type = "shap")

# check dimensions
expect_equal(terra::nlyr(regr_psp_shap), 6)

# check values
expect_equivalent(terra::global(regr_psp_shap, "mean", na.rm = TRUE)[[1]][[6]],
                  -0.2943066, tolerance = 0.0001)

# Only the second cell encounters a missing prediction along a SHAP path.
background = data.frame(z = c(0, 1), x = c(0, 1))
predict_partial = function(model, newdata) {
  with(newdata, ifelse(x == 1 & z == 0, NA_real_, x + 2 * z))
}
explainer = DALEX::explain(predict_partial, data = background,
                           y = predict_partial(NULL, background),
                           predict_function = predict_partial, verbose = FALSE)
observations = data.frame(z = c(-1, 1), x = c(-1, 1))
raster = terra::rast(nrows = 1, ncols = 2, nlyrs = ncol(observations),
                     names = names(observations), vals = as.matrix(observations))

set.seed(1)
contributions = terra::values(map_shap(explainer, raster, B = 2))
expect_equal(contributions[1, ], c(z = -3, x = -1.5))
baseline = mean(predict_partial(NULL, background))
expect_equal(baseline + sum(contributions[1, ]), predict_partial(NULL, observations[1, ]))
expect_equal(contributions[2, ], c(z = NA_real_, x = NA_real_))
