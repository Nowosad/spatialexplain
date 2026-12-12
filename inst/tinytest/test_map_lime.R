library(terra)
predictors_agg = rast(system.file("raster/predictors_agg.tif", package = "spatialexplain"))
data("regr_exp", package = "spatialexplain")
my_maxcell = 20

regr_pss_lime1 = map_lime(regr_exp, predictors_agg, maxcell = my_maxcell)
# regr_pss_lime2 = map_lime(regr_exp, predictors_agg, maxcell = my_maxcell, type = "iml")
# regr_pss_lime3 = map_lime(regr_exp, predictors_agg, maxcell = my_maxcell, type = "lime")

# check dimensions
# expect_equal(terra::ncell(regr_pss_lime1), terra::ncell(regr_pss_lime2))
expect_equal(terra::nlyr(regr_pss_lime1), 8)
# expect_equal(terra::nlyr(regr_pss_lime2), 6)

# check values
expect_equivalent(terra::global(regr_pss_lime1, "mean", na.rm = TRUE)[[1]][[1]],
                  15.10157, tolerance = 0.0001)
expect_equivalent(terra::global(regr_pss_lime1, "mean", na.rm = TRUE)[[1]][[8]],
                  -0.7605135, tolerance = 0.0001)
# expect_equivalent(terra::global(regr_pss_lime2, "mean", na.rm = TRUE)[[1]][[6]],
#                   4.259218, tolerance = 0.0001)

# check invalid backend
expect_error(map_lime(regr_exp, predictors_agg, maxcell = my_maxcell, type = "unsupported"),
             "type must be one of")

# The model is flat along each predictor at (0, 0), so only (10, 10) gets a surrogate.
background = expand.grid(x = 0:20, z = 0:20)
predict_product = function(model, newdata) newdata$x * newdata$z
product_exp = DALEX::explain(predict_product, data = background,
                             y = with(background, x * z),
                             predict_function = predict_product, verbose = FALSE)
cells = terra::rast(nrows = 1, ncols = 2, nlyrs = 2, names = names(background),
                    vals = cbind(c(0, 10), c(0, 10)))
product_lime = terra::values(map_lime(product_exp, cells))
expect_true(all(is.na(product_lime[1, ])))
expect_true(all(is.finite(product_lime[2, ])))

# check classification model
# data("clas_exp", package = "spatialexplain")
# clas_pss_lime1 = map_lime(clas_exp, predictors_agg, maxcell = my_maxcell, type = "iml")
# expect_equal(terra::nlyr(clas_pss_lime1), 7)
