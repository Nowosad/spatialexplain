library(terra)
predictors_agg = rast(system.file("raster/predictors_agg.tif", package = "spatialexplain"))
data("regr_exp", package = "spatialexplain")
my_maxcell = 20

regr_psp_bd = map_breakdown(regr_exp, predictors_agg, maxcell = my_maxcell)

# check dimensions
expect_equal(terra::nlyr(regr_psp_bd), 7)

# check values
expect_equivalent(terra::global(regr_psp_bd, "mean", na.rm = TRUE)[[1]][[1]],
                  15.10157, tolerance = 0.0001)

# check break_down_interactions
regr_psp_bd_int = map_breakdown(regr_exp, predictors_agg, maxcell = my_maxcell,
                                type = "break_down_interactions")
expect_true(inherits(regr_psp_bd_int, "SpatRaster"))
expect_true(terra::nlyr(regr_psp_bd_int) >= 1)
expect_true(all(nzchar(names(regr_psp_bd_int))))

# Test a known interaction, a pair absent from another cell, and a masked cell.
background = expand.grid(x = -1:1, z = -1:1)
background$y = with(background, x * z + z / 4)
interaction_model = stats::lm(y ~ x * z, data = background)
interaction_exp = DALEX::explain(interaction_model, data = background[c("x", "z")],
                                 y = background$y, verbose = FALSE)
interaction_obs = terra::rast(nrows = 1, ncols = 3, nlyrs = 2,
                              names = c("x", "z"),
                              vals = cbind(c(1, 0, NA), c(1, 1, NA)))
interaction_map = map_breakdown(interaction_exp, interaction_obs,
                                type = "break_down_interactions")
expect_equal(names(interaction_map), c("intercept", "x", "x:z", "z"))
expect_equal(terra::values(interaction_map)[, "x:z"], c(1.25, NA_real_, NA_real_))
expect_true(all(is.na(terra::values(interaction_map)[3, ])))

terra::values(interaction_obs) = NA_real_
masked_map = map_breakdown(interaction_exp, interaction_obs,
                           type = "break_down_interactions")
expect_true(terra::compareGeom(masked_map, interaction_obs))
expect_equal(names(masked_map), c("intercept", "x", "z"))
expect_true(all(is.na(terra::values(masked_map))))

# check classification model
data("clas_exp", package = "spatialexplain")
clas_psp_bd = map_breakdown(clas_exp, predictors_agg, maxcell = my_maxcell)
expect_equal(terra::nlyr(clas_psp_bd), 7)
