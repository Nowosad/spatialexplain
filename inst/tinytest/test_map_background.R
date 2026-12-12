maximum = 20
background = expand.grid(contribution_rate = 0:maximum, label = 0:maximum)
response = with(background, 2 * contribution_rate + 3 * label)
model = stats::lm(response ~ contribution_rate + label, data = background)
explainer = DALEX::explain(model, data = background, y = response, verbose = FALSE)
raster = terra::rast(nrows = 1, ncols = 2, nlyrs = 2,
                     names = names(background),
                     vals = matrix(maximum, nrow = 2, ncol = 2))

# Each method should use the same reference sample for both identical cells.
set.seed(9)
reference = background[sample.int(nrow(background), 3), ]
expected = c(2, 3) * (maximum - colMeans(reference))

set.seed(9)
breakdown = terra::values(map_breakdown(explainer, raster, N = 3))
expect_equal(colnames(breakdown), c("intercept", names(background)))
expect_equal(unname(breakdown[1, ]), c(5 * maximum - sum(expected), unname(expected)))
expect_equal(breakdown[1, ], breakdown[2, ])

set.seed(9)
shap = terra::values(map_shap(explainer, raster, N = 3, B = 2))
expect_equal(shap[1, ], expected)
expect_equal(shap[1, ], shap[2, ])

set.seed(9)
oscillations = terra::values(map_oscillations(explainer, raster, N = 3,
                                             type = "oscillations_emp"))
expect_equal(oscillations[1, ], expected)
expect_equal(oscillations[1, ], oscillations[2, ])

lime = map_lime(explainer, raster)
expect_equal(names(lime), c("model_mean", "intercept", names(background)))
expect_true(all(is.finite(terra::values(lime)[, names(background)])))
