test_that("PIConfiguration object is correctly created", {
  piConfiguration <- PIConfiguration$new()
  expect_s3_class(piConfiguration, "PIConfiguration")
})

test_that("PIConfiguration instance prints without errors", {
  piConfiguration <- PIConfiguration$new()
  expect_snapshot(print(piConfiguration))
})

test_that("Initialization sets default values correctly", {
  piConfiguration <- PIConfiguration$new()
  # expect_false(piConfiguration$simulateSteadyState)
  # expect_equal(piConfiguration$steadyStateTime, 1000)
  expect_false(piConfiguration$printEvaluationFeedback)
  expect_equal(piConfiguration$objectiveType, "lsq")
  expect_equal(
    piConfiguration$objectiveFunctionOptions$residualWeightingMethod,
    "none"
  )
  expect_equal(
    piConfiguration$objectiveFunctionOptions$robustMethod,
    "none"
  )
  expect_equal(piConfiguration$algorithm, "BOBYQA")
})

# test_that("simulateSteadyState can be set and retrieved correctly", {
#   piConfiguration <- PIConfiguration$new()
#   piConfiguration$simulateSteadyState <- TRUE
#   expect_true(piConfiguration$simulateSteadyState)
#   piConfiguration$simulateSteadyState <- FALSE
#   expect_false(piConfiguration$simulateSteadyState)
# })
#
# test_that("steadyStateTime can be set and retrieved correctly", {
#   piConfiguration <- PIConfiguration$new()
#   piConfiguration$steadyStateTime <- 500
#   expect_equal(piConfiguration$steadyStateTime, 500)
#   expect_error(
#     piConfiguration$steadyStateTime <- -1,
#     "steadyStateTime must be a positive numerical value, but the value is "
#   )
# })

test_that("printEvaluationFeedback can be set and retrieved correctly", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$printEvaluationFeedback <- TRUE
  expect_true(piConfiguration$printEvaluationFeedback)
  piConfiguration$printEvaluationFeedback <- FALSE
  expect_false(piConfiguration$printEvaluationFeedback)
})

test_that("autoEstimateCI can be set and retrieved correctly", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$autoEstimateCI <- FALSE
  expect_false(piConfiguration$autoEstimateCI)
  piConfiguration$autoEstimateCI <- TRUE
  expect_true(piConfiguration$autoEstimateCI)
})

test_that("objectiveFunctionOptions can be set and retrieved correctly", {
  piConfiguration <- PIConfiguration$new()
  expect_silent(
    piConfiguration$objectiveFunctionOptions <- list(
      residualWeightingMethod = "error",
      robustMethod = "huber",
      scaleVar = TRUE
    )
  )
  expect_equal(
    piConfiguration$objectiveFunctionOptions$residualWeightingMethod,
    "error"
  )
  expect_equal(
    piConfiguration$objectiveFunctionOptions$robustMethod,
    "huber"
  )
  expect_true(piConfiguration$objectiveFunctionOptions$scaleVar)
})

test_that("algorithm can be set and retrieved correctly", {
  piConfiguration <- PIConfiguration$new()
  validAlgorithm <- "HJKB"
  piConfiguration$algorithm <- validAlgorithm
  expect_equal(piConfiguration$algorithm, validAlgorithm)
  expect_error(piConfiguration$algorithm <- "invalidAlgorithm")
})


# objectiveFunctionOptions validation

test_that("objectiveFunctionOptions single-field assignment is validated", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$objectiveFunctionOptions$residualWeightingMethod <- "error"

  expect_equal(
    piConfiguration$objectiveFunctionOptions$residualWeightingMethod,
    "error"
  )
  expect_equal(
    piConfiguration$objectiveFunctionOptions$scaleVar,
    FALSE
  )
})

test_that("objectiveType accepts mle and rejects other values", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$objectiveType <- "mle"
  expect_identical(piConfiguration$objectiveType, "mle")
  expect_snapshot(
    piConfiguration$objectiveType <- "nll",
    error = TRUE,
    transform = scrubCallerName
  )
  expect_identical(piConfiguration$objectiveType, "mle")
})

test_that("mle rejects robust weighting, whichever field is set second", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$objectiveFunctionOptions <- list(robustMethod = "huber")
  expect_snapshot(piConfiguration$objectiveType <- "mle", error = TRUE)
  expect_identical(piConfiguration$objectiveType, "lsq")
  piConfiguration$objectiveFunctionOptions <- list(robustMethod = "none")
  piConfiguration$objectiveType <- "mle"
  expect_snapshot(
    piConfiguration$objectiveFunctionOptions <- list(robustMethod = "bisquare"),
    error = TRUE
  )
  expect_identical(
    piConfiguration$objectiveFunctionOptions$robustMethod,
    "none"
  )
})

test_that("mle rejects scaleVar with error weighting, whichever field is set second", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$objectiveFunctionOptions <- list(
    scaleVar = TRUE,
    residualWeightingMethod = "error"
  )
  expect_snapshot(piConfiguration$objectiveType <- "mle", error = TRUE)
  # With an estimated standard deviation the scale factor is allowed
  piConfiguration$objectiveFunctionOptions <- list(
    residualWeightingMethod = "none"
  )
  piConfiguration$objectiveType <- "mle"
  expect_true(piConfiguration$objectiveFunctionOptions$scaleVar)
  expect_snapshot(
    piConfiguration$objectiveFunctionOptions <- list(
      residualWeightingMethod = "error"
    ),
    error = TRUE
  )
  piConfiguration$objectiveFunctionOptions <- list(scaleVar = FALSE)
  piConfiguration$objectiveFunctionOptions <- list(
    residualWeightingMethod = "error"
  )
  expect_snapshot(
    piConfiguration$objectiveFunctionOptions <- list(scaleVar = TRUE),
    error = TRUE
  )
})

test_that("objectiveFunctionOptions rejects removed weighting methods std and mean", {
  piConfiguration <- PIConfiguration$new()
  expect_error(
    piConfiguration$objectiveFunctionOptions$residualWeightingMethod <- "std",
    regexp = "residualWeightingMethod"
  )
  expect_error(
    piConfiguration$objectiveFunctionOptions$residualWeightingMethod <- "mean",
    regexp = "residualWeightingMethod"
  )
})

test_that("objectiveFunctionOptions rejects invalid scaleVar", {
  piConfiguration <- PIConfiguration$new()
  expect_snapshot(
    piConfiguration$objectiveFunctionOptions$scaleVar <- "yes",
    error = TRUE,
    transform = scrubCallerName
  )
})

test_that("objectiveFunctionType stops with an error naming objectiveType", {
  piConfiguration <- PIConfiguration$new()
  expect_snapshot(
    piConfiguration$objectiveFunctionOptions$objectiveFunctionType <- "m3",
    error = TRUE
  )
  expect_snapshot(
    piConfiguration$objectiveFunctionOptions <- list(
      objectiveFunctionType = "lsq"
    ),
    error = TRUE
  )
  expect_null(piConfiguration$objectiveFunctionOptions$objectiveFunctionType)
  expect_null(piConfiguration$modelCostField)
})

test_that("objectiveFunctionOptions partial list merges with current settings", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$objectiveFunctionOptions <- list(scaleVar = TRUE)

  expect_true(piConfiguration$objectiveFunctionOptions$scaleVar)
  expect_equal(
    piConfiguration$objectiveFunctionOptions$residualWeightingMethod,
    "none"
  )
})

test_that("objectiveFunctionOptions warns and ignores unknown keys", {
  piConfiguration <- PIConfiguration$new()

  expect_warning(
    piConfiguration$objectiveFunctionOptions <- list(unknownKey = "x"),
    messages$warningUnknownOptions("unknownKey", "objectiveFunctionOptions"),
    fixed = TRUE
  )
  expect_false(
    "unknownKey" %in% names(piConfiguration$objectiveFunctionOptions)
  )
  # A key that only starts with objectiveFunctionType is unknown as well
  expect_warning(
    piConfiguration$objectiveFunctionOptions <- list(
      objectiveFunctionTypes = "m3"
    ),
    messages$warningUnknownOptions(
      "objectiveFunctionTypes",
      "objectiveFunctionOptions"
    ),
    fixed = TRUE
  )
})


# algorithmOptions validation

test_that("algorithmOptions NULL when not set", {
  piConfiguration <- PIConfiguration$new()
  expect_null(piConfiguration$algorithmOptions)
})

test_that("algorithmOptions single-field assignment works", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$algorithmOptions$maxeval <- 500L
  expect_equal(piConfiguration$algorithmOptions$maxeval, 500L)
})

test_that("algorithmOptions warns and ignores unknown keys", {
  piConfiguration <- PIConfiguration$new()
  expect_warning(
    piConfiguration$algorithmOptions <- list(unknownKey = 1),
    regexp = messages$warningUnknownOptions("unknownKey", "algorithmOptions"),
    fixed = TRUE
  )
  expect_null(piConfiguration$algorithmOptions)
})

test_that("algorithmOptions partial list accumulates overrides", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$algorithmOptions <- list(maxeval = 500L)
  piConfiguration$algorithmOptions <- list(xtol_rel = 1e-4)

  expect_equal(piConfiguration$algorithmOptions$maxeval, 500L)
  expect_equal(piConfiguration$algorithmOptions$xtol_rel, 1e-4)
  expect_named(
    piConfiguration$algorithmOptions,
    c("maxeval", "xtol_rel"),
    ignore.order = TRUE
  )
})

test_that("algorithmOptions reset to NULL clears overrides", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$algorithmOptions$maxeval <- 500L
  piConfiguration$algorithmOptions <- NULL
  expect_null(piConfiguration$algorithmOptions)
})

test_that("changing algorithm resets algorithmOptions with message", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$algorithmOptions$maxeval <- 500L

  expect_message(
    piConfiguration$algorithm <- "HJKB",
    messages$messageOptionsReset(
      "algorithm",
      "BOBYQA",
      "HJKB",
      "algorithmOptions"
    ),
    fixed = TRUE
  )
  expect_null(piConfiguration$algorithmOptions)
  piConfiguration$algorithmOptions <- list(tol = 1e-5) # HJKB-specific key
  expect_equal(piConfiguration$algorithmOptions$tol, 1e-5)
})

test_that("changing algorithm does not message when options are default", {
  piConfiguration <- PIConfiguration$new()
  expect_no_message(piConfiguration$algorithm <- "HJKB")
})

test_that("algorithmOptions rejects previous algorithm's keys after switch", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$algorithm <- "HJKB"
  expect_warning(
    piConfiguration$algorithmOptions <- list(maxeval = 500L),
    regexp = messages$warningUnknownOptions("maxeval", "algorithmOptions"),
    fixed = TRUE
  )
  expect_null(piConfiguration$algorithmOptions)
})


# ciOptions validation

test_that("ciOptions getter returns NULL when not set", {
  piConfiguration <- PIConfiguration$new()
  expect_null(piConfiguration$ciOptions)
})

test_that("ciOptions single-field assignment is validated", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$ciOptions$confLevel <- 0.9
  expect_equal(piConfiguration$ciOptions$confLevel, 0.9)
})

test_that("ciOptions rejects invalid values", {
  piConfiguration <- PIConfiguration$new()
  expect_error(piConfiguration$ciOptions$confLevel <- 1.5, regexp = "confLevel")
  expect_error(piConfiguration$ciOptions <- list(r = 1L), regexp = "r")
  expect_error(piConfiguration$ciOptions <- list(d = 0), regexp = "d")
})

test_that("ciOptions warns and ignores unknown keys", {
  piConfiguration <- PIConfiguration$new()
  expect_warning(
    piConfiguration$ciOptions <- list(unknownKey = 1),
    messages$warningUnknownOptions("unknownKey", "ciOptions"),
    fixed = TRUE
  )
  expect_false("unknownKey" %in% names(piConfiguration$ciOptions))
})

test_that("ciOptions reset to NULL clears overrides", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$ciOptions$confLevel <- 0.9
  piConfiguration$ciOptions <- NULL
  expect_null(piConfiguration$ciOptions)
})

test_that("changing ciMethod resets ciOptions with message", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$ciOptions$confLevel <- 0.9
  expect_message(
    piConfiguration$ciMethod <- "PL",
    messages$messageOptionsReset("ciMethod", "hessian", "PL", "ciOptions"),
    fixed = TRUE
  )
  expect_null(piConfiguration$ciOptions)
})

test_that("changing ciMethod does not message when options are default", {
  piConfiguration <- PIConfiguration$new()
  expect_no_message(piConfiguration$ciMethod <- "PL")
})

test_that("ciOptions PL: maxIter validated and epsilon allows NULL and vector", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$ciMethod <- "PL"
  piConfiguration$ciOptions <- list(maxIter = 200L)
  expect_equal(piConfiguration$ciOptions$maxIter, 200L)
  expect_error(
    piConfiguration$ciOptions <- list(maxIter = 0L),
    regexp = messages$errorOptionValidationFailed(),
    fixed = TRUE
  )
  piConfiguration$ciOptions <- list(epsilon = NULL)
  expect_null(piConfiguration$ciOptions$epsilon)
  piConfiguration$ciOptions <- list(epsilon = c(1e-4, 1e-5))
  expect_equal(piConfiguration$ciOptions$epsilon, c(1e-4, 1e-5))
})

test_that("ciOptions bootstrap: nBootstrap validated and seed allows NULL", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$ciMethod <- "bootstrap"
  piConfiguration$ciOptions <- list(nBootstrap = 500L)
  expect_equal(piConfiguration$ciOptions$nBootstrap, 500L)
  expect_error(
    piConfiguration$ciOptions <- list(nBootstrap = 0L),
    regexp = "nBootstrap"
  )
  piConfiguration$ciOptions <- list(seed = 42L)
  expect_equal(piConfiguration$ciOptions$seed, 42L)
  piConfiguration$ciOptions <- list(seed = NULL)
  expect_null(piConfiguration$ciOptions$seed)
})


# BLQ configuration fields

test_that("blqRemove and blqMethod have expected defaults", {
  piConfiguration <- PIConfiguration$new()
  expect_equal(piConfiguration$blqRemove, "none")
  expect_equal(piConfiguration$blqMethod, "lloqHalf")
})

test_that("blqRemove accepts valid modes and rejects invalid ones", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$blqRemove <- "always"
  expect_equal(piConfiguration$blqRemove, "always")
  piConfiguration$blqRemove <- "trailingSingle"
  expect_equal(piConfiguration$blqRemove, "trailingSingle")
  expect_snapshot(piConfiguration$blqRemove <- "sometimes", error = TRUE)
})

test_that("blqRemove and blqMethod reject more than one value", {
  piConfiguration <- PIConfiguration$new()
  expect_snapshot(
    piConfiguration$blqRemove <- c("none", "always"),
    error = TRUE,
    transform = scrubCallerName
  )
  expect_snapshot(
    piConfiguration$blqMethod <- c("m3", "none"),
    error = TRUE,
    transform = scrubCallerName
  )
  expect_equal(piConfiguration$blqRemove, "none")
  expect_equal(piConfiguration$blqMethod, "lloqHalf")
})

test_that("blqMethod accepts all four methods and rejects invalid ones", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$objectiveType <- "mle"
  for (method in c("none", "lloq", "lloqHalf", "m3")) {
    piConfiguration$blqMethod <- method
    expect_equal(piConfiguration$blqMethod, method)
  }
  expect_snapshot(piConfiguration$blqMethod <- "censored", error = TRUE)
})

test_that("blqOptions defaults to a coefficient of variation of 0.2", {
  piConfiguration <- PIConfiguration$new()
  expect_equal(piConfiguration$blqOptions, list(cv = 0.2))
})

test_that("blqOptions sets cv by list and by field", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$blqOptions <- list(cv = 0.3)
  expect_equal(piConfiguration$blqOptions$cv, 0.3)
  piConfiguration$blqOptions$cv <- 1
  expect_equal(piConfiguration$blqOptions$cv, 1)
})

test_that("blqOptions rejects a cv outside (0, 1]", {
  piConfiguration <- PIConfiguration$new()
  expect_snapshot(
    piConfiguration$blqOptions$cv <- 0,
    error = TRUE,
    transform = scrubCallerName
  )
  expect_snapshot(
    piConfiguration$blqOptions$cv <- 1.5,
    error = TRUE,
    transform = scrubCallerName
  )
  expect_equal(piConfiguration$blqOptions$cv, 0.2)
})

test_that("objectiveFunctionOptions stops on the removed keys linScaleCV and logScaleSD", {
  piConfiguration <- PIConfiguration$new()
  expect_snapshot(
    piConfiguration$objectiveFunctionOptions$logScaleSD <- 0.1,
    error = TRUE
  )
  expect_snapshot(
    piConfiguration$objectiveFunctionOptions <- list(linScaleCV = 0.2),
    error = TRUE
  )
})

test_that("blqOptions warns and ignores unknown keys", {
  piConfiguration <- PIConfiguration$new()
  expect_snapshot(piConfiguration$blqOptions <- list(unknownKey = "x"))
  expect_false("unknownKey" %in% names(piConfiguration$blqOptions))
})

test_that("blqOptions and objectiveFunctionOptions stop on elements without a name", {
  piConfiguration <- PIConfiguration$new()
  expect_snapshot(piConfiguration$blqOptions <- list(0.3), error = TRUE)
  expect_snapshot(
    piConfiguration$objectiveFunctionOptions <- list(scaleVar = TRUE, "huber"),
    error = TRUE
  )
  expect_equal(piConfiguration$blqOptions, list(cv = 0.2))
  expect_false(piConfiguration$objectiveFunctionOptions$scaleVar)
})

test_that("blqRemove always and blqMethod m3 are rejected in either order", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$objectiveType <- "mle"
  piConfiguration$blqRemove <- "always"
  expect_snapshot(piConfiguration$blqMethod <- "m3", error = TRUE)
  expect_equal(piConfiguration$blqMethod, "lloqHalf")

  piConfiguration <- PIConfiguration$new()
  piConfiguration$objectiveType <- "mle"
  piConfiguration$blqMethod <- "m3"
  expect_snapshot(piConfiguration$blqRemove <- "always", error = TRUE)
  expect_equal(piConfiguration$blqRemove, "none")
})

test_that("blqMethod m3 needs objectiveType mle in either order", {
  piConfiguration <- PIConfiguration$new()
  expect_snapshot(piConfiguration$blqMethod <- "m3", error = TRUE)
  expect_identical(piConfiguration$blqMethod, "lloqHalf")

  piConfiguration$objectiveType <- "mle"
  piConfiguration$blqMethod <- "m3"
  expect_snapshot(piConfiguration$objectiveType <- "lsq", error = TRUE)
  expect_identical(piConfiguration$objectiveType, "mle")

  piConfiguration$blqMethod <- "none"
  piConfiguration$objectiveType <- "lsq"
  expect_identical(piConfiguration$objectiveType, "lsq")
})

test_that("blqRemove trailingSingle is allowed with blqMethod m3", {
  piConfiguration <- PIConfiguration$new()
  piConfiguration$objectiveType <- "mle"
  piConfiguration$blqMethod <- "m3"
  expect_silent(piConfiguration$blqRemove <- "trailingSingle")
  expect_equal(piConfiguration$blqRemove, "trailingSingle")
})
