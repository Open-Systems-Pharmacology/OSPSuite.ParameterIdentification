# Maximum likelihood against least squares and against the normal density

# The negative log-likelihood of residuals with one standard deviation,
# estimated from them
pooledNegLogLikelihood <- function(residuals) {
  sigma <- sqrt(mean(residuals^2))
  -sum(stats::dnorm(residuals, mean = 0, sd = sigma, log = TRUE))
}

test_that("the mle cost is the normal likelihood at the estimated standard deviation", {
  task <- testPiTask()
  task$configuration$objectiveType <- "mle"
  cost <- taskObjective(task)$evaluate(currStartValues(task))
  expect_equal(
    cost$modelCost,
    pooledNegLogLikelihood(cost$residualDetails$rawResiduals)
  )
})

test_that("mle estimates one standard deviation for all output mappings", {
  task <- testTwoSimulationsTask()
  # Twice the observed values, so that the residuals of the mappings differ
  task$outputMappings[[2]]$setDataTransformations(yFactors = 2)
  task$configuration$objectiveType <- "mle"
  cost <- taskObjective(task)$evaluate(currStartValues(task))
  residuals <- cost$residualDetails$rawResiduals
  expect_equal(cost$modelCost, pooledNegLogLikelihood(residuals))
  perMapping <- tapply(
    residuals,
    cost$residualDetails$index,
    pooledNegLogLikelihood
  )
  expect_false(isTRUE(all.equal(cost$modelCost, sum(perMapping))))
})

test_that("mle with error weighting is the normal likelihood at the measured standard deviations", {
  # Values 10 / 5 / 1 µmol/l with their SDs in µmol/l
  standardDeviations <- c(0.5, 0.25, 0.1)
  mapping <- transformedLloqMapping(
    c(study = 0),
    lloq = NA,
    yErrorValues = standardDeviations
  )
  mapping$scaling <- "lin"
  task <- ParameterIdentification$new(
    simulations = testSimulation(),
    parameters = testParameters(testSimulation()),
    outputMappings = mapping
  )
  task$configuration$objectiveFunctionOptions <- list(
    residualWeightingMethod = "error"
  )
  values <- currStartValues(task)
  lsqCosts <- lapply(list(values, values + 0.5), taskObjective(task)$evaluate)
  task$configuration$objectiveType <- "mle"
  mleCosts <- lapply(list(values, values + 0.5), taskObjective(task)$evaluate)

  details <- mleCosts[[1]]$residualDetails
  expect_equal(
    mleCosts[[1]]$modelCost,
    -sum(stats::dnorm(
      details$yObserved,
      mean = details$ySimulated,
      sd = standardDeviations,
      log = TRUE
    ))
  )
  # The likelihood ranks parameter values as the weighted least squares do
  weightedSSR <- function(cost) cost$costVariables$weightedSSR
  expect_equal(
    mleCosts[[2]]$modelCost - mleCosts[[1]]$modelCost,
    (weightedSSR(lsqCosts[[2]]) - weightedSSR(lsqCosts[[1]])) / 2
  )
})

test_that("run() under mle finds the least-squares estimate with one standard deviation", {
  fit <- function(objectiveType) {
    task <- testPiTask()
    task$configuration$objectiveType <- objectiveType
    task$configuration$autoEstimateCI <- FALSE
    task$configuration$algorithmOptions <- list(xtol_rel = 1e-6, maxeval = 60)
    result <- task$run()$toList()
    list(task = task, result = result)
  }
  lsq <- fit("lsq")
  mle <- fit("mle")
  expect_identical(mle$result$costDetails$objectiveType, "mle")
  expect_identical(lsq$result$costDetails$objectiveType, "lsq")
  expect_equal(
    mle$result$objectiveValue,
    pooledNegLogLikelihood(mle$result$costDetails$residualDetails$rawResiduals)
  )
  expect_false(isTRUE(all.equal(
    mle$result$objectiveValue,
    lsq$result$objectiveValue
  )))
  expect_equal(
    unname(mle$result$finalParameters),
    unname(lsq$result$finalParameters),
    tolerance = 1e-3
  )
  # Each estimate is as good as the other under the likelihood
  expect_equal(
    taskObjective(mle$task)$evaluate(lsq$result$finalParameters)$modelCost,
    mle$result$objectiveValue,
    tolerance = 1e-6
  )
})

# The profile-likelihood intervals use a least-squares threshold

test_that("run() under mle stops for the PL intervals before the fit", {
  task <- testPiTask()
  task$configuration$objectiveType <- "mle"
  task$configuration$ciMethod <- "PL"
  expect_snapshot(task$run(), error = TRUE)
  expect_null(task$.__enclos_env__$private$.lastOptimResult)
})

test_that("estimateCI() under mle stops for the PL intervals", {
  task <- testPiTask()
  task$configuration$objectiveType <- "mle"
  task$configuration$autoEstimateCI <- FALSE
  task$configuration$algorithmOptions <- list(maxeval = 2)
  suppressMessages(task$run())
  task$configuration$ciMethod <- "PL"
  expect_snapshot(task$estimateCI(), error = TRUE)
})

test_that("run() under mle estimates the Hessian intervals of least squares", {
  hessianFit <- function(objectiveType) {
    task <- testPiTask()
    task$configuration$objectiveType <- objectiveType
    # The default step is too coarse for the logarithm in the likelihood
    task$configuration$ciOptions <- list(d = 0.01)
    suppressMessages(task$run())
  }
  lsq <- hessianFit("lsq")
  mle <- hessianFit("mle")
  # The two fits stop at slightly different estimates
  expect_equal(mle$toDataFrame()$sd, lsq$toDataFrame()$sd, tolerance = 2e-2)
  expect_equal(
    mle$toDataFrame()[c("lowerCI", "upperCI")],
    lsq$toDataFrame()[c("lowerCI", "upperCI")],
    tolerance = 2e-2
  )
})

test_that("run() under mle estimates the bootstrap intervals of least squares", {
  bootstrapFit <- function(objectiveType) {
    mapping <- PIOutputMapping$new(quantity = testQuantity())
    mapping$addObservedDataSets(syntheticObservedData())
    task <- ParameterIdentification$new(
      simulations = testSimulation(),
      parameters = testParameters(),
      outputMappings = mapping,
      configuration = bootstrapPiConfiguration(iter = 40)
    )
    task$configuration$objectiveType <- objectiveType
    suppressMessages(task$run()$toList())
  }
  mle <- bootstrapFit("mle")
  lsq <- bootstrapFit("lsq")
  expect_identical(mle$costDetails$objectiveType, "mle")
  expect_null(mle$ciError)
  expect_gt(mle$sd, 0)
  # The replicates have the same estimates under both objectives
  expect_equal(mle$sd, lsq$sd, tolerance = 1e-2)
  expect_equal(mle$lowerCI, lsq$lowerCI, tolerance = 1e-2)
  expect_equal(mle$upperCI, lsq$upperCI, tolerance = 1e-2)
})
