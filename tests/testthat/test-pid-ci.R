# ParameterIdentification - confidence interval

resetTestFactories()

# Hessian CI Method

test_that("estimateCI() throws error if optimization has not been executed", {
  piTask <- testPiTask()

  expect_error(
    expect_message(
      ciResult <- piTask$estimateCI(),
      messages$errorMissingOptimizationResult(),
      fixed = TRUE
    )
  )
})

test_that("estimateCI() works as expected using Hessian", {
  piTask <- testPiTask()
  piTask$configuration$algorithmOptions <- list(maxeval = 200L)
  piTask$configuration$autoEstimateCI <- FALSE
  suppressMessages(piResult <- piTask$run())

  expect_no_error(
    expect_message(
      piResult <- piTask$estimateCI(),
      messages$ciMethod("hessian", piTask$parameters[[1]]$currValue, FALSE),
      fixed = TRUE
    )
  )

  expect_snapshot_value(
    piResult$toList()$ciDetails,
    style = "deparse",
    tolerance = 1e-3
  )
  expect_snapshot_value(
    piResult$toDataFrame(),
    style = "deparse",
    tolerance = 1e-3
  )
})

# A task with the Laskin data and a copy with 20% higher values on one mapping
replicateDataTask <- function(structure = NULL) {
  dataSet <- testObservedData()[[1]]
  replicate <- .copyDataSet(dataSet, yValues = 1.2 * dataSet$yValues)
  replicate$name <- "replicate"
  mapping <- PIOutputMapping$new(quantity = testQuantity())
  mapping$addObservedDataSets(list(dataSet, replicate))
  mapping$dataSetStructure <- structure
  ParameterIdentification$new(
    simulations = testSimulation(),
    parameters = testParameters(),
    outputMappings = mapping,
    configuration = lowIterPiConfiguration()
  )
}

test_that("run() warns about several data sets without a declared structure", {
  piTask <- replicateDataTask()
  expect_snapshot(piResult <- suppressMessages(piTask$run()))
})

test_that("run() checks the declared structure before the optimization", {
  piTask <- replicateDataTask("replicates")
  piTask$outputMappings[[1]]$addObservedDataSets(
    testObservedDataMultiple()$dataSet2
  )
  expect_snapshot(piTask$run(), error = TRUE)
  expect_equal(
    piTask$parameters[[1]]$currValue,
    piTask$parameters[[1]]$startValue
  )
})

test_that("estimateCI() follows the declared data set structure", {
  piTask <- replicateDataTask("independent")
  mapping <- piTask$outputMappings[[1]]
  piTask$configuration$autoEstimateCI <- FALSE
  # The fewest Richardson iterations, the relations below hold for any
  piTask$configuration$ciOptions <- list(r = 2L)
  suppressMessages(piTask$run())
  suppressMessages(pooled <- piTask$estimateCI()$toList())
  mapping$dataSetStructure <- "replicates"
  suppressMessages(replicates <- piTask$estimateCI()$toList())
  mapping$dataSetStructure <- "groups"
  suppressMessages(groups <- piTask$estimateCI()$toList())

  # Replicates use the residual variance of the means
  details <- pooled$costDetails$residualDetails
  nPar <- length(pooled$sd)
  meanResiduals <- tapply(details$weightedResiduals, details$x, mean)
  pooledVariance <- sum(details$weightedResiduals^2) / (nrow(details) - nPar)
  meanVariance <- 2 * sum(meanResiduals^2) / (length(meanResiduals) - nPar)
  expect_null(replicates$ciError)
  expect_equal(
    replicates$sd / pooled$sd,
    rep(sqrt(meanVariance / pooledVariance), nPar),
    tolerance = 1e-6
  )

  expect_null(groups$ciError)
  # The sandwich of one parameter and two groups, from the sums of the
  # scores per data set
  par <- piTask$parameters[[1]]$currValue
  objective <- taskObjective(piTask)
  slope <- numDeriv::jacobian(
    function(p) objective$evaluate(p)$residualDetails$weightedResiduals,
    x = par,
    method.args = list(r = 2)
  )[, 1]
  groupScores <- tapply(
    slope * details$weightedResiduals,
    details$dataSet,
    sum
  )
  expect_equal(
    groups$sd,
    sqrt(2 * sum(groupScores^2)) / (groups$ciDetails$hessian[1, 1] / 2),
    tolerance = 1e-6
  )

  # A structure that has become invalid after the fit stops the next call
  mapping$dataSetStructure <- "replicates"
  mapping$addObservedDataSets(testObservedDataMultiple()$dataSet2)
  expect_snapshot(piTask$estimateCI(), error = TRUE)
})

test_that("estimateCI() stops when the estimate fails to simulate", {
  piTask <- testPiTask()
  piTask$configuration <- lowIterPiConfiguration()
  piTask$configuration$autoEstimateCI <- FALSE
  suppressMessages(piTask$run())
  # Every simulation returns no results
  local_mocked_bindings(
    runSimulationBatches = function(simulationBatches, ...) {
      lapply(simulationBatches, function(batch) list())
    },
    .package = "ospsuite"
  )
  expect_error(
    suppressMessages(piTask$estimateCI()),
    class = "initialSimulationError"
  )
})

test_that("estimateCI() reports an error of the observed data before it simulates", {
  piTask <- testPiTask()
  piTask$configuration <- lowIterPiConfiguration()
  piTask$configuration$autoEstimateCI <- FALSE
  suppressMessages(piTask$run())
  mapping <- piTask$outputMappings[[1]]
  mapping$scaling <- "log"
  for (dataSet in mapping$observedDataSets) {
    dataSet$LLOQ <- 0
  }
  # Every simulation returns no results
  local_mocked_bindings(
    runSimulationBatches = function(simulationBatches, ...) {
      lapply(simulationBatches, function(batch) list())
    },
    .package = "ospsuite"
  )
  expect_snapshot(
    suppressWarnings(suppressMessages(piTask$estimateCI())),
    error = TRUE
  )
})

test_that("run() reads the observed data once when it estimates the CI", {
  piTask <- testPiTask()
  piTask$configuration <- lowIterPiConfiguration()
  expect_true(piTask$configuration$autoEstimateCI)
  observedDataReads <- localObservedDataReads()

  suppressMessages(piResult <- piTask$run())
  expect_false(is.null(piResult$toList()$ciDetails))
  expect_equal(observedDataReads$reads, 1)

  # A later call reads them again
  suppressMessages(piTask$estimateCI())
  expect_equal(observedDataReads$reads, 2)
})


# Bootstrap CI Method

weights <- rep(list(rep(2, 11)), 4) |>
  c(list(c(0, 1, 1, 2, 2, 1, 1, 1, 1, 1, 0.5))) |>
  setNames(names(syntheticObservedData()))

test_that("estimateCI() works with bootstrap and individual data", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity())
  outputMapping$addObservedDataSets(syntheticObservedData())
  outputMapping$setDataWeights(weights)

  piTask <- ParameterIdentification$new(
    simulations = testSimulation(),
    parameters = testParameters(),
    outputMappings = outputMapping,
    configuration = bootstrapPiConfiguration()
  )
  piTask$configuration$algorithmOptions <- list(maxeval = 200L)
  piTask$configuration$autoEstimateCI <- FALSE
  suppressMessages(piResult <- piTask$run())

  suppressMessages(
    expect_no_error(piResult <- piTask$estimateCI())
  )

  expect_snapshot_value(
    piResult$toDataFrame(),
    style = "deparse",
    tolerance = 1e-3
  )

  # Test initial OutputMapping weights are restored
  expect_equal(
    lapply(piTask$outputMappings, `[[`, "dataWeights"),
    list(weights)
  )
})

test_that("estimateCI() works with bootstrap and aggregated data", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity())
  outputMapping$addObservedDataSets(testObservedData())
  outputMapping$setSubjectCount(13)
  yValuesInitial <- outputMapping$observedDataSets[[1]]$yValues

  piTask <- ParameterIdentification$new(
    simulations = testSimulation(),
    parameters = testParameters(),
    outputMappings = outputMapping,
    configuration = bootstrapPiConfiguration()
  )
  piTask$configuration$algorithmOptions <- list(maxeval = 200L)
  piTask$configuration$autoEstimateCI <- FALSE
  suppressMessages(piResult <- piTask$run())

  suppressMessages(
    expect_no_error(piResult <- piTask$estimateCI())
  )

  expect_snapshot_value(
    piResult$toDataFrame(),
    style = "deparse",
    tolerance = 1e-3
  )

  # Test initial OutputMapping yValues are restored
  expect_equal(
    outputMapping$observedDataSets[[1]]$yValues,
    yValuesInitial
  )
})

test_that("bootstrap stops before the first replicate when aggregated data have no subject count", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity())
  outputMapping$addObservedDataSets(testObservedData())
  piTask <- ParameterIdentification$new(
    simulations = testSimulation(),
    parameters = testParameters(),
    outputMappings = outputMapping,
    configuration = bootstrapPiConfiguration()
  )
  piTask$configuration$autoEstimateCI <- FALSE
  suppressMessages(piTask$run())
  expect_snapshot(piTask$estimateCI(), error = TRUE)
})

test_that("run() with autoEstimateCI and bootstrap checks the subject counts before the optimization", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity())
  outputMapping$addObservedDataSets(testObservedData())
  piTask <- ParameterIdentification$new(
    simulations = testSimulation(),
    parameters = testParameters(),
    outputMappings = outputMapping,
    configuration = bootstrapPiConfiguration()
  )
  expect_snapshot(piTask$run(), error = TRUE)
  expect_equal(
    piTask$parameters[[1]]$currValue,
    piTask$parameters[[1]]$startValue
  )
})

test_that("run() that stops on a missing subject count keeps the previous fit", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity())
  outputMapping$addObservedDataSets(testObservedData())
  piTask <- ParameterIdentification$new(
    simulations = testSimulation(),
    parameters = testParameters(),
    outputMappings = outputMapping,
    configuration = bootstrapPiConfiguration()
  )
  piTask$configuration$autoEstimateCI <- FALSE
  suppressMessages(piTask$run())
  piTask$configuration$autoEstimateCI <- TRUE
  expect_snapshot(suppressMessages(piTask$run()), error = TRUE)
  suppressMessages(piTask$configuration$ciMethod <- "hessian")
  expect_no_error(suppressMessages(piTask$estimateCI()))
})

test_that("run() that stops on the observed data keeps the previous fit", {
  task <- testPiTask()
  task$configuration$algorithmOptions <- list(maxeval = 5L)
  task$configuration$autoEstimateCI <- FALSE
  suppressMessages(fit <- task$run())
  for (dataSet in task$outputMappings[[1]]$observedDataSets) {
    dataSet$LLOQ <- 1e6
  }
  task$configuration$blqRemove <- "always"
  expect_snapshot(suppressMessages(task$run()), error = TRUE)
  task$configuration$blqRemove <- "none"
  suppressMessages(result <- task$estimateCI())
  expect_equal(result$toList()$finalParameters, fit$toList()$finalParameters)
})

test_that("bootstrap warns about replicates drawn again because of blqRemove", {
  outputMapping <- aggregatedStudiesMapping()
  outputMapping$setSubjectCount(2)
  for (dataSet in outputMapping$observedDataSets) {
    dataSet$LLOQ <- 19.6
  }
  piTask <- ParameterIdentification$new(
    simulations = testSimulation(),
    parameters = testParameters(),
    outputMappings = outputMapping,
    configuration = bootstrapPiConfiguration(iter = 2, nBootstrap = 10)
  )
  piTask$configuration$blqRemove <- "always"
  piTask$configuration$autoEstimateCI <- FALSE
  suppressMessages(piTask$run())
  expect_snapshot(result <- suppressMessages(piTask$estimateCI()))
  expect_equal(nrow(result$toList()$ciDetails$bootstrapResults), 10)
})

test_that("bootstrap results report the subject counts used", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity())
  outputMapping$addObservedDataSets(testObservedData())
  outputMapping$setSubjectCount(13)
  piTask <- ParameterIdentification$new(
    simulations = testSimulation(),
    parameters = testParameters(),
    outputMappings = outputMapping,
    configuration = bootstrapPiConfiguration(iter = 10, nBootstrap = 2)
  )
  piTask$configuration$autoEstimateCI <- FALSE
  suppressMessages(piTask$run())
  suppressMessages(result <- piTask$estimateCI())
  expect_identical(
    result$toList()$ciDetails$subjectCounts,
    list(c("AciclovirLaskinData.Laskin 1982.Group A" = 13L))
  )
  expect_gt(result$toDataFrame()$sd[[1]], 0)
})

test_that("estimateCI() with bootstrap gives identical intervals for the same seed on mixed data", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity())
  outputMapping$addObservedDataSets(testObservedData()) # aggregated
  outputMapping$setSubjectCount(13)
  outputMapping$addObservedDataSets(syntheticObservedData()) # individual
  piTask <- ParameterIdentification$new(
    simulations = testSimulation(),
    parameters = testParameters(),
    outputMappings = outputMapping,
    configuration = bootstrapPiConfiguration(iter = 10, nBootstrap = 2)
  )
  piTask$configuration$autoEstimateCI <- FALSE
  suppressMessages(piTask$run())

  suppressMessages(first <- piTask$estimateCI()$toDataFrame())
  suppressMessages(second <- piTask$estimateCI()$toDataFrame())
  expect_gt(first$sd[[1]], 0)
  expect_identical(first, second)
})

test_that("estimateCI() restarts evaluation counter from 1 for each bootstrap iteration", {
  nBootstrap <- 3L

  piTask <- testPiTask()
  piTask$configuration$algorithmOptions <- list(maxeval = 3L)
  piTask$configuration$ciMethod <- "bootstrap"
  piTask$configuration$ciOptions <- list(seed = 2203L, nBootstrap = nBootstrap)
  piTask$configuration$printEvaluationFeedback <- TRUE
  piTask$configuration$autoEstimateCI <- FALSE
  capture_output(suppressMessages(piTask$run()))

  evalOutput <- capture_output(suppressMessages(piTask$estimateCI()))

  fnevals <- parseFnevals(evalOutput)
  expect_equal(sum(fnevals == 1L), nBootstrap)
})

test_that("estimateCI() outputs expected messages for mixed datasets", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity())
  outputMapping$addObservedDataSets(testObservedData()) # aggregated
  outputMapping$setSubjectCount(13)
  outputMapping$addObservedDataSets(syntheticObservedData()) # individual

  piTask <- ParameterIdentification$new(
    simulations = testSimulation(),
    parameters = testParameters(),
    outputMappings = outputMapping,
    configuration = bootstrapPiConfiguration()
  )
  piTask$configuration$algorithmOptions <- list(maxeval = 200L)
  piTask$configuration$autoEstimateCI <- FALSE
  suppressMessages(piResult <- piTask$run())

  expect_snapshot(temp <- piTask$estimateCI())
})

# The output mapping of the last replicate of `bootstrapPiConfiguration()`:
# `Optimizer` seeds the replicates with `set.seed(seed)` and
# `sample(1e6, nBootstrap)`
lastReplicate <- function(outputMapping, nBootstrap = 1) {
  seeds <- .withSeed(2203, sample(1e6, nBootstrap))
  data <- PIObservations$new(list(outputMapping))
  data$resample(seeds[[nBootstrap]])$outputMappings[[1]]
}

test_that("estimateCI() applies bootstrap resampling to individual data", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity())
  outputMapping$addObservedDataSets(syntheticObservedData())

  expect_snapshot_value(
    lastReplicate(outputMapping)$dataWeights,
    style = "deparse",
    tolerance = 1e-12
  )
})

test_that("estimateCI() applies bootstrap resampling to individual data with initial weights", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity())
  outputMapping$addObservedDataSets(syntheticObservedData())
  outputMapping$setDataWeights(weights)

  expect_snapshot_value(
    lastReplicate(outputMapping)$dataWeights,
    style = "deparse",
    tolerance = 1e-12
  )
})

test_that("estimateCI() applies bootstrap resampling to mixed data (individual and aggregated)", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity())
  outputMapping$addObservedDataSets(testObservedData())
  outputMapping$setSubjectCount(13)
  outputMapping$addObservedDataSets(syntheticObservedData())
  outputMapping$setDataWeights(
    list("AciclovirLaskinData.Laskin 1982.Group A" = 20)
  )

  replicate <- lastReplicate(outputMapping, nBootstrap = 2)
  expect_snapshot_value(
    replicate$dataWeights,
    style = "deparse",
    tolerance = 1e-12
  )
  expect_snapshot_value(
    lapply(replicate$observedDataSets, "[[", "yValues"),
    style = "deparse",
    tolerance = 1e-6
  )
})
