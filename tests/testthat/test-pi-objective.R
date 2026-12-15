test_that("evaluate() returns the modelCost of the frozen objective function", {
  task <- testPiTask()
  objective <- taskObjective(task)
  currVals <- currStartValues(task)
  cost <- objective$evaluate(currVals)
  expect_s3_class(cost, "modelCost")
  expect_identical(
    asFrozenCost(cost),
    withoutLikelihood(frozenObjectiveFunction(task, currVals))
  )
})

test_that("evaluate() under mle minimizes the likelihood of the least-squares cost", {
  task <- testPiTask()
  currVals <- currStartValues(task)
  lsqCost <- taskObjective(task)$evaluate(currVals)
  task$configuration$objectiveType <- "mle"
  mleCost <- taskObjective(task)$evaluate(currVals)
  expect_identical(mleCost$modelCost, lsqCost$negLogLikelihood)
  expect_false(isTRUE(all.equal(mleCost$modelCost, lsqCost$modelCost)))
  expect_identical(mleCost$objectiveType, "mle")
  expect_identical(mleCost$costVariables, lsqCost$costVariables)
  expect_identical(mleCost$residualDetails, lsqCost$residualDetails)
})

test_that("the objective of a task and its bootstrap replicates use objectiveType", {
  task <- testPiTask()
  task$configuration$objectiveType <- "mle"
  values <- currStartValues(task)
  priv <- task$.__enclos_env__$private
  priv$.batchInitialization()
  objective <- priv$.objectiveFor()
  expect_identical(objective$evaluate(values)$objectiveType, "mle")
  replicate <- objective$withData(PIObservations$new(priv$.outputMappings))
  expect_identical(replicate$evaluate(values), objective$evaluate(values))
})

test_that("a bootstrap replicate under mle has a finite likelihood", {
  task <- testPiTask()
  task$outputMappings[[1]]$addObservedDataSets(syntheticObservedData())
  task$configuration$objectiveType <- "mle"
  # Seed 2 leaves out at least one data set
  replicate <- taskObjective(task, seed = 2)
  expect_lt(
    length(unique(replicate$observedData[[1]]$name)),
    length(task$outputMappings[[1]]$observedDataSets)
  )
  expect_true(is.finite(replicate$evaluate(currStartValues(task))$modelCost))
})

test_that("a bootstrap replicate under mle draws again when its data sets have no observations", {
  # blqRemove removes every value of "removed", and seed 2 first draws only
  # that data set
  mapping <- transformedLloqMapping(
    c(removed = 0, quantified = 0),
    yValues = list(c(1, 1, 1), c(10, 5, 4))
  )
  task <- ParameterIdentification$new(
    simulations = testSimulation(),
    parameters = testParameters(testSimulation()),
    outputMappings = mapping
  )
  task$configuration$blqRemove <- "always"
  task$configuration$objectiveType <- "mle"
  replicate <- taskObjective(task, seed = 2)
  expect_identical(unique(replicate$observedData[[1]]$name), "quantified")
  expect_true(is.finite(replicate$evaluate(currStartValues(task))$modelCost))
})

test_that("a failed simulation under mle gives the infinite error cost", {
  task <- testModifiedTask()
  task$configuration$objectiveType <- "mle"
  suppressMessages(
    cost <- taskObjective(task)$evaluate(currStartValues(task))
  )
  expect_identical(cost$modelCost, Inf)
  expect_identical(cost$negLogLikelihood, Inf)
})

# The task with an LLOQ of 2.5 on its first observed data set
lloqTask <- function(blqMethod = "lloqHalf") {
  task <- testPiTask()
  dataSet <- task$outputMappings[[1]]$observedDataSets[[1]]
  dataSet$LLOQ <- 2.5
  if (blqMethod == "m3") {
    task$configuration$objectiveType <- "mle"
  }
  task$configuration$blqMethod <- blqMethod
  task
}

test_that("evaluate() with an LLOQ gives the recorded cost of each blqMethod", {
  recorded <- c(
    none = 778.1292477241019,
    lloq = 1113.5973312932574,
    lloqHalf = 1174.3753775817763,
    m3 = 34.291437810367164
  )
  for (blqMethod in names(recorded)) {
    task <- lloqTask(blqMethod)
    expect_equal(
      taskObjective(task)$evaluate(currStartValues(task))$modelCost,
      recorded[[blqMethod]]
    )
  }
})

test_that("run() under mle with m3 estimates Hessian intervals", {
  task <- lloqTask("m3")
  suppressMessages(result <- task$run()$toList())
  expect_null(result$ciError)
  expect_true(is.finite(result$sd) && result$sd > 0)
  expect_true(result$lowerCI < result$finalParameters)
  expect_true(result$upperCI > result$finalParameters)
})

test_that("the m3 likelihood is that of the quantified observations plus the censored term", {
  task <- lloqTask("m3")
  cost <- taskObjective(task)$evaluate(currStartValues(task))
  quantified <- lloqTask("none")
  quantified$configuration$objectiveType <- "mle"
  quantified$configuration$blqRemove <- "always"
  expect_gt(cost$costVariables$M3Contribution, 0)
  expect_equal(
    cost$modelCost,
    taskObjective(quantified)$evaluate(currStartValues(quantified))$modelCost +
      cost$costVariables$M3Contribution / 2
  )
})

test_that("the objective of a task leaves out the BLQ observations removed by blqRemove", {
  residualRows <- function(blqRemove) {
    task <- lloqTask()
    task$configuration$blqRemove <- blqRemove
    priv <- task$.__enclos_env__$private
    priv$.batchInitialization()
    cost <- priv$.objectiveFor()$evaluate(currStartValues(task))
    nrow(cost$residualDetails)
  }
  dataSet <- lloqTask()$outputMappings[[1]]$observedDataSets[[1]]
  blqCount <- sum(dataSet$yValues <= dataSet$LLOQ)
  expect_gt(blqCount, 1)
  all <- residualRows("none")
  expect_identical(residualRows("always"), all - blqCount)
  trailing <- residualRows("trailingSingle")
  expect_gte(trailing, all - blqCount + 1)
  expect_lt(trailing, all)
})

test_that("withData() keeps blqMethod and cv", {
  task <- lloqTask("m3")
  task$configuration$blqOptions$cv <- 0.5
  objective <- taskObjective(task)
  priv <- task$.__enclos_env__$private
  replicate <- objective$withData(PIObservations$new(priv$.outputMappings))
  values <- currStartValues(task)
  expect_identical(replicate$evaluate(values), objective$evaluate(values))
  expect_gt(objective$evaluate(values)$costVariables$M3Contribution, 0)
})

test_that("the objective of a task uses blqMethod and cv of its configuration", {
  task <- lloqTask("m3")
  task$configuration$blqOptions$cv <- 0.5
  values <- currStartValues(task)
  expected <- taskObjective(task)$evaluate(values)
  cost <- objectiveClosure(task)(values)
  expect_identical(cost, expected)
  expect_gt(cost$costVariables$M3Contribution, 0)
})

test_that("evaluate() with m3 censors nothing in a mapping without an LLOQ", {
  m3Cost <- function(withLloq, blqMethod = "m3") {
    task <- testTwoSimulationsTask()
    for (idx in withLloq) {
      dataSet <- task$outputMappings[[idx]]$observedDataSets[[1]]
      dataSet$LLOQ <- 2.5
    }
    task$configuration$objectiveType <- "mle"
    task$configuration$blqMethod <- blqMethod
    taskObjective(task)$evaluate(currStartValues(task))
  }
  rowsOfMapping <- function(cost, idx) sum(cost$residualDetails$index == idx)
  withoutLloq <- m3Cost(integer())
  expect_identical(withoutLloq$costVariables$M3Contribution, 0)
  expect_identical(
    withoutLloq$modelCost,
    m3Cost(integer(), blqMethod = "none")$modelCost
  )
  firstOnly <- m3Cost(1)
  expect_gt(firstOnly$costVariables$M3Contribution, 0)
  expect_lt(rowsOfMapping(firstOnly, 1), rowsOfMapping(withoutLloq, 1))
  expect_identical(rowsOfMapping(firstOnly, 2), rowsOfMapping(withoutLloq, 2))
})

test_that("evaluate() names the data set of every residual", {
  task <- testPiTask()
  mapping <- task$outputMappings[[1]]
  mapping$addObservedDataSets(testObservedDataMultiple())
  cost <- taskObjective(task)$evaluate(currStartValues(task))
  expect_equal(
    c(table(cost$residualDetails$dataSet)),
    lengths(lapply(mapping$observedDataSets, function(dataSet) {
      dataSet$yValues
    }))[
      sort(names(mapping$observedDataSets))
    ]
  )
})

test_that("evaluate() is the same on every call and leaves the task alone", {
  task <- testPiTask()
  objective <- taskObjective(task)
  priv <- task$.__enclos_env__$private
  currVals <- currStartValues(task)
  expect_identical(objective$evaluate(currVals), objective$evaluate(currVals))
  expect_identical(priv$.fnEvaluations, 0)
})

test_that("evaluate() logs a failed simulation and returns the error cost structure", {
  task <- testModifiedTask()
  priv <- task$.__enclos_env__$private
  priv$.batchInitialization()
  objective <- PIObjective$new(
    model = priv$.model,
    data = PIObservations$new(priv$.outputMappings),
    objectiveFunctionOptions = task$configuration$objectiveFunctionOptions,
    blqMethod = task$configuration$blqMethod,
    blqOptions = task$configuration$blqOptions
  )
  suppressMessages(
    expect_message(
      cost <- objective$evaluate(currStartValues(task)),
      messages$simulationError(),
      fixed = TRUE
    )
  )
  expect_identical(cost, .createErrorCostStructure())
  expect_identical(priv$.model$loggedFailures, 1)
  expect_identical(priv$.failedEvaluations, 0)
})

test_that("the start check of run() logs nothing", {
  task <- testModifiedTask()
  expect_no_message(
    expect_error(task$run(), class = "initialSimulationError")
  )
})

test_that("an infinite cost of successful simulations is not counted as a failed evaluation", {
  task <- testPiTask()
  priv <- task$.__enclos_env__$private
  priv$.batchInitialization()
  priv$.objective <- list(
    evaluate = function(values) .createErrorCostStructure(),
    observedData = NULL
  )
  cost <- priv$.evaluationClosure(priv$.objective)(currStartValues(task))
  expect_identical(priv$.failedEvaluations, 0)
  expect_identical(priv$.lastCostSummary, cost)
})

test_that("observedData of PIObjective is read-only", {
  task <- testPiTask()
  priv <- task$.__enclos_env__$private
  priv$.batchInitialization()
  options <- task$configuration$objectiveFunctionOptions
  data <- PIObservations$new(priv$.outputMappings)
  objective <- PIObjective$new(
    priv$.model,
    data,
    options,
    "lloqHalf",
    BLQOptions
  )
  expect_snapshot(objective$observedData <- NULL, error = TRUE)
})

test_that("PIObjective validates the model and the data", {
  task <- testPiTask()
  priv <- task$.__enclos_env__$private
  priv$.batchInitialization()
  options <- task$configuration$objectiveFunctionOptions
  data <- PIObservations$new(priv$.outputMappings)
  expect_error(
    PIObjective$new(list(1), data, options),
    messages$errorWrongType("model", "list", "SimulationModel"),
    fixed = TRUE
  )
  expect_error(
    PIObjective$new(priv$.model, list(1), options),
    messages$errorWrongType("data", "list", "PIObservations"),
    fixed = TRUE
  )
})

test_that("PIObjective validates its options", {
  task <- testPiTask()
  priv <- task$.__enclos_env__$private
  priv$.batchInitialization()
  options <- task$configuration$objectiveFunctionOptions
  data <- PIObservations$new(priv$.outputMappings)
  expect_snapshot(
    PIObjective$new(priv$.model, data, options, "censored", BLQOptions),
    error = TRUE,
    transform = scrubCallerName
  )
  expect_snapshot(
    PIObjective$new(priv$.model, data, options, "m3", list(cv = 0)),
    error = TRUE,
    transform = scrubCallerName
  )
  options$robustMethod <- "tukey"
  expect_snapshot(
    PIObjective$new(priv$.model, data, options, "m3", BLQOptions),
    error = TRUE,
    transform = scrubCallerName
  )
})

test_that("withData() gives an objective on the new data and leaves the original alone", {
  task <- testPiTask()
  objective <- taskObjective(task)
  data <- PIObservations$new(task$outputMappings)
  currVals <- currStartValues(task)
  cost <- objective$evaluate(currVals)
  resampled <- objective$withData(data$resample(1))
  expect_identical(resampled$observedData, data$resample(1)$observedData)
  expect_false(identical(resampled$evaluate(currVals), cost))
  expect_identical(objective$evaluate(currVals), cost)
})

# LLOQ of transformed data with log scaling

# ospsuite warns about the LLOQs that are not positive
lloqObjective <- function(
  mapping,
  blqMethod,
  scaling = "log",
  blqRemove = "none"
) {
  task <- testPiTask()
  priv <- task$.__enclos_env__$private
  priv$.batchInitialization()
  mapping$scaling <- scaling
  suppressWarnings(PIObjective$new(
    priv$.model,
    PIObservations$new(list(mapping), blqRemove),
    task$configuration$objectiveFunctionOptions,
    blqMethod,
    BLQOptions
  ))
}

test_that("log scaling stops for an LLOQ that is not positive, for every blqMethod", {
  # LLOQ 2 with y offsets of -2 and -3 gives LLOQs of 0 and -1
  mapping <- transformedLloqMapping(c(toZero = -2, below = -3, unchanged = 0))
  expect_snapshot(lloqObjective(mapping, "none"), error = TRUE)
  expect_snapshot(lloqObjective(mapping, "lloqHalf"), error = TRUE)
})

test_that("lloqHalf with log scaling stops for a midpoint that is not positive", {
  # LLOQ 0.5 and BLQ interval [-1.5, 0.5) with the midpoint -0.5
  mapping <- transformedLloqMapping(c(shifted = -1.5))
  expect_snapshot(lloqObjective(mapping, "lloqHalf"), error = TRUE)
  expect_no_error(lloqObjective(mapping, "lloq"))
})

# The rule holds per data set, so that a bootstrap replicate, whose redrawn
# means can gain a BLQ value, gets the same answer as the fit
test_that("log scaling stops for a data set without BLQ values", {
  # Values 9 / 4 / 0 with an LLOQ of -0.5
  quantified <- transformedLloqMapping(c(quantified = -1), lloq = 0.5)
  expect_snapshot(lloqObjective(quantified, "lloq"), error = TRUE)
})

test_that("log scaling stops when blqRemove removes the BLQ values", {
  # Values 8.5 / 3.5 / -0.5 with an LLOQ of 0.5 and the midpoint -0.5
  mapping <- transformedLloqMapping(c(shifted = -1.5))
  expect_snapshot(
    lloqObjective(mapping, "lloqHalf", blqRemove = "always"),
    error = TRUE
  )
})

test_that("log scaling checks a data set that blqRemove removes completely", {
  # All values of "removed" are BLQ, so blqRemove = "always" drops the data
  # set, whose LLOQ 0.5 has the midpoint -0.5
  mapping <- transformedLloqMapping(
    c(removed = -1.5, quantified = 0),
    yValues = list(c(1, 1, 1), c(10, 5, 4))
  )
  expect_snapshot(
    lloqObjective(mapping, "lloqHalf", blqRemove = "always"),
    error = TRUE
  )
})

test_that("linear scaling accepts an LLOQ that is not positive", {
  mapping <- transformedLloqMapping(c(below = -3))
  for (blqMethod in c("none", "lloq", "lloqHalf", "m3")) {
    expect_no_error(lloqObjective(mapping, blqMethod, scaling = "lin"))
  }
})

test_that("log scaling accepts data sets without an LLOQ", {
  mixed <- transformedLloqMapping(
    c(withLloq = 0, withoutLloq = 0),
    lloq = c(2, NA)
  )
  expect_no_error(lloqObjective(mixed, "lloqHalf"))
  none <- transformedLloqMapping(c(withoutLloq = 0), lloq = NA)
  expect_no_error(lloqObjective(none, "lloqHalf"))
})

# Preconditions of maximum likelihood

# A task with one data set "study" with the values `yValues` in µmol/l
# shifted by `yOffset` and the arithmetic SDs `yErrorValues`, or geometric SDs
# with `geometric = TRUE`
errorTask <- function(
  objectiveType,
  yErrorValues = c(0.5, 0.5, 0.5),
  yOffset = 0,
  residualWeightingMethod = "error",
  dataWeights = NULL,
  scaling = "lin",
  yValues = c(10, 5, 1),
  lloq = NA,
  geometric = FALSE
) {
  mapping <- transformedLloqMapping(
    c(study = yOffset),
    lloq = lloq,
    yValues = yValues,
    yErrorValues = yErrorValues
  )
  if (geometric) {
    dataSet <- mapping$observedDataSets$study
    dataSet$yErrorType <- ospsuite::DataErrorType$GeometricStdDev
  }
  mapping$scaling <- scaling
  if (!is.null(dataWeights)) {
    mapping$setDataWeights(list(study = dataWeights))
  }
  task <- ParameterIdentification$new(
    simulations = testSimulation(),
    parameters = testParameters(testSimulation()),
    outputMappings = mapping
  )
  task$configuration$objectiveFunctionOptions <- list(
    residualWeightingMethod = residualWeightingMethod
  )
  task$configuration$objectiveType <- objectiveType
  task
}

test_that("mle stops for a data weight of zero and lsq does not", {
  expect_no_error(taskObjective(errorTask("lsq", dataWeights = c(1, 0, 1))))
  expect_snapshot(
    taskObjective(errorTask("mle", dataWeights = c(1, 0, 1))),
    error = TRUE
  )
  expect_snapshot(
    taskObjective(errorTask(
      "mle",
      dataWeights = c(1, 0, 1),
      residualWeightingMethod = "none"
    )),
    error = TRUE
  )
})

test_that("mle with error weighting stops for observations without a usable error value", {
  # An arithmetic SD of 0 gives no weight
  expect_snapshot(
    taskObjective(errorTask("mle", yErrorValues = c(0.5, 0, 0))),
    error = TRUE
  )
  expect_no_error(
    taskObjective(errorTask("lsq", yErrorValues = c(0.5, 0, 0)))
  )
  # An infinite SD gives a weight of zero
  expect_snapshot(
    taskObjective(errorTask("mle", yErrorValues = c(0.5, Inf, 0.5))),
    error = TRUE
  )
  expect_no_error(
    taskObjective(errorTask("lsq", yErrorValues = c(0.5, Inf, 0.5)))
  )
  expect_no_error(
    taskObjective(errorTask(
      "mle",
      yErrorValues = c(0.5, 0, 0),
      residualWeightingMethod = "none"
    ))
  )
})

test_that("mle with error weighting scores values of zero or below on the linear scale", {
  # Values 5 / 0 / -4 µmol/l with an SD of 0.5 µmol/l
  task <- errorTask("mle", yOffset = -5)
  cost <- taskObjective(task)$evaluate(currStartValues(task))
  expect_equal(cost$residualDetails$errorWeights, c(2, 2, 2))
  expect_true(is.finite(cost$modelCost))
})

test_that("mle checks the error values of BLQ observations after their substitution", {
  # The BLQ value 0 has no geometric SD, the substituted half LLOQ of 1 has
  task <- errorTask(
    "mle",
    yValues = c(10, 5, 0),
    yErrorValues = c(1.5, 1.5, 1.5),
    lloq = 2,
    geometric = TRUE
  )
  cost <- taskObjective(task)$evaluate(currStartValues(task))
  expect_true(all(cost$residualDetails$errorWeights != 1))
  expect_true(is.finite(cost$modelCost))
  task$configuration$blqMethod <- "none"
  expect_snapshot(taskObjective(task), error = TRUE)
})

test_that("mle does not check observations that the cost leaves out", {
  # An x offset of -90 moves the first of the times 60 / 120 / 180 below
  # zero, where the cost has no observation
  task <- errorTask(
    "mle",
    yErrorValues = c(0, 0.5, 0.5),
    dataWeights = c(0, 1, 1)
  )
  task$outputMappings[[1]]$setDataTransformations(xOffsets = -90)
  cost <- taskObjective(task)$evaluate(currStartValues(task))
  expect_identical(cost$costVariables$nObservations, 2L)
})

test_that("mle with error weighting stops for values of zero or below on the log scale", {
  expect_snapshot(
    suppressWarnings(
      taskObjective(errorTask("mle", yOffset = -5, scaling = "log"))
    ),
    error = TRUE
  )
})

test_that("mle with m3 and error weighting needs no error value for censored observations", {
  # The value 1 is below the LLOQ of 2 and has no usable error value
  task <- errorTask("mle", yErrorValues = c(0.5, 0.5, 0), lloq = 2)
  task$configuration$blqMethod <- "m3"
  cost <- taskObjective(task)$evaluate(currStartValues(task))
  expect_identical(cost$costVariables$nObservations, 2L)
  expect_true(is.finite(cost$modelCost))
  # The quantified value 5 still needs one
  task <- errorTask("mle", yErrorValues = c(0.5, 0, 0), lloq = 2)
  task$configuration$blqMethod <- "m3"
  expect_snapshot(taskObjective(task), error = TRUE)
})

test_that("mle with m3 and error weighting stops for a censored observation with an LLOQ of zero", {
  # LLOQ 2 with a y offset of -2 gives an LLOQ of 0
  task <- errorTask("mle", yOffset = -2, lloq = 2)
  task$configuration$blqMethod <- "m3"
  expect_snapshot(suppressWarnings(taskObjective(task)), error = TRUE)
  task$configuration$objectiveFunctionOptions <- list(
    residualWeightingMethod = "none"
  )
  expect_no_error(suppressWarnings(taskObjective(task)))
})

test_that("mle with m3 without error weighting needs a quantified observation", {
  censoredTask <- function(yValues) {
    task <- errorTask(
      "mle",
      residualWeightingMethod = "none",
      yValues = yValues,
      lloq = 2
    )
    task$configuration$blqMethod <- "m3"
    task
  }
  expect_snapshot(taskObjective(censoredTask(c(1, 1, 1))), error = TRUE)
  expect_no_error(taskObjective(censoredTask(c(5, 1, 1))))
  # With error weighting the censored observations have a likelihood alone
  task <- censoredTask(c(1, 1, 1))
  task$configuration$objectiveFunctionOptions <- list(
    residualWeightingMethod = "error"
  )
  expect_no_error(taskObjective(task))
})

test_that("a bootstrap replicate under mle with m3 draws again without a quantified observation", {
  # Every value of "censored" is below the LLOQ of 2, and seed 2 first draws
  # only that data set
  mapping <- transformedLloqMapping(
    c(censored = 0, quantified = 0),
    yValues = list(c(1, 1, 1), c(10, 5, 4))
  )
  task <- ParameterIdentification$new(
    simulations = testSimulation(),
    parameters = testParameters(testSimulation()),
    outputMappings = mapping
  )
  task$configuration$objectiveType <- "mle"
  task$configuration$blqMethod <- "m3"
  replicate <- taskObjective(task, seed = 2)
  expect_identical(unique(replicate$observedData[[1]]$name), "quantified")
  expect_true(is.finite(replicate$evaluate(currStartValues(task))$modelCost))
})

test_that("the bootstrap of a task with m3 requires a quantified observation", {
  mapping <- transformedLloqMapping(
    c(censored = 0, quantified = 0),
    yValues = list(c(1, 1, 1), c(10, 5, 4))
  )
  task <- ParameterIdentification$new(
    simulations = testSimulation(),
    parameters = testParameters(testSimulation()),
    outputMappings = mapping
  )
  drawnNames <- function(seed) {
    priv <- task$.__enclos_env__$private
    priv$.batchInitialization()
    priv$.objectiveFor()
    unique(priv$.data$resample(seed)$observedData[[1]]$name)
  }
  # Seed 2 first draws only the censored data set
  expect_identical(drawnNames(2), "censored")
  task$configuration$objectiveType <- "mle"
  task$configuration$blqMethod <- "m3"
  expect_identical(drawnNames(2), "quantified")
})
