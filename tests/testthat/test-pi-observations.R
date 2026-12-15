laskinName <- "AciclovirLaskinData.Laskin 1982.Group A"

# Two mappings with five individual data sets and one aggregated data set each
mixedMappings <- function() {
  lapply(1:2, function(i) {
    mapping <- PIOutputMapping$new(quantity = testQuantity())
    mapping$addObservedDataSets(syntheticObservedData())
    mapping$addObservedDataSets(testObservedData())
    mapping$setSubjectCount(13)
    mapping
  })
}

test_that("PIObservations reads the observed data of the output mappings once", {
  mappings <- testPiTask()$outputMappings
  reads <- localObservedDataReads()
  data <- PIObservations$new(mappings)
  expect_equal(reads$reads, length(mappings))
  expect_identical(data$outputMappings, mappings)
  expect_identical(data$observedData, lapply(mappings, .prepareObservedData))
})

test_that("resample() is a function of the data and the seed", {
  mappings <- mixedMappings()
  data <- PIObservations$new(mappings)
  summary <- function(resampled) {
    lapply(resampled$outputMappings, function(mapping) {
      list(
        weights = mapping$dataWeights,
        means = mapping$observedDataSets[[laskinName]]$yValues
      )
    })
  }
  first <- summary(data$resample(4))
  # The output mappings are drawn independently of each other
  expect_false(identical(first[[1]]$weights, first[[2]]$weights))
  expect_false(identical(first[[1]]$means, first[[2]]$means))
  expect_identical(summary(data$resample(4)), first)
  expect_identical(
    data$resample(4L)$observedData,
    data$resample(4)$observedData
  )
  expect_false(identical(
    data$resample(5)$observedData,
    data$resample(4)$observedData
  ))
  # Individual data that are drawn keep their values, only their weights move
  resampledDataSets <- data$resample(4)$outputMappings[[1]]$observedDataSets
  individualName <- intersect(
    names(syntheticObservedData()),
    names(resampledDataSets)
  )[[1]]
  expect_identical(
    resampledDataSets[[individualName]]$yValues,
    mappings[[1]]$observedDataSets[[individualName]]$yValues
  )
})

test_that("resample() leaves the data, the DataSet objects and the random state unchanged", {
  mappings <- mixedMappings()
  mappings[[1]]$setDataWeights(stats::setNames(list(20), laskinName))
  dataSet <- mappings[[1]]$observedDataSets[[laskinName]]
  yBefore <- dataSet$yValues
  weightsBefore <- mappings[[1]]$dataWeights
  data <- PIObservations$new(mappings)
  observedBefore <- data$observedData
  set.seed(1)
  seedBefore <- .Random.seed

  expect_no_warning(resampled <- data$resample(7))

  expect_identical(.Random.seed, seedBefore)
  expect_identical(dataSet$yValues, yBefore)
  expect_identical(mappings[[1]]$dataWeights, weightsBefore)
  expect_identical(data$observedData, observedBefore)
  expect_identical(data$outputMappings, mappings)
  expect_false(identical(
    resampled$observedData[[1]]$yValues,
    observedBefore[[1]]$yValues
  ))
  expect_setequal(
    names(resampled$outputMappings[[1]]$dataWeights),
    names(resampled$outputMappings[[1]]$observedDataSets)
  )
})

test_that("resample() redraws means with errors converted to the unit of the means", {
  aggregatedMapping <- function(yErrorValues, yErrorUnit) {
    dataSet <- ospsuite::DataSet$new(name = "aggregated")
    dataSet$setValues(
      xValues = c(1, 2),
      yValues = c(10, 20),
      yErrorValues = yErrorValues
    )
    dataSet$yDimension <- ospsuite::ospDimensions$`Concentration (mass)`
    dataSet$yUnit <- "mg/l"
    dataSet$yErrorType <- "ArithmeticStdDev"
    dataSet$yErrorUnit <- yErrorUnit
    mapping <- PIOutputMapping$new(quantity = testQuantity())
    mapping$addObservedDataSets(dataSet)
    mapping$setSubjectCount(13)
    list(mapping)
  }
  redrawnMeans <- function(mappings) {
    resampled <- PIObservations$new(mappings)$resample(7)
    resampled$outputMappings[[1]]$observedDataSets$aggregated$yValues
  }
  expect_equal(
    redrawnMeans(aggregatedMapping(c(2000, 4000), "µg/l")),
    redrawnMeans(aggregatedMapping(c(2, 4), "mg/l"))
  )
})

test_that("resample() draws only the weights of a mapping without a subject count", {
  mapping <- PIOutputMapping$new(quantity = testQuantity())
  mapping$addObservedDataSets(syntheticObservedData())
  data <- PIObservations$new(list(mapping))
  resampled <- data$resample(2)
  drawn <- names(resampled$outputMappings[[1]]$observedDataSets)
  expect_identical(
    resampled$outputMappings[[1]]$observedDataSets,
    mapping$observedDataSets[drawn]
  )
  expect_false(identical(
    resampled$outputMappings[[1]]$dataWeights,
    .completeDataWeights(mapping)[drawn]
  ))
})

test_that("resample() drops the data sets a replicate does not draw", {
  mapping <- PIOutputMapping$new(quantity = testQuantity())
  mapping$addObservedDataSets(syntheticObservedData())
  data <- PIObservations$new(list(mapping))
  # Seed 2 leaves out at least one of the five data sets
  resampled <- data$resample(2)
  resampledMapping <- resampled$outputMappings[[1]]
  drawn <- names(resampledMapping$observedDataSets)
  expect_lt(length(drawn), length(mapping$observedDataSets))
  expect_gt(length(drawn), 0)
  expect_named(resampledMapping$dataWeights, drawn)
  expect_true(all(unlist(resampledMapping$dataWeights) > 0))
  expect_setequal(unique(resampled$observedData[[1]]$name), drawn)
  expect_identical(
    length(resampled$observedData[[1]]$yValues),
    sum(lengths(lapply(mapping$observedDataSets[drawn], `[[`, "yValues")))
  )
  # The mapping of the fit keeps all its data sets
  expect_length(data$outputMappings[[1]]$observedDataSets, 5)
})

test_that("resample() keeps the data sets of a mapping whose drawn data sets have no observations", {
  # blqRemove removes every value of "removed", so a replicate that draws
  # only that data set would leave the mapping without observations
  mapping <- transformedLloqMapping(
    c(removed = 0, quantified = 0),
    yValues = list(c(1, 1, 1), c(10, 5, 4))
  )
  data <- PIObservations$new(list(mapping), "always")
  for (seed in 1:10) {
    resampled <- data$resample(seed)
    expect_gt(length(resampled$observedData[[1]]$yValues), 0)
  }
})

test_that("resample() draws a quantified observation only when it is required", {
  # Every value of "censored" is below the LLOQ of 2
  mapping <- transformedLloqMapping(
    c(censored = 0, quantified = 0),
    yValues = list(c(1, 1, 1), c(10, 5, 4))
  )
  drawnNames <- function(requireQuantified, seed) {
    data <- PIObservations$new(
      list(mapping),
      requireQuantified = requireQuantified
    )
    unique(data$resample(seed)$observedData[[1]]$name)
  }
  onlyCensored <- vapply(
    1:20,
    function(seed) identical(drawnNames(FALSE, seed), "censored"),
    logical(1)
  )
  expect_true(any(onlyCensored))
  for (seed in which(onlyCensored)) {
    expect_true("quantified" %in% drawnNames(TRUE, seed))
  }
  # Other replicates are the same with and without the requirement
  seed <- which(!onlyCensored)[[1]]
  expect_identical(drawnNames(TRUE, seed), drawnNames(FALSE, seed))
})

test_that("resample() keeps a mapping whose weights are all zero", {
  mapping <- PIOutputMapping$new(quantity = testQuantity())
  mapping$addObservedDataSets(syntheticObservedData())
  dataSets <- mapping$observedDataSets
  mapping$setDataWeights(lapply(dataSets, function(dataSet) {
    rep(0, length(dataSet$yValues))
  }))
  resampled <- PIObservations$new(list(mapping))$resample(2)
  expect_named(resampled$outputMappings[[1]]$observedDataSets, names(dataSets))
})

test_that("resample() redraws each data set with its own subject count", {
  redrawnLogDeviations <- function(subjectCounts) {
    mapping <- aggregatedStudiesMapping()
    mapping$setSubjectCount(subjectCounts)
    resampled <- PIObservations$new(list(mapping))$resample(3)
    lapply(resampled$outputMappings[[1]]$observedDataSets, function(dataSet) {
      log(dataSet$yValues / c(10, 20))
    })
  }
  sameCount <- redrawnLogDeviations(c(studyA = 12, studyB = 12))
  fourfoldCount <- redrawnLogDeviations(c(studyA = 12, studyB = 48))
  # DataSet stores values in single precision
  expect_equal(fourfoldCount$studyA, sameCount$studyA, tolerance = 1e-6)
  expect_equal(fourfoldCount$studyB, sameCount$studyB / 2, tolerance = 1e-6)
})

test_that("resample() redraws only the data sets with a subject count and keeps the counts", {
  mapping <- aggregatedStudiesMapping()
  mapping$setSubjectCount(c(studyA = 12))
  resampled <- PIObservations$new(list(mapping))$resample(3)$outputMappings[[1]]
  original <- mapping$observedDataSets
  expect_false(identical(
    resampled$observedDataSets$studyA$yValues,
    original$studyA$yValues
  ))
  expect_identical(
    resampled$observedDataSets$studyB$yValues,
    original$studyB$yValues
  )
  expect_identical(resampled$subjectCount, c(studyA = 12L))
})

test_that("resample() keeps the weights of aggregated data sets in every replicate", {
  mapping <- aggregatedStudiesMapping()
  mapping$setSubjectCount(c(studyA = 8, studyB = 20))
  data <- PIObservations$new(list(mapping))
  for (seed in 1:20) {
    resampled <- data$resample(seed)
    expect_identical(
      resampled$outputMappings[[1]]$dataWeights,
      .completeDataWeights(mapping)
    )
  }
})

test_that("resample() draws only the weights of individual data sets when data are mixed", {
  mapping <- mixedMappings()[[1]]
  data <- PIObservations$new(list(mapping))
  individualWeights <- list()
  for (seed in 1:20) {
    resampled <- data$resample(seed)$outputMappings[[1]]
    expect_identical(
      resampled$dataWeights[[laskinName]],
      .completeDataWeights(mapping)[[laskinName]]
    )
    individualWeights[[seed]] <- resampled$dataWeights[
      setdiff(names(resampled$dataWeights), laskinName)
    ]
  }
  expect_gt(length(unique(individualWeights)), 1)
})

test_that(".copyDataSet() prepares like the original and takes new y values", {
  aggregated <- ospsuite::DataSet$new(name = "aggregated")
  aggregated$setValues(
    xValues = c(1, 2),
    yValues = c(10, 20),
    yErrorValues = c(2000, 4000)
  )
  aggregated$yDimension <- ospsuite::ospDimensions$`Concentration (mass)`
  aggregated$yUnit <- "mg/l"
  aggregated$yErrorType <- "ArithmeticStdDev"
  aggregated$yErrorUnit <- "µg/l"
  aggregated$LLOQ <- 0.5
  aggregated$molWeight <- 225.2
  for (dataSet in list(testObservedData()[[1]], aggregated)) {
    mapping <- PIOutputMapping$new(quantity = testQuantity())
    mapping$addObservedDataSets(dataSet)
    copied <- mapping$clone()
    copied$addObservedDataSets(.copyDataSet(dataSet))
    expect_identical(
      .prepareObservedData(copied),
      .prepareObservedData(mapping)
    )
  }
  yBefore <- aggregated$yValues
  doubled <- .copyDataSet(aggregated, yValues = 2 * yBefore)
  expect_equal(doubled$yValues, 2 * yBefore)
  expect_equal(doubled$LLOQ, 0.5)
  expect_identical(aggregated$yValues, yBefore)
})

test_that(".completeDataWeights() fills the data sets without weights with 1", {
  mapping <- PIOutputMapping$new(quantity = testQuantity())
  mapping$addObservedDataSets(syntheticObservedData())
  names <- names(mapping$observedDataSets)
  mapping$setDataWeights(stats::setNames(list(2), names[[2]]))
  weights <- .completeDataWeights(mapping)
  expect_identical(names(weights), names)
  expect_identical(
    weights[[2]],
    rep(2, length(mapping$observedDataSets[[2]]$yValues))
  )
  expect_identical(
    weights[[1]],
    rep(1, length(mapping$observedDataSets[[1]]$yValues))
  )
})

test_that("PIObservations validates its input and is read-only", {
  expect_snapshot(
    PIObservations$new(list(1)),
    error = TRUE,
    transform = scrubCallerName
  )
  data <- PIObservations$new(testPiTask()$outputMappings)
  expect_snapshot(data$observedData <- NULL, error = TRUE)
  expect_snapshot(data$outputMappings <- NULL, error = TRUE)
})

# One data set at 0, 1, 2 and 3 h with an LLOQ of 1 mg/l. The values at 1 and
# 3 h are below it
blqMapping <- function(yValues = c(5, 0.1, 4, 0.1)) {
  dataSet <- ospsuite::DataSet$new(name = "blq")
  dataSet$setValues(xValues = seq_along(yValues) - 1, yValues = yValues)
  dataSet$xUnit <- "h"
  dataSet$yDimension <- ospsuite::ospDimensions$`Concentration (mass)`
  dataSet$yUnit <- "mg/l"
  dataSet$molWeight <- 225.21
  dataSet$LLOQ <- 1
  mapping <- PIOutputMapping$new(quantity = testQuantity())
  mapping$addObservedDataSets(dataSet)
  mapping
}

test_that("the prepared data flag the observations at or below the LLOQ", {
  observed <- .prepareObservedData(blqMapping(c(5, 0.1, 1, 4)))
  expect_identical(observed$censored, c(FALSE, TRUE, TRUE, FALSE))
})

test_that("blqRemove = always keeps every per-observation vector at the quantified rows", {
  mapping <- blqMapping()
  all <- .prepareObservedData(mapping)
  kept <- PIObservations$new(list(mapping), "always")$observedData[[1]]
  expect_identical(kept$dataSetIndex, c(1L, 3L))
  for (field in setdiff(names(all), c("logEpsilon", "xUnit"))) {
    expect_identical(kept[[field]], all[[field]][c(1, 3)], label = field)
  }
  expect_identical(kept$logEpsilon, all$logEpsilon)
  expect_identical(kept$xUnit, all$xUnit)
})

test_that("blqRemove = trailingSingle drops all but the first of the trailing run", {
  kept <- PIObservations$new(
    list(blqMapping()),
    "trailingSingle"
  )$observedData[[1]]
  expect_identical(kept$dataSetIndex, 1:4)
  mapping <- blqMapping(c(5, 0.1, 4, 0.1, 0.1))
  kept <- PIObservations$new(list(mapping), "trailingSingle")$observedData[[1]]
  expect_identical(kept$dataSetIndex, 1:4)
})

test_that("blqRemove = none keeps the prepared data unchanged", {
  mapping <- blqMapping()
  expect_identical(
    PIObservations$new(list(mapping))$observedData[[1]],
    .prepareObservedData(mapping)
  )
})

test_that("blqRemove that removes every observation of a mapping stops", {
  expect_snapshot(
    PIObservations$new(list(blqMapping(c(0.1, 0.2))), "always"),
    error = TRUE
  )
})

test_that("run() stops on a mapping that blqRemove empties", {
  task <- testPiTask()
  for (dataSet in task$outputMappings[[1]]$observedDataSets) {
    dataSet$LLOQ <- 1e6
  }
  task$configuration$blqRemove <- "always"
  expect_snapshot(task$run(), error = TRUE)
})

test_that("estimateCI() stops on a mapping that blqRemove empties", {
  task <- testPiTask()
  task$configuration$algorithmOptions <- list(maxeval = 5L)
  task$configuration$autoEstimateCI <- FALSE
  suppressMessages(task$run())
  for (dataSet in task$outputMappings[[1]]$observedDataSets) {
    dataSet$LLOQ <- 1e6
  }
  task$configuration$blqRemove <- "always"
  expect_snapshot(task$estimateCI(), error = TRUE)
})

test_that("data weights that no longer match their data set stop", {
  mapping <- blqMapping()
  mapping$setDataWeights(list(blq = c(1, 2, 3, 4)))
  mapping$observedDataSets$blq$setValues(0:5, c(5, 0.1, 4, 0.1, 3, 2))
  expect_snapshot(PIObservations$new(list(mapping), "none"), error = TRUE)
})

test_that("the data weights follow the kept observations", {
  mapping <- blqMapping()
  mapping$setDataWeights(list(blq = c(1, 2, 3, 4)))
  costControl <- PIConfiguration$new()$objectiveFunctionOptions
  costControl$scaling <- "lin"
  costControl$blqMethod <- "none"
  costControl$cv <- 0.2
  terms <- .mappingCostTerms(
    simulated = list(xValues = c(0, 1e4), yValues = c(1, 1)),
    observed = PIObservations$new(list(mapping), "always")$observedData[[1]],
    dataWeights = mapping$dataWeights,
    costControl = costControl,
    index = 1L
  )
  expect_identical(terms$userWeights, c(1, 3))
})

test_that("resample() applies blqRemove to the redrawn values", {
  mapping <- aggregatedStudiesMapping()
  mapping$setSubjectCount(4)
  for (dataSet in mapping$observedDataSets) {
    dataSet$LLOQ <- 9
  }
  # The means at 1 h are just above the LLOQ, so the original data keep them
  original <- PIObservations$new(list(mapping), "always")
  expect_identical(original$observedData[[1]]$dataSetIndex, c(1L, 2L, 1L, 2L))
  droppedPoint <- FALSE
  for (seed in 1:10) {
    redrawn <- PIObservations$new(list(mapping))$resample(seed)
    observed <- redrawn$observedData[[1]]
    expected <- observed$dataSetIndex[
      !.isBlqValues(observed$yValues, observed$lloq)
    ]
    resampled <- original$resample(seed)$observedData[[1]]
    kept <- resampled$dataSetIndex
    expect_identical(kept, expected)
    expect_length(resampled$lloqHalf, length(kept))
    expect_length(resampled$logLloqHalf, length(kept))
    droppedPoint <- droppedPoint || length(kept) < 4
  }
  expect_true(droppedPoint)
})

test_that("resample() keeps the BLQ means of the original data", {
  mapping <- aggregatedStudiesMapping()
  mapping$setSubjectCount(4)
  for (dataSet in mapping$observedDataSets) {
    dataSet$LLOQ <- 10
  }
  data <- PIObservations$new(list(mapping))
  # The means at 1 h equal the LLOQ, those at 2 h are twice the LLOQ
  isBlq <- data$observedData[[1]]$dataSetIndex == 1L
  original <- data$observedData[[1]]$yValues
  for (seed in 1:5) {
    redrawn <- data$resample(seed)$observedData[[1]]$yValues
    expect_identical(redrawn[isBlq], original[isBlq])
    expect_false(any(redrawn[!isBlq] == original[!isBlq]))
  }
})

test_that("resample() draws a mapping again that blqRemove would empty", {
  mapping <- aggregatedStudiesMapping()
  mapping$setSubjectCount(2)
  for (dataSet in mapping$observedDataSets) {
    # Just below the highest mean of 20, so many draws fall below it
    dataSet$LLOQ <- 19.6
  }
  data <- PIObservations$new(list(mapping), "always")
  expect_identical(data$redrawnPaths, character())
  replicates <- lapply(1:20, data$resample)
  nObserved <- vapply(
    replicates,
    function(replicate) length(replicate$observedData[[1]]$yValues),
    integer(1)
  )
  expect_true(all(nObserved > 0))
  isRedrawn <- lengths(lapply(replicates, `[[`, "redrawnPaths")) > 0
  expect_true(any(isRedrawn) && !all(isRedrawn))
  expect_identical(
    replicates[[which(isRedrawn)[1]]]$redrawnPaths,
    mapping$quantity$path
  )
})

test_that("resample() reports how often each observation was drawn", {
  mapping <- PIOutputMapping$new(quantity = testQuantity())
  dataSets <- syntheticObservedData()
  mapping$addObservedDataSets(dataSets)
  # A data set with the weight 2 is in the pool twice
  mapping$setDataWeights(stats::setNames(
    list(rep(2, length(dataSets[[1]]$yValues))),
    names(dataSets)[[1]]
  ))
  data <- PIObservations$new(list(mapping))
  expect_null(data$observedData[[1]]$drawCounts)
  resampled <- data$resample(3)
  observed <- resampled$observedData[[1]]
  weights <- resampled$outputMappings[[1]]$dataWeights
  original <- .completeDataWeights(mapping)
  for (name in names(weights)) {
    expect_equal(
      observed$drawCounts[observed$name == name],
      (weights[[name]] / original[[name]])^2
    )
  }
  expect_true(any(observed$drawCounts > 1))
})

test_that("resample() draws means again that leave m3 without a quantified one", {
  mapping <- aggregatedStudiesMapping()
  mapping$setSubjectCount(2)
  for (dataSet in mapping$observedDataSets) {
    dataSet$LLOQ <- 19.6
  }
  data <- PIObservations$new(list(mapping), requireQuantified = TRUE)
  replicates <- lapply(1:20, data$resample)
  allCensored <- vapply(
    replicates,
    function(replicate) all(replicate$observedData[[1]]$censored),
    logical(1)
  )
  expect_false(any(allCensored))
  expect_true(any(lengths(lapply(replicates, `[[`, "redrawnPaths")) > 0))
  expect_snapshot(cat(messages$warningReplicatesRedrawn(2, 20, "path", "none")))
})
