# PIOutputMapping

testQuantity <- ospsuite::getQuantity(
  path = "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)",
  container = testSimulation()
)

test_that("PIOutputMapping object is correctly created", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  expect_s3_class(outputMapping, "PIOutputMapping")
  expect_equal(outputMapping$observedDataSets, list())
  expect_equal(outputMapping$quantity, testQuantity)
  expect_equal(outputMapping$scaling, "lin")
  expect_equal(outputMapping$transformResultsFunction, NULL)
})

test_that("PIOutputMapping instance prints without errors", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity())
  expect_snapshot(print(outputMapping))
})

test_that("PIOutputMapping prints the weights of every data set", {
  dataSets <- testObservedDataMultiple()
  dataSets$dataSet3 <- DataSet$new(name = "dataSet3")
  dataSets$dataSet3$setValues(
    xValues = dataSets$dataSet2$xValues,
    yValues = 0.5 * dataSets$dataSet2$yValues
  )
  outputMapping <- PIOutputMapping$new(quantity = testQuantity())
  outputMapping$addObservedDataSets(dataSets)
  # dataSet1 keeps the default weight, dataSet2 gets weights from 0.5 to 2,
  # and dataSet3 one weight for all its points
  nValues <- length(dataSets$dataSet2$yValues)
  outputMapping$setDataWeights(list(
    dataSet2 = seq(0.5, 2, length.out = nValues),
    dataSet3 = 3
  ))
  expect_snapshot(print(outputMapping))
})

test_that("PIOutputMapping read-only fields cannot be set", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  expect_error(outputMapping$observedDataSets <- list(), "is readonly")
  expect_error(outputMapping$dataTransformations <- list(), "is readonly")
  expect_error(outputMapping$dataWeights <- list(), "is readonly")
  expect_error(outputMapping$quantity <- NULL, "is readonly")
  expect_error(outputMapping$simId <- NULL, "is readonly")
})

test_that("PIOutputMapping adds and removes observed data sets correctly", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  observedData <- testObservedData()
  label <- observedData[[1]]$name

  expect_no_error(outputMapping$addObservedDataSets(observedData[[1]]))
  expect_equal(outputMapping$observedDataSets[[label]], observedData[[1]])

  expect_no_error(outputMapping$removeObservedDataSet(label))
  expect_equal(length(outputMapping$observedDataSets), 0)
})

test_that("PIOutputMapping allows scaling to be changed to predefined values", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  outputMapping$scaling <- "log"
  expect_equal(outputMapping$scaling, "log")
  outputMapping$scaling <- "lin"
  expect_equal(outputMapping$scaling, "lin")
  expect_error(
    outputMapping$scaling <- "invalidScaling",
    "is not a valid value"
  )
})

test_that("PIOutputMapping has no data set structure until it is declared", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  expect_null(outputMapping$dataSetStructure)
  for (structure in c("independent", "replicates", "groups")) {
    outputMapping$dataSetStructure <- structure
    expect_equal(outputMapping$dataSetStructure, structure)
  }
  outputMapping$dataSetStructure <- NULL
  expect_null(outputMapping$dataSetStructure)
})

test_that("PIOutputMapping rejects an unknown data set structure", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  expect_snapshot(outputMapping$dataSetStructure <- "pooled", error = TRUE)
  expect_snapshot(
    outputMapping$dataSetStructure <- c("replicates", "groups"),
    error = TRUE,
    transform = scrubCallerName
  )
  expect_null(outputMapping$dataSetStructure)
})

twoStudyMapping <- function() {
  studyA <- DataSet$new(name = "studyA")
  studyA$setValues(xValues = c(1, 2, 3, 4), yValues = c(10, 20, 30, 40))
  studyB <- DataSet$new(name = "studyB")
  studyB$setValues(xValues = c(1, 2, 3), yValues = c(20, 30, 40))
  mapping <- PIOutputMapping$new(quantity = testQuantity)
  mapping$addObservedDataSets(list(studyA, studyB))
  mapping
}

renameDataSet <- function(mapping, from, to) {
  dataSet <- mapping$observedDataSets[[from]]
  dataSet$name <- to
}

test_that("dataTransformations gives no transformation to every data set", {
  expect_identical(
    twoStudyMapping()$dataTransformations,
    list(
      xOffsets = c(studyA = 0, studyB = 0),
      yOffsets = c(studyA = 0, studyB = 0),
      xFactors = c(studyA = 1, studyB = 1),
      yFactors = c(studyA = 1, studyB = 1)
    )
  )
})

test_that("dataTransformations is empty without observed data sets", {
  transformations <- PIOutputMapping$new(
    quantity = testQuantity
  )$dataTransformations
  expect_named(
    transformations,
    c("xOffsets", "yOffsets", "xFactors", "yFactors")
  )
  expect_true(all(lengths(transformations) == 0))
})

test_that("setDataTransformations() applies one unnamed value to every data set", {
  mapping <- twoStudyMapping()
  mapping$setDataTransformations(xOffsets = -5, yFactors = 0.8)
  expect_identical(
    mapping$dataTransformations$xOffsets,
    c(studyA = -5, studyB = -5)
  )
  expect_identical(
    mapping$dataTransformations$yFactors,
    c(studyA = 0.8, studyB = 0.8)
  )
  expect_identical(
    mapping$dataTransformations$xFactors,
    c(studyA = 1, studyB = 1)
  )
})

test_that("setDataTransformations() sets named data sets and keeps the others", {
  mapping <- twoStudyMapping()
  mapping$setDataTransformations(xOffsets = 0.5)
  mapping$setDataTransformations(
    xOffsets = c(studyB = 0.2),
    yFactors = c(studyB = 0.8)
  )
  expect_identical(
    mapping$dataTransformations$xOffsets,
    c(studyA = 0.5, studyB = 0.2)
  )
  expect_identical(
    mapping$dataTransformations$yFactors,
    c(studyA = 1, studyB = 0.8)
  )
})

test_that("setDataTransformations() orders the values as the data sets", {
  mapping <- twoStudyMapping()
  mapping$setDataTransformations(yOffsets = c(studyB = 2, studyA = 1))
  expect_identical(
    mapping$dataTransformations$yOffsets,
    c(studyA = 1, studyB = 2)
  )
})

test_that("setDataTransformations() keeps the arguments it is not given", {
  mapping <- twoStudyMapping()
  mapping$setDataTransformations(xFactors = 2)
  mapping$setDataTransformations(yOffsets = 3)
  expect_identical(
    mapping$dataTransformations$xFactors,
    c(studyA = 2, studyB = 2)
  )
})

test_that("setDataTransformations() still accepts the deprecated labels", {
  # Otherwise the warning is shown only once per session
  previous <- options(lifecycle_verbosity = "warning")
  on.exit(options(previous))

  mapping <- twoStudyMapping()
  mapping$setDataTransformations(yOffsets = 3)
  expect_snapshot(
    mapping$setDataTransformations("studyB", xOffsets = 0.5, yFactors = 0.8)
  )
  expect_identical(
    mapping$dataTransformations,
    list(
      xOffsets = c(studyA = 0, studyB = 0.5),
      yOffsets = c(studyA = 3, studyB = 3),
      xFactors = c(studyA = 1, studyB = 1),
      yFactors = c(studyA = 1, studyB = 0.8)
    )
  )
})

test_that("setDataTransformations() matches the deprecated labels with the values", {
  previous <- options(lifecycle_verbosity = "quiet")
  on.exit(options(previous))

  mapping <- twoStudyMapping()
  mapping$setDataTransformations(
    labels = c("studyB", "studyA"),
    xOffsets = c(2, 1),
    xFactors = 4
  )
  expect_identical(
    mapping$dataTransformations$xOffsets,
    c(studyA = 1, studyB = 2)
  )
  expect_identical(
    mapping$dataTransformations$xFactors,
    c(studyA = 4, studyB = 4)
  )

  transformations <- mapping$dataTransformations
  expect_snapshot(
    mapping$setDataTransformations(labels = "studyA", xOffsets = c(1, 2)),
    error = TRUE
  )
  expect_snapshot(
    mapping$setDataTransformations(
      labels = c("studyA", "studyB", "studyC"),
      xOffsets = c(1, 2)
    ),
    error = TRUE
  )
  expect_snapshot(
    mapping$setDataTransformations(labels = "studyC", xOffsets = 1),
    error = TRUE
  )
  expect_identical(mapping$dataTransformations, transformations)
})

test_that("setDataTransformations() and setSubjectCount() name the data sets that are not found", {
  mapping <- twoStudyMapping()
  expect_snapshot(
    mapping$setDataTransformations(
      xOffsets = c(studyA = 1, studyC = 1, studyD = 1)
    ),
    error = TRUE
  )
  expect_snapshot(mapping$setSubjectCount(c(studyC = 12)), error = TRUE)
  expect_identical(
    mapping$dataTransformations,
    twoStudyMapping()$dataTransformations
  )
})

test_that("setDataTransformations() rejects invalid values and changes nothing", {
  expect_snapshot(
    PIOutputMapping$new(quantity = testQuantity)$setDataTransformations(
      xOffsets = 1
    ),
    error = TRUE
  )
  mapping <- twoStudyMapping()
  expect_snapshot(
    mapping$setDataTransformations(xOffsets = c(studyC = 1)),
    error = TRUE
  )
  expect_snapshot(
    mapping$setDataTransformations(xOffsets = c(1, 2)),
    error = TRUE
  )
  expect_snapshot(
    mapping$setDataTransformations(yFactors = NA_real_),
    error = TRUE
  )
  expect_snapshot(mapping$setDataTransformations(yFactors = Inf), error = TRUE)
  expect_snapshot(
    mapping$setDataTransformations(yFactors = numeric()),
    error = TRUE
  )
  expect_snapshot(
    mapping$setDataTransformations(xOffsets = 1, yFactors = c(studyC = 1)),
    error = TRUE
  )
  expect_snapshot(
    mapping$setDataTransformations(xOffsets = list(studyB = 0.2)),
    error = TRUE
  )
  expect_snapshot(
    mapping$setDataTransformations(xOffsets = c(studyA = 1, studyA = 2)),
    error = TRUE
  )
  expect_identical(
    mapping$dataTransformations,
    twoStudyMapping()$dataTransformations
  )
})

test_that("replacing a data set keeps its transformations and weights", {
  mapping <- twoStudyMapping()
  mapping$setDataTransformations(xOffsets = c(studyB = 0.2))
  mapping$setDataWeights(list(studyB = 2))
  mapping$addObservedDataSets(mapping$observedDataSets$studyB)
  expect_identical(
    mapping$dataTransformations$xOffsets,
    c(studyA = 0, studyB = 0.2)
  )
  expect_identical(mapping$dataWeights, list(studyB = c(2, 2, 2)))
})

test_that("a data set added after transformations were set has none", {
  studyC <- DataSet$new(name = "studyC")
  studyC$setValues(xValues = c(1, 2), yValues = c(15, 25))
  mapping <- twoStudyMapping()
  mapping$setDataTransformations(xOffsets = 0.5)
  expect_no_warning(mapping$addObservedDataSets(studyC))
  expect_identical(
    mapping$dataTransformations$xOffsets,
    c(studyA = 0.5, studyB = 0.5, studyC = 0)
  )
})

test_that("removeObservedDataSet() rejects anything but one string and changes nothing", {
  mapping <- twoStudyMapping()
  mapping$setDataTransformations(xOffsets = 0.5)
  mapping$setDataWeights(list(studyA = 2))
  expect_snapshot(mapping$removeObservedDataSet(1), error = TRUE)
  expect_snapshot(mapping$removeObservedDataSet(character()), error = TRUE)
  expect_snapshot(mapping$removeObservedDataSet(NA_character_), error = TRUE)
  expect_named(mapping$observedDataSets, c("studyA", "studyB"))
  expect_identical(
    mapping$dataTransformations$xOffsets,
    c(studyA = 0.5, studyB = 0.5)
  )
  expect_named(mapping$dataWeights, "studyA")
})

test_that("removeObservedDataSet() stops for a data set that the mapping does not hold", {
  mapping <- twoStudyMapping()
  renameDataSet(mapping, "studyB", "studyB revised")
  expect_snapshot(mapping$removeObservedDataSet("studyB"), error = TRUE)
  expect_named(mapping$observedDataSets, c("studyA", "studyB revised"))
})

test_that("setDataTransformations() stops after the last data set was removed", {
  mapping <- twoStudyMapping()
  mapping$removeObservedDataSet("studyA")
  mapping$removeObservedDataSet("studyB")
  expect_snapshot(mapping$setDataTransformations(xOffsets = 1), error = TRUE)
})

test_that("removing a data set drops its transformations and weights", {
  mapping <- twoStudyMapping()
  studyB <- mapping$observedDataSets$studyB
  mapping$setDataTransformations(xOffsets = 0.2)
  mapping$setDataWeights(list(studyA = 2, studyB = 3))
  mapping$removeObservedDataSet("studyB")
  expect_identical(mapping$dataTransformations$xOffsets, c(studyA = 0.2))
  expect_named(mapping$dataWeights, "studyA")
  expect_snapshot(mapping$addObservedDataSets(studyB))
  expect_identical(
    mapping$dataTransformations$xOffsets,
    c(studyA = 0.2, studyB = 0)
  )
  expect_named(mapping$dataWeights, "studyA")
})

test_that("dataWeights is NULL after the last weighted data set was removed", {
  mapping <- twoStudyMapping()
  studyA <- mapping$observedDataSets$studyA
  mapping$setDataWeights(c(studyA = 2))
  mapping$removeObservedDataSet("studyA")
  expect_null(mapping$dataWeights)

  unweighted <- twoStudyMapping()
  unweighted$removeObservedDataSet("studyA")
  expect_identical(
    capture.output(print(mapping)),
    capture.output(print(unweighted))
  )
  expect_no_warning(mapping$addObservedDataSets(studyA))
})

shortStudyB <- function() {
  studyB <- DataSet$new(name = "studyB")
  studyB$setValues(xValues = c(1, 2), yValues = c(20, 30))
  studyB
}

test_that("replacing a data set with another number of y-values drops its weights", {
  mapping <- twoStudyMapping()
  mapping$setDataWeights(list(studyA = 2, studyB = c(1, 0, 2)))
  expect_snapshot(mapping$addObservedDataSets(shortStudyB()))
  expect_identical(mapping$dataWeights, list(studyA = c(2, 2, 2, 2)))
})

test_that("replacing a data set with new weights does not warn", {
  mapping <- twoStudyMapping()
  mapping$setDataWeights(list(studyA = 2, studyB = c(1, 0, 2)))
  expect_no_warning(
    mapping$addObservedDataSets(shortStudyB(), weights = c(studyB = 3))
  )
  expect_identical(
    mapping$dataWeights,
    list(studyA = c(2, 2, 2, 2), studyB = c(3, 3))
  )

  mapping <- twoStudyMapping()
  mapping$setDataWeights(list(studyB = c(1, 0, 2)))
  expect_no_warning(mapping$addObservedDataSets(shortStudyB(), weights = 3))
  expect_identical(
    mapping$dataWeights,
    list(studyB = c(3, 3))
  )
})

test_that("replacing a data set warns when the call passes weights for another data set only", {
  mapping <- twoStudyMapping()
  mapping$setDataWeights(list(studyA = 2, studyB = c(1, 0, 2)))
  expect_snapshot(
    mapping$addObservedDataSets(shortStudyB(), weights = c(studyA = 3))
  )
  expect_identical(mapping$dataWeights, list(studyA = c(3, 3, 3, 3)))
})

test_that("replacing a data set with invalid weights warns about the dropped weights", {
  mapping <- twoStudyMapping()
  mapping$setDataWeights(list(studyA = 2, studyB = c(1, 0, 2)))
  expect_snapshot(try(
    mapping$addObservedDataSets(
      shortStudyB(),
      weights = list(studyB = c(1, 0, 2))
    ),
    silent = TRUE
  ))
  expect_identical(mapping$dataWeights, list(studyA = c(2, 2, 2, 2)))
})

test_that("one number in addObservedDataSets() reaches only the data sets of the call", {
  studyC <- DataSet$new(name = "studyC")
  studyC$setValues(xValues = c(1, 2), yValues = c(15, 25))
  mapping <- twoStudyMapping()
  mapping$setDataWeights(list(studyA = c(1, 1, 0, 2)))
  expect_snapshot(mapping$addObservedDataSets(studyC, weights = 0.5))
  expect_identical(
    mapping$dataWeights,
    list(studyA = c(1, 1, 0, 2), studyC = c(0.5, 0.5))
  )
})

test_that("a data set without values takes empty weights and loses them when it gets values", {
  mapping <- twoStudyMapping()
  mapping$addObservedDataSets(DataSet$new(name = "studyC"))
  mapping$setDataWeights(list(studyC = numeric()))
  expect_identical(mapping$dataWeights, list(studyC = numeric()))

  studyC <- DataSet$new(name = "studyC")
  studyC$setValues(xValues = c(1, 2), yValues = c(15, 25))
  expect_snapshot(mapping$addObservedDataSets(studyC))
  expect_null(mapping$dataWeights)
})

test_that("a renamed data set keeps its transformations, weights and subject count", {
  renamedMapping <- function() {
    mapping <- twoStudyMapping()
    mapping$setDataTransformations(xOffsets = c(studyB = 0.2))
    mapping$setDataWeights(c(studyB = 2))
    mapping$setSubjectCount(c(studyB = 12))
    renameDataSet(mapping, "studyB", "studyB revised")
    mapping
  }
  # A fresh mapping each, because every getter must follow the rename itself
  expect_named(
    renamedMapping()$observedDataSets,
    c("studyA", "studyB revised")
  )
  expect_identical(
    renamedMapping()$dataTransformations$xOffsets,
    c(studyA = 0, "studyB revised" = 0.2)
  )
  expect_identical(
    renamedMapping()$dataWeights,
    list("studyB revised" = c(2, 2, 2))
  )
  expect_identical(
    renamedMapping()$subjectCount,
    c("studyB revised" = 12L)
  )
})

test_that("a renamed data set can be addressed by its new name", {
  mapping <- twoStudyMapping()
  mapping$setDataTransformations(xOffsets = c(studyB = 0.2))
  renameDataSet(mapping, "studyB", "studyB revised")
  mapping$setDataTransformations(yFactors = c("studyB revised" = 3))
  expect_identical(
    mapping$dataTransformations$yFactors,
    c(studyA = 1, "studyB revised" = 3)
  )

  mapping <- twoStudyMapping()
  renameDataSet(mapping, "studyB", "studyB revised")
  mapping$removeObservedDataSet("studyB revised")
  expect_named(mapping$observedDataSets, "studyA")
})

test_that("data sets that swap their names keep their own transformations", {
  mapping <- twoStudyMapping()
  mapping$setDataTransformations(xOffsets = c(studyA = 1, studyB = 2))
  dataSets <- mapping$observedDataSets
  dataSets$studyA$name <- "studyB"
  dataSets$studyB$name <- "studyA"
  expect_identical(
    mapping$dataTransformations$xOffsets,
    c(studyB = 1, studyA = 2)
  )
})

test_that("a data set added under the old name of a renamed one does not replace it", {
  mapping <- twoStudyMapping()
  mapping$setDataTransformations(xOffsets = c(studyB = 0.2))
  renameDataSet(mapping, "studyB", "studyB revised")
  mapping$addObservedDataSets(shortStudyB())
  expect_identical(
    mapping$dataTransformations$xOffsets,
    c(studyA = 0, "studyB revised" = 0.2, studyB = 0)
  )
})

test_that("a data set renamed to the name of another one stops until the names differ", {
  mapping <- twoStudyMapping()
  mapping$setDataTransformations(xOffsets = c(studyA = 1, studyB = 2))
  studyB <- mapping$observedDataSets$studyB
  studyB$name <- "studyA"
  expect_snapshot(mapping$observedDataSets, error = TRUE)
  studyB$name <- "studyC"
  expect_identical(
    mapping$dataTransformations$xOffsets,
    c(studyA = 1, studyC = 2)
  )
})

test_that("a mapping with two data sets of the same name can be printed and repaired", {
  mapping <- twoStudyMapping()
  mapping$setDataTransformations(xOffsets = c(studyA = 1, studyB = 2))
  renameDataSet(mapping, "studyB", "studyA")
  expect_output(print(mapping), "studyA, studyB")
  mapping$removeObservedDataSet("studyB")
  expect_identical(mapping$dataTransformations$xOffsets, c(studyA = 1))
})

test_that("PIOutputMapping errors when non-function passed to transformResultsFunction", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  expect_error(
    outputMapping$transformResultsFunction("invalid"),
    "non-function"
  )
})

test_that("PIOutputMapping applies transformResultsFunction correctly", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  outputMapping$transformResultsFunction <- function(x) x * 2
  expect_equal(outputMapping$transformResultsFunction(5), 10)
})

test_that("PIOutputMapping cannot set weights when no observed data is present", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  weights <- list(c(1, 2, 3))
  expect_error(
    outputMapping$setDataWeights(weights),
    messages$errorNoObservedDataSets()
  )
})

test_that("PIOutputMapping cannot set weights with invalid input", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  outputMapping$addObservedDataSets(testObservedData())

  weights <- c(1, 2, 3)
  expect_snapshot(outputMapping$setDataWeights(weights), error = TRUE)
})

test_that("PIOutputMapping cannot set weights with invalid dataset label", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  outputMapping$addObservedDataSets(testObservedData())

  weights <- list(invalidLabel = c(1, 2))
  expect_snapshot(outputMapping$setDataWeights(weights), error = TRUE)

  weights <- list(c(1, 2), c(2, 3))
  names(weights) <- c(outputMapping$observedDataSets[[1]]$name, "invalidLabel")
  expect_snapshot(outputMapping$setDataWeights(weights), error = TRUE)
})

test_that("PIOutputMapping cannot set weights when lengths do not match y-values", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  outputMapping$addObservedDataSets(testObservedData())

  label <- outputMapping$observedDataSets[[1]]$name
  weights <- list(c(1, 2))
  names(weights) <- label

  yLen <- length(outputMapping$observedDataSets[[1]]$yValues)
  expect_error(
    outputMapping$setDataWeights(weights),
    messages$errorWeightsVectorLengthMismatch(label, yLen, length(weights[[1]]))
  )
})

test_that("PIOutputMapping can set scalar weights correctly", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  outputMapping$addObservedDataSets(testObservedData())

  label <- outputMapping$observedDataSets[[1]]$name
  weights <- list(2)
  names(weights) <- label

  expect_no_error(outputMapping$setDataWeights(weights))
  expect_equal(
    outputMapping$dataWeights[[label]],
    rep(2, length(outputMapping$observedDataSets[[1]]$yValues))
  )
})

test_that("PIOutputMapping can set weight vectors correctly", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  outputMapping$addObservedDataSets(testObservedData())

  label <- outputMapping$observedDataSets[[1]]$name
  weights <- list(c(rep(2, 5), rep(1.5, 6)))
  names(weights) <- label

  expect_no_error(outputMapping$setDataWeights(weights))
  expect_equal(outputMapping$dataWeights[[label]], weights[[1]])
})

test_that("PIOutputMapping fails with unknown label in weights for multiple datasets", {
  dataSet1 <- DataSet$new(name = "dataSet1")
  dataSet1$setValues(xValues = c(1, 2, 3, 4), yValues = c(10, 20, 30, 40))

  dataSet2 <- DataSet$new(name = "dataSet2")
  dataSet2$setValues(xValues = c(1, 2, 3), yValues = c(20, 30, 40))

  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  outputMapping$addObservedDataSets(dataSet1)
  outputMapping$addObservedDataSets(dataSet2)

  weights <- list(
    dataSet1 = rep(1.5, 4),
    dataSet3 = rep(2, 3) # incorrect label
  )

  expect_snapshot(outputMapping$setDataWeights(weights), error = TRUE)
})

test_that("PIOutputMapping fails with wrong weight length for one of multiple datasets", {
  dataSet1 <- DataSet$new(name = "dataSet1")
  dataSet1$setValues(xValues = c(1, 2, 3, 4), yValues = c(10, 20, 30, 40))

  dataSet2 <- DataSet$new(name = "dataSet2")
  dataSet2$setValues(xValues = c(1, 2, 3), yValues = c(20, 30, 40))

  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  outputMapping$addObservedDataSets(dataSet1)
  outputMapping$addObservedDataSets(dataSet2)

  weights <- list(
    dataSet1 = rep(1.5, 4),
    dataSet2 = rep(2, 4) # incorrect length
  )

  expect_error(
    outputMapping$setDataWeights(weights),
    messages$errorWeightsVectorLengthMismatch("dataSet2", 3, 4)
  )
})

test_that("PIOutputMapping warns if data weights exist and new datasets are added", {
  dataSet1 <- DataSet$new(name = "dataSet1")
  dataSet1$setValues(xValues = c(1, 2, 3, 4), yValues = c(10, 20, 30, 40))

  dataSet2 <- DataSet$new(name = "dataSet2")
  dataSet2$setValues(xValues = c(1, 2, 3), yValues = c(20, 30, 40))

  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  outputMapping$addObservedDataSets(dataSet1)

  weights <- list(dataSet1 = rep(1, 4))
  outputMapping$setDataWeights(weights)

  expect_warning(
    outputMapping$addObservedDataSets(dataSet2),
    messages$warningDataWeightsPresent()
  )
})

test_that("PIOutputMapping can set weight vectors correctly through `addObservedDataSets`", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  label <- testObservedData()[[1]]$name
  weights <- list(c(rep(2, 5), rep(1.5, 6)))
  names(weights) <- label

  expect_no_error(
    outputMapping$addObservedDataSets(testObservedData(), weights = weights)
  )
  expect_equal(outputMapping$dataWeights[[label]], weights[[1]])
})

test_that("setDataWeights() gives the same weights for all three forms", {
  expected <- list(studyA = c(2, 2, 2, 2), studyB = c(2, 2, 2))
  expect_identical(twoStudyMapping()$setDataWeights(2)$dataWeights, expected)
  expect_identical(
    twoStudyMapping()$setDataWeights(c(studyA = 2, studyB = 2))$dataWeights,
    expected
  )
  expect_identical(
    twoStudyMapping()$setDataWeights(list(studyA = 2, studyB = 2))$dataWeights,
    expected
  )
})

test_that("setDataWeights() changes only the named data sets", {
  mapping <- twoStudyMapping()
  mapping$setDataWeights(list(studyA = c(1, 1, 0, 2)))
  mapping$setDataWeights(c(studyB = 0.5))
  expect_identical(
    mapping$dataWeights,
    list(studyA = c(1, 1, 0, 2), studyB = c(0.5, 0.5, 0.5))
  )
  mapping$setDataWeights(c(studyA = 2L))
  expect_identical(mapping$dataWeights$studyA, c(2L, 2L, 2L, 2L))
})

test_that("addObservedDataSets() passes one number to the data sets of the call", {
  dataSets <- twoStudyMapping()$observedDataSets
  mapping <- PIOutputMapping$new(quantity = testQuantity)
  mapping$addObservedDataSets(dataSets, weights = 2)
  expect_identical(
    mapping$dataWeights,
    list(studyA = c(2, 2, 2, 2), studyB = c(2, 2, 2))
  )
})

test_that("setDataWeights() rejects invalid names and changes nothing", {
  mapping <- twoStudyMapping()
  mapping$setDataWeights(list(studyA = 2))
  expect_snapshot(error = TRUE, {
    mapping$setDataWeights(list(2))
    mapping$setDataWeights(list(1, 2))
    mapping$setDataWeights(c(1, 2))
    mapping$setDataWeights(c(studyC = 1))
    mapping$setDataWeights(c(studyA = 1, studyA = 2))
    mapping$setDataWeights(stats::setNames(c(1, 2), c("studyA", "")))
    mapping$setDataWeights(list(studyB = 3, studyC = 1))
  })
  expect_identical(mapping$dataWeights, list(studyA = c(2, 2, 2, 2)))
})

test_that("setDataWeights() rejects invalid values and changes nothing", {
  mapping <- twoStudyMapping()
  mapping$setDataWeights(list(studyA = 2))
  expect_snapshot(error = TRUE, {
    mapping$setDataWeights("2")
    mapping$setDataWeights(NULL)
    mapping$setDataWeights(NA)
    mapping$setDataWeights(NA_real_)
    mapping$setDataWeights(Inf)
    mapping$setDataWeights(-1)
    mapping$setDataWeights(numeric())
    mapping$setDataWeights(list())
    mapping$setDataWeights(list(studyA = "2"))
    mapping$setDataWeights(list(studyA = list(1)))
    mapping$setDataWeights(list(studyA = numeric()))
    mapping$setDataWeights(c(studyA = NaN))
    mapping$setDataWeights(c(studyB = -0.5))
    mapping$setDataWeights(list(studyB = 3, studyA = c(1, NA, 1, 1)))
    mapping$setDataWeights(list(studyB = 3, studyA = c(1, 2)))
  })
  expect_identical(mapping$dataWeights, list(studyA = c(2, 2, 2, 2)))
})

test_that("PIOutputMapping adds data without molecular weight and retrieves it", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  observedData <- testObservedData()
  observedData[[1]]$molWeight <- NA_real_

  expect_no_error(
    outputMapping$addObservedDataSets(
      observedData$`AciclovirLaskinData.Laskin 1982.Group A`
    )
  )
  expect_equal(
    outputMapping$observedDataSets[[1]]$molWeight,
    225.21
  )
})

test_that("PIOutputMapping throws error when unit conversion fails", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  observedData <- testObservedData()

  observedData[[1]]$yDimension <- "Amount"
  observedData[[1]]$yUnit <- "mol"

  expect_error(
    outputMapping$addObservedDataSets(
      observedData[[1]]
    ),
    "Unit conversion failed for quantity .* and observed data .*"
  )
})

test_that("PIOutputMapping errors when mol weight is missing and can't be retrieved", {
  outputMapping <- PIOutputMapping$new(quantity = testQuantity)
  observedData <- testObservedData()
  observedData[[1]]$molWeight <- NA_real_

  mockthat::with_mock(
    `ospsuite::getMolWeightFor` = function(quantity) stop(),
    {
      expect_error(
        outputMapping$addObservedDataSets(
          observedData$`AciclovirLaskinData.Laskin 1982.Group A`
        ),
        "Unit conversion failed for quantity .* and observed data .*"
      )
    }
  )
})

test_that("setSubjectCount() gives one number to every data set of the mapping", {
  mapping <- PIOutputMapping$new(quantity = testQuantity())
  expect_null(mapping$subjectCount)
  mapping$addObservedDataSets(testObservedData())
  mapping$addObservedDataSets(syntheticObservedData())
  mapping$setSubjectCount(13)
  labels <- names(mapping$observedDataSets)
  expect_identical(
    mapping$subjectCount,
    setNames(rep(13L, length(labels)), labels)
  )
})

test_that("setSubjectCount() sets counts by data set label and keeps the others", {
  laskin <- "AciclovirLaskinData.Laskin 1982.Group A"
  synthetic <- "AciclovirDataIndividuals.Aciclovir.Synthetic.id1"
  mapping <- PIOutputMapping$new(quantity = testQuantity())
  mapping$addObservedDataSets(testObservedData())
  mapping$addObservedDataSets(syntheticObservedData()[[synthetic]])
  mapping$setSubjectCount(12)
  mapping$setSubjectCount(setNames(48, synthetic))
  expect_identical(
    mapping$subjectCount,
    setNames(c(12L, 48L), c(laskin, synthetic))
  )
})

test_that("replacing or removing a data set clears its subject count", {
  synthetic <- "AciclovirDataIndividuals.Aciclovir.Synthetic.id1"
  mapping <- PIOutputMapping$new(quantity = testQuantity())
  mapping$addObservedDataSets(testObservedData())
  mapping$addObservedDataSets(syntheticObservedData()[[synthetic]])
  mapping$setSubjectCount(12)
  mapping$addObservedDataSets(testObservedData())
  expect_identical(mapping$subjectCount, setNames(12L, synthetic))
  mapping$removeObservedDataSet(synthetic)
  expect_length(mapping$subjectCount, 0)
})

test_that("setSubjectCount() rejects invalid counts and the binding is read-only", {
  mapping <- PIOutputMapping$new(quantity = testQuantity())
  expect_snapshot(mapping$setSubjectCount(13), error = TRUE)
  mapping$addObservedDataSets(testObservedData())
  expect_snapshot(mapping$setSubjectCount(0), error = TRUE)
  expect_snapshot(mapping$setSubjectCount(2.5), error = TRUE)
  expect_snapshot(mapping$setSubjectCount(NA), error = TRUE)
  expect_snapshot(mapping$setSubjectCount(numeric()), error = TRUE)
  expect_snapshot(mapping$setSubjectCount(c(3, 4)), error = TRUE)
  expect_snapshot(mapping$setSubjectCount(c(unknownStudy = 12)), error = TRUE)
  label <- names(mapping$observedDataSets)[[1]]
  expect_snapshot(
    mapping$setSubjectCount(setNames(c(12, 13), c(label, label))),
    error = TRUE
  )
  expect_snapshot(mapping$setSubjectCount(1e10), error = TRUE)
  expect_snapshot(mapping$subjectCount <- 5, error = TRUE)
})
