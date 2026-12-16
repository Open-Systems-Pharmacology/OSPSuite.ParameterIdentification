# .calculateCensoredContribution

# The coefficient of variation whose log-scale SD sqrt(log(1 + cv^2)) is the
# value 0.086 the recorded log-scale results were calculated with
cvOfSd0086 <- sqrt(exp(0.086^2) - 1)

obsVsPredDf <- readr::read_csv(
  getTestDataFilePath("Aciclovir_obsVsPredDf.csv"),
  show_col_types = FALSE
)

obsDf <- obsVsPredDf[obsVsPredDf$dataType == "observed", ]
predDf <- obsVsPredDf[obsVsPredDf$dataType == "simulated", ]

test_that(".calculateCensoredContribution sums -2 ln of the censoring probabilities", {
  # Simulated values one sigma below, 2.5 sigma above and at the LLOQ
  lloq <- c(1, 1, 2)
  simulated <- c(0.8, 1.5, 2)
  sigma <- c(0.2, 0.2, 0.4)
  expect_equal(
    .calculateCensoredContribution(lloq, simulated, sigma),
    -2 * (log(stats::pnorm(1)) + log(stats::pnorm(-2.5)) + log(0.5))
  )
})

test_that(".calculateCensoredContribution uses the sigma of each LLOQ", {
  # A cv of 0.2 on the LLOQs 1 and 10, both simulated one sigma above
  expect_equal(
    .calculateCensoredContribution(c(1, 10), c(1.2, 12), 0.2 * c(1, 10)),
    -4 * log(stats::pnorm(-1))
  )
  # One sigma for all values
  expect_equal(
    .calculateCensoredContribution(c(1, 10), c(1.2, 10.2), 0.2),
    -4 * log(stats::pnorm(-1))
  )
})

test_that(".calculateCensoredContribution is 0 without censored values", {
  expect_identical(
    .calculateCensoredContribution(numeric(), numeric(), numeric()),
    0
  )
})

test_that(".calculateCensoredContribution keeps growing far above the LLOQ", {
  # 95 and 495 standard deviations above the LLOQ, where the probability
  # itself is zero in double precision
  far <- .calculateCensoredContribution(1, 20, 0.2)
  farther <- .calculateCensoredContribution(1, 100, 0.2)
  expect_equal(far, -2 * stats::pnorm(-95, log.p = TRUE))
  expect_true(is.finite(farther))
  expect_gt(farther, far)
})


# BLQ scoring in the kernel

# Simulated values at 0 to 3 h and observed values at 1, 2 and 3 h with an
# LLOQ of 1 mg/l. The simulated values at the observed times are 5, 1.5 and
# 3.5, and the observed value at 2 h is below the LLOQ.
blqDf <- function(observedX = c(1, 2, 3), observedY = c(5, 0.2, 4)) {
  tibble::tibble(
    dataType = rep(c("simulated", "observed"), c(4, 3)),
    xValues = c(0, 1, 2, 3, observedX),
    yValues = c(6, 5, 1.5, 3.5, observedY),
    xDimension = "Time",
    yDimension = "Concentration (mass)",
    xUnit = "h",
    yUnit = "mg/l",
    lloq = rep(c(NA, 1), c(4, 3)),
    weights = NA_real_
  )
}

test_that("blqMethod substitutes only the observed BLQ values", {
  for (case in list(
    list(blqMethod = "none", substitute = 0.2),
    list(blqMethod = "lloq", substitute = 1),
    list(blqMethod = "lloqHalf", substitute = 0.5)
  )) {
    cost <- .calculateCostMetrics(blqDf(), blqMethod = case$blqMethod)
    expect_identical(cost$residualDetails$yObserved, c(5, case$substitute, 4))
    expect_identical(cost$residualDetails$ySimulated, c(5, 1.5, 3.5))
    expect_equal(cost$modelCost, (1.5 - case$substitute)^2 + (3.5 - 4)^2)
  }
})

test_that("lloqHalf on log values substitutes the log of half the LLOQ", {
  logDf <- blqDf()
  logDf$yValues <- log(logDf$yValues)
  logDf$lloq <- log(logDf$lloq)
  cost <- .calculateCostMetrics(logDf, blqMethod = "lloqHalf", scaling = "log")
  expect_equal(cost$residualDetails$yObserved, log(c(5, 0.5, 4)))
})

test_that(".calculateCostMetrics() works without a weights column", {
  df <- blqDf()
  df$weights <- NULL
  cost <- .calculateCostMetrics(df, blqMethod = "none")
  expect_equal(cost$modelCost, (1.5 - 0.2)^2 + (3.5 - 4)^2)
})

test_that("BLQ substitution under log scaling gives error weights of the linear substituted value", {
  dataSet <- ospsuite::DataSet$new(name = "logError")
  dataSet$xUnit <- ospsuite::ospUnits$Time$min
  dataSet$yDimension <- ospsuite::ospDimensions$`Concentration (molar)`
  dataSet$yUnit <- "µmol/l"
  dataSet$setValues(
    xValues = c(60, 120, 180),
    yValues = c(20, 15, 1.5),
    yErrorValues = c(2, 2, 2)
  )
  dataSet$yErrorType <- ospsuite::DataErrorType$ArithmeticStdDev
  dataSet$yErrorUnit <- "µmol/l"
  dataSet$LLOQ <- 10
  mapping <- PIOutputMapping$new(quantity = testQuantity())
  mapping$addObservedDataSets(dataSet)
  costControl <- PIConfiguration$new()$objectiveFunctionOptions
  costControl$scaling <- "log"
  costControl$residualWeightingMethod <- "error"
  costControl$cv <- 0.2
  for (case in list(
    list(blqMethod = "lloqHalf", substitute = 5),
    list(blqMethod = "lloq", substitute = 10)
  )) {
    costControl$blqMethod <- case$blqMethod
    terms <- .mappingCostTerms(
      simulated = list(xValues = c(60, 120, 180), yValues = c(18, 14, 4)),
      observed = .prepareObservedData(mapping),
      dataWeights = NULL,
      costControl = costControl,
      index = 1L
    )
    expect_equal(terms$yObserved[[3]], log(case$substitute))
    expect_equal(
      terms$errorWeights[[3]],
      1 / sqrt(log(1 + (2 / case$substitute)^2))
    )
  }
})

test_that("lloqHalf substitutes the midpoint of the BLQ interval of data with a y offset", {
  # Transformed values 12 / 7 / 3 with an LLOQ of 3.5, so the BLQ interval is
  # [2, 3.5) with the midpoint 2.75, which is neither the stored BLQ value 3
  # nor half the LLOQ. The error weights follow the linear midpoint.
  observed <- .prepareObservedData(
    transformedLloqMapping(
      yOffsets = c(up = 2),
      lloq = 1.5,
      yErrorValues = c(0.5, 0.5, 0.5)
    )
  )
  costControl <- PIConfiguration$new()$objectiveFunctionOptions
  costControl$blqMethod <- "lloqHalf"
  costControl$residualWeightingMethod <- "error"
  costControl$cv <- 0.2
  for (scaling in c("lin", "log")) {
    costControl$scaling <- scaling
    terms <- .mappingCostTerms(
      simulated = list(xValues = observed$xValues, yValues = c(12, 7, 2.75)),
      observed = observed,
      dataWeights = NULL,
      costControl = costControl,
      index = 1L
    )
    expected <- if (scaling == "log") log(c(12, 7, 2.75)) else c(12, 7, 2.75)
    expect_equal(terms$yObserved, expected, label = scaling)
    expect_equal(terms$rawResiduals, c(0, 0, 0), label = scaling)
    expectedWeight <- if (scaling == "log") {
      1 / sqrt(log(1 + (0.5 / 2.75)^2))
    } else {
      1 / 0.5
    }
    expect_equal(terms$errorWeights[[3]], expectedWeight, label = scaling)
  }
})

# .newModelCost

test_that(".newModelCost builds the canonical schema with index owned by the constructor", {
  result <- .newModelCost(
    modelCost = 12.5,
    negLogLikelihood = 7.25,
    nObservations = 3,
    weightedSSR = 12.5,
    rawSSR = 14.0,
    M3Contribution = 1.5,
    x = c(1, 2, 3),
    yObserved = c(10, 8, 6),
    ySimulated = c(11, 7, 5),
    scaleFactor = c(1, 1, 1),
    errorWeights = c(1, 1, 1),
    robustWeights = c(1, 1, 1),
    userWeights = c(1, 1, 1),
    totalWeights = c(1, 1, 1),
    rawResiduals = c(1, -1, -1),
    weightedResiduals = c(1, -1, -1),
    index = 2
  )

  expect_s3_class(result, "modelCost")
  expect_equal(
    names(result),
    c(
      "modelCost",
      "negLogLikelihood",
      "objectiveType",
      "errorModel",
      "costVariables",
      "residualDetails"
    )
  )
  expect_identical(result$objectiveType, "lsq")
  expect_equal(
    names(result$costVariables),
    c("nObservations", "M3Contribution", "rawSSR", "weightedSSR", "sumLogSigma")
  )
  expect_equal(
    names(result$residualDetails),
    c(
      "index",
      "dataSet",
      "x",
      "yObserved",
      "ySimulated",
      "scaleFactor",
      "errorWeights",
      "robustWeights",
      "userWeights",
      "totalWeights",
      "rawResiduals",
      "weightedResiduals"
    )
  )
  expect_equal(result$residualDetails$index, c(2, 2, 2))
})

test_that(".newModelCost fills a single NA residual row when per-observation vectors are omitted", {
  result <- .newModelCost(
    modelCost = Inf,
    negLogLikelihood = Inf,
    nObservations = 1,
    weightedSSR = Inf
  )

  expect_equal(nrow(result$residualDetails), 1)
  expect_equal(result$residualDetails$x, NA_real_)
  expect_equal(result$residualDetails$index, NA_real_)
  expect_equal(result$residualDetails$dataSet, NA_character_)
})

# negLogLikelihood

# Cost terms of observations at 1, 2 and 3 h with the raw residuals -0.4, -0.7
# and 0.8
likelihoodTerms <- function(userWeights = rep(NA_real_, 3), ...) {
  arguments <- utils::modifyList(
    list(
      simulatedX = c(1, 2, 3),
      simulatedY = c(1, 2, 3),
      observedX = c(1, 2, 3),
      observedY = c(1.4, 2.7, 2.2),
      userWeights = userWeights,
      yErrorValues = NULL,
      yErrorType = NULL,
      residualWeightingMethod = "none",
      robustMethod = "none",
      scaleVar = FALSE,
      cv = 0.2,
      lloq = rep(NA_real_, 3),
      blqMethod = "none",
      scaling = "lin",
      observedYLinear = c(1.4, 2.7, 2.2),
      lloqLinear = rep(NA_real_, 3),
      censored = rep(FALSE, 3),
      lloqHalf = rep(NA_real_, 3),
      lloqHalfLinear = rep(NA_real_, 3),
      index = 1L
    ),
    list(...)
  )
  do.call(.costKernel, arguments)
}
likelihoodResiduals <- c(-0.4, -0.7, 0.8)

# The Gaussian negative log-likelihood with the standard deviations
# `scale / weights`, at the scale that maximizes it
concentratedNegLogLikelihood <- function(residuals, weights = 1) {
  scale <- sqrt(mean((residuals * weights)^2))
  -sum(stats::dnorm(residuals, 0, scale / weights, log = TRUE))
}

test_that("negLogLikelihood concentrates one sigma without error weights", {
  cost <- .combineCostTerms(list(likelihoodTerms()), "none")
  expect_equal(
    cost$negLogLikelihood,
    concentratedNegLogLikelihood(likelihoodResiduals)
  )
  expect_identical(cost$costVariables$sumLogSigma, 0)
  expect_identical(cost$objectiveType, "lsq")
})

test_that("the cost carries the error model of the residual weighting method", {
  expect_identical(
    .combineCostTerms(list(likelihoodTerms()), "none")$errorModel,
    "constant"
  )
  expect_identical(
    .combineCostTerms(list(likelihoodTerms()), "error")$errorModel,
    "dataError"
  )
})

test_that("negLogLikelihood concentrates one sigma over all output mappings", {
  cost <- .combineCostTerms(
    list(
      likelihoodTerms(),
      likelihoodTerms(simulatedY = c(2, 2, 2), index = 2L)
    ),
    "none"
  )
  expect_equal(
    cost$negLogLikelihood,
    concentratedNegLogLikelihood(c(likelihoodResiduals, 0.6, -0.7, -0.2))
  )
})

test_that("negLogLikelihood scales the concentrated sigma by the data weights", {
  dataWeights <- c(2, 1, 0.5)
  cost <- .combineCostTerms(
    list(likelihoodTerms(userWeights = dataWeights)),
    "none"
  )
  expect_equal(
    cost$negLogLikelihood,
    concentratedNegLogLikelihood(likelihoodResiduals, dataWeights)
  )
  expect_equal(cost$costVariables$sumLogSigma, -sum(log(dataWeights)))
})

test_that("negLogLikelihood takes the measured standard deviations with error weights", {
  standardDeviations <- c(0.5, 1, 2)
  cost <- .combineCostTerms(
    list(likelihoodTerms(
      residualWeightingMethod = "error",
      yErrorValues = standardDeviations,
      yErrorType = rep("ArithmeticStdDev", 3)
    )),
    "error"
  )
  expect_equal(
    cost$negLogLikelihood,
    -sum(stats::dnorm(likelihoodResiduals, 0, standardDeviations, log = TRUE))
  )
})

test_that("negLogLikelihood follows scaleVar only with error weights", {
  # Without error weights the scale factor 1 / 3 moves into the concentrated
  # sigma. With error weights it multiplies the measured standard deviations,
  # as in the cost.
  cost <- .combineCostTerms(list(likelihoodTerms(scaleVar = TRUE)), "none")
  expect_equal(
    cost$negLogLikelihood,
    concentratedNegLogLikelihood(likelihoodResiduals)
  )
  expect_equal(cost$costVariables$sumLogSigma, 3 * log(3))

  standardDeviations <- c(0.5, 1, 2)
  cost <- .combineCostTerms(
    list(likelihoodTerms(
      scaleVar = TRUE,
      residualWeightingMethod = "error",
      yErrorValues = standardDeviations,
      yErrorType = rep("ArithmeticStdDev", 3)
    )),
    "error"
  )
  expect_equal(
    cost$negLogLikelihood,
    -sum(stats::dnorm(
      likelihoodResiduals,
      0,
      3 * standardDeviations,
      log = TRUE
    ))
  )
})

test_that("negLogLikelihood leaves out observations with a weight of zero", {
  cost <- .combineCostTerms(
    list(likelihoodTerms(userWeights = c(1, 0, 1))),
    "none"
  )
  expect_equal(
    cost$negLogLikelihood,
    concentratedNegLogLikelihood(likelihoodResiduals[c(1, 3)])
  )
  expect_identical(cost$costVariables$nObservations, 3L)

  noWeight <- .combineCostTerms(
    list(likelihoodTerms(userWeights = c(0, 0, 0))),
    "none"
  )
  expect_identical(noWeight$negLogLikelihood, 0)
})

test_that("negLogLikelihood is finite when bisquare weighting gives a weight of zero", {
  times <- 1:8
  cost <- .combineCostTerms(
    list(likelihoodTerms(
      userWeights = rep(NA_real_, 8),
      simulatedX = times,
      simulatedY = rep(1, 8),
      observedX = times,
      observedY = c(1.1, 0.9, 1.2, 0.8, 1.1, 0.9, 1.05, 50),
      observedYLinear = c(1.1, 0.9, 1.2, 0.8, 1.1, 0.9, 1.05, 50),
      robustMethod = "bisquare",
      lloq = rep(NA_real_, 8),
      lloqLinear = rep(NA_real_, 8),
      censored = rep(FALSE, 8),
      lloqHalf = rep(NA_real_, 8),
      lloqHalfLinear = rep(NA_real_, 8)
    )),
    "none"
  )
  expect_identical(cost$residualDetails$robustWeights[8], 0)
  expect_true(is.finite(cost$negLogLikelihood))
})

# The quantified observations of `blqDf()` have the residuals 0 and -0.5, and
# the censored one a simulated value of 1.5 above its LLOQ of 1
test_that("m3 takes censored observations out of the residuals and scores them with the concentrated sigma", {
  cost <- .calculateCostMetrics(blqDf(), blqMethod = "m3")
  expect_identical(cost$residualDetails$x, c(1, 3))
  expect_equal(cost$costVariables$nObservations, 2)
  sigma <- sqrt(0.5^2 / 2)
  m3 <- -2 * stats::pnorm((1 - 1.5) / sigma, log.p = TRUE)
  expect_equal(cost$costVariables$weightedSSR, 0.25)
  expect_equal(cost$modelCost, 0.25)
  expect_equal(cost$costVariables$M3Contribution, m3)
  expect_equal(
    cost$negLogLikelihood,
    concentratedNegLogLikelihood(c(0, -0.5)) + m3 / 2
  )
})

test_that("m3 with error weights scores censored observations with cv times the LLOQ", {
  df <- blqDf()
  df$yErrorValues <- 0.5
  df$yErrorType <- "ArithmeticStdDev"
  df$yErrorUnit <- "mg/l"
  cost <- .calculateCostMetrics(
    df,
    blqMethod = "m3",
    residualWeightingMethod = "error",
    cv = 0.3
  )
  logProbability <- stats::pnorm((1 - 1.5) / (0.3 * 1), log.p = TRUE)
  expect_equal(cost$costVariables$M3Contribution, -2 * logProbability)
  expect_equal(
    cost$negLogLikelihood,
    -sum(stats::dnorm(c(0, -0.5), 0, 0.5, log = TRUE)) - logProbability
  )
})

# The kernel terms with the second observation censored at an LLOQ of 1,
# where the simulated value is 2
censoredTerms <- function(...) {
  arguments <- utils::modifyList(
    list(
      blqMethod = "m3",
      censored = c(FALSE, TRUE, FALSE),
      lloq = rep(1, 3),
      lloqLinear = rep(1, 3)
    ),
    list(...)
  )
  do.call(likelihoodTerms, arguments)
}

test_that("the censored flag decides which observations m3 censors", {
  # All observed values lie above the LLOQ, and the flagged one is far off
  terms <- censoredTerms(observedY = c(1.4, -50, 2.2))
  expect_identical(terms$scored, c(TRUE, FALSE, TRUE))
  expect_identical(terms$x, c(1, 3))
  expect_identical(terms$nObservations, 2L)
  expect_equal(terms$rawSSR, 0.4^2 + 0.8^2)
  expect_identical(terms$modelCost, terms$weightedSSR)
  expect_identical(terms$censoredLloq, 1)
  expect_identical(terms$censoredSimulated, 2)
})

test_that("the standard deviation of a censored observation follows the error model", {
  weights <- c(NA, 2, NA)
  expect_identical(censoredTerms()$censoredSigmaShape, 1)
  expect_identical(censoredTerms(userWeights = weights)$censoredSigmaShape, 0.5)
  errorTerms <- function(...) {
    censoredTerms(
      userWeights = weights,
      residualWeightingMethod = "error",
      yErrorValues = rep(1.2, 3),
      yErrorType = rep("GeometricStdDev", 3),
      cv = 0.3,
      ...
    )
  }
  expect_equal(
    errorTerms(lloqLinear = rep(4, 3))$censoredSigmaShape,
    0.3 * 4 / 2
  )
  expect_equal(
    errorTerms(scaling = "log")$censoredSigmaShape,
    sqrt(log(1 + 0.3^2)) / 2
  )
})

test_that("scaleVar counts the censored observations of a mapping", {
  # Three observations, all censored: the factor is 1 / 3 and not 1 / 0
  terms <- censoredTerms(censored = rep(TRUE, 3), scaleVar = TRUE)
  expect_identical(terms$nObservations, 0L)
  expect_equal(terms$censoredSigmaShape, rep(3, 3))
  # Without censored observations the factor is as without m3
  expect_identical(
    censoredTerms(censored = rep(FALSE, 3), scaleVar = TRUE)$scaleFactor,
    likelihoodTerms(scaleVar = TRUE)$scaleFactor
  )
})

test_that("a censored time off the simulated grid gets a finite cost", {
  # The observed time differs from the simulated time in the last bit
  terms <- censoredTerms(observedX = c(1, 2 + 2^-51, 3))
  expect_equal(terms$censoredSimulated, 2)
  expect_true(is.finite(
    .combineCostTerms(list(terms), "none")$negLogLikelihood
  ))
})

test_that("an exact fit keeps the censored contribution finite", {
  terms <- censoredTerms(observedY = c(1, 2.7, 3))
  cost <- .combineCostTerms(list(terms), "none")
  expect_identical(cost$costVariables$weightedSSR, 0)
  expect_true(is.finite(cost$costVariables$M3Contribution))
  expect_true(is.finite(cost$negLogLikelihood))
})

test_that("a missing simulated value at a censored time gives the error cost", {
  expect_snapshot(
    terms <- likelihoodTerms(
      blqMethod = "m3",
      observedX = c(1, 2, 5),
      censored = c(FALSE, FALSE, TRUE),
      lloq = rep(1, 3),
      lloqLinear = rep(1, 3)
    )
  )
  expect_identical(terms$modelCost, Inf)
})

test_that("censored observations of all output mappings share the concentrated sigma", {
  cost <- .combineCostTerms(
    list(likelihoodTerms(), censoredTerms(index = 2L)),
    "none"
  )
  residuals <- c(-0.4, -0.7, 0.8, -0.4, 0.8)
  sigma <- sqrt(mean(residuals^2))
  m3 <- -2 * stats::pnorm((1 - 2) / sigma, log.p = TRUE)
  expect_equal(cost$costVariables$M3Contribution, m3)
  expect_equal(
    cost$negLogLikelihood,
    concentratedNegLogLikelihood(residuals) + m3 / 2
  )
})

test_that("data with only censored observations have a likelihood with error weights only", {
  df <- blqDf(observedY = c(0.2, 0.2, 0.2))
  cost <- .calculateCostMetrics(df, blqMethod = "m3")
  expect_equal(cost$costVariables$nObservations, 0)
  expect_identical(cost$costVariables$M3Contribution, Inf)
  expect_identical(cost$negLogLikelihood, Inf)

  df$yErrorValues <- 0.5
  df$yErrorType <- "ArithmeticStdDev"
  df$yErrorUnit <- "mg/l"
  cost <- .calculateCostMetrics(
    df,
    blqMethod = "m3",
    residualWeightingMethod = "error"
  )
  # A cv of 0.2 and simulated values of 5, 1.5 and 3.5
  expect_equal(
    cost$negLogLikelihood,
    -sum(stats::pnorm((1 - c(5, 1.5, 3.5)) / 0.2, log.p = TRUE))
  )
})

test_that("negLogLikelihood is infinite when an output mapping has no cost", {
  cost <- .combineCostTerms(
    list(likelihoodTerms(), .errorCostTerms(index = 2L)),
    "none"
  )
  expect_identical(cost$negLogLikelihood, Inf)
  expect_identical(.pkModelCost(Inf, 1L)$negLogLikelihood, Inf)
})

# .createErrorCostStructure

test_that(".createErrorCostStructure shares the canonical schema with kernel output", {
  kernelOut <- .calculateCostMetrics(obsVsPredDf)
  errorOut <- .createErrorCostStructure()

  expect_equal(
    names(errorOut$costVariables),
    names(kernelOut$costVariables)
  )
  expect_equal(
    names(errorOut$residualDetails),
    names(kernelOut$residualDetails)
  )
  expect_equal(errorOut$modelCost, Inf)
})

test_that(".createErrorCostStructure stamps a non-NA index onto the residual row", {
  errorOut <- .createErrorCostStructure(index = 2)
  expect_equal(errorOut$residualDetails$index, 2)
})

test_that(".createErrorCostStructure counts no observations", {
  expect_equal(.createErrorCostStructure()$costVariables$nObservations, 0)
})

test_that("a mapping whose cost cannot be computed adds no observations to the combined cost", {
  threeObservations <- .costKernel(
    simulatedX = c(0, 1, 2, 3),
    simulatedY = c(1, 2, 3, 2),
    observedX = c(0.5, 1.5, 2.5),
    observedY = c(1.4, 2.7, 2.2),
    userWeights = c(1, 1, 1),
    yErrorValues = NULL,
    yErrorType = NULL,
    residualWeightingMethod = "none",
    robustMethod = "none",
    scaleVar = FALSE,
    cv = 0.2,
    lloq = rep(NA_real_, 3),
    blqMethod = "none",
    scaling = "lin",
    observedYLinear = c(1.4, 2.7, 2.2),
    lloqLinear = rep(NA_real_, 3),
    censored = rep(FALSE, 3),
    lloqHalf = rep(NA_real_, 3),
    lloqHalfLinear = rep(NA_real_, 3),
    index = 1L
  )
  combined <- .combineCostTerms(
    list(threeObservations, .errorCostTerms(index = 2L)),
    "none"
  )
  expect_equal(combined$costVariables$nObservations, 3)
})

# .validateModelCost

test_that(".validateModelCost accepts the cost of the kernel and of a failure", {
  expect_no_error(.validateModelCost(.calculateCostMetrics(obsVsPredDf)))
  expect_no_error(.validateModelCost(.createErrorCostStructure()))
})

test_that(".validateModelCost stops on an object that is not a modelCost", {
  expect_snapshot(.validateModelCost(list(modelCost = 1)), error = TRUE)
})

test_that(".validateModelCost names the missing fields", {
  cost <- .createErrorCostStructure()
  cost$negLogLikelihood <- NULL
  cost$costVariables$weightedSSR <- NULL
  cost$residualDetails$totalWeights <- NULL
  expect_snapshot(.validateModelCost(cost), error = TRUE)
})

test_that(".validateModelCost names a missing table once, without its columns", {
  cost <- .createErrorCostStructure()
  cost$residualDetails <- NULL
  expect_snapshot(.validateModelCost(cost), error = TRUE)
})

# plot.modelCost

test_that("plot.modelCost shows only the raw series when weighting leaves residuals unchanged", {
  result <- .calculateCostMetrics(obsVsPredDf, index = 1)
  # Default weighting is inert, so weighted == raw and the overlay is skipped.
  expect_true(all(
    result$residualDetails$rawResiduals ==
      result$residualDetails$weightedResiduals
  ))
  expect_silent(plot.modelCost(result, legpos = NA))
})

test_that("plot.modelCost overlays the weighted series when weighting changes the residuals", {
  result <- .calculateCostMetrics(obsVsPredDf, robustMethod = "huber")
  # Mirror the predicate that gates the overlay: the weighted series is drawn
  # only when it differs from the raw series.
  expect_false(all(
    result$residualDetails$rawResiduals ==
      result$residualDetails$weightedResiduals
  ))
  vdiffr::expect_doppelganger(
    "model-cost-raw-and-weighted-residuals",
    function() plot.modelCost(result)
  )
})

test_that("plot.modelCost errors on a failed-evaluation cost object with no finite residuals", {
  errorCost <- .createErrorCostStructure()
  expect_true(all(is.na(errorCost$residualDetails$rawResiduals)))
  expect_error(
    plot.modelCost(errorCost),
    regexp = messages$errorNoResidualsToPlot(),
    fixed = TRUE
  )
})

# .calculateHuberWeights

test_that(".calculateHuberWeights calculates correct weights for standard residuals", {
  residuals <- c(-2, -1, 0, 1, 2)
  expected_weights <- c(1, 1, 1, 1, 1)
  expect_equal(
    .calculateHuberWeights(residuals),
    expected_weights,
    tolerance = 0.01
  )
})

test_that(".calculateHuberWeights returns empty vector for empty residuals", {
  residuals <- numeric(0)
  expect_equal(.calculateHuberWeights(residuals), logical(0))
})

# .calculateBisquareWeights

test_that(".calculateBisquareWeights calculates correct weights for standard residuals", {
  residuals <- c(-2, -1, 0, 1, 2)
  expected_weights <- c(0.841, 0.959, 1, 0.959, 0.841)
  expect_equal(
    .calculateBisquareWeights(residuals),
    expected_weights,
    tolerance = 0.01
  )
})

test_that(".calculateBisquareWeights returns empty vector for empty residuals", {
  residuals <- numeric(0)
  expect_equal(.calculateHuberWeights(residuals), logical(0))
})

# calculateCostMetrics

test_that("calculateCostMetrics returns expected cost metrics for valid input data and default parameters", {
  result <- .calculateCostMetrics(obsVsPredDf)
  expect_s3_class(result, "modelCost")
  expect_true(all(
    c("modelCost", "negLogLikelihood", "costVariables", "residualDetails") %in%
      names(result)
  ))
})

test_that("calculateCostMetrics returns correct cost metric values for default parameters", {
  result <- .calculateCostMetrics(obsVsPredDf)
  expect_snapshot_value(result, style = "deparse")
})

test_that("calculateCostMetrics stamps the supplied index onto every residual row", {
  result <- .calculateCostMetrics(obsVsPredDf, index = 7)
  expect_equal(
    result$residualDetails$index,
    rep(7, result$costVariables$nObservations)
  )
})

test_that("calculateCostMetrics returns the indexed error structure when the cost is NA", {
  # Push one observed time beyond the simulated range so interpolation yields
  # NA, which propagates to an NA model cost and triggers the fallback.
  obsVsPredDfNA <- obsVsPredDf
  firstObs <- which(obsVsPredDfNA$dataType == "observed")[1]
  obsVsPredDfNA$xValues[firstObs] <- max(obsVsPredDfNA$xValues) * 10

  expect_warning(
    result <- .calculateCostMetrics(obsVsPredDfNA, index = 5),
    regexp = "Invalid model cost"
  )
  expect_s3_class(result, "modelCost")
  expect_equal(result$modelCost, Inf)
  expect_equal(result$residualDetails$index, 5)
})

test_that("calculateCostMetrics with residualWeightingMethod `none` returns expected results", {
  result <- .calculateCostMetrics(obsVsPredDf, residualWeightingMethod = "none")
  expect_s3_class(result, "modelCost")
  expect_snapshot_value(result$modelCost, tolerance = 1e-3)
})

test_that("calculateCostMetrics rejects removed weighting methods std and mean", {
  expect_error(
    .calculateCostMetrics(obsVsPredDf, residualWeightingMethod = "std"),
    regexp = "std"
  )
  expect_error(
    .calculateCostMetrics(obsVsPredDf, residualWeightingMethod = "mean"),
    regexp = "mean"
  )
})

test_that("calculateCostMetrics with residualWeightingMethod `error` returns expected results", {
  # ArithmeticStdDev
  resultArith <- .calculateCostMetrics(
    obsVsPredDf,
    residualWeightingMethod = "error"
  )
  expect_snapshot_value(resultArith$modelCost, tolerance = 1e-3)

  # GeometricStdDev: the GSD whose SD is the arithmetic SD when y is the
  # geometric mean. With u = exp(sigma^2), CV^2 = u^2 - u, so
  # GSD = exp(sqrt(log((1 + sqrt(1 + 4 * CV^2)) / 2))) where CV = arithSD / y
  obsVsPredDfGeom <- obsVsPredDf
  obs <- obsVsPredDfGeom[obsVsPredDfGeom$dataType == "observed", ]
  validIdx <- !is.na(obs$yErrorValues) & obs$yErrorValues > 0
  cv <- obs$yErrorValues[validIdx] / obs$yValues[validIdx]
  obs$yErrorValues[validIdx] <- exp(sqrt(log((1 + sqrt(1 + 4 * cv^2)) / 2)))
  obsVsPredDfGeom[obsVsPredDfGeom$dataType == "observed", ] <- obs
  obsVsPredDfGeom$yErrorType <- "GeometricStdDev"
  resultGeom <- .calculateCostMetrics(
    obsVsPredDfGeom,
    residualWeightingMethod = "error"
  )
  expect_equal(resultArith$modelCost, resultGeom$modelCost)
})

test_that("the weights in residualDetails reproduce the weighted residuals", {
  # A valid SD for every observation, so that every error weight differs
  # from 1
  withErrors <- obsVsPredDf
  observed <- withErrors$dataType == "observed"
  withErrors$yErrorType <- "ArithmeticStdDev"
  withErrors$yErrorValues[observed] <- 0.1 * withErrors$yValues[observed] + 0.05
  result <- .calculateCostMetrics(
    withErrors,
    residualWeightingMethod = "error",
    robustMethod = "huber"
  )
  details <- result$residualDetails
  expect_equal(
    details$errorWeights * details$robustWeights * details$userWeights,
    details$totalWeights
  )
  expect_equal(
    details$rawResiduals * details$scaleFactor * details$totalWeights,
    details$weightedResiduals
  )
})

test_that("robust methods (huber, bisquare) modify the residuals appropriately", {
  resultHuber <- .calculateCostMetrics(obsVsPredDf, robustMethod = "huber")
  resultBisquare <- .calculateCostMetrics(
    obsVsPredDf,
    robustMethod = "bisquare"
  )
  expect_equal(resultHuber$modelCost, 8.94396, tolerance = 1e-4)
  expect_equal(resultBisquare$modelCost, 4.929464, tolerance = 1e-4)
})

test_that("least squares and M3 methods produce different model costs", {
  obsVsPredDf$lloq <- 2.5
  result_lsq <- .calculateCostMetrics(
    obsVsPredDf,
    blqMethod = "lloqHalf"
  )
  result_m3 <- .calculateCostMetrics(
    obsVsPredDf,
    blqMethod = "m3",
    scaling = "lin",
    cv = 0.2
  )
  expect_true(result_lsq$modelCost != result_m3$modelCost)
})

test_that("kernel costs with an LLOQ equal the recorded values", {
  obsVsPredDf$lloq <- 2.5
  expect_equal(
    .calculateCostMetrics(obsVsPredDf, blqMethod = "lloqHalf")$modelCost,
    679.97101306389038
  )
  expect_equal(
    .calculateCostMetrics(
      obsVsPredDf,
      blqMethod = "m3",
      scaling = "lin",
      cv = 0.2
    )$negLogLikelihood,
    30.861462159377467
  )
})

test_that("calculateCostMetrics correctly scales residuals when scaleVar is TRUE", {
  result_scaled <- .calculateCostMetrics(obsVsPredDf, scaleVar = TRUE)
  result_unscaled <- .calculateCostMetrics(obsVsPredDf, scaleVar = FALSE)
  expect_true(result_scaled$modelCost != result_unscaled$modelCost)
})

test_that("the cost stops without simulated or observed data", {
  for (dataType in c("simulated", "observed")) {
    expect_error(
      .calculateCostMetrics(obsVsPredDf[obsVsPredDf$dataType != dataType, ]),
      messages$errorNoDataForCost(dataType),
      fixed = TRUE
    )
  }

  costControl <- PIConfiguration$new()$objectiveFunctionOptions
  costControl$scaling <- "lin"
  costControl$blqMethod <- "lloqHalf"
  costControl$cv <- 0.2
  observed <- .prepareObservedData(testOutputMapping()[[1]])
  expect_error(
    .mappingCostTerms(
      simulated = list(xValues = c(0, 60), yValues = c(NA, Inf)),
      observed = observed,
      dataWeights = NULL,
      costControl = costControl,
      index = 2L,
      quantityPath = "Organism|A"
    ),
    paste0(
      "No simulated values of output mapping 2 ('Organism|A') enter the ",
      "cost: every value has a time below 0, or a missing or infinite time ",
      "or value."
    ),
    fixed = TRUE
  )
  observed$yValues[] <- NA
  expect_error(
    .mappingCostTerms(
      simulated = list(xValues = c(0, 60), yValues = c(1, 2)),
      observed = observed,
      dataWeights = NULL,
      costControl = costControl,
      index = 2L,
      quantityPath = "Organism|A"
    ),
    paste0(
      "No observed values of output mapping 2 ('Organism|A') enter the ",
      "cost: every value has a time below 0, or a missing or infinite time ",
      "or value. Check the data transformations of the output mapping, for ",
      "example xOffsets."
    ),
    fixed = TRUE
  )
})

test_that("observed times all below 0 stop the call with the output mapping", {
  task <- testPiTask()
  mapping <- task$outputMappings[[1]]
  # Shifts every observed time below 0. The data sets have the same x unit.
  lastTime <- max(unlist(lapply(mapping$observedDataSets, `[[`, "xValues")))
  mapping$setDataTransformations(xOffsets = -(lastTime + 1))
  expect_error(
    task$gridSearch(lower = -0.5, upper = 0.5, totalEvaluations = 2),
    messages$errorNoDataForCost("observed", 1, mapping$quantity$path),
    fixed = TRUE
  )
})

test_that("calculateCostMetrics handles infinite values in xValues and yValues correctly", {
  obsVsPredDfInf <- obsVsPredDf
  obsVsPredDfInf$xValues[1] <- Inf
  obsVsPredDfInf$yValues[1] <- -Inf
  expect_silent(.calculateCostMetrics(obsVsPredDfInf))
})

# observed-data caching

# state-variable parameter routing

test_that("fixture state-variable path is classified as a state variable", {
  sim <- loadSimulation(
    system.file("extdata", "Aciclovir.pkml", package = "ospsuite")
  )
  expect_true(
    getParameter(stateVariableParameterPath, container = sim)$isStateVariable
  )
  expect_false(
    getParameter("Aciclovir|Lipophilicity", container = sim)$isStateVariable
  )
})

test_that("objective function runs with only a state-variable parameter", {
  task <- testStateVariableOnlyTask()
  priv <- task$.__enclos_env__$private
  priv$.batchInitialization()

  # The parameters bucket is empty for this simulation
  simId <- names(priv$.simulations)[[1]]
  expect_length(priv$.model$variableParameters[[simId]], 0L)

  cost <- taskObjective(task)$evaluate(currStartValues(task))
  expect_true(is.finite(cost$modelCost))
})

test_that("simulatedOutputs() returns the simulated rows of a full evaluation", {
  task <- testPiTask()
  priv <- task$.__enclos_env__$private
  priv$.batchInitialization()
  currVals <- currStartValues(task)

  full <- .observedVsPredicted(
    priv$.model$simulate(currVals),
    task$outputMappings
  )[[1]]$toDataFrame()
  fullSimulated <- full[full$dataType == "simulated", , drop = FALSE]
  simulated <- priv$.model$simulatedOutputs(currVals, task$outputMappings)

  expect_length(simulated, 1)
  expect_identical(simulated[[1]]$xValues, fullSimulated$xValues)
  expect_identical(simulated[[1]]$yValues, fullSimulated$yValues)
})

test_that("simulatedOutputs() reads several outputs of one simulation", {
  sim <- loadSimulation(
    system.file("extdata", "Aciclovir.pkml", package = "ospsuite")
  )
  piParameter <- PIParameters$new(
    parameters = list(getParameter("Aciclovir|Lipophilicity", container = sim))
  )
  mappings <- lapply(
    c(
      paste0(
        "Organism|PeripheralVenousBlood|Aciclovir|",
        "Plasma (Peripheral Venous Blood)"
      ),
      "Organism|VenousBlood|Plasma|Aciclovir|Concentration"
    ),
    function(path) {
      mapping <- PIOutputMapping$new(quantity = getQuantity(path, sim))
      mapping$addObservedDataSets(
        testObservedData()$`AciclovirLaskinData.Laskin 1982.Group A`
      )
      mapping
    }
  )
  task <- ParameterIdentification$new(
    simulations = sim,
    parameters = piParameter,
    outputMappings = mappings
  )
  priv <- task$.__enclos_env__$private
  priv$.batchInitialization()
  currVals <- currStartValues(task)

  full <- .observedVsPredicted(
    priv$.model$simulate(currVals),
    task$outputMappings
  )
  simulated <- priv$.model$simulatedOutputs(currVals, task$outputMappings)

  expect_length(simulated, 2)
  for (idx in 1:2) {
    df <- full[[idx]]$toDataFrame()
    df <- df[df$dataType == "simulated", , drop = FALSE]
    expect_identical(simulated[[idx]]$xValues, df$xValues)
    expect_identical(simulated[[idx]]$yValues, df$yValues)
  }
  expect_false(identical(simulated[[1]]$yValues, simulated[[2]]$yValues))
})

test_that(".simulatedValues orders a population result as DataCombined", {
  sim <- freshSimulation()
  # Three individuals with different lipophilicity, so that their values
  # differ at every time
  populationFile <- tempfile(fileext = ".csv")
  on.exit(unlink(populationFile), add = TRUE)
  writeLines(
    c('"IndividualId","Aciclovir|Lipophilicity"', "0,-0.5", "1,0.3", "2,1"),
    populationFile
  )
  results <- runSimulations(
    sim,
    population = loadPopulation(populationFile)
  )[[1]]
  path <- testQuantity(sim)$path

  simulated <- .simulatedValues(results, path, .simulatedTimes(results))
  dataCombined <- DataCombined$new()
  dataCombined$addSimulationResults(results, quantitiesOrPaths = path)
  df <- dataCombined$toDataFrame()

  expect_identical(sort(unique(df$IndividualId)), 0:2)
  expect_identical(simulated$xValues, df$xValues)
  expect_identical(simulated$yValues, df$yValues)
})

# several simulations

test_that(".resolveParameterTargets resolves groups over two simulations", {
  clPath <- paste0(
    "Neighborhoods|Kidney_pls_Kidney_ur|Aciclovir|",
    "Renal Clearances-TS-Aciclovir|TSspec"
  )
  lipophilicityPath <- "Aciclovir|Lipophilicity"
  volumePath <- "Organism|Liver|Volume"
  simulations <- replicate(
    2,
    freshSimulation(),
    simplify = FALSE
  )
  ids <- vapply(simulations, function(sim) sim$root$id, character(1))
  group <- function(path, positions) {
    PIParameters$new(
      parameters = lapply(simulations[positions], function(sim) {
        getParameter(path, container = sim)
      })
    )
  }
  groups <- list(
    # Both simulations, the second one first
    group(clPath, 2:1),
    # Both simulations
    group(lipophilicityPath, 1:2),
    # A path of the second simulation that the second group has, too: the
    # last group wins
    group(lipophilicityPath, 2),
    # A state variable in both simulations
    group(stateVariableParameterPath, 1:2),
    # The same path twice in one group
    group(volumePath, c(1, 1))
  )

  targets <- .resolveParameterTargets(groups)
  expect_identical(names(targets), rev(ids))
  expect_identical(
    targets[[ids[[1]]]],
    list(
      parameterPaths = c(clPath, lipophilicityPath, volumePath),
      parameterGroups = c(1L, 2L, 5L),
      moleculePaths = stateVariableParameterPath,
      moleculeGroups = 4L
    )
  )
  expect_identical(
    targets[[ids[[2]]]],
    list(
      parameterPaths = c(clPath, lipophilicityPath),
      parameterGroups = c(1L, 3L),
      moleculePaths = stateVariableParameterPath,
      moleculeGroups = 4L
    )
  )
})

# The intravenous and the oral Clarithromycin task, and one with both, built
# once for the tests below
clarithromycinTasks <- local({
  tasks <- NULL
  function() {
    if (is.null(tasks)) {
      tasks <<- list(
        both = testClarithromycinTask(),
        IV250 = testClarithromycinTask("IV250"),
        PO250 = testClarithromycinTask("PO250")
      )
      for (task in tasks) {
        task$.__enclos_env__$private$.batchInitialization()
      }
    }
    tasks
  }
})

test_that("the cost of two simulations is the sum of their costs", {
  tasks <- clarithromycinTasks()
  objective <- function(name, values) {
    taskObjective(tasks[[name]])$evaluate(values)
  }
  startValues <- currStartValues(tasks$both)

  for (values in list(startValues, startValues * c(2, 0.5, 1.1))) {
    both <- objective("both", values)
    # The intravenous simulation has only the first two groups
    iv <- objective("IV250", values[1:2])
    po <- objective("PO250", values)

    expect_identical(both$modelCost, po$modelCost + iv$modelCost)
    weightedResiduals <- both$residualDetails$weightedResiduals
    expect_equal(
      both$negLogLikelihood,
      -sum(stats::dnorm(
        weightedResiduals,
        0,
        sqrt(mean(weightedResiduals^2)),
        log = TRUE
      ))
    )
    expect_identical(both$costVariables, po$costVariables + iv$costVariables)
    # The first output mapping is that of the oral simulation, the second
    # that of the intravenous one
    ivRows <- iv$residualDetails
    ivRows$index <- 2L
    expect_identical(both$residualDetails, rbind(po$residualDetails, ivRows))
    expect_identical(unique(both$residualDetails$index), 1:2)
  }
})

test_that("simulatedOutputs() reads the outputs of two simulations", {
  task <- clarithromycinTasks()$both
  priv <- task$.__enclos_env__$private
  currVals <- currStartValues(task)

  full <- .observedVsPredicted(
    priv$.model$simulate(currVals),
    task$outputMappings
  )
  simulated <- priv$.model$simulatedOutputs(currVals, task$outputMappings)

  expect_length(simulated, 2)
  for (idx in 1:2) {
    df <- full[[idx]]$toDataFrame()
    df <- df[df$dataType == "simulated", , drop = FALSE]
    expect_identical(simulated[[idx]]$xValues, df$xValues)
    expect_identical(simulated[[idx]]$yValues, df$yValues)
  }
  # Each simulation has its own output times, those of its observed data
  expect_false(identical(simulated[[1]]$xValues, simulated[[2]]$xValues))
  expect_false(identical(simulated[[1]]$yValues, simulated[[2]]$yValues))
})

test_that("objective function reads the observed data once and reuses them", {
  task <- testPiTask()
  priv <- task$.__enclos_env__$private
  priv$.batchInitialization()
  currVals <- currStartValues(task)
  observedDataReads <- localObservedDataReads()

  expect_null(priv$.data)

  objective <- objectiveClosure(task)
  cost1 <- objective(currVals)
  observedData <- priv$.data$observedData
  expect_false(is.null(observedData))
  expect_equal(observedDataReads$reads, 1)

  cost2 <- objective(currVals)
  objectiveClosure(task)(currVals * 2)
  expect_equal(observedDataReads$reads, 1)
  expect_identical(priv$.data$observedData, observedData)
  expect_identical(cost2, cost1)
})

test_that("observed data equal the observed rows of a full evaluation", {
  task <- testPiTask()
  priv <- task$.__enclos_env__$private
  priv$.batchInitialization()
  currVals <- currStartValues(task)

  full <- .observedVsPredicted(
    priv$.model$simulate(currVals),
    task$outputMappings
  )[[1]]$toDataFrame()
  converted <- ospsuite:::.unitConverter(
    full,
    xUnit = ospsuite::getBaseUnit("Time"),
    yUnit = ospsuite::getBaseUnit(task$outputMappings[[1]]$quantity$dimension)
  )
  # The log transformation of 2.2.0.9009 takes its epsilon from the first,
  # simulated row
  logged <- frozenApplyLogTransformation(converted)
  isObserved <- converted$dataType == "observed"
  expected <- converted[isObserved, , drop = FALSE]

  observed <- taskObjective(task)$observedData[[1]]

  for (column in c(
    "xValues",
    "yValues",
    "yErrorValues",
    "yErrorType",
    "lloq"
  )) {
    expect_identical(observed[[column]], expected[[column]])
  }
  expect_identical(observed$name, as.character(expected$name))
  expect_identical(observed$logYValues, logged$yValues[isObserved])
  expect_identical(observed$logLloq, logged$lloq[isObserved])
})

test_that(".prepareObservedData() gives the midpoint of the transformed BLQ interval", {
  mapping <- transformedLloqMapping(
    yOffsets = c(
      none = 0,
      up = 2,
      toZero = -2,
      below = -3,
      both = 2,
      flipped = 0
    ),
    yFactors = c(
      none = 1,
      up = 1,
      toZero = 1,
      below = 1,
      both = 2,
      flipped = -2
    )
  )
  # ospsuite warns about the LLOQs that are not positive
  observed <- suppressWarnings(.prepareObservedData(mapping))
  expected <- list(
    none = c(lloq = 2, lloqHalf = 1),
    up = c(lloq = 4, lloqHalf = 3),
    toZero = c(lloq = 0, lloqHalf = -1),
    below = c(lloq = -1, lloqHalf = -2),
    both = c(lloq = 8, lloqHalf = 6),
    flipped = c(lloq = NA_real_, lloqHalf = NA_real_)
  )
  for (dataSet in names(expected)) {
    rows <- observed$name == dataSet
    expect_equal(observed$lloq[rows], rep(expected[[dataSet]][["lloq"]], 3))
    expect_equal(
      observed$lloqHalf[rows],
      rep(expected[[dataSet]][["lloqHalf"]], 3),
      label = dataSet
    )
  }
  positive <- observed$name %in% c("none", "up", "both")
  expect_equal(observed$logLloqHalf[positive], log(observed$lloqHalf[positive]))
})

test_that(".prepareObservedData() converts the midpoint to base units", {
  mapping <- transformedLloqMapping(yOffsets = c(up = 2), yUnit = "mmol/l")
  observed <- .prepareObservedData(mapping)
  # LLOQ 4 mmol/l, BLQ interval [2, 4) mmol/l
  expect_equal(observed$lloqHalf, rep(3000, 3))
})

test_that("a data set without an LLOQ has no midpoint", {
  mapping <- transformedLloqMapping(
    yOffsets = c(withLloq = 2, withoutLloq = 2),
    lloq = c(2, NA)
  )
  observed <- .prepareObservedData(mapping)
  withLloq <- observed$name == "withLloq"
  expect_equal(observed$lloqHalf[withLloq], rep(3, 3))
  expect_identical(observed$lloqHalf[!withLloq], rep(NA_real_, 3))
  expect_identical(observed$logLloqHalf[!withLloq], rep(NA_real_, 3))
})

test_that("observed data apply the transformations of each data set to its rows", {
  mapping <- testPiTask()$outputMappings[[1]]
  mapping$addObservedDataSets(syntheticObservedData()[[1]])
  dataSet <- mapping$observedDataSets[[2]]
  second <- dataSet$name
  before <- .prepareObservedData(mapping)
  mapping$setDataTransformations(
    xOffsets = setNames(1, second),
    xFactors = setNames(2, second),
    yOffsets = setNames(0.5, second),
    yFactors = setNames(0.8, second)
  )
  after <- .prepareObservedData(mapping)
  isSecond <- before$name == second
  expect_identical(after$name, before$name)
  expect_identical(after$xValues[!isSecond], before$xValues[!isSecond])
  expect_identical(after$yValues[!isSecond], before$yValues[!isSecond])
  expect_equal(
    after$xValues[isSecond],
    ospsuite::toBaseUnit(
      ospsuite::ospDimensions$Time,
      values = (dataSet$xValues + 1) * 2,
      unit = dataSet$xUnit
    )
  )
  expect_equal(
    after$yValues[isSecond],
    ospsuite::toBaseUnit(
      mapping$quantity,
      values = (dataSet$yValues + 0.5) * 0.8,
      unit = dataSet$yUnit,
      molWeight = dataSet$molWeight,
      molWeightUnit = "g/mol"
    )
  )
})

# The objective function against that of 2.2.0.9009, which calculated the
# cost on data frames (`frozenObjectiveFunction()`, see
# helper-frozen-objective-function.R). Each test builds one task and applies
# several settings to it. A setting sets the scaling of every output mapping
# and every objective function option, so it does not depend on the settings
# applied before it.

# The value of an expression and the messages of its warnings
withWarningMessages <- function(expr) {
  warningMessages <- character()
  value <- withCallingHandlers(expr, warning = function(w) {
    warningMessages <<- c(warningMessages, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = warningMessages)
}

# Sets the scaling of every output mapping (`scaling` is recycled) and every
# objective function option, the given ones and the defaults for the others,
# and initializes the batches, as a public method does. The observed data are
# then read again.
applyCostSetting <- function(
  task,
  scaling = "lin",
  options = list(),
  blq = list()
) {
  mappings <- task$outputMappings
  scaling <- rep_len(scaling, length(mappings))
  for (idx in seq_along(mappings)) {
    mappings[[idx]]$scaling <- scaling[[idx]]
  }
  task$configuration$objectiveFunctionOptions <- utils::modifyList(
    PIConfiguration$new()$objectiveFunctionOptions,
    options
  )
  # m3 needs mle, whichever of the two is set first
  isM3 <- identical(blq$blqMethod, "m3")
  if (isM3) {
    task$configuration$objectiveType <- "mle"
  }
  task$configuration$blqMethod <- blq$blqMethod %||% "lloqHalf"
  if (!isM3) {
    task$configuration$objectiveType <- "lsq"
  }
  task$configuration$blqOptions <- utils::modifyList(
    PIConfiguration$new()$blqOptions,
    blq$blqOptions %||% list()
  )
  task$.__enclos_env__$private$.batchInitialization()
}

# Expects equal results and identical warnings from the objective function and
# from the objective function of 2.2.0.9009, for each parameter value, in this
# order, the objective function in the convention of 2.2.0.9009
# (`asFrozenCost()`). The tolerance absorbs the last-bit differences of sums
# whose terms are added in another order, which show on platforms without
# extended precision. The first evaluation reads the observed data, the later
# ones reuse them.
expectFrozenObjective <- function(task, values, bootstrapSeed = NULL) {
  objective <- taskObjective(task, bootstrapSeed)
  for (value in values) {
    testthat::expect_equal(
      withWarningMessages(asFrozenCost(objective$evaluate(value))),
      withWarningMessages(withoutLikelihood(
        frozenObjectiveFunction(task, value, bootstrapSeed)
      )),
      tolerance = 1e-9
    )
  }
}

# Applies each setting to the task and compares the objective functions
expectFrozenForSettings <- function(task, settings, values) {
  for (setting in settings) {
    do.call(applyCostSetting, c(list(task), setting))
    expectFrozenObjective(task, values)
  }
}

# The model costs for each setting and parameter value, in this order. The
# objective function of 2.2.0.9009 handled BLQ data differently, so data with
# an LLOQ are compared with costs recorded when the BLQ handling moved into
# the kernel.
recordedCosts <- function(task, settings, values) {
  costs <- numeric(0)
  for (setting in settings) {
    do.call(applyCostSetting, c(list(task), setting))
    objective <- taskObjective(task)
    for (value in values) {
      # The warnings are compared with 2.2.0.9009 on the data without LLOQs
      cost <- suppressWarnings(objective$evaluate(value))
      costs <- c(costs, cost$modelCost)
    }
  }
  costs
}

aciclovirPlasmaPaths <- c(
  paste0(
    "Organism|PeripheralVenousBlood|Aciclovir|",
    "Plasma (Peripheral Venous Blood)"
  ),
  "Organism|VenousBlood|Plasma|Aciclovir|Concentration"
)

# A task with the lipophilicity of one Aciclovir simulation as the parameter
# and a list of observed data sets for each output path
aciclovirTask <- function(dataSetsByPath) {
  sim <- freshSimulation()
  ParameterIdentification$new(
    simulations = sim,
    parameters = PIParameters$new(
      parameters = list(ospsuite::getParameter("Aciclovir|Lipophilicity", sim))
    ),
    outputMappings = lapply(names(dataSetsByPath), function(path) {
      mapping <- PIOutputMapping$new(
        quantity = ospsuite::getQuantity(path, sim)
      )
      mapping$addObservedDataSets(dataSetsByPath[[path]])
      mapping
    })
  )
}

# Two outputs of one simulation with the same observed data, optionally with
# an LLOQ, and with data weights for the first output
twoOutputsTask <- function(lloq = NULL, weights = FALSE) {
  data <- testObservedData()$`AciclovirLaskinData.Laskin 1982.Group A`
  if (!is.null(lloq)) {
    data$LLOQ <- lloq
  }
  task <- aciclovirTask(
    stats::setNames(list(data, data), aciclovirPlasmaPaths)
  )
  if (weights) {
    task$outputMappings[[1]]$setDataWeights(
      stats::setNames(list(seq(0.5, 2, length.out = 11)), data$name)
    )
  }
  task
}

lipophilicityValues <- c(-0.097, 0.3)

test_that("objective function equals 2.2.0.9009 for scaling and options", {
  expectFrozenForSettings(
    twoOutputsTask(),
    list(
      list(),
      list(scaling = "log"),
      list(options = list(residualWeightingMethod = "error")),
      list(options = list(robustMethod = "huber")),
      list(scaling = "log", options = list(robustMethod = "bisquare")),
      list(options = list(scaleVar = TRUE))
    ),
    lipophilicityValues
  )
})

test_that("objective function equals 2.2.0.9009 with data weights", {
  expectFrozenForSettings(
    twoOutputsTask(weights = TRUE),
    list(
      list(scaling = c("lin", "log")),
      list(scaling = c("log", "lin"))
    ),
    lipophilicityValues
  )
})

test_that("objective function with an LLOQ gives the recorded costs", {
  costs <- recordedCosts(
    twoOutputsTask(lloq = 0.5),
    list(list(), list(scaling = "log")),
    lipophilicityValues
  )
  expect_equal(
    costs,
    c(
      1220.2393362842672104,
      657.4726692176054712,
      16.3816363783996124,
      10.3372856741677115
    )
  )
})

test_that("objective function with an LLOQ and m3 gives the recorded costs", {
  costs <- recordedCosts(
    twoOutputsTask(lloq = 0.5),
    list(
      list(blq = list(blqMethod = "m3")),
      list(
        scaling = "log",
        blq = list(blqMethod = "m3", blqOptions = list(cv = cvOfSd0086))
      )
    ),
    lipophilicityValues
  )
  expect_equal(
    costs,
    c(
      60.9131927906554012,
      55.8955494516766933,
      11.3753899982947004,
      9.2552232735343321
    )
  )
})

test_that("objective function with two LLOQs in an output mapping gives the recorded costs", {
  dataSets <- testObservedDataMultiple()
  dataSets$dataSet1$LLOQ <- 0.5
  dataSets$dataSet2$LLOQ <- 2
  task <- aciclovirTask(
    stats::setNames(list(dataSets), aciclovirPlasmaPaths[[1]])
  )
  costs <- recordedCosts(
    task,
    list(list(), list(scaling = "log")),
    lipophilicityValues
  )
  expect_equal(
    costs,
    c(
      1412.6285263451634364,
      868.3906019359211541,
      12.9622061142714955,
      9.0495445371042802
    )
  )
  m3Costs <- recordedCosts(
    task,
    list(
      list(blq = list(blqMethod = "m3")),
      list(
        scaling = "log",
        blq = list(blqMethod = "m3", blqOptions = list(cv = cvOfSd0086))
      )
    ),
    lipophilicityValues
  )
  expect_equal(
    m3Costs,
    c(
      55.327987715569670,
      51.633055097101902,
      10.957614639010629,
      10.062463431079028
    )
  )
})

test_that("m3 censors only the observations at or below the LLOQ of their own data set", {
  dataSets <- testObservedDataMultiple()
  # The second data set has no LLOQ, and values below that of the first
  lloq <- stats::median(dataSets$dataSet1$yValues)
  dataSets$dataSet1$LLOQ <- lloq
  censored <- sum(dataSets$dataSet1$yValues <= lloq)
  expect_gt(censored, 0)
  expect_gt(sum(dataSets$dataSet2$yValues <= lloq), 0)
  task <- aciclovirTask(
    stats::setNames(list(dataSets), aciclovirPlasmaPaths[[1]])
  )
  task$configuration$objectiveType <- "mle"
  task$configuration$blqMethod <- "m3"
  cost <- taskObjective(task)$evaluate(lipophilicityValues[[1]])
  expect_identical(
    as.vector(table(cost$residualDetails$dataSet)[c(
      dataSets$dataSet1$name,
      dataSets$dataSet2$name
    )]),
    c(
      length(dataSets$dataSet1$yValues) - censored,
      length(dataSets$dataSet2$yValues)
    )
  )
  expect_gt(cost$costVariables$M3Contribution, 0)
})

test_that("censored values contribute alike in one or in two output mappings", {
  dataSets <- testObservedDataMultiple()
  dataSets$dataSet1$LLOQ <- 0.5
  dataSets$dataSet2$LLOQ <- 2
  # The M3 contribution with the data sets in the given output mappings
  m3Contribution <- function(dataSetsByMapping, scaling, blq) {
    sim <- freshSimulation()
    task <- ParameterIdentification$new(
      simulations = sim,
      parameters = PIParameters$new(
        parameters = list(
          ospsuite::getParameter("Aciclovir|Lipophilicity", sim)
        )
      ),
      outputMappings = lapply(dataSetsByMapping, function(mappingDataSets) {
        mapping <- PIOutputMapping$new(
          quantity = ospsuite::getQuantity(aciclovirPlasmaPaths[[1]], sim)
        )
        mapping$addObservedDataSets(mappingDataSets)
        mapping
      })
    )
    applyCostSetting(task, scaling = scaling, blq = blq)
    taskObjective(task)$evaluate(
      lipophilicityValues[[1]]
    )$costVariables$M3Contribution
  }

  for (setting in list(
    list(
      scaling = "lin",
      blq = list(blqMethod = "m3")
    ),
    list(
      scaling = "log",
      blq = list(blqMethod = "m3", blqOptions = list(cv = cvOfSd0086))
    )
  )) {
    together <- m3Contribution(
      list(unname(dataSets)),
      setting$scaling,
      setting$blq
    )
    separate <- m3Contribution(
      list(dataSets$dataSet1, dataSets$dataSet2),
      setting$scaling,
      setting$blq
    )
    expect_gt(together, 0)
    expect_equal(together, separate)
  }
})

test_that("objective function equals 2.2.0.9009 with observed values of zero", {
  # A zero and a value below the epsilon of the log transformation
  dataSet <- ospsuite::DataSet$new(name = "withZeros")
  dataSet$xUnit <- ospsuite::ospUnits$Time$min
  dataSet$yDimension <- ospsuite::ospDimensions$`Concentration (molar)`
  dataSet$yUnit <- "nmol/l"
  dataSet$setValues(
    xValues = c(30, 60, 120, 240, 480, 720),
    yValues = c(12000, 9000, 0, 3000, 1e-20, 500)
  )
  task <- aciclovirTask(
    stats::setNames(list(dataSet), aciclovirPlasmaPaths[[1]])
  )
  expectFrozenForSettings(
    task,
    list(
      list(),
      list(scaling = "log"),
      list(scaling = "log", options = list(robustMethod = "bisquare"))
    ),
    lipophilicityValues
  )
  # Both values are replaced by the epsilon, in the base unit of the data
  logYValues <- taskObjective(task)$observedData[[1]]$logYValues
  expect_equal(
    logYValues[c(3, 5)],
    rep(log(ospsuite::getOSPSuiteSetting("LOG_SAFE_EPSILON")), 2)
  )
  expect_true(all(is.finite(logYValues)))
})

# Molar data in min with geometric SD
molarDataSet <- function(name, lloq = NULL) {
  dataSet <- ospsuite::DataSet$new(name = name)
  dataSet$xUnit <- ospsuite::ospUnits$Time$min
  dataSet$yDimension <- ospsuite::ospDimensions$`Concentration (molar)`
  dataSet$yUnit <- "nmol/l"
  dataSet$setValues(
    xValues = c(30, 60, 120, 240, 480, 720),
    yValues = c(12000, 9000, 6000, 3000, 1200, 500),
    yErrorValues = c(1.2, 1.3, 1.5, 1.4, 1.8, 2)
  )
  dataSet$yErrorType <- ospsuite::DataErrorType$GeometricStdDev
  if (!is.null(lloq)) {
    dataSet$LLOQ <- lloq
  }
  dataSet
}

# One simulation with two outputs. The first output has three data sets, with
# y transformations: the data of Laskin 1982 (mg/l, arithmetic SD) with a data
# weight, the same data times 1.5 without the last point, with an LLOQ and a
# data weight per point, and molar data. The second output has molar data
# with an LLOQ, with x and y transformations. Without `lloq`, no data set has
# an LLOQ.
severalDataSetsTask <- function(lloq = TRUE) {
  dataSets <- testObservedDataMultiple()
  if (lloq) {
    dataSets$dataSet2$LLOQ <- 1
  }
  task <- aciclovirTask(stats::setNames(
    list(
      c(dataSets, dataSet3 = molarDataSet("dataSet3")),
      molarDataSet("dataSet4", lloq = if (lloq) 1000)
    ),
    aciclovirPlasmaPaths
  ))
  task$outputMappings[[1]]$setDataTransformations(
    yOffsets = 0.05,
    yFactors = 0.9
  )
  task$outputMappings[[1]]$setDataWeights(
    list(dataSet1 = 2, dataSet2 = seq(1, 0.1, length.out = 10))
  )
  # M3 compares the censored observations with the simulated values at the
  # same times, so the transformed times must be times of the simulation
  # results, which are single precision numbers
  task$outputMappings[[2]]$setDataTransformations(
    xOffsets = 2,
    xFactors = 1.5,
    yFactors = 1.2
  )
  task
}

# Without log scaling and error weights: 2.2.0.9009 calculated the error weights
# on the log scale from the log values (#325), see the tests after those of
# `.computeErrorWeights()`
test_that("objective function equals 2.2.0.9009 for several data sets", {
  expectFrozenForSettings(
    severalDataSetsTask(lloq = FALSE),
    list(
      list(),
      list(scaling = "log"),
      list(options = list(residualWeightingMethod = "error")),
      list(
        scaling = c("lin", "log"),
        options = list(robustMethod = "huber", scaleVar = TRUE)
      )
    ),
    lipophilicityValues
  )
})

test_that("evaluate() takes the measured standard deviations with error weights", {
  task <- severalDataSetsTask(lloq = FALSE)
  applyCostSetting(task, options = list(residualWeightingMethod = "error"))
  # The data sets without error values warn and get unit weights
  cost <- withWarningMessages(
    taskObjective(task)$evaluate(lipophilicityValues[[1]])
  )$value
  details <- cost$residualDetails
  expect_equal(
    cost$negLogLikelihood,
    -sum(stats::dnorm(
      details$rawResiduals,
      0,
      1 / details$totalWeights,
      log = TRUE
    ))
  )
})

test_that("objective function for several data sets with LLOQs gives the recorded costs", {
  task <- severalDataSetsTask()
  # Whether the LLOQ and geometric SDs follow the y transformations depends on
  # the ospsuite version, so the recorded costs use the data untransformed in y
  task$outputMappings[[1]]$setDataTransformations(yOffsets = 0, yFactors = 1)
  task$outputMappings[[2]]$setDataTransformations(
    xOffsets = 2,
    xFactors = 1.5,
    yFactors = 1
  )
  costs <- recordedCosts(
    task,
    list(
      list(),
      list(scaling = "log"),
      list(options = list(residualWeightingMethod = "error")),
      list(
        scaling = c("lin", "log"),
        options = list(robustMethod = "huber", scaleVar = TRUE)
      )
    ),
    lipophilicityValues
  )
  expect_equal(
    costs,
    c(
      3737.97005154714361197,
      2036.85337632925234175,
      12.89016745191842261,
      10.41685644516104325,
      3428.44038882649010702,
      1846.48875580170351896,
      0.30434990899737097,
      0.31129713507553064
    )
  )
})

test_that("objective function for several data sets with m3 gives the recorded costs", {
  costs <- recordedCosts(
    severalDataSetsTask(),
    list(
      list(blq = list(blqMethod = "m3")),
      list(
        scaling = "log",
        blq = list(blqMethod = "m3", blqOptions = list(cv = cvOfSd0086))
      )
    ),
    lipophilicityValues
  )
  expect_equal(
    costs,
    c(
      114.594678812093420,
      105.450202280677644,
      32.214127607573282,
      25.253145849389924
    )
  )
})

test_that("objective function equals 2.2.0.9009 for two simulations with grouped parameters", {
  # Mass data, parameter groups over both simulations and over one
  task <- testClarithromycinTask()
  startValues <- currStartValues(task)
  expectFrozenForSettings(
    task,
    list(
      list(),
      list(scaling = "log"),
      list(scaling = c("lin", "log"), options = list(robustMethod = "huber"))
    ),
    list(startValues, startValues * c(2, 0.5, 1.1))
  )
})

test_that("objective function equals 2.2.0.9009 for the Midazolam model", {
  sim <- ospsuite::loadSimulation(
    getTestDataFilePath("Midazolam_Smith_1981_iv_5mg.pkml"),
    loadFromCache = FALSE,
    addToCache = FALSE
  )
  filePath <- getTestDataFilePath("Midazolam_Smith_1981.xlsx")
  dataConfig <- ospsuite::createImporterConfigurationForFile(filePath)
  dataConfig$sheets <- "Smith1981"
  dataConfig$namingPattern <- "{Source}.{Sheet}"
  mapping <- PIOutputMapping$new(
    quantity = ospsuite::getQuantity(
      paste0(
        "Organism|PeripheralVenousBlood|Midazolam|",
        "Plasma (Peripheral Venous Blood)"
      ),
      sim
    )
  )
  mapping$addObservedDataSets(
    ospsuite::loadDataSetsFromExcel(filePath, dataConfig)
  )
  task <- ParameterIdentification$new(
    simulations = sim,
    parameters = lapply(
      c(
        "Midazolam|Lipophilicity",
        "Midazolam-CYP3A4-Patki et al. 2003 rCYP3A4|kcat"
      ),
      function(path) {
        PIParameters$new(parameters = list(ospsuite::getParameter(path, sim)))
      }
    ),
    outputMappings = mapping
  )
  expectFrozenForSettings(
    task,
    list(list(), list(scaling = "log")),
    list(c(3.9, 320), c(3, 600))
  )
})

test_that("objective function equals 2.2.0.9009 with bootstrap weights", {
  # Five individual data sets, the first with a data weight: the bootstrap
  # resamples the weights of the data sets, not their values
  dataSets <- syntheticObservedData()
  task <- aciclovirTask(stats::setNames(
    list(dataSets),
    aciclovirPlasmaPaths[1]
  ))
  mapping <- task$outputMappings[[1]]
  mapping$setDataWeights(stats::setNames(list(2), dataSets[[1]]$name))
  applyCostSetting(task)

  for (seed in 1:2) {
    expectFrozenObjective(task, lipophilicityValues, bootstrapSeed = seed)
    resampled <- PIObservations$new(task$outputMappings)$resample(seed)
    expect_false(identical(
      resampled$outputMappings[[1]]$dataWeights,
      mapping$dataWeights
    ))
  }
  applyCostSetting(task, scaling = "log")
  expectFrozenObjective(task, lipophilicityValues[[2]], bootstrapSeed = 3L)

  # The data of the task are unchanged
  expect_identical(
    mapping$dataWeights,
    stats::setNames(
      list(rep(2, length(dataSets[[1]]$yValues))),
      dataSets[[1]]$name
    )
  )
  expectFrozenObjective(task, lipophilicityValues[[2]])
})

test_that(".combineCostTerms equals the sum of the costs of 2.2.0.9009", {
  kernelTerms <- function(index) {
    .costKernel(
      simulatedX = c(0, 1, 2, 3),
      simulatedY = c(1, 2, 3, 2) * index,
      observedX = c(0.5, 1.5, 2.5),
      observedY = c(1.4, 2.7, 2.2),
      userWeights = c(NA, 2, 0.5),
      yErrorValues = NULL,
      yErrorType = NULL,
      residualWeightingMethod = "none",
      robustMethod = "huber",
      scaleVar = FALSE,
      cv = 0.2,
      lloq = rep(NA_real_, 3),
      blqMethod = "none",
      scaling = "lin",
      observedYLinear = c(1.4, 2.7, 2.2),
      lloqLinear = rep(NA_real_, 3),
      censored = rep(FALSE, 3),
      lloqHalf = rep(NA_real_, 3),
      lloqHalfLinear = rep(NA_real_, 3),
      index = index
    )
  }
  terms <- list(kernelTerms(1L), .errorCostTerms(index = 2L), kernelTerms(3L))
  costs <- lapply(terms, function(t) {
    # The terms that `.combineCostTerms()` turns into the censored contribution
    t[c(
      "nPositiveWeights",
      "scored",
      "censoredLloq",
      "censoredSimulated",
      "censoredSigmaShape",
      "censoredDrawCounts"
    )] <- NULL
    do.call(
      .newModelCost,
      c(
        t,
        negLogLikelihood = NA_real_,
        M3Contribution = if (is.finite(t$modelCost)) 0 else Inf
      )
    )
  })

  expect_identical(
    withoutLikelihood(.combineCostTerms(terms, "none")),
    withoutLikelihood(Reduce(frozenSummarizeCostLists, costs))
  )
  expect_identical(
    asFrozenCost(.createErrorCostStructure(index = 2L)),
    withoutLikelihood(frozenCreateErrorCostStructure(index = 2L))
  )
})

test_that(".combineCostTerms keeps the data sets next to mappings without them", {
  kernelTerms <- function(index, observedY) {
    .costKernel(
      simulatedX = c(0, 1, 2),
      simulatedY = c(1, 2, 3),
      observedX = c(0, 1, 2),
      observedY = observedY,
      userWeights = rep(NA_real_, 3),
      yErrorValues = NULL,
      yErrorType = NULL,
      residualWeightingMethod = "none",
      robustMethod = "none",
      scaleVar = FALSE,
      cv = 0.2,
      index = index,
      lloq = rep(NA_real_, 3),
      blqMethod = "none",
      scaling = "lin",
      observedYLinear = observedY,
      lloqLinear = rep(NA_real_, 3),
      censored = rep(FALSE, 3),
      lloqHalf = rep(NA_real_, 3),
      lloqHalfLinear = rep(NA_real_, 3)
    )
  }
  healthy <- kernelTerms(1L, observedY = c(1.4, 2.7, 2.2))
  healthy$dataSet <- c("rat1", "rat1", "rat2")
  # The squared residual overflows, so the cost is infinite on all three rows
  infinite <- kernelTerms(3L, observedY = c(1.4, 2.7, 1e200))
  expect_identical(infinite$modelCost, Inf)

  combined <- .combineCostTerms(
    list(healthy, .errorCostTerms(index = 2L), infinite),
    "none"
  )
  expect_identical(
    combined$residualDetails$dataSet,
    c("rat1", "rat1", "rat2", rep(NA_character_, 4))
  )
})

test_that("calculateCostMetrics equals 2.2.0.9009 in the settings above", {
  # The data frames of the tests of `.calculateCostMetrics()` above
  naDf <- obsVsPredDf
  firstObserved <- which(naDf$dataType == "observed")[1]
  naDf$xValues[firstObserved] <- max(naDf$xValues) * 10
  geometricDf <- obsVsPredDf
  validErrors <- geometricDf$dataType == "observed" &
    !is.na(geometricDf$yErrorValues) &
    geometricDf$yErrorValues > 0
  cv <- geometricDf$yErrorValues[validErrors] /
    geometricDf$yValues[validErrors]
  geometricDf$yErrorValues[validErrors] <- exp(sqrt(log(1 + cv^2)))
  geometricDf$yErrorType <- "GeometricStdDev"
  lloqDf <- obsVsPredDf
  lloqDf$lloq <- 2.5
  infiniteDf <- obsVsPredDf
  infiniteDf$xValues[1] <- Inf
  infiniteDf$yValues[1] <- -Inf

  settings <- list(
    list(df = obsVsPredDf),
    list(df = obsVsPredDf, index = 7),
    list(df = naDf, index = 5),
    list(df = obsVsPredDf, residualWeightingMethod = "none"),
    list(df = obsVsPredDf, residualWeightingMethod = "error"),
    list(df = geometricDf, residualWeightingMethod = "error"),
    list(df = obsVsPredDf, robustMethod = "huber"),
    list(df = obsVsPredDf, robustMethod = "bisquare"),
    list(df = obsVsPredDf, scaleVar = TRUE),
    list(df = infiniteDf)
  )
  for (setting in settings) {
    expect_identical(
      withWarningMessages(asFrozenCost(do.call(
        .calculateCostMetrics,
        setting
      ))),
      withWarningMessages(withoutLikelihood(
        do.call(frozenCalculateCostMetrics, frozenCostArguments(setting))
      ))
    )
  }
})

test_that("observed data are read again at the start of every public call", {
  task <- testPiTask()
  priv <- task$.__enclos_env__$private
  priv$.batchInitialization()
  currVals <- currStartValues(task)
  costBefore <- objectiveClosure(task)(currVals)$modelCost

  # Public methods start with the batch initialization, so a change of the
  # data transformations between two calls takes effect
  task$outputMappings[[1]]$setDataTransformations(yFactors = 0.5)
  priv$.batchInitialization()
  expect_null(priv$.objective)
  costAfter <- objectiveClosure(task)(currVals)$modelCost

  freshTask <- testPiTask()
  freshTask$outputMappings[[1]]$setDataTransformations(yFactors = 0.5)
  freshPriv <- freshTask$.__enclos_env__$private
  freshPriv$.batchInitialization()

  expect_false(costAfter == costBefore)
  expect_identical(
    costAfter,
    objectiveClosure(freshTask)(currStartValues(freshTask))$modelCost
  )
})

test_that("LLOQ, scaling and weights changed between calls take effect", {
  change <- function(task) {
    mapping <- task$outputMappings[[1]]
    dataSet <- mapping$observedDataSets[[1]]
    dataSet$LLOQ <- stats::median(dataSet$yValues)
    mapping$scaling <- "log"
    mapping$setDataWeights(
      stats::setNames(list(2), names(mapping$observedDataSets))
    )
  }
  gridSearch <- function(task) {
    task$gridSearch(lower = -0.5, upper = 0.5, totalEvaluations = 3)
  }

  task <- testPiTask()
  before <- gridSearch(task)
  change(task)
  after <- gridSearch(task)

  freshTask <- testPiTask()
  change(freshTask)
  expect_false(identical(after$ofv, before$ofv))
  expect_identical(after, gridSearch(freshTask))
})

test_that("a missing simulated value is left out with an LLOQ", {
  costControl <- PIConfiguration$new()$objectiveFunctionOptions
  costControl$scaling <- "lin"
  costControl$blqMethod <- "lloqHalf"
  costControl$cv <- 0.2
  dataSet <- testObservedData()$`AciclovirLaskinData.Laskin 1982.Group A`
  dataSet$LLOQ <- 0.5
  mapping <- PIOutputMapping$new(quantity = testQuantity())
  mapping$addObservedDataSets(dataSet)
  terms <- .mappingCostTerms(
    simulated = list(xValues = c(0, 60, 1e4), yValues = c(0, NA, 1)),
    observed = .prepareObservedData(mapping),
    dataWeights = mapping$dataWeights,
    costControl = costControl,
    index = 1L
  )
  expect_true(is.finite(terms$modelCost))
})

# .computeErrorWeights

test_that(".computeErrorWeights uses exact lognormal SD formula for GeometricStdDev", {
  yValues <- c(10, 20)
  yErrorValues <- c(2.0, 3.0)
  yErrorType <- c("GeometricStdDev", "GeometricStdDev")

  result <- .computeErrorWeights(yValues, yErrorValues, yErrorType)

  # y is the geometric mean, SD = y * exp(sigma^2 / 2) * sqrt(exp(sigma^2) - 1)
  # GSD=2, y=10: sigma^2=0.4805, SD=10*1.2716*0.7854=9.986
  # GSD=3, y=20: sigma^2=1.2069, SD=20*1.8285*1.5308=55.98
  expect_equal(result, c(1 / 9.986, 1 / 55.98), tolerance = 1e-3)
})

test_that(".computeErrorWeights treats y as the geometric mean of a GSD (#332)", {
  # The SD of log-normal samples with median 1 and GSD 2.5 is 1.745
  expect_equal(
    .computeErrorWeights(1, 2.5, "GeometricStdDev"),
    1 / 1.7452,
    tolerance = 1e-4
  )
})

test_that(".computeErrorWeights warns when error weighting falls back to unit weights", {
  yValues <- c(5, 10)
  yErrorValues <- c(0, 0)
  yErrorType <- c("ArithmeticStdDev", "ArithmeticStdDev")

  expect_warning(
    .computeErrorWeights(yValues, yErrorValues, yErrorType),
    regexp = "unit weights"
  )
})

test_that(".computeErrorWeights warns when some GSD error values are invalid", {
  yValues <- c(10, 20, 15)
  yErrorValues <- c(2.0, 0.5, 3.0)
  yErrorType <- c("GeometricStdDev", "GeometricStdDev", "GeometricStdDev")

  expect_warning(
    .computeErrorWeights(yValues, yErrorValues, yErrorType),
    regexp = "unit weights"
  )
})

test_that(".computeErrorWeights weights values of zero or below by an arithmetic SD on the linear scale", {
  expect_no_warning(
    weights <- .computeErrorWeights(
      yValues = c(-1, 0, 2),
      yErrorValues = c(0.5, 0.25, 0.1),
      yErrorType = rep("ArithmeticStdDev", 3),
      scaling = "lin"
    )
  )
  expect_equal(weights, c(2, 4, 10))
})

test_that(".computeErrorWeights warns for an SD of zero at a value of zero or below", {
  expect_warning(
    weights <- .computeErrorWeights(
      yValues = c(-1, 2),
      yErrorValues = c(0, 0.1),
      yErrorType = rep("ArithmeticStdDev", 2),
      scaling = "lin"
    ),
    regexp = "unit weights"
  )
  expect_equal(weights, c(1, 10))
})

test_that(".computeErrorWeights keeps the default weight for values of zero or below on the log scale", {
  expect_no_warning(
    weights <- .computeErrorWeights(
      yValues = c(-1, 2),
      yErrorValues = c(0.5, 0.1),
      yErrorType = rep("ArithmeticStdDev", 2),
      scaling = "log"
    )
  )
  expect_equal(weights, c(1, 1 / sqrt(log(1 + 0.05^2))))
})

test_that(".hasUsableErrorValue follows the weight formulas", {
  yValues <- c(-1, 2, 2, 2, -1, 2)
  yErrorValues <- c(0.5, 0, NA, 1.5, 1.5, 1)
  yErrorType <- c(rep("ArithmeticStdDev", 3), rep("GeometricStdDev", 3))
  expect_identical(
    .hasUsableErrorValue(yValues, yErrorValues, yErrorType, "lin"),
    c(TRUE, FALSE, FALSE, TRUE, FALSE, FALSE)
  )
  expect_identical(
    .hasUsableErrorValue(yValues, yErrorValues, yErrorType, "log"),
    c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE)
  )
  expect_identical(
    .hasUsableErrorValue(2, 0.5, NA_character_, "lin"),
    FALSE
  )
})

test_that(".computeErrorWeights uses log(GSD) as the SD on the log scale", {
  # The SD of the log of a log-normal value is log(GSD), whatever the value,
  # also for values below 1: 1 / log(1.5) = 2.466303, 1 / log(2) = 1.442695
  result <- .computeErrorWeights(
    yValues = c(0.5, 2, 10),
    yErrorValues = c(1.5, 2, 1.5),
    yErrorType = rep("GeometricStdDev", 3),
    scaling = "log"
  )

  expect_equal(result, c(2.466303, 1.442695, 2.466303), tolerance = 1e-6)
})

test_that(".computeErrorWeights converts arithmetic SDs to the log scale", {
  # CV = 0.2 for both values: SD of the log = sqrt(log(1 + 0.2^2)) = 0.198042
  result <- .computeErrorWeights(
    yValues = c(10, 0.5),
    yErrorValues = c(2, 0.1),
    yErrorType = rep("ArithmeticStdDev", 2),
    scaling = "log"
  )

  expect_equal(result, c(5.049429, 5.049429), tolerance = 1e-6)
})

test_that(".computeErrorWeights weights an SD like its GSD on the log scale", {
  # CV = 0.1 and 0.4, and the GSD exp(sqrt(log(1 + CV^2))) of a log-normal
  # value with the same CV: 1 / sqrt(log(1 + CV^2)) = 10.024927 and 2.595696
  yValues <- c(10, 0.5)
  arithmeticSd <- c(1, 0.2)
  gsd <- exp(sqrt(log(1 + (arithmeticSd / yValues)^2)))

  weights <- list(
    arithmetic = .computeErrorWeights(
      yValues = yValues,
      yErrorValues = arithmeticSd,
      yErrorType = rep("ArithmeticStdDev", 2),
      scaling = "log"
    ),
    geometric = .computeErrorWeights(
      yValues = yValues,
      yErrorValues = gsd,
      yErrorType = rep("GeometricStdDev", 2),
      scaling = "log"
    )
  )

  expected <- c(10.024927, 2.595696)
  expect_equal(
    weights,
    list(arithmetic = expected, geometric = expected),
    tolerance = 1e-6
  )
})

test_that(".computeErrorWeights stops when its inputs differ in length", {
  # Two error values, then two error types, for three observations: each case
  # covers one of the two length checks. Without them, R recycles the shorter
  # input, and the error values 1 and 2 give the weights 1, 0.5 and NA (#335)
  yValues <- c(10, 20, 30)
  expect_snapshot(
    .computeErrorWeights(
      yValues = yValues,
      yErrorValues = c(1, 2),
      yErrorType = rep("ArithmeticStdDev", 3)
    ),
    error = TRUE
  )
  expect_snapshot(
    .computeErrorWeights(
      yValues = yValues,
      yErrorValues = c(1, 2, 3),
      yErrorType = rep("ArithmeticStdDev", 2)
    ),
    error = TRUE
  )
})

# Cost terms of an output mapping with log scaling and error weights, for
# observations at 1, 2 and 3 min
logScaleErrorTerms <- function(
  yValues,
  yErrorValues,
  yErrorType = "GeometricStdDev"
) {
  observed <- list(
    name = rep("dataSet", 3),
    xValues = c(1, 2, 3),
    xDimension = rep(ospsuite::ospDimensions$Time, 3),
    yValues = yValues,
    yErrorValues = yErrorValues,
    yErrorType = rep(yErrorType, 3),
    lloq = rep(NA_real_, 3),
    censored = rep(FALSE, 3),
    logYValues = log(yValues),
    logLloq = rep(NA_real_, 3),
    lloqHalf = rep(NA_real_, 3),
    logLloqHalf = rep(NA_real_, 3),
    logEpsilon = 1e-20,
    xUnit = ospsuite::ospUnits$Time$min
  )
  simulated <- list(xValues = 0:4, yValues = c(1, 0.6, 2.2, 11, 5))
  costControl <- list(
    objectiveFunctionType = "lsq",
    blqMethod = "lloqHalf",
    cv = 0.2,
    residualWeightingMethod = "error",
    robustMethod = "none",
    scaleVar = FALSE,
    scaling = "log"
  )
  .mappingCostTerms(simulated, observed, list(), costControl, 1)
}

test_that("GSD weights of a mapping on the log scale are 1 / log(GSD)", {
  # The same GSD for all observations, one of them below 1 (#325)
  terms <- logScaleErrorTerms(c(0.5, 2, 10), rep(1.5, 3))

  # 1 / log(1.5) for every observation
  expect_equal(terms$errorWeights, rep(1 / log(1.5), 3))
})

test_that("arithmetic SD weights of a mapping on the log scale use the CV", {
  # CV = 0.2 for all observations, one of them below 1 (#325):
  # 1 / sqrt(log(1 + 0.2^2))
  terms <- logScaleErrorTerms(
    c(0.5, 2, 10),
    c(0.1, 0.4, 2),
    yErrorType = "ArithmeticStdDev"
  )

  expect_equal(terms$errorWeights, rep(1 / sqrt(log(1 + 0.2^2)), 3))
})

test_that("an invalid error of a value below 1 on the log scale is reported", {
  # The GSD of 1 of the value 0.5 is invalid. 2.2.0.9009 did not report it,
  # because it checked the log value, which is below 0 (#325)
  expect_warning(
    terms <- logScaleErrorTerms(c(0.5, 2, 10), c(1, 1.5, 1.5)),
    regexp = "unit weights"
  )
  expect_equal(terms$errorWeights, c(1, 1 / log(1.5), 1 / log(1.5)))
})

test_that("objective function weights GSDs by 1 / log(GSD) on the log scale", {
  # Molar data with the GSDs 1.2, 1.3, 1.5, 1.4, 1.8 and 2 and values from
  # 0.5 to 12 µmol/l in the base unit, so some log values are below 0
  task <- aciclovirTask(stats::setNames(
    list(list(molarDataSet("dataSet"))),
    aciclovirPlasmaPaths[2]
  ))
  applyCostSetting(
    task,
    scaling = "log",
    options = list(residualWeightingMethod = "error")
  )

  details <- taskObjective(task)$evaluate(lipophilicityValues[[
    1
  ]])$residualDetails

  # 1 / log(GSD), to the single precision in which a DataSet stores values
  expect_equal(
    details$errorWeights,
    1 / log(c(1.2, 1.3, 1.5, 1.4, 1.8, 2)),
    tolerance = 1e-6
  )
})

test_that("objective function weights arithmetic SDs by CV on the log scale", {
  # Molar data in nmol/l with arithmetic SDs in mmol/l. In the base unit
  # µmol/l, the CVs are 0.1 to 0.6, a different one for each observation
  dataSet <- molarDataSet("dataSet")
  dataSet$yErrorType <- ospsuite::DataErrorType$ArithmeticStdDev
  dataSet$yErrorUnit <- "mmol/l"
  dataSet$setValues(
    xValues = dataSet$xValues,
    yValues = dataSet$yValues,
    yErrorValues = c(1.2, 1.8, 1.8, 1.2, 0.6, 0.3) / 1000
  )
  task <- aciclovirTask(stats::setNames(
    list(list(dataSet)),
    aciclovirPlasmaPaths[2]
  ))
  # The first observation, at 30 min, moves to -10 min and is not used
  task$outputMappings[[1]]$setDataTransformations(xOffsets = -40)
  applyCostSetting(
    task,
    scaling = "log",
    options = list(residualWeightingMethod = "error")
  )

  details <- taskObjective(task)$evaluate(lipophilicityValues[[
    1
  ]])$residualDetails

  # 1 / sqrt(log(1 + CV^2)) for the CVs 0.2 to 0.6, to the single precision
  # in which a DataSet stores values
  expect_equal(
    details$errorWeights,
    1 / sqrt(log(1 + c(0.2, 0.3, 0.4, 0.5, 0.6)^2)),
    tolerance = 1e-6
  )
})

test_that("an observation drawn k times scores like k observations", {
  # The quantified observation at 1 and the censored one at 2 are drawn twice,
  # the one at 3 once
  rows <- c(1, 1, 2, 2, 3)
  observedY <- c(1.4, 0.5, 2.2)
  for (method in c("none", "error")) {
    score <- function(rows, ...) {
      terms <- censoredTerms(
        observedX = rows,
        observedY = observedY[rows],
        observedYLinear = observedY[rows],
        censored = rows == 2,
        lloq = rep(1, length(rows)),
        lloqLinear = rep(1, length(rows)),
        lloqHalf = rep(0.5, length(rows)),
        lloqHalfLinear = rep(0.5, length(rows)),
        residualWeightingMethod = method,
        yErrorValues = rep(0.3, length(rows)),
        yErrorType = rep("ArithmeticStdDev", length(rows)),
        ...
      )
      .combineCostTerms(list(terms), method)
    }
    duplicated <- score(rows, userWeights = rep(3, 5))
    # A draw multiplies the data weight of 3 by the square root of the count
    drawn <- score(
      1:3,
      userWeights = 3 * sqrt(c(2, 2, 1)),
      drawCounts = c(2, 2, 1)
    )
    expect_equal(drawn$negLogLikelihood, duplicated$negLogLikelihood)
    expect_equal(
      drawn$costVariables$M3Contribution,
      duplicated$costVariables$M3Contribution
    )
  }
})
