#' @title Calculate Cost Metrics for Model Evaluation
#'
#' @description Internal utility to calculate the residual-based cost metrics
#' of one output mapping from a data frame of simulated and observed data, for
#' example that of a `DataCombined` object. The objective function calculates
#' the same cost on numeric vectors with `.mappingCostTerms()`. Both use
#' `.costKernel()`. Without LLOQ data, the tests compare both with the
#' calculation of version 2.2.0.9009 by `identical()` (see
#' `tests/testthat/helper-frozen-objective-function.R`). With LLOQ data, whose
#' handling changed since, they compare both with recorded costs.
#'
#' @param df A dataframe containing the combined data for simulation and
#'   observation. Supports dataframes created from a `DataCombined` object via
#'   `$toDataFrame()`. Must include columns for `dataType`, `xValues`,
#'   `yValues`, and optionally `yErrorValues` and `yErrorType` if
#'   `residualWeightingMethod = "error"`. The error type must be one of
#'   `"ArithmeticStdDev"`, `"GeometricStdDev"`.
#' @param blqMethod A `BLQMethods` value selecting how observations at or
#'   below their LLOQ (column `lloq`) contribute to the cost. Defaults to
#'   `"none"`.
#' @param residualWeightingMethod A string indicating the method to weight the
#'   residuals. Options include `"none"` (default) and `"error"`.
#' @param robustMethod A string indicating the robust method to apply to the
#'   residuals. Options include `"none"` (default), `"huber"`, and `"bisquare"`.
#' @param scaleVar A boolean indicating whether to scale residuals by the number
#'   of observations. Defaults to `FALSE`.
#' @param index Output-mapping index stored on every `residualDetails` row.
#'   Defaults to `NA_real_`.
#' @param scaling Scale of `yValues` and `lloq`, `"lin"` (default) or `"log"`,
#'   for half the LLOQ, the SD of a censored observation and the error
#'   weights. The error weights of `"log"` need linear values, which a data
#'   frame on the log scale does not carry, so error weighting is meant for
#'   `"lin"` only.
#' @param cv Coefficient of variation of a measurement at the LLOQ, for
#'   `blqMethod = "m3"`. Defaults to that of `BLQOptions`.
#'
#' @details The function calculates the residuals between the simulated and
#' observed values, applies the specified weighting method, and computes the
#' cost metrics.
#'
#' @return A cost metrics summary list containing the following fields:
#' - `modelCost`: The total cost calculated from the scaled sum of squared residuals.
#' - `negLogLikelihood`: The negative log-likelihood of the fit, see
#'   `.combineCostTerms()`.
#' - `objectiveType`: The objective function type, `"lsq"`.
#' - `costVariables`: A dataframe with details on the cost calculations.
#' - `residualDetails`: A dataframe with the calculated residuals and their weights.
#' The summary has the class `modelCost`.
#'
#' @examples
#' \dontrun{
#'
#' # Assuming DataCombined is a valid ospsuite DataCombined object
#' df <- DataCombined$toDataFrame()
#'
#' # Calculate cost metrics
#' costMetrics <- .calculateCostMetrics(df, residualWeightingMethod = "error", scaleVar = TRUE)
#'
#' # View model cost
#' print(costMetrics$modelCost)
#' }
#'
#' @keywords internal
#' @noRd
.calculateCostMetrics <- function(
  df,
  blqMethod = "none",
  residualWeightingMethod = "none",
  robustMethod = "none",
  scaleVar = FALSE,
  index = NA_real_,
  scaling = "lin",
  cv = BLQOptions$cv
) {
  # Validate input dataframe structure
  ospsuite.utils::validateIsOfType(df, "tbl_df")
  ospsuite.utils::validateIsIncluded(
    c(
      "dataType",
      "xDimension",
      "yDimension",
      "xValues",
      "yValues",
      "xUnit",
      "yUnit"
    ),
    colnames(df)
  )
  ospsuite.utils::validateIsOfLength(unique(df$xUnit), 1)
  ospsuite.utils::validateIsOfLength(unique(df$yUnit), 1)
  ospsuite.utils::validateIsIncluded(unique(df$xDimension), "Time")

  # Ensure methods are recognized
  ospsuite.utils::validateEnumValue(
    residualWeightingMethod,
    residualWeightingOptions
  )
  if (residualWeightingMethod == "error") {
    ospsuite.utils::validateIsIncluded(
      c("yErrorValues", "yErrorUnit", "yErrorType"),
      colnames(df)
    )
  }
  ospsuite.utils::validateEnumValue(robustMethod, robustMethodOptions)

  # Handle infinite values and negative times
  df <- df[.finiteValues(df$xValues, df$yValues), ]

  # Splitting dataframe into simulated and observed data
  simulatedData <- df[df$dataType == "simulated", ]
  simulatedData <- simulatedData[!is.na(simulatedData$yValues), ]
  observedData <- df[df$dataType == "observed", ]
  observedData <- observedData[!is.na(observedData$yValues), ]

  # Ensuring there is enough data to perform calculations
  if (NROW(simulatedData) < 1 | is.null(simulatedData)) {
    stop(messages$errorNoDataForCost("simulated"))
  }
  if (NROW(observedData) < 1 | is.null(observedData)) {
    stop(messages$errorNoDataForCost("observed"))
  }

  # Applying M3 method for censored error calculation
  censoredContribution <- 0
  if (blqMethod == "m3") {
    censoredContribution <- .calculateCensoredContribution(
      observed = observedData,
      simulated = simulatedData,
      scaling = scaling,
      cv = cv
    )
  }

  # The data frame carries no data transformations, so the BLQ interval
  # starts at zero
  lloq <- observedData$lloq %||% rep(NA_real_, nrow(observedData))
  costTerms <- .costKernel(
    simulatedX = simulatedData[["xValues"]],
    simulatedY = simulatedData[["yValues"]],
    observedX = observedData[["xValues"]],
    observedY = observedData[["yValues"]],
    userWeights = observedData[["weights"]] %||%
      rep(NA_real_, nrow(observedData)),
    yErrorValues = observedData[["yErrorValues"]],
    yErrorType = observedData[["yErrorType"]],
    residualWeightingMethod = residualWeightingMethod,
    robustMethod = robustMethod,
    scaleVar = scaleVar,
    censoredContribution = censoredContribution,
    index = index,
    lloq = lloq,
    blqMethod = blqMethod,
    scaling = scaling,
    observedYLinear = observedData[["yValues"]],
    lloqLinear = lloq,
    censored = .isBlqValues(observedData[["yValues"]], lloq),
    lloqHalf = if (scaling == "log") lloq - log(2) else lloq / 2,
    lloqHalfLinear = lloq / 2
  )

  .combineCostTerms(list(costTerms), residualWeightingMethod)
}

#' Cost terms of one output mapping
#'
#' @description Interpolates the simulated values at the observed times and
#'   calculates the residuals, their weights and the cost of one output
#'   mapping. Shared by `.calculateCostMetrics()` and the objective function.
#'   The values must be finite, with times of at least zero.
#'
#' @param simulatedX,simulatedY Simulated times and values.
#' @param observedX,observedY Observed times and values.
#' @param userWeights Data weights of the observations, `NA` for none.
#' @param yErrorValues,yErrorType Error values and error types of the
#'   observations, used when `residualWeightingMethod` is `"error"`.
#' @param residualWeightingMethod,robustMethod,scaleVar Options of the
#'   objective function, see `.calculateCostMetrics()`.
#' @param censoredContribution Contribution of the censored observations
#'   (M3 method), 0 otherwise.
#' @param index Output-mapping index stored on every `residualDetails` row.
#' @param lloq LLOQ of the observations on the scale of `observedY`, `NA` for
#'   none.
#' @param blqMethod A `BLQMethods` value. `lloq` and `lloqHalf` substitute the
#'   observed values flagged in `censored`, `none` and `m3` keep them.
#' @param scaling Scale of `simulatedY` and `observedY`, `"lin"` or `"log"`.
#' @param observedYLinear,lloqLinear Observed values and LLOQ on the linear
#'   scale, for the error weights. The same as `observedY` and `lloq` for
#'   `scaling = "lin"`.
#' @param censored Logical vector, `TRUE` for a BLQ observation, whose
#'   observed value `blqMethod` substitutes.
#' @param lloqHalf,lloqHalfLinear Midpoint of the BLQ interval of the
#'   observations on the scale of `observedY` and on the linear scale, `NA`
#'   for none.
#'
#' @return A list of cost terms for `.combineCostTerms()`. When the model cost
#'   is `NA`, a warning and the terms of `.createErrorCostStructure()`.
#' @keywords internal
#' @noRd
.costKernel <- function(
  simulatedX,
  simulatedY,
  observedX,
  observedY,
  userWeights,
  yErrorValues,
  yErrorType,
  residualWeightingMethod,
  robustMethod,
  scaleVar,
  censoredContribution,
  index,
  lloq,
  blqMethod,
  scaling,
  observedYLinear,
  lloqLinear,
  censored,
  lloqHalf,
  lloqHalfLinear
) {
  # Interpolating simulated Y values based on observed X values if applicable
  if (length(unique(simulatedX)) > 1) {
    simulatedYApprox <- stats::approx(
      simulatedX,
      simulatedY,
      xout = observedX
    )$y
  } else {
    simulatedYApprox <- simulatedY[match(observedX, simulatedX)]
  }

  # Substitute on both scales. The linear values give the error weights
  observedYLinear <- .applyBlqSubstitution(
    observedYLinear,
    lloqLinear,
    lloqHalfLinear,
    censored,
    blqMethod
  )
  observedY <- .applyBlqSubstitution(
    observedY,
    lloq,
    lloqHalf,
    censored,
    blqMethod
  )

  # Calculate raw residuals
  rawResiduals <- simulatedYApprox - observedY

  # Scaling residuals by the number of observations if requested
  scaleFactor <- if (scaleVar) 1 / length(observedY) else 1
  normalizedResiduals <- rawResiduals * scaleFactor

  # Compute user-defined weights if available
  userWeights[is.na(userWeights)] <- 1

  # Determining the method for residual weighting
  errorWeights <-
    switch(
      residualWeightingMethod,
      "none" = 1,
      "error" = .computeErrorWeights(
        yValues = observedYLinear,
        yErrorValues = yErrorValues,
        yErrorType = yErrorType,
        scaling = scaling
      )
    )

  # Calculate robust weights based on the specified robust method
  robustWeights <- switch(
    robustMethod,
    "huber" = .calculateHuberWeights(normalizedResiduals),
    "bisquare" = .calculateBisquareWeights(normalizedResiduals),
    rep(1, length(normalizedResiduals))
  )

  # Weight and organizing residuals
  totalWeights <- errorWeights * userWeights * robustWeights
  weightedResiduals <- normalizedResiduals * totalWeights

  weightedSSR <- sum(weightedResiduals^2)

  # The standard deviation of a residual is proportional to the inverse of
  # its applied weight. A weight of zero carries no likelihood information.
  appliedWeights <- scaleFactor * totalWeights
  hasWeight <- appliedWeights > 0

  # Ensure that the modelCost calculation does not result in NA
  if (is.na(weightedSSR + censoredContribution)) {
    warning(
      "Invalid model cost detected (NA). ",
      "Returning infinite error cost structure."
    )
    return(.errorCostTerms(index = index))
  }

  list(
    modelCost = weightedSSR + censoredContribution,
    nObservations = length(rawResiduals),
    nPositiveWeights = sum(hasWeight),
    sumLogSigma = -sum(log(appliedWeights[hasWeight])),
    M3Contribution = censoredContribution,
    rawSSR = sum(rawResiduals^2),
    weightedSSR = weightedSSR,
    x = observedX,
    yObserved = observedY,
    ySimulated = simulatedYApprox,
    scaleFactor = scaleFactor,
    errorWeights = errorWeights,
    robustWeights = robustWeights,
    userWeights = userWeights,
    totalWeights = totalWeights,
    rawResiduals = rawResiduals,
    weightedResiduals = weightedResiduals,
    index = index
  )
}

#' Cost terms of one output mapping in the objective function
#'
#' @description Applies the log transformation and the data weights to the
#'   simulated values and the prepared observed data of one output mapping and
#'   calculates its cost terms, BLQ handling included, with `.costKernel()`.
#'
#' @param simulated A list with `xValues` and `yValues`, the simulated values
#'   in base units (see `.simulatedValues()`).
#' @param observed The prepared observed data of the output mapping (see
#'   `.prepareObservedData()`).
#' @param dataWeights The data weights of the output mapping, a named list by
#'   data set.
#' @param costControl The objective function options, with the scaling of the
#'   output mapping as `scaling`, and `blqMethod` and `cv`.
#' @param index Index of the output mapping.
#' @param quantityPath Path of the quantity of the output mapping, for the
#'   message when no simulated or observed values enter the cost.
#'
#' @return A list of cost terms for `.combineCostTerms()`.
#' @keywords internal
#' @noRd
.mappingCostTerms <- function(
  simulated,
  observed,
  dataWeights,
  costControl,
  index,
  quantityPath = NULL
) {
  simulatedY <- simulated$yValues
  if (costControl$scaling == "log") {
    simulatedY <- ospsuite.utils::logSafe(
      simulatedY,
      epsilon = observed$logEpsilon,
      base = exp(1)
    )
    observedY <- observed$logYValues
    lloq <- observed$logLloq
    lloqHalf <- observed$logLloqHalf
  } else {
    observedY <- observed$yValues
    lloq <- observed$lloq
    lloqHalf <- observed$lloqHalf
  }

  # Data weights by data set, NA where the output mapping has none
  userWeights <- rep(NA_real_, length(observedY))
  for (dataSet in names(dataWeights)) {
    rows <- observed$name == dataSet
    userWeights[rows] <- dataWeights[[dataSet]][observed$dataSetIndex[rows]]
  }

  keepSimulated <- .finiteValues(simulated$xValues, simulatedY)
  keepObserved <- .finiteValues(observed$xValues, observedY)
  simulatedX <- simulated$xValues[keepSimulated]
  simulatedY <- simulatedY[keepSimulated]
  observedX <- observed$xValues[keepObserved]
  observedY <- observedY[keepObserved]

  # Ensuring there is enough data to perform calculations
  if (length(simulatedX) < 1) {
    stop(
      messages$errorNoDataForCost("simulated", index, quantityPath),
      call. = FALSE
    )
  }
  if (length(observedX) < 1) {
    stop(
      messages$errorNoDataForCost("observed", index, quantityPath),
      call. = FALSE
    )
  }

  # Applying M3 method for censored error calculation
  censoredContribution <- 0
  if (costControl$blqMethod == "m3" && any(is.finite(observed$lloq))) {
    censoredContribution <- .calculateCensoredContribution(
      observed = data.frame(
        xValues = observedX,
        xUnit = observed$xUnit,
        xDimension = observed$xDimension[keepObserved],
        yValues = observedY,
        lloq = lloq[keepObserved]
      ),
      simulated = data.frame(
        xValues = simulatedX,
        xUnit = observed$xUnit,
        xDimension = ospsuite::ospDimensions$Time,
        yValues = simulatedY
      ),
      scaling = costControl$scaling,
      cv = costControl$cv
    )
  }

  costTerms <- .costKernel(
    simulatedX = simulatedX,
    simulatedY = simulatedY,
    observedX = observedX,
    observedY = observedY,
    userWeights = userWeights[keepObserved],
    yErrorValues = observed$yErrorValues[keepObserved],
    yErrorType = observed$yErrorType[keepObserved],
    residualWeightingMethod = costControl$residualWeightingMethod,
    robustMethod = costControl$robustMethod,
    scaleVar = costControl$scaleVar,
    censoredContribution = censoredContribution,
    index = index,
    lloq = lloq[keepObserved],
    blqMethod = costControl$blqMethod,
    scaling = costControl$scaling,
    observedYLinear = observed$yValues[keepObserved],
    lloqLinear = observed$lloq[keepObserved],
    censored = observed$censored[keepObserved],
    lloqHalf = lloqHalf[keepObserved],
    lloqHalfLinear = observed$lloqHalf[keepObserved]
  )
  # The error cost terms have one row of `NA` values and no data set
  if (is.finite(costTerms$modelCost)) {
    costTerms$dataSet <- observed$name[keepObserved]
  }
  costTerms
}

#' Values that enter the cost
#'
#' @description Keeps the values with a finite time of at least zero and a
#'   finite value. Used by `.calculateCostMetrics()` and the objective
#'   function.
#'
#' @param xValues,yValues Times and values.
#' @return A logical vector.
#' @keywords internal
#' @noRd
.finiteValues <- function(xValues, yValues) {
  xValues[xValues == Inf | xValues == -Inf] <- NA
  yValues[yValues == Inf | yValues == -Inf] <- NA
  xValues[xValues < 0] <- NA
  !(is.na(xValues) | is.na(yValues))
}

#' Combine the cost terms of all output mappings
#'
#' @description Sums the scalar cost terms of the output mappings in their
#'   order and binds their per-observation terms into one `modelCost` object,
#'   in one step. The model cost, the cost variables and the rows are identical
#'   to adding the `modelCost` objects of the output mappings one after the
#'   other and binding their rows, as the objective function of version
#'   2.2.0.9009 did.
#'
#'   The negative log-likelihood is calculated once for all output mappings,
#'   because they share the residual scale that is concentrated without error
#'   weights. It counts the observations with a positive weight, includes the
#'   censored contribution, and is infinite when a mapping has no cost.
#'
#'   It is the likelihood of the residuals as the cost weights them. The
#'   standard deviation of a residual is proportional to the inverse of its
#'   applied weight, so data weights, robust weights and `scaleVar` change it,
#'   also with error weights. With a robust method the weights depend on the
#'   residuals, and the values of two fits cannot be compared. The residuals
#'   are on the scale of the cost, so values with linear and with log scaling
#'   cannot be compared either. With `blqMethod = "m3"` a BLQ observation
#'   contributes its residual and its censored contribution, as in the model
#'   cost and with the scale of the model cost.
#'
#' @param costTerms A list of results of `.costKernel()`, one per output
#'   mapping.
#' @param residualWeightingMethod One of `residualWeightingOptions`, which
#'   selects the error model of the likelihood.
#' @return A `modelCost` object.
#' @keywords internal
#' @noRd
.combineCostTerms <- function(costTerms, residualWeightingMethod) {
  sumOf <- function(field) Reduce(`+`, lapply(costTerms, `[[`, field))
  rowFields <- c(
    "x",
    "yObserved",
    "ySimulated",
    "scaleFactor",
    "errorWeights",
    "robustWeights",
    "userWeights",
    "totalWeights",
    "rawResiduals",
    "weightedResiduals",
    "index"
  )
  rows <- lapply(rowFields, function(field) {
    unlist(
      lapply(costTerms, function(terms) {
        rep_len(terms[[field]], length(terms$x))
      }),
      use.names = FALSE
    )
  })
  names(rows) <- rowFields
  rows$dataSet <- unlist(
    lapply(costTerms, function(terms) {
      rep_len(terms$dataSet %||% NA_character_, length(terms$x))
    }),
    use.names = FALSE
  )

  weightedSSR <- sumOf("weightedSSR")
  sumLogSigma <- sumOf("sumLogSigma")
  M3Contribution <- sumOf("M3Contribution")
  negLogLikelihood <- Inf
  if (is.finite(weightedSSR)) {
    negLogLikelihood <- .negLogLikelihood(
      weightedSSR = weightedSSR,
      nObservations = sumOf("nPositiveWeights"),
      sumLogSigma = sumLogSigma,
      errorModel = .errorModelFor(residualWeightingMethod)
    ) +
      M3Contribution
  }

  do.call(
    .newModelCost,
    c(
      list(
        modelCost = sumOf("modelCost"),
        negLogLikelihood = negLogLikelihood,
        nObservations = sumOf("nObservations"),
        weightedSSR = weightedSSR,
        rawSSR = sumOf("rawSSR"),
        M3Contribution = M3Contribution,
        sumLogSigma = sumLogSigma
      ),
      rows
    )
  )
}

#' Add the observed data of an output mapping to a `DataCombined`
#'
#' @description Adds the observed data sets of a `PIOutputMapping` to a
#'   `DataCombined` object, in the group named by the path of the mapped
#'   quantity, and applies the data transformations of the mapping. Used for
#'   the observed data of the objective function and of the plots.
#'
#' @param dataCombined A `DataCombined` object.
#' @param outputMapping A `PIOutputMapping` object.
#'
#' @return `dataCombined`, invisibly.
#' @keywords internal
#' @noRd
.addObservedData <- function(dataCombined, outputMapping) {
  observedDataSets <- outputMapping$observedDataSets
  transformations <- outputMapping$dataTransformations
  dataCombined$addDataSets(
    observedDataSets,
    groups = outputMapping$quantity$path
  )
  dataCombined$setDataTransformations(
    forNames = names(observedDataSets),
    xOffsets = transformations$xOffsets,
    xScaleFactors = transformations$xFactors,
    yOffsets = transformations$yOffsets,
    yScaleFactors = transformations$yFactors
  )
  invisible(dataCombined)
}

#' Epsilon of the log transformation
#'
#' @description The ospsuite setting `LOG_SAFE_EPSILON` in the unit of the
#'   values to transform, converted with a molecular weight of 1. Values
#'   below it are replaced by it before the log transformation (see
#'   `ospsuite.utils::logSafe()`).
#'
#' @param dimension Dimension of the values.
#' @param unit Unit of the values.
#'
#' @return A numeric value.
#' @keywords internal
#' @noRd
.logEpsilon <- function(dimension, unit) {
  ospsuite::toUnit(
    quantityOrDimension = dimension,
    values = ospsuite::getOSPSuiteSetting("LOG_SAFE_EPSILON"),
    targetUnit = unit,
    molWeight = 1
  )
}

#' Prepare the observed data of an output mapping
#'
#' @description Reads the observed data sets of a `PIOutputMapping`, applies
#'   its data transformations and converts x values, y values, LLOQ and
#'   arithmetic error values to the base units of time and of the mapped
#'   quantity. It uses the same `DataCombined` transformations and unit
#'   conversion as a full evaluation, so the values are identical.
#'
#' @param outputMapping A `PIOutputMapping` object.
#'
#' @return A list with one entry per observation in `name` (the data set),
#'   `dataSetIndex` (the position of the observation in its data set, for the
#'   data weights), `xValues`, `xDimension`, `yValues`, `yErrorValues`,
#'   `yErrorType`, `lloq`, `censored` (`TRUE` for a value at or below its
#'   LLOQ, the one test of censoring that removal and substitution read) and
#'   `lloqHalf` (the midpoint of the BLQ interval,
#'   which is half the LLOQ without a y offset), the log-transformed
#'   `logYValues`, `logLloq` and `logLloqHalf`, and `logEpsilon` and `xUnit`,
#'   the unit of the x values.
#' @keywords internal
#' @noRd
.prepareObservedData <- function(outputMapping) {
  dataCombined <- .addObservedData(ospsuite::DataCombined$new(), outputMapping)

  yDimension <- outputMapping$quantity$dimension
  xUnit <- ospsuite::getBaseUnit("Time")
  yUnit <- ospsuite::getBaseUnit(yDimension)
  transformed <- dataCombined$toDataFrame()
  rows <- ospsuite:::.unitConverter(transformed, xUnit = xUnit, yUnit = yUnit)

  # The BLQ interval starts at the transformed zero, which is in the unit of
  # the data set, so its midpoint is converted like the LLOQ
  transformations <- dataCombined$dataTransformations
  dataSet <- match(transformed$name, transformations$name)
  transformedZero <- transformations$yOffsets[dataSet] *
    transformations$yScaleFactors[dataSet]
  transformed$lloq <- (transformedZero + transformed$lloq) / 2
  lloqHalf <- ospsuite:::.unitConverter(
    transformed,
    xUnit = xUnit,
    yUnit = yUnit
  )$lloq

  lloq <- rows$lloq
  name <- as.character(rows$name)
  logEpsilon <- .logEpsilon(yDimension, yUnit)

  list(
    name = name,
    dataSetIndex = stats::ave(seq_along(name), name, FUN = seq_along),
    xValues = rows$xValues,
    xDimension = rows$xDimension,
    yValues = rows$yValues,
    yErrorValues = rows$yErrorValues,
    yErrorType = rows$yErrorType,
    lloq = lloq,
    censored = .isBlqValues(rows$yValues, lloq),
    logYValues = ospsuite.utils::logSafe(
      rows$yValues,
      epsilon = logEpsilon,
      base = exp(1)
    ),
    logLloq = ospsuite.utils::logSafe(
      lloq,
      epsilon = logEpsilon,
      base = exp(1)
    ),
    lloqHalf = lloqHalf,
    logLloqHalf = ospsuite.utils::logSafe(
      lloqHalf,
      epsilon = logEpsilon,
      base = exp(1)
    ),
    logEpsilon = logEpsilon,
    xUnit = xUnit
  )
}

#' Construct a canonical `modelCost` object
#'
#' Single constructor for the `modelCost` schema. Every producer (the kernel
#' happy path and the error/failure substitute) routes through it so
#' `costVariables` and `residualDetails` always share one fixed column set,
#' which keeps the cost terms of several output mappings safe to combine (see
#' `.combineCostTerms()`). The constructor owns the `index` field.
#'
#' @param modelCost Total scalar cost the optimizer minimizes.
#' @param negLogLikelihood Scalar negative log-likelihood of the fit.
#' @param nObservations Number of observations entering the cost.
#' @param weightedSSR Weighted sum of squared residuals.
#' @param rawSSR Unweighted sum of squared residuals.
#' @param M3Contribution Censored-data contribution to the cost.
#' @param sumLogSigma Negated sum of the log of the applied weights of the
#'   observations with a positive weight.
#' @param objectiveType Objective function type the cost belongs to.
#' @param x,yObserved,ySimulated,scaleFactor,errorWeights,robustWeights,userWeights,totalWeights,rawResiduals,weightedResiduals
#'   Per-observation vectors forming `residualDetails`. Default to `NA_real_` for
#'   the failure substitute.
#' @param index Output-mapping index stored on every `residualDetails` row.
#' @param dataSet Name of the observed data set of each observation, `NA` when
#'   unknown.
#' @return A `modelCost` object: a list with `modelCost`, `negLogLikelihood`,
#'   `objectiveType`, `costVariables`, and `residualDetails`.
#' @keywords internal
#' @noRd
.newModelCost <- function(
  modelCost,
  negLogLikelihood,
  nObservations,
  weightedSSR,
  rawSSR = NA_real_,
  M3Contribution = 0,
  x = NA_real_,
  yObserved = NA_real_,
  ySimulated = NA_real_,
  scaleFactor = NA_real_,
  errorWeights = NA_real_,
  robustWeights = NA_real_,
  userWeights = NA_real_,
  totalWeights = NA_real_,
  rawResiduals = NA_real_,
  weightedResiduals = NA_real_,
  index = NA_real_,
  dataSet = NA_character_,
  sumLogSigma = 0,
  objectiveType = "lsq"
) {
  costVariables <- data.frame(
    nObservations = nObservations,
    M3Contribution = M3Contribution,
    rawSSR = rawSSR,
    weightedSSR = weightedSSR,
    sumLogSigma = sumLogSigma
  )

  residualDetails <- data.frame(
    index = index,
    dataSet = dataSet,
    x = x,
    yObserved = yObserved,
    ySimulated = ySimulated,
    scaleFactor = scaleFactor,
    errorWeights = errorWeights,
    robustWeights = robustWeights,
    userWeights = userWeights,
    totalWeights = totalWeights,
    rawResiduals = rawResiduals,
    weightedResiduals = weightedResiduals
  )

  structure(
    list(
      modelCost = modelCost,
      negLogLikelihood = negLogLikelihood,
      objectiveType = objectiveType,
      costVariables = costVariables,
      residualDetails = residualDetails
    ),
    class = "modelCost"
  )
}

#' Validate the structure of a `modelCost` object
#'
#' Stops unless the object is a `modelCost` object with the fields, the
#' `costVariables` columns and the `residualDetails` columns that
#' `.newModelCost()` creates.
#'
#' @param costDetails The object to validate.
#' @return `costDetails`, invisibly.
#' @keywords internal
#' @noRd
.validateModelCost <- function(costDetails) {
  if (!inherits(costDetails, "modelCost")) {
    stop(messages$errorNotModelCost(class(costDetails)))
  }
  reference <- .createErrorCostStructure()
  missingFields <- setdiff(names(reference), names(costDetails))
  for (table in setdiff(c("costVariables", "residualDetails"), missingFields)) {
    missingColumns <- setdiff(
      names(reference[[table]]),
      names(costDetails[[table]])
    )
    missingFields <- c(
      missingFields,
      paste0(table, "$", missingColumns, recycle0 = TRUE)
    )
  }
  if (length(missingFields) > 0) {
    stop(messages$errorModelCostFieldsMissing(missingFields))
  }
  invisible(costDetails)
}

#' Compute error-based residual weights
#'
#' @param yValues Vector of y-values on the linear scale, required for
#'   conversion
#' @param yErrorValues Vector of y-value errors
#' @param yErrorType Vector of error type strings (`ArithmeticStdDev`,
#'   `GeometricStdDev`)
#' @param scaling Scale of the residuals the weights apply to, `"lin"` or
#'   `"log"`. On the linear scale, a GSD is that of a log-normal value with
#'   geometric mean `y`, so the SD is
#'   `y * exp(log(GSD)^2 / 2) * sqrt(exp(log(GSD)^2) - 1)`. On the log scale,
#'   the SD is that of the log of a log-normal value: `log(GSD)`, or
#'   `sqrt(log(1 + (SD / y)^2))` for an arithmetic SD.
#' @param defaultWeight Fallback weight value when inputs are missing or invalid
#' @return Numeric vector of residual weights computed as 1 / StdDev
#'
#' @keywords internal
#' @noRd
.computeErrorWeights <- function(
  yValues,
  yErrorValues,
  yErrorType,
  scaling = "lin",
  defaultWeight = 1
) {
  ospsuite.utils::validateIsNumeric(yValues)
  ospsuite.utils::validateIsNumeric(yErrorValues)
  ospsuite.utils::validateIsCharacter(yErrorType)
  ospsuite.utils::validateIsSameLength(yValues, yErrorValues)
  ospsuite.utils::validateIsSameLength(yValues, yErrorType)

  weights <- rep(defaultWeight, length(yValues))
  usable <- .hasUsableErrorValue(yValues, yErrorValues, yErrorType, scaling)

  idxArith <- which(usable & yErrorType == "ArithmeticStdDev")
  if (length(idxArith) > 0) {
    stDev <- yErrorValues[idxArith]
    if (scaling == "log") {
      # sigma = sqrt(log(1 + CV^2)) for a log-normal value with CV = SD / mean
      stDev <- sqrt(log(1 + (stDev / yValues[idxArith])^2))
    }
    weights[idxArith] <- 1 / stDev
  }

  idxGSD <- which(usable & yErrorType == "GeometricStdDev")
  if (length(idxGSD) > 0) {
    sigma <- log(yErrorValues[idxGSD])
    # y is the geometric mean exp(mu), so the SD on the linear scale is
    # exp(mu + sigma^2 / 2) * sqrt(e^(sigma^2) - 1), and sigma on the log scale
    stDev <- if (scaling == "log") {
      sigma
    } else {
      yValues[idxGSD] * exp(sigma^2 / 2) * sqrt(exp(sigma^2) - 1)
    }
    weights[idxGSD] <- 1 / stDev
  }

  # An arithmetic SD on the linear scale holds for any value
  nEligible <- sum(
    (yErrorType == "ArithmeticStdDev" & scaling == "lin") |
      (yErrorType %in% c("ArithmeticStdDev", "GeometricStdDev") & yValues > 0),
    na.rm = TRUE
  )
  if (sum(usable) < nEligible) {
    warning(messages$warningNoValidErrorValues())
  }

  return(weights)
}

#' Whether an error value gives an error weight
#'
#' @param yValues,yErrorValues,yErrorType,scaling As in
#'   `.computeErrorWeights()`.
#' @return A logical vector, `TRUE` for an arithmetic SD above 0 and for a
#'   geometric SD above 1. A geometric SD, and an arithmetic SD on the log
#'   scale, also need a positive y-value, because their SD is derived from
#'   it. `FALSE` for missing values and other error types.
#' @keywords internal
#' @noRd
.hasUsableErrorValue <- function(yValues, yErrorValues, yErrorType, scaling) {
  arithmetic <- yErrorType == "ArithmeticStdDev" &
    yErrorValues > 0 &
    (scaling == "lin" | yValues > 0)
  geometric <- yErrorType == "GeometricStdDev" &
    yErrorValues > 1 &
    yValues > 0
  (arithmetic | geometric) %in% TRUE
}

#' Plot Model Cost Residuals
#'
#' Plots raw residuals and, if different, weighted residuals from a `modelCost`
#' object.
#'
#' @param x A `modelCost` object containing residuals to plot.
#' @param legpos Position of the legend; default is "topright". Use NA to omit
#'   the legend.
#' @param ... Additional arguments passed to the plot function.
#' @return Generates a plot.
#' @examples
#' # Assuming modelCostObj is a valid `modelCost` object
#' \dontrun{
#' plot.modelCost(modelCostObj)
#' }
#' @export
plot.modelCost <- function(x, legpos = "topright", ...) {
  if (!inherits(x, "modelCost")) {
    stop("x must be a 'modelCost' object.")
  }

  # Ensure 'residualDetails' is present
  if (!"residualDetails" %in% names(x)) {
    stop("'residualDetails' component missing in 'modelCost' object.")
  }

  # Extracting residuals data
  residualsData <- x$residualDetails

  if (all(is.na(residualsData$rawResiduals))) {
    stop(messages$errorNoResidualsToPlot())
  }

  showWeighted <- any(
    residualsData$rawResiduals != residualsData$weightedResiduals,
    na.rm = TRUE
  )

  # Setup base plot
  plot(
    residualsData$x,
    residualsData$rawResiduals,
    xlab = "x",
    ylab = "Residuals",
    pch = 16,
    col = "black",
    ...
  )

  if (showWeighted) {
    graphics::points(
      residualsData$x,
      residualsData$weightedResiduals,
      pch = 17,
      col = "red",
      ...
    )
  }

  # Legend
  legends <- "Raw Residuals"
  colors <- "black"
  pchValues <- 16

  if (showWeighted) {
    legends <- c(legends, "Weighted Residuals")
    colors <- c(colors, "red")
    pchValues <- c(pchValues, 17)
  }

  if (!is.na(legpos)) {
    graphics::legend(legpos, legend = legends, col = colors, pch = pchValues)
  }
}

#' Constructs Model Cost Summary for Error Handling
#'
#' Creates an infinite-cost `modelCost` object for simulation or objective
#' function failures, routed through `.newModelCost()` so it shares the
#' canonical schema.
#'
#' @param index Output-mapping index stored on the `residualDetails` row.
#'   Defaults to `NA_real_`.
#' @return A `modelCost` object filled with infinite cost values.
#' @keywords internal
#' @noRd
.createErrorCostStructure <- function(index = NA_real_) {
  .combineCostTerms(list(.errorCostTerms(index = index)), "none")
}

#' Cost terms of a failed evaluation
#'
#' @description The terms of `.createErrorCostStructure()`: infinite costs,
#'   no observations and one `residualDetails` row of `NA` values.
#'
#' @param index Output-mapping index stored on the `residualDetails` row.
#' @return A list of cost terms for `.combineCostTerms()`.
#' @keywords internal
#' @noRd
.errorCostTerms <- function(index = NA_real_) {
  list(
    modelCost = Inf,
    nObservations = 0,
    nPositiveWeights = 0,
    sumLogSigma = 0,
    weightedSSR = Inf,
    rawSSR = Inf,
    M3Contribution = Inf,
    x = NA_real_,
    yObserved = NA_real_,
    ySimulated = NA_real_,
    scaleFactor = NA_real_,
    errorWeights = NA_real_,
    robustWeights = NA_real_,
    userWeights = NA_real_,
    totalWeights = NA_real_,
    rawResiduals = NA_real_,
    weightedResiduals = NA_real_,
    index = index
  )
}

#' Calculate Contribution of Censored Data
#'
#'
#' Evaluates the impact of censored data (below quantification limit, BQL) on
#' model cost, employing maximum likelihood estimation to integrate BQL
#' observations effectively. By acknowledging BQL data as censored observations,
#' this method ensures such data contribute to model accuracy without
#' misrepresenting actual concentrations. It applies linear or logarithmic
#' scaling to calculate standard deviations for censored probabilities,
#' enhancing overall model cost assessment with respect to detection limits.
#'
#' @param observed Data frame containing observed data, must include 'lloq',
#'   'xValues', 'xUnit', 'xDimension', and 'yValues' columns.
#' @param simulated Data frame containing simulated data, must include
#'   'xValues', 'xUnit', 'xDimension', and 'yValues' columns.
#' @param scaling Character string specifying the scaling method; should be one
#'   of the predefined scaling options.
#' @param cv Numeric, coefficient of variation of a measurement at the LLOQ.
#'   The standard deviation of a censored observation is `cv` times its LLOQ
#'   under linear scaling and `sqrt(log(1 + cv^2))` under logarithmic scaling.
#' @return Numeric value representing the sum of squared errors for censored
#'   observations, contributing to the model's total cost.
#' @keywords internal
#' @examples
#' \dontrun{
#' .calculateCensoredContribution(observedData, simulatedData, scaling = "lin", cv = 0.2)
#' }
.calculateCensoredContribution <- function(
  observed,
  simulated,
  scaling,
  cv
) {
  ospsuite.utils::validateIsIncluded(c("lloq", "xValues"), colnames(observed))
  ospsuite.utils::validateIsNumeric(cv)
  ospsuite.utils::validateEnumValue(scaling, ScalingOptions)

  lloq <- unique(stats::na.omit(observed$lloq))
  ospsuite.utils::validateIsNumeric(lloq)

  if (length(lloq) == 0) {
    stop("LLOQ value not provided with the data.")
  } else if (any(is.na(observed$lloq))) {
    observed$lloq[is.na(observed$lloq)] <- min(lloq, na.rm = TRUE)
  }

  # Identify censored and uncensored observations based on LLOQ
  observedUncensored <- observed[
    is.na(observed$lloq) |
      (observed$yValues > observed$lloq),
  ]
  observedCensored <- observed[
    !is.na(observed$lloq) &
      (observed$yValues <= observed$lloq),
  ]
  # Summed in time order, since without extended precision the sum depends on
  # the order of its terms in the last bit
  observedCensored <- observedCensored[order(observedCensored$xValues), ]
  # No censored data to process
  if (nrow(observedCensored) == 0) {
    return(0)
  }

  # Interpolated as in `.costKernel()`, since an observed time can differ from
  # the simulated time it lies on in the last bit
  simulatedCensored <- observedCensored["lloq"]
  simulatedCensored$yValues <- if (length(unique(simulated$xValues)) > 1) {
    stats::approx(
      simulated$xValues,
      simulated$yValues,
      xout = observedCensored$xValues
    )$y
  } else {
    simulated$yValues[match(observedCensored$xValues, simulated$xValues)]
  }

  stDev <- if (scaling == "lin") {
    abs(cv * simulatedCensored$lloq)
  } else {
    sqrt(log1p(cv^2))
  }

  censoredProbabilities <- stats::pnorm(
    (simulatedCensored$lloq - simulatedCensored$yValues) / stDev
  )
  censoredProbabilities[censoredProbabilities == 0] <- .Machine$double.xmin
  censoredErrorVector <- -2 * log(censoredProbabilities, base = 10)
  censoredErrorVector <- sqrt(censoredErrorVector)

  return(sum(censoredErrorVector^2))
}

#' Calculate Huber Weights for Residuals
#'
#' This function calculates Huber weights for residuals, reducing the influence
#' of outliers. Uses MAD for scaling and applies a cutoff at `k` times MAD.
#' @param residuals Numeric vector of residuals.
#' @param k Tuning parameter for outlier cutoff. Default is 1.345.
#' @return Numeric vector of Huber weights.
#' @keywords internal
.calculateHuberWeights <- function(residuals, k = 1.345) {
  # Calculate the scale of the residuals (MAD = Median Absolute Deviation)
  mad <- mad(residuals, constant = 1.4826)
  # Scale residuals
  standardizedResiduals <- residuals / (k * mad)
  # Huber weights
  weights <- ifelse(
    abs(standardizedResiduals) <= 1,
    1,
    1 / abs(standardizedResiduals)
  )
  return(weights)
}

#' Calculate Bisquare Weights for Residuals
#'
#' This function calculates Bisquare (Tukey's biweight) weights for residuals,
#' aggressively reducing outlier influence. Scales residuals using MAD with a
#' cutoff at `c` times MAD.
#' @param residuals Numeric vector of residuals.
#' @param c Tuning parameter for outlier exclusion. Default is 4.685.
#' @return Numeric vector of Bisquare weights.
#' @keywords internal
.calculateBisquareWeights <- function(residuals, c = 4.685) {
  # Calculate the scale of the residuals (MAD = Median Absolute Deviation)
  mad <- mad(residuals, constant = 1.4826)
  # Scale residuals
  standardizedResiduals <- residuals / (c * mad)
  # Bisquare weights
  weights <- ifelse(
    abs(standardizedResiduals) < 1,
    (1 - standardizedResiduals^2)^2,
    0
  )
  return(weights)
}
