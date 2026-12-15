#' @title Internal Message Templates
#'
#' @keywords internal
#' @noRd
messages <- ospsuite.utils::messages

messages$errorDimensionsNotEqual <- function() {
  "All quantities must have the same dimension, but they do not!"
}

messages$errorNoObservedDataSets <- function() {
  "Cannot assign weights: no observed data sets defined."
}

messages$errorWeightsNames <- function(dataSetNames) {
  ospsuite.utils::cliFormat(
    "Weights must be one unnamed number, or be named by the observed data sets {.val {dataSetNames}}, each used once."
  )
}

messages$errorWeightsValues <- function() {
  ospsuite.utils::cliFormat(
    "Weights must be finite numbers that are not negative."
  )
}

messages$errorWeightsVectorLengthMismatch <- function(label, expected, actual) {
  sprintf(
    "Weights for '%s' must have length %d matching y-values, but got %d.",
    label,
    expected,
    actual
  )
}

messages$errorSubjectCount <- function(n) {
  maxCount <- .Machine$integer.max
  ospsuite.utils::cliFormat(
    "Each subject count must be a positive whole number up to {.val {maxCount}}, not {.val {n}}."
  )
}

messages$errorNoObservedDataSetsForSubjectCount <- function() {
  ospsuite.utils::cliFormat(
    "Cannot set subject counts: no observed data sets defined. Add the data sets with {.fn PIOutputMapping$addObservedDataSets} first."
  )
}

messages$errorSubjectCountNames <- function(dataSetNames) {
  ospsuite.utils::cliFormat(
    "Subject counts must be one unnamed number for all data sets, or a vector named by the observed data sets {.val {dataSetNames}}, with each name used once."
  )
}

messages$warningDataSetStructureUndeclared <- function(paths, ciMethod) {
  ospsuite.utils::cliFormat(
    "Output mappings with several data sets and no declared structure: {.val {paths}}. The {.val {ciMethod}} confidence intervals treat all their observations as independent, which can make the intervals too narrow. Declare the structure with {.field PIOutputMapping$dataSetStructure}, see {.code vignette(\"confidence-intervals\")}."
  )
}

messages$warningDataSetStructureIgnored <- function(structures) {
  ospsuite.utils::cliFormat(
    "The {.val PL} confidence intervals ignore the data set structure {.val {structures}} declared with {.field PIOutputMapping$dataSetStructure} and treat all observations as independent. Use {.code ciMethod = \"hessian\"} to account for it."
  )
}

messages$errorDataSetStructuresMixed <- function() {
  ospsuite.utils::cliFormat(
    "The output mappings of one task cannot combine the data set structures {.val replicates} and {.val groups} in {.field PIOutputMapping$dataSetStructure}."
  )
}

messages$errorDataSetStructureSingle <- function(structure, path) {
  ospsuite.utils::cliFormat(
    "The data set structure {.val {structure}} of output mapping {.val {path}} needs at least two observed data sets."
  )
}

messages$errorDataSetStructureLloq <- function(structure, path) {
  ospsuite.utils::cliFormat(
    "The data set structure {.val {structure}} of output mapping {.val {path}} does not support data sets with LLOQ values. Remove the declaration to estimate the confidence intervals without it."
  )
}

messages$errorReplicateTimePoints <- function(path) {
  ospsuite.utils::cliFormat(
    "The data sets of output mapping {.val {path}} are declared as {.val replicates} but do not share their time points. Every data set must have each time point exactly once."
  )
}

messages$errorDataSetStructureZeroWeights <- function(structure, path) {
  ospsuite.utils::cliFormat(
    "The data set structure {.val {structure}} of output mapping {.val {path}} does not support data weights of 0. Remove the data sets or observations with a weight of 0, or remove the declaration."
  )
}

messages$errorGroupsTooFew <- function(nGroups, nPar) {
  ospsuite.utils::cliFormat(
    "The {.val groups} confidence intervals need more groups than fitted parameters, where every observation of an output mapping that is not declared as {.val groups} counts as a group of its own. Found {.val {nGroups}} for {.val {nPar}} fitted parameters."
  )
}

messages$errorGroupsWithoutResiduals <- function(nGroups) {
  ospsuite.utils::cliFormat(
    "The {.val groups} confidence intervals need at least two groups with observations that enter the cost. Found {.val {nGroups}}."
  )
}

messages$errorReplicateTimePointsTooFew <- function(nTimePoints, nPar) {
  ospsuite.utils::cliFormat(
    "The {.val replicates} confidence intervals need more time points than fitted parameters, where every observation of an output mapping that is not declared as {.val replicates} counts like a time point. Found {.val {nTimePoints}} for {.val {nPar}} fitted parameters."
  )
}

messages$errorHessianNotPositiveDefinite <- function() {
  ospsuite.utils::cliFormat(
    "The Hessian is not positive definite, so the {.val groups} confidence intervals cannot be calculated. The estimate may not be a minimum of the objective function, or a parameter may not be identifiable."
  )
}

messages$errorDataSetStructureCensored <- function(structure) {
  ospsuite.utils::cliFormat(
    "The data set structure {.val {structure}} does not support the censored observations of {.code blqMethod = \"m3\"}.",
    "Remove the declaration to estimate the confidence intervals without it, or use {.code ciMethod = \"bootstrap\"}."
  )
}

messages$errorNoObservedDataSetsForTransformations <- function() {
  ospsuite.utils::cliFormat(
    "Cannot set data transformations: no observed data sets defined. Add the data sets with {.fn PIOutputMapping$addObservedDataSets} first."
  )
}

messages$errorTransformationValues <- function(argument) {
  ospsuite.utils::cliFormat(
    "{.arg {argument}} must be a numeric vector of finite numbers."
  )
}

messages$errorTransformationNames <- function(argument, dataSetNames) {
  ospsuite.utils::cliFormat(
    "{.arg {argument}} must be one unnamed number for all data sets, or a vector named by the observed data sets {.val {dataSetNames}}, with each name used once."
  )
}

messages$errorRenamedDataSets <- function(oldNames, newNames) {
  ospsuite.utils::cliFormat(
    "The observed data set(s) {.val {oldNames}} were renamed to {.val {newNames}} after they were added to the output mapping. Remove them with {.fn PIOutputMapping$removeObservedDataSet} under the old name and add them again, then set their weights, transformations and subject count again."
  )
}

messages$errorDataSetLabel <- function() {
  ospsuite.utils::cliFormat(
    "{.arg label} must be the name of one observed data set, given as a single string."
  )
}

messages$warningDataTransformationsPresent <- function(dataSetNames) {
  ospsuite.utils::cliFormat(
    "Data transformations have already been set. The added data set(s) {.val {dataSetNames}} have none, so set them with {.fn PIOutputMapping$setDataTransformations} if they need any."
  )
}

messages$errorMissingSubjectCount <- function(dataSetNames) {
  ospsuite.utils::cliFormat(
    "The aggregated data set(s) {.val {dataSetNames}} have no subject count. Bootstrap confidence intervals redraw the means of aggregated data from their mean and SD divided by the square root of the number of subjects, so call {.fn PIOutputMapping$setSubjectCount} on their output mapping with that number."
  )
}

messages$statusAggregatedWithoutErrors <- function(dataSetName) {
  ospsuite.utils::cliFormat(
    "Data set {.val {dataSetName}} has a {.field yErrorType} but no usable error values (an SD above 0 or a GSD above 1) and is drawn as a whole data set."
  )
}

messages$warningDataWeightsPresent <- function() {
  "Data weights have already been set. Check if they are still valid after adding new datasets."
}

messages$warningDataWeightsDropped <- function(label) {
  ospsuite.utils::cliFormat(
    "The weights of {.val {label}} were removed, because its number of y-values changed. Set them again with {.fn PIOutputMapping$setDataWeights}."
  )
}

messages$errorNotAFunction <- function() {
  "The assigned value must be a function with arguments 'xVals' and 'yVals'!"
}

messages$logSimulationError <- function(values, errorCondition) {
  message("Simulation failed for parameter values: ", toString(values))
  message("Error: ", errorCondition$message)
}

messages$warningMostEvaluationsFailed <- function(failed, total) {
  ospsuite.utils::cliFormat(
    "The simulations failed in {.val {failed}} of {.val {total}} evaluations. Check the parameter bounds and the solver settings."
  )
}

messages$simulationError <- function(values) {
  paste0("Returning infinite cost structure due to simulation failure.")
}

messages$initialSimulationError <- function(reason) {
  paste(
    ospsuite.utils::cliFormat(
      "Stopping optimization: the simulation failed at the start values."
    ),
    reason,
    ospsuite.utils::cliFormat(
      "Try other start values, check the solver tolerances, or set {.field simulationRunOptions$checkForNegativeValues} of the configuration to {.val {FALSE}}."
    ),
    sep = "\n"
  )
}

# `simulationNames` are the names of all simulations of the task and `failed`
# the positions of the failed ones. A name that several simulations share is
# followed by the position of the simulation. `reasons` are the messages of
# the simulation engine. With several failed simulations, the engine does not
# say which reason belongs to which simulation, so the distinct reasons are
# listed after the names.
messages$errorSimulationsFailed <- function(
  simulationNames,
  failed = seq_along(simulationNames),
  reasons = character()
) {
  failedNames <- simulationNames[failed]
  labels <- paste0("'", failedNames, "'")
  shared <- failedNames %in% simulationNames[duplicated(simulationNames)]
  labels[shared] <- paste0(labels[shared], " (position ", failed[shared], ")")
  text <- paste0(
    if (length(failed) == 1) "Simulation " else "Simulations ",
    paste(labels, collapse = ", "),
    " failed"
  )
  reasons <- unique(reasons)
  if (length(reasons) == 0) {
    return(paste0(text, "."))
  }
  paste0(text, ": ", paste(reasons, collapse = "; "))
}

# The first line of each reason of the simulation engine, marked as shortened
# if the reason has more lines. For a reason of a kind that was logged in full
# before (see `.failureReasonKinds()`).
messages$shortenedFailureReason <- function(reasons) {
  vapply(
    reasons,
    function(reason) {
      lines <- .reasonLines(reason)
      if (length(lines) <= 1) {
        return(reason)
      }
      paste0(trimws(lines[[1]], which = "right"), " [...]")
    },
    character(1),
    USE.NAMES = FALSE
  )
}

# `mappingIndices` are the positions of output mappings and `quantityPaths`
# the paths of their quantities
# `dataType` is "simulated" or "observed". `index` is the position of the
# output mapping and `quantityPath` the path of its quantity, both `NULL` for
# a cost calculated without an output mapping.
messages$errorNoDataForCost <- function(
  dataType,
  index = NULL,
  quantityPath = NULL
) {
  text <- paste0(
    "No ",
    dataType,
    " values ",
    if (!is.null(index)) {
      paste0("of output mapping ", index, " ('", quantityPath, "') ")
    },
    "enter the cost: every value has a time below 0, or a missing or ",
    "infinite time or value."
  )
  if (dataType == "observed" && !is.null(index)) {
    text <- paste0(
      text,
      " Check the data transformations of the output mapping, for example ",
      "xOffsets."
    )
  }
  text
}

messages$profilesNotSupplied <- function() {
  "Supply the result of the calculateOFVProfiles() method as the argument to the plotOFVProfiles() method."
}

messages$gridSearchParameterValueSet <- function(bestValues) {
  cat(
    "Grid search completed.",
    "\n",
    "Starting point for the next optimization updated to parameter values: ",
    "\n",
    paste(signif(bestValues, 4), collapse = " ")
  )
}

messages$warningGridSearchAllFailed <- function() {
  ospsuite.utils::cliFormat(
    "Every evaluation of the grid search failed, so the start values are not updated. Check the parameter bounds and the solver settings."
  )
}

messages$logScaleFlagError <- function() {
  "Logarithmic scaling is not available for non-positive parameter values."
}

messages$optimizationAlgorithm <- function(name, par, error = FALSE) {
  if (error) {
    paste0("Unknown optimization algorithm: ", name)
  } else {
    paste0(
      "Starting optimization using '",
      name,
      "' with initial value(s):\n  ",
      paste(.formatValues(par), collapse = ", ")
    )
  }
}

messages$ciMethod <- function(name, par, error = FALSE) {
  if (error) {
    paste0("Unknown CI estimation method: ", name)
  } else {
    paste0(
      "Starting confidence interval estimation using '",
      name,
      "' for parameter value(s):\n  ",
      paste(.formatValues(par), collapse = ", ")
    )
  }
}

messages$evaluationFeedback <- function(fneval, par, objValue) {
  paste0(
    "fneval: ",
    fneval,
    " | parameters: ",
    paste(.formatValues(par), collapse = ", "),
    " | objective: ",
    .formatValues(objValue),
    "\n",
    sep = ""
  )
}

messages$statusAutoEstimateCI <- function() {
  "Skipping confidence interval estimation (autoEstimateCI = FALSE)"
}

messages$errorMissingOptimizationResult <- function() {
  "No optimization result found. Ensure the optimization was run before estimating confidence intervals."
}

messages$errorSimulationIdMissing <- function(
  simulationIds,
  piParamIds,
  outputMappingIds = NULL
) {
  kinds <- if (is.null(outputMappingIds)) {
    "PIParameter IDs."
  } else {
    "PIParameter and OutputMapping IDs."
  }
  paste(
    c(
      "Mismatch or missing ID detected.",
      paste("Ensure each Simulation ID matches with corresponding", kinds),
      paste("Simulation IDs:", paste(simulationIds, collapse = ", ")),
      paste("PIParameter IDs:", paste(piParamIds, collapse = ", ")),
      if (!is.null(outputMappingIds)) {
        paste("OutputMapping IDs:", paste(outputMappingIds, collapse = ", "))
      }
    ),
    collapse = "\n"
  )
}

messages$errorObservedDataNotFound <- function(
  caller,
  quantityPath,
  simulationPath
) {
  sprintf(
    "%s: No observed data found for quantity path: \"%s\"\nin simulation: \"%s\"",
    caller,
    quantityPath,
    simulationPath
  )
}

messages$errorUnitConversion <- function(quantityName, observedDataName) {
  paste0(
    "Unit conversion failed for quantity '",
    quantityName,
    "' and observed data '",
    observedDataName,
    "'."
  )
}

messages$fixedParamError <- function(error) {
  if (error == "fixed") {
    "All parameters are fixed! Optimization requires at least one free parameter."
  } else if (error == "length") {
    "`fixedParams$idx` and `fixedParams$values` must have the same length."
  }
}

messages$objectiveFnOutputError <- function(field) {
  paste0("Objective function must return a list containing '", field, "'.")
}

messages$errorHessianCostVariables <- function(fields) {
  ospsuite.utils::cliFormat(
    "The Hessian method needs {.field weightedSSR} and {.field nObservations} in {.field costVariables} of the objective function value, missing: {.val {fields}}. Return a value with these fields, for example a {.cls modelCost} object as {.cls ParameterIdentification} does."
  )
}

messages$errorProfileLikelihoodCostVariables <- function() {
  ospsuite.utils::cliFormat(
    "The profile likelihood method needs {.field nObservations} in {.field costVariables} of the objective function value to estimate the residual spread. Return a value with this field, for example a {.cls modelCost} object as {.cls ParameterIdentification} does."
  )
}

messages$errorNotModelCost <- function(class) {
  ospsuite.utils::cliFormat(
    "Internal error: the cost details passed to the result are {.cls {class}}, not the expected cost structure. Please report this at {.url https://github.com/Open-Systems-Pharmacology/OSPSuite.ParameterIdentification/issues}."
  )
}

messages$errorModelCostFieldsMissing <- function(fields) {
  ospsuite.utils::cliFormat(
    "Internal error: the cost details passed to the result lack the field{?s} {.field {fields}}. Please report this at {.url https://github.com/Open-Systems-Pharmacology/OSPSuite.ParameterIdentification/issues}."
  )
}

messages$errorBootstrapReplicateMissing <- function() {
  ospsuite.utils::cliFormat(
    "The bootstrap method needs {.arg replicate}, a {.code function(seed)} that returns the objective function of one bootstrap replicate."
  )
}

messages$ciEstimationError <- function(step, errorMessage) {
  paste0("Error during CI estimation step '", step, "': ", errorMessage)
}

messages$statusProfileLikelihood <- function(index, value) {
  paste0("Profiling CI for parameter ", index, ": ", value)
}

messages$plMaxiterWarning <- function(index) {
  paste0(
    "maxIter reached for parameter ",
    index,
    " without meeting cost threshold. Setting CI to Inf."
  )
}

messages$plFirstStepWarning <- function(index, epsilon) {
  ospsuite.utils::cliFormat(
    "The first profile step of parameter {index} already passes the boundary of the confidence interval, so the bound is set to the estimate.",
    "Set an {.field epsilon} below {.val {epsilon}} in {.arg ciOptions}."
  )
}

messages$statusObservedDataClassification <- function(
  nIndividual,
  nAggregated
) {
  sprintf(
    "Classified observed data: %d individual, %d aggregated dataset(s).",
    nIndividual,
    nAggregated
  )
}

messages$warningLowIndividualData <- function(n = 3) {
  sprintf(
    "Less than %d individual datasets detected - bootstrap CI may be unreliable.",
    n
  )
}

messages$statusBootstrap <- function(index, nTotal) {
  paste0("Running bootstrap replicate ", index, " of ", nTotal, ".")
}

messages$warnParameterMetadata <- function(message) {
  paste0(
    "Could not extract parameter metadata from piParameters: ",
    message
  )
}

messages$errorParameterMetadataMissing <- function() {
  paste0(
    "Parameter metadata is not available. `toDataFrame()` cannot be called ",
    "on a `PIResult` created without `piParameters`."
  )
}

messages$messageOptionsReset <- function(
  field,
  oldValue,
  newValue,
  optionsField
) {
  ospsuite.utils::cliFormat(
    "{.field {field}} changed from {.val {oldValue}} to {.val {newValue}}. {.field {optionsField}} reset to defaults."
  )
}

messages$errorRemovedBlqOption <- function(keys) {
  ospsuite.utils::cliFormat(
    "{cli::qty(length(keys))}Option{?s} {.arg {keys}} {?was/were} removed. Set the coefficient of variation of BLQ observations with {.code blqOptions$cv} instead."
  )
}

messages$errorUnnamedOptions <- function(fieldName) {
  ospsuite.utils::cliFormat(
    "Every element of {.field {fieldName}} must be named."
  )
}

messages$errorObjectiveFunctionTypeRemoved <- function() {
  ospsuite.utils::cliFormat(
    "{.arg objectiveFunctionType} has been removed from {.field objectiveFunctionOptions}.",
    "Use {.arg objectiveType} to select {.val lsq} or {.val mle} scoring.",
    "For the M3 method set {.code blqMethod = \"m3\"}."
  )
}

messages$errorObjectiveTypeInPKMode <- function(objectiveType) {
  ospsuite.utils::cliFormat(
    "PK metric targets are scored by least squares, but {.arg objectiveType} is {.val {objectiveType}}.",
    "Set {.code objectiveType = \"lsq\"}, or use {.arg outputMappings} instead of {.arg pkOutputMappings}."
  )
}

messages$errorNonPositiveWeightsUnderMle <- function(quantityPath) {
  ospsuite.utils::cliFormat(
    "{.val {quantityPath}} has a data weight of zero or less, which {.code objectiveType = \"mle\"} cannot represent.",
    "A weight of zero means an infinite residual standard deviation, not an excluded observation.",
    "Remove the observation from the data set instead."
  )
}

messages$errorUnusableErrorValues <- function(quantityPath, nUnusable) {
  ospsuite.utils::cliFormat(
    "{.code objectiveType = \"mle\"} with {.code residualWeightingMethod = \"error\"} needs a usable error value for every observation, and {.val {quantityPath}} has {nUnusable} observation{?s} without one.",
    "Supply the error values, or set {.code residualWeightingMethod = \"none\"} to estimate one residual standard deviation."
  )
}

messages$errorMleRejectsRobust <- function(robustMethod) {
  ospsuite.utils::cliFormat(
    "{.code objectiveType = \"mle\"} cannot be combined with {.arg robustMethod} {.val {robustMethod}}.",
    "Robust weights change with the fit, so the weighted residuals are not a likelihood.",
    "Set {.code robustMethod = \"none\"}, or use {.code objectiveType = \"lsq\"}."
  )
}

messages$errorMleRejectsScaleVar <- function() {
  ospsuite.utils::cliFormat(
    "{.code objectiveType = \"mle\"} cannot be combined with {.code scaleVar = TRUE} while {.code residualWeightingMethod = \"error\"}.",
    "A measured standard deviation cannot be rescaled by the number of observations.",
    "Set {.code scaleVar = FALSE}, or use {.code residualWeightingMethod = \"none\"}."
  )
}

messages$errorUnknownErrorModelSource <- function(residualWeightingMethod) {
  ospsuite.utils::cliFormat(
    "No error model is defined for {.code residualWeightingMethod = {.val {residualWeightingMethod}}}."
  )
}

messages$errorBlqRemoveEmptiesMapping <- function(quantityPath, blqRemove) {
  ospsuite.utils::cliFormat(
    "{.code blqRemove = {.val {blqRemove}}} removes every observed value of the output mapping for {.val {quantityPath}}, because all are below the LLOQ. Choose another {.arg blqRemove}."
  )
}

messages$errorNonPositiveLloqLogScaling <- function(
  quantityPath,
  dataSetNames
) {
  ospsuite.utils::cliFormat(
    "Log scaling needs a positive LLOQ, but the transformed LLOQ of {cli::qty(length(dataSetNames))}data set{?s} {.val {dataSetNames}} of the output mapping for {.val {quantityPath}} is not positive. Change the LLOQ or the y offset, or use linear scaling."
  )
}

messages$errorNonPositiveLloqHalfLogScaling <- function(
  quantityPath,
  dataSetNames
) {
  ospsuite.utils::cliFormat(
    "{.code blqMethod = \"lloqHalf\"} with log scaling needs a positive midpoint of the BLQ interval, but it is not positive for {cli::qty(length(dataSetNames))}data set{?s} {.val {dataSetNames}} of the output mapping for {.val {quantityPath}}. Change the LLOQ or the y offset, choose another {.arg blqMethod} or use linear scaling."
  )
}

messages$errorM3RequiresMle <- function(objectiveType) {
  ospsuite.utils::cliFormat(
    "{.code blqMethod = \"m3\"} needs {.code objectiveType = \"mle\"}, but {.arg objectiveType} is {.val {objectiveType}}. Censored observations are scored by their likelihood, which least squares does not have. Set {.arg objectiveType} first."
  )
}

messages$errorLsqStrandsM3 <- function() {
  ospsuite.utils::cliFormat(
    "{.code objectiveType = \"lsq\"} cannot score the censored observations of {.code blqMethod = \"m3\"}. Choose another {.arg blqMethod} first."
  )
}

messages$errorNoQuantifiedObservations <- function() {
  ospsuite.utils::cliFormat(
    "{.code blqMethod = \"m3\"} without error weighting estimates the residual standard deviation from the quantified observations, but every observation is below its LLOQ. Use {.code residualWeightingMethod = \"error\"} or another {.arg blqMethod}."
  )
}

messages$errorZeroLloqUnderM3 <- function(quantityPath) {
  ospsuite.utils::cliFormat(
    "{.code blqMethod = \"m3\"} with error weighting and linear scaling takes the standard deviation of a censored observation as {.code blqOptions$cv} times its LLOQ, but the output mapping for {.val {quantityPath}} has censored observations with an LLOQ of 0. Change the y offset or use {.code residualWeightingMethod = \"none\"}."
  )
}

messages$warningReplicatesRedrawn <- function(
  nRedrawn,
  nReplicates,
  quantityPaths,
  blqRemove
) {
  if (blqRemove != "always") {
    return(ospsuite.utils::cliFormat(
      "The means of {nRedrawn} of {nReplicates} bootstrap replicates were drawn again for {.val {quantityPaths}}, because all of them were at or below the LLOQ and {.code blqMethod = \"m3\"} needs a quantified observation. The confidence intervals can be biased."
    ))
  }
  ospsuite.utils::cliFormat(
    "The means of {nRedrawn} of {nReplicates} bootstrap replicates were drawn again for {.val {quantityPaths}}, because {.code blqRemove = {.val {blqRemove}}} would have removed all of them. The confidence intervals can be biased. Consider another {.arg blqRemove}."
  )
}

messages$errorBlqRemoveWithM3 <- function() {
  ospsuite.utils::cliFormat(
    "{.code blqRemove = \"always\"} removes every BLQ observation, so {.code blqMethod = \"m3\"} has nothing to censor. Choose another {.arg blqRemove} or {.arg blqMethod}."
  )
}

messages$warningUnknownOptions <- function(keys, fieldName) {
  ospsuite.utils::cliFormat(
    "{cli::qty(length(keys))}Unknown option{?s} for {.field {fieldName}}: {.val {keys}}. Ignored."
  )
}

messages$errorNAValue <- function(argName) {
  ospsuite.utils::cliFormat(
    "{.arg {argName}} must not be {.val NA}."
  )
}

messages$errorNonPositiveValue <- function(argName) {
  ospsuite.utils::cliFormat(
    "{.arg {argName}} must be greater than zero."
  )
}

messages$errorZeroStartValueBounds <- function() {
  ospsuite.utils::cliFormat(
    "Cannot derive optimization bounds from a start value of {.val {0}}. Provide explicit {.arg minValue} and {.arg maxValue} when creating the {.cls PIParameters}."
  )
}

messages$errorInvalidBound <- function(value, startValue) {
  ospsuite.utils::cliFormat(
    "{.arg minValue} and {.arg maxValue} must bracket the start value ({.val {startValue}}) with {.arg minValue} < {.arg maxValue}. Provided bound: {.val {value}}."
  )
}

messages$errorPKMappingUnitConversion <- function(
  pkParameter,
  unit,
  dimension,
  detail
) {
  ospsuite.utils::cliFormat(
    "Incompatible {.arg targetUnit} {.val {unit}} for {.val {pkParameter}} (dimension: {.val {dimension}}). Detail: {detail}"
  )
}

messages$errorPKParameterNotAvailable <- function(
  pkParameter,
  quantityPath,
  detail = NULL
) {
  if (is.null(detail)) {
    ospsuite.utils::cliFormat(
      "{.val {pkParameter}} cannot be computed from simulated data for {.val {quantityPath}}."
    )
  } else {
    ospsuite.utils::cliFormat(
      "{.val {pkParameter}} cannot be computed from simulated data for {.val {quantityPath}}.\nDetail: {detail}"
    )
  }
}

messages$errorPIMixedMappings <- function() {
  ospsuite.utils::cliFormat(
    "Provide either {.arg outputMappings} or {.arg pkOutputMappings}, not both."
  )
}

messages$errorPKMappingsReceivedConfiguration <- function() {
  ospsuite.utils::cliFormat(
    "{.arg pkOutputMappings} received a {.cls PIConfiguration} object. Did you mean to pass it as {.arg configuration}?"
  )
}

messages$errorPINoMappings <- function() {
  ospsuite.utils::cliFormat(
    "Provide either {.arg outputMappings} or {.arg pkOutputMappings}."
  )
}

messages$errorPKMappingsEmpty <- function() {
  ospsuite.utils::cliFormat(
    "{.arg pkOutputMappings} must contain at least one mapping."
  )
}

messages$errorParameterValuesLengthMismatch <- function(expected, actual) {
  ospsuite.utils::cliFormat(
    "Parameter values must supply one entry for each of the {expected} {.cls PIParameters} object{?s}, but {actual} {?was/were} given."
  )
}

messages$errorMethodNotApplicableInPKMode <- function(methodName) {
  ospsuite.utils::cliFormat(
    "{.fn {methodName}} is not applicable for PK metric optimization."
  )
}

messages$errorPKMappingSimulationMismatch <- function() {
  ospsuite.utils::cliFormat(
    "All {.cls PKOutputMapping} objects must belong to the simulation passed to {.cls ParameterIdentification}."
  )
}

messages$errorPKMultiIndividualSimulation <- function(
  pkParameter,
  quantityPath,
  n
) {
  ospsuite.utils::cliFormat(
    "Multi-individual simulation results are not supported in PK mode. Expected 1 value for {.val {pkParameter}} at {.val {quantityPath}}, got {n}."
  )
}

messages$errorPKValueNotFinite <- function(pkParameter, quantityPath) {
  ospsuite.utils::cliFormat(
    "The PK parameter {.val {pkParameter}} of {.val {quantityPath}} is not finite."
  )
}

messages$warnAchievedPKValuesFailure <- function(detail) {
  ospsuite.utils::cliFormat(
    "Post-optimization PK value computation failed. {.field achievedValue} will be {.val NA}. Detail: {detail}"
  )
}

messages$warningSimulationStateNotRestored <- function(simulationName, error) {
  ospsuite.utils::cliFormat(
    "The output selections and output schema of simulation {.val {simulationName}} could not be restored: {error}"
  )
}

messages$warningNoValidErrorValues <- function() {
  ospsuite.utils::cliFormat(
    "Some error values are invalid and will use unit weights (equivalent to {.val none})."
  )
}

messages$errorNoResidualsToPlot <- function() {
  ospsuite.utils::cliFormat(
    "No residuals to plot: this {.cls modelCost} has no finite residuals."
  )
}

messages$convergenceHJKB <- function(stopReason) {
  switch(
    stopReason,
    tol = ospsuite.utils::cliFormat("Step size fell below {.arg tol}."),
    maxfeval = ospsuite.utils::cliFormat(
      "Stopped because {.arg maxfeval} was reached before step size fell below {.arg tol}."
    ),
    target = ospsuite.utils::cliFormat(
      "Stopped because the absolute objective value exceeded {.arg target}."
    )
  )
}

messages$convergenceDEoptim <- function(
  iterations,
  itermax,
  lastN,
  converged
) {
  rule <- if (converged) "is" else "is not"
  ospsuite.utils::cliFormat(
    "Used {iterations} of {.arg itermax} = {itermax} generation{?s}. Relative change of the best value over the last {lastN} generation{?s} {rule} below 1e-5."
  )
}

messages$objectiveValueNotFinite <- function() {
  ospsuite.utils::cliFormat("The objective value is not finite.")
}
