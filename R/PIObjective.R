#' @title PIObjective
#' @docType class
#' @description The cost of a parameter vector for the observed data it was
#'   built with, simulated through a `SimulationModel`. `evaluate()` keeps no
#'   state between calls. Counting the evaluations and tracking the best cost
#'   are left to the `ParameterIdentification` facade, which builds one
#'   objective per public call and wraps it in its evaluation closure, and
#'   `withData()` gives the objective of a bootstrap replicate on the
#'   resampled data. A failed simulation is logged with the model and gives
#'   the error cost structure, and the cost calculation warns about an
#'   invalid cost.
#'
#' @keywords internal
#' @noRd
PIObjective <- R6::R6Class(
  "PIObjective",
  cloneable = FALSE,
  private = list(
    # The `SimulationModel` that simulates the output mappings
    .model = NULL,
    # The `PIObservations` object with the output mappings and their prepared
    # observed data
    .data = NULL,
    # The complete list of `PIConfiguration$objectiveFunctionOptions`
    .objectiveFunctionOptions = NULL,
    # `PIConfiguration$blqMethod` and `PIConfiguration$blqOptions`
    .blqMethod = NULL,
    .blqOptions = NULL,
    # `PIConfiguration$objectiveType`
    .objectiveType = NULL,
    # The objective function options of each output mapping, with its scaling,
    # `blqMethod` and `cv`
    .costControls = NULL,

    # Stops for data that have no likelihood: a data weight of zero or below
    # is an infinite standard deviation, and with error weighting every
    # observation needs a measured one. Checks the observations and values
    # that `.mappingCostTerms()` scores.
    .stopOnUnscorableData = function(data, residualWeightingMethod, blqMethod) {
      nQuantified <- 0
      for (idx in seq_along(data$outputMappings)) {
        mapping <- data$outputMappings[[idx]]
        observed <- data$observedData[[idx]]
        scored <- .finiteValues(
          observed$xValues,
          if (mapping$scaling == "log") {
            observed$logYValues
          } else {
            observed$yValues
          }
        )
        for (dataSet in names(mapping$dataWeights)) {
          rows <- observed$name == dataSet & scored
          weights <- mapping$dataWeights[[dataSet]][observed$dataSetIndex[rows]]
          if (any(weights <= 0)) {
            stop(
              messages$errorNonPositiveWeightsUnderMle(mapping$quantity$path),
              call. = FALSE
            )
          }
        }
        # Censored observations have no residual and no measured error
        isCensored <- scored & observed$censored & blqMethod == "m3"
        scored <- scored & !isCensored
        nQuantified <- nQuantified + sum(scored)
        if (residualWeightingMethod != "error") {
          next
        }
        if (mapping$scaling == "lin" && any(observed$lloq[isCensored] == 0)) {
          stop(
            messages$errorZeroLloqUnderM3(mapping$quantity$path),
            call. = FALSE
          )
        }
        yValues <- .applyBlqSubstitution(
          observed$yValues,
          observed$lloq,
          observed$lloqHalf,
          observed$censored,
          blqMethod
        )
        # An infinite standard deviation gives a weight of zero
        usable <- .hasUsableErrorValue(
          yValues[scored],
          observed$yErrorValues[scored],
          observed$yErrorType[scored],
          mapping$scaling
        ) &
          is.finite(observed$yErrorValues[scored])
        if (!all(usable)) {
          stop(
            messages$errorUnusableErrorValues(
              mapping$quantity$path,
              sum(!usable)
            ),
            call. = FALSE
          )
        }
      }
      # The residual standard deviation is estimated from the residuals
      if (
        blqMethod == "m3" &&
          residualWeightingMethod != "error" &&
          nQuantified == 0
      ) {
        stop(messages$errorNoQuantifiedObservations(), call. = FALSE)
      }
    }
  ),
  active = list(
    # The prepared observed data of each output mapping (read-only)
    observedData = function(value) {
      if (missing(value)) {
        private$.data$observedData
      } else {
        stop(messages$errorPropertyReadOnly("observedData"))
      }
    }
  ),
  public = list(
    # @param model A `SimulationModel` object.
    # @param data A `PIObservations` object.
    # @param objectiveFunctionOptions The complete list of
    #   `PIConfiguration$objectiveFunctionOptions`.
    # @param blqMethod `PIConfiguration$blqMethod`.
    # @param blqOptions The complete list of `PIConfiguration$blqOptions`.
    # @param objectiveType `PIConfiguration$objectiveType`.
    initialize = function(
      model,
      data,
      objectiveFunctionOptions,
      blqMethod,
      blqOptions,
      objectiveType = "lsq"
    ) {
      ospsuite.utils::validateIsOfType(model, "SimulationModel")
      ospsuite.utils::validateIsOfType(data, "PIObservations")
      ospsuite.utils::validateIsOption(
        objectiveFunctionOptions,
        ObjectiveFunctionSpecs
      )
      ospsuite.utils::validateEnumValue(blqMethod, BLQMethods)
      ospsuite.utils::validateIsOption(blqOptions, BLQOptionSpecs)
      ospsuite.utils::validateEnumValue(objectiveType, ObjectiveTypes)
      # A y offset can move the LLOQ or the midpoint of the BLQ interval to
      # zero or below, where the log scale has no value for them
      for (idx in seq_along(data$outputMappings)) {
        mapping <- data$outputMappings[[idx]]
        if (mapping$scaling != "log") {
          next
        }
        # Also the data sets that `blqRemove` removes, so that the answer
        # does not depend on which values are BLQ
        observed <- data$limits[[idx]]
        notPositive <- function(values) {
          unique(observed$name[!is.na(values) & values <= 0])
        }
        dataSetNames <- notPositive(observed$lloq)
        if (length(dataSetNames) > 0) {
          stop(
            messages$errorNonPositiveLloqLogScaling(
              mapping$quantity$path,
              dataSetNames
            ),
            call. = FALSE
          )
        }
        dataSetNames <- notPositive(observed$lloqHalf)
        if (blqMethod == "lloqHalf" && length(dataSetNames) > 0) {
          stop(
            messages$errorNonPositiveLloqHalfLogScaling(
              mapping$quantity$path,
              dataSetNames
            ),
            call. = FALSE
          )
        }
      }
      if (objectiveType == "mle") {
        private$.stopOnUnscorableData(
          data,
          objectiveFunctionOptions$residualWeightingMethod,
          blqMethod
        )
      }
      private$.model <- model
      private$.data <- data
      private$.objectiveFunctionOptions <- objectiveFunctionOptions
      private$.blqMethod <- blqMethod
      private$.blqOptions <- blqOptions
      private$.objectiveType <- objectiveType
      private$.costControls <- lapply(data$outputMappings, function(mapping) {
        costControl <- objectiveFunctionOptions
        costControl$scaling <- mapping$scaling
        costControl$blqMethod <- blqMethod
        costControl$cv <- blqOptions$cv
        costControl
      })
    },

    # Evaluates the cost of the parameter values.
    # @param values Vector of parameter values.
    # @return A `modelCost` object, the error cost structure when the
    #   simulations fail.
    evaluate = function(values) {
      outputMappings <- private$.data$outputMappings
      simulated <- tryCatch(
        private$.model$simulatedOutputs(values, outputMappings),
        simulationsFailedError = function(cond) {
          private$.model$logFailure(values, cond)
          message(messages$simulationError())
          NULL
        }
      )
      if (is.null(simulated)) {
        return(
          .finalizeObjective(
            .createErrorCostStructure(),
            private$.objectiveType
          )
        )
      }
      observedData <- private$.data$observedData
      costTerms <- vector("list", length(outputMappings))
      for (idx in seq_along(outputMappings)) {
        mapping <- outputMappings[[idx]]
        costTerms[[idx]] <- .mappingCostTerms(
          simulated = simulated[[idx]],
          observed = observedData[[idx]],
          dataWeights = mapping$dataWeights,
          costControl = private$.costControls[[idx]],
          index = idx,
          quantityPath = mapping$quantity$path
        )
      }
      cost <- .combineCostTerms(
        costTerms,
        private$.costControls[[1]]$residualWeightingMethod
      )
      .finalizeObjective(cost, private$.objectiveType)
    },

    # The objective on other data, with the same options and model.
    # @param data A `PIObservations` object.
    # @return A new `PIObjective` object.
    withData = function(data) {
      PIObjective$new(
        model = private$.model,
        data = data,
        objectiveFunctionOptions = private$.objectiveFunctionOptions,
        blqMethod = private$.blqMethod,
        blqOptions = private$.blqOptions,
        objectiveType = private$.objectiveType
      )
    }
  )
)
