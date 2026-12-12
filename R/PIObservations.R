#' @title PIObservations
#' @docType class
#' @description The observed data of the output mappings of a task, read once
#'   and never changed. `resample()` returns the data of one bootstrap
#'   replicate as a new instance, so the `DataSet` objects of the user are
#'   never written. The `ParameterIdentification` facade builds one instance
#'   per public call and `PIObjective` reads the prepared data from it.
#'
#' @keywords internal
#' @noRd
PIObservations <- R6::R6Class(
  "PIObservations",
  cloneable = FALSE,
  private = list(
    # List of `PIOutputMapping` objects: those of the task, or clones carrying
    # the copied, resampled data sets and the resampled weights
    .outputMappings = NULL,
    # The prepared observed data of each output mapping (see
    # `.prepareObservedData()`)
    .observedData = NULL,
    # The data set, LLOQ and midpoint of the BLQ interval of every observation
    # of each output mapping, before `blqRemove`
    .limits = NULL,
    # `PIConfiguration$blqRemove`
    .blqRemove = NULL,
    # Whether a replicate must draw a quantified observation
    .requireQuantified = NULL,

    # The prepared observed data `observed` of `mapping` without the
    # observations that `blqRemove` removes
    .selectObservations = function(mapping, observed) {
      keep <- .blqKeepMask(
        observed$name,
        observed$xValues,
        observed$yValues,
        observed$censored,
        private$.blqRemove
      )
      if (length(keep) > 0 && !any(keep)) {
        stop(
          messages$errorBlqRemoveEmptiesMapping(
            mapping$quantity$path,
            private$.blqRemove
          ),
          call. = FALSE
        )
      }
      perObservation <- setdiff(names(observed), c("logEpsilon", "xUnit"))
      observed[perObservation] <- lapply(observed[perObservation], `[`, keep)
      observed
    },

    # The means of an aggregated data set redrawn for `subjectCount` subjects
    # (see `.resampleDataSetValues()`), the values of other data sets
    .redrawMeans = function(dataSet, subjectCount) {
      yErrorValues <- dataSet$yErrorValues
      # An arithmetic SD may be in another unit than the means
      if (identical(dataSet$yErrorType, "ArithmeticStdDev")) {
        yErrorValues <- ospsuite::toUnit(
          dataSet$yDimension,
          yErrorValues,
          targetUnit = dataSet$yUnit,
          sourceUnit = dataSet$yErrorUnit
        )
      }
      .resampleDataSetValues(
        dataSet$yValues,
        yErrorValues,
        dataSet$yErrorType,
        subjectCount
      )
    }
  ),
  active = list(
    # The output mappings the data were read from (read-only)
    outputMappings = function(value) {
      if (missing(value)) {
        private$.outputMappings
      } else {
        stop(messages$errorPropertyReadOnly("outputMappings"))
      }
    },
    # The data set, LLOQ and midpoint of the BLQ interval of every observation
    # of each output mapping, also of the observations that `blqRemove`
    # removes, for the checks that hold per data set (read-only)
    limits = function(value) {
      if (missing(value)) {
        private$.limits
      } else {
        stop(messages$errorPropertyReadOnly("limits"))
      }
    },
    # The prepared observed data of each output mapping (read-only)
    observedData = function(value) {
      if (missing(value)) {
        private$.observedData
      } else {
        stop(messages$errorPropertyReadOnly("observedData"))
      }
    }
  ),
  public = list(
    # @param outputMappings List of `PIOutputMapping` objects.
    # @param blqRemove `PIConfiguration$blqRemove`, which BLQ observations are
    #   removed before the objective is evaluated.
    # @param requireQuantified Whether a bootstrap replicate must draw a
    #   quantified observation in every output mapping that has one, as
    #   `blqMethod = "m3"` needs to estimate the residual standard deviation.
    initialize = function(
      outputMappings,
      blqRemove = "none",
      requireQuantified = FALSE
    ) {
      ospsuite.utils::validateIsOfType(outputMappings, "PIOutputMapping")
      ospsuite.utils::validateEnumValue(blqRemove, BLQRemoveModes)
      private$.outputMappings <- outputMappings
      private$.blqRemove <- blqRemove
      private$.requireQuantified <- requireQuantified
      prepared <- lapply(outputMappings, .prepareObservedData)
      private$.limits <- lapply(prepared, `[`, c("name", "lloq", "lloqHalf"))
      private$.observedData <- Map(
        private$.selectObservations,
        outputMappings,
        prepared
      )
    },

    # The data of one bootstrap replicate: the weights of the individual data
    # sets of every output mapping resampled (see `.resampleDataSetWeights()`)
    # and the means of the aggregated data sets with a subject count redrawn,
    # all under `seed`. Aggregated data sets with error values keep their
    # weights. A data set that the replicate does not draw is left out, so
    # that it does not count as observations. The global random state is left
    # as it was.
    # @param seed Integer seed of the replicate.
    # @return A new `PIObservations` object.
    resample = function(seed) {
      ospsuite.utils::validateIsNumeric(seed)
      mappings <- lapply(private$.outputMappings, function(mapping) {
        mapping$clone()
      })
      .withSeed(seed, {
        weights <- lapply(seq_along(mappings), function(idx) {
          mapping <- mappings[[idx]]
          weights <- .completeDataWeights(mapping)
          isIndividual <- !vapply(
            mapping$observedDataSets,
            .isAggregatedWithErrors,
            logical(1)
          )
          if (!any(isIndividual)) {
            return(weights)
          }
          # `blqRemove` can leave a data set without observations. A draw of
          # only such data sets is repeated, a few times at most because a
          # mapping whose weights are all zero never has a drawn data set.
          observed <- private$.observedData[[idx]]
          observedNames <- observed$name
          if (private$.requireQuantified && !all(observed$censored)) {
            observedNames <- observed$name[!observed$censored]
          }
          for (attempt in 1:20) {
            drawn <- .resampleDataSetWeights(weights[isIndividual])
            isDrawn <- vapply(drawn, function(w) any(w != 0), logical(1))
            if (
              any(names(drawn)[isDrawn] %in% observedNames) ||
                any(names(weights)[!isIndividual] %in% observedNames)
            ) {
              break
            }
          }
          weights[isIndividual] <- drawn
          weights
        })
        for (idx in seq_along(mappings)) {
          mapping <- mappings[[idx]]
          isUndrawn <- vapply(
            weights[[idx]],
            function(dataSetWeights) all(dataSetWeights == 0),
            logical(1)
          )
          # The data sets that remain must hold an observation of the fit. They
          # hold none when `blqRemove` removes all their values, or when the
          # user set all weights of the mapping to zero.
          drawnNames <- names(weights[[idx]])[!isUndrawn]
          if (any(drawnNames %in% private$.observedData[[idx]]$name)) {
            for (dataSetName in names(weights[[idx]])[isUndrawn]) {
              mapping$removeObservedDataSet(dataSetName)
            }
            weights[[idx]] <- weights[[idx]][!isUndrawn]
          }
          # Weights for every data set first, so that replacing a data set
          # below does not warn about weights of other data sets
          mapping$setDataWeights(weights[[idx]])
          subjectCounts <- mapping$subjectCount %||% integer()
          for (dataSet in mapping$observedDataSets) {
            subjectCount <- unname(subjectCounts[dataSet$name])
            if (is.na(subjectCount)) {
              next
            }
            # Replacing the data set drops its count, restored below
            mapping$addObservedDataSets(.copyDataSet(
              dataSet,
              yValues = private$.redrawMeans(dataSet, subjectCount)
            ))
          }
          if (length(subjectCounts) > 0) {
            mapping$setSubjectCount(subjectCounts)
          }
        }
      })
      PIObservations$new(
        mappings,
        private$.blqRemove,
        private$.requireQuantified
      )
    }
  )
)

#' Copy a data set
#'
#' @param dataSet A `DataSet` object.
#' @param yValues The y values of the copy, in the unit of `dataSet`.
#' @return A new `DataSet` with the name, dimensions, units, molecular weight,
#'   error type and LLOQ of `dataSet`, its x and error values and `yValues`.
#' @keywords internal
#' @noRd
.copyDataSet <- function(dataSet, yValues = dataSet$yValues) {
  copy <- ospsuite::DataSet$new(name = dataSet$name)
  copy$xDimension <- dataSet$xDimension
  copy$xUnit <- dataSet$xUnit
  copy$yDimension <- dataSet$yDimension
  copy$yUnit <- dataSet$yUnit
  if (!is.null(dataSet$molWeight)) {
    copy$molWeight <- dataSet$molWeight
  }
  copy$setValues(dataSet$xValues, yValues, dataSet$yErrorValues)
  if (!is.null(dataSet$yErrorType)) {
    copy$yErrorType <- dataSet$yErrorType
    copy$yErrorUnit <- dataSet$yErrorUnit
  }
  if (!is.null(dataSet$LLOQ)) {
    copy$LLOQ <- dataSet$LLOQ
  }
  copy
}

#' The data weights of every data set of an output mapping
#'
#' @param mapping A `PIOutputMapping` object.
#' @return A named list in the order of `mapping$observedDataSets`, with the
#'   weights of the mapping or a weight of 1 per y value where it has none.
#' @keywords internal
#' @noRd
.completeDataWeights <- function(mapping) {
  dataSets <- mapping$observedDataSets
  weights <- mapping$dataWeights
  lapply(stats::setNames(nm = names(dataSets)), function(name) {
    weights[[name]] %||% rep(1, length(dataSets[[name]]$yValues))
  })
}
