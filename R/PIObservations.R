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
    # See the active binding `redrawnPaths`
    .redrawnPaths = NULL,

    # The prepared observed data `observed` of `mapping` without the
    # observations that `blqRemove` removes
    .selectObservations = function(mapping, observed) {
      weights <- mapping$dataWeights
      for (dataSet in names(weights)) {
        nValues <- sum(observed$name == dataSet)
        if (length(weights[[dataSet]]) != nValues) {
          stop(
            messages$errorWeightsVectorLengthMismatch(
              dataSet,
              nValues,
              length(weights[[dataSet]])
            ),
            call. = FALSE
          )
        }
      }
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
    # (see `.resampleDataSetValues()`), the values of other data sets. A BLQ
    # mean records a convention and no measured mean, so it keeps its value and
    # `blqRemove` and `blqMethod` treat it as in the fit.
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
      yValues <- .resampleDataSetValues(
        dataSet$yValues,
        yErrorValues,
        dataSet$yErrorType,
        subjectCount
      )
      isBlq <- .isBlqValues(dataSet$yValues, dataSet$LLOQ %||% NA_real_)
      yValues[isBlq] <- dataSet$yValues[isBlq]
      yValues
    },

    # Whether `dataSets` with the values `yValues`, a list with one vector per
    # data set, hold only BLQ observations although the fit needs a quantified
    # one, because `blqRemove` removes the others or `requireQuantified` is set
    .isEmptied = function(dataSets, yValues) {
      if (private$.blqRemove != "always" && !private$.requireQuantified) {
        return(FALSE)
      }
      isBlq <- unlist(Map(
        function(dataSet, values) {
          .isBlqValues(values, dataSet$LLOQ %||% NA_real_)
        },
        dataSets,
        yValues
      ))
      length(isBlq) > 0 && all(isBlq)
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
    },
    # The quantity paths of the output mappings whose means `resample()` drew
    # again, because no quantified observation was left (read-only)
    redrawnPaths = function(value) {
      if (missing(value)) {
        private$.redrawnPaths
      } else {
        stop(messages$errorPropertyReadOnly("redrawnPaths"))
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
    # @param redrawnPaths Set by `resample()`, see the active binding.
    # @param drawCounts Set by `resample()`: for each output mapping, how often
    #   each data set was drawn, relative to its share in the pool, as a vector
    #   named by data set. Added to the prepared data as `drawCounts`.
    initialize = function(
      outputMappings,
      blqRemove = "none",
      requireQuantified = FALSE,
      redrawnPaths = character(),
      drawCounts = NULL
    ) {
      ospsuite.utils::validateIsOfType(outputMappings, "PIOutputMapping")
      ospsuite.utils::validateEnumValue(blqRemove, BLQRemoveModes)
      private$.outputMappings <- outputMappings
      private$.blqRemove <- blqRemove
      private$.requireQuantified <- requireQuantified
      private$.redrawnPaths <- redrawnPaths
      prepared <- lapply(outputMappings, .prepareObservedData)
      private$.limits <- lapply(prepared, `[`, c("name", "lloq", "lloqHalf"))
      private$.observedData <- Map(
        private$.selectObservations,
        outputMappings,
        prepared
      )
      for (idx in seq_along(drawCounts)) {
        names <- private$.observedData[[idx]]$name
        private$.observedData[[idx]]$drawCounts <-
          unname(drawCounts[[idx]][names])
      }
    },

    # The data of one bootstrap replicate: the weights of the individual data
    # sets of every output mapping resampled (see `.resampleDataSetWeights()`)
    # and the means of the aggregated data sets with a subject count redrawn,
    # all under `seed`. Aggregated data sets with error values keep their
    # weights. A data set that the replicate does not draw is left out, so
    # that it does not count as observations. Means that leave no quantified
    # observation, although the fit needs one, are drawn again. The global random state is left as it was.
    # @param seed Integer seed of the replicate.
    # @return A new `PIObservations` object.
    resample = function(seed) {
      ospsuite.utils::validateIsNumeric(seed)
      mappings <- lapply(private$.outputMappings, function(mapping) {
        mapping$clone()
      })
      redrawnPaths <- character()
      drawCounts <- vector("list", length(mappings))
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
          # A draw multiplies all weights of a data set by one factor
          drawCounts[[idx]] <- mapply(
            function(drawn, original) {
              if (any(original > 0)) max(drawn)^2 / max(original)^2 else 1
            },
            weights[[idx]],
            .completeDataWeights(mapping)
          )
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
          dataSets <- mapping$observedDataSets
          originalValues <- lapply(dataSets, `[[`, "yValues")
          isCounted <- names(dataSets) %in% names(subjectCounts)
          drawValues <- function() {
            values <- originalValues
            for (name in names(dataSets)[isCounted]) {
              values[[name]] <- private$.redrawMeans(
                dataSets[[name]],
                subjectCounts[[name]]
              )
            }
            values
          }
          values <- drawValues()
          # Ends, because a mean above the LLOQ can be drawn above it again
          if (
            private$.isEmptied(dataSets, values) &&
              !private$.isEmptied(dataSets, originalValues)
          ) {
            redrawnPaths <- c(redrawnPaths, mapping$quantity$path)
            while (private$.isEmptied(dataSets, values)) {
              values <- drawValues()
            }
          }
          for (name in names(dataSets)[isCounted]) {
            # Replacing the data set drops its count, restored below
            mapping$addObservedDataSets(.copyDataSet(
              dataSets[[name]],
              yValues = values[[name]]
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
        private$.requireQuantified,
        redrawnPaths,
        drawCounts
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
