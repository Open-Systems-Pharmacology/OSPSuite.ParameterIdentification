#' @title PIOutputMapping
#' @docType class
#' @description Establishes connections between simulated quantities and
#'   corresponding observed data sets. Utilized within `ParameterIdentification`
#'   instances to align and compare simulation outputs with empirical data.
#' @export
#' @format NULL
PIOutputMapping <- R6::R6Class(
  "PIOutputMapping",
  cloneable = TRUE,
  active = list(
    #' @field observedDataSets A named list containing `DataSet` objects for
    #'   comparison with simulation outcomes.
    observedDataSets = function(value) {
      if (missing(value)) {
        private$.followRenamedDataSets()
        as.list(private$.observedDataSets)
      } else {
        stop(messages$errorPropertyReadOnly("observedDataSets"))
      }
    },

    #' @field dataTransformations A list with the numeric vectors `xOffsets`,
    #'   `yOffsets`, `xFactors` and `yFactors`. Each vector has one value per
    #'   observed data set, named by the data set and in the order of
    #'   `observedDataSets`. A data set without transformations has offsets of
    #'   0 and factors of 1.
    dataTransformations = function(value) {
      if (missing(value)) {
        dataSetNames <- names(self$observedDataSets)
        identity <- c(xOffsets = 0, yOffsets = 0, xFactors = 1, yFactors = 1)
        transformations <- list()
        for (key in names(identity)) {
          values <- rep(identity[[key]], length(dataSetNames))
          names(values) <- dataSetNames
          stored <- private$.dataTransformations[[key]]
          values[names(stored)] <- stored
          transformations[[key]] <- values
        }
        transformations
      } else {
        stop(messages$errorPropertyReadOnly(
          "dataTransformations",
          optionalMessage = "Use $setDataTransformations() to change the value."
        ))
      }
    },

    #' @field dataWeights A named list of y-value weights that holds the data
    #'   sets with weights, `NULL` when no data set has weights.
    dataWeights = function(value) {
      if (missing(value)) {
        private$.followRenamedDataSets()
        if (length(private$.dataWeights) > 0) private$.dataWeights
      } else {
        stop(messages$errorPropertyReadOnly(
          "dataWeights",
          optionalMessage = "Use $setDataWeights() to change the value."
        ))
      }
    },

    #' @field subjectCount Named integer vector with the number of subjects
    #'   behind each observed data set, `NULL` until set with
    #'   `$setSubjectCount()`.
    subjectCount = function(value) {
      if (missing(value)) {
        private$.followRenamedDataSets()
        private$.subjectCount
      } else {
        stop(messages$errorPropertyReadOnly(
          "subjectCount",
          optionalMessage = "Use $setSubjectCount() to change the value."
        ))
      }
    },

    #' @field quantity Simulation quantities to be aligned with observed data
    #'   values.
    quantity = function(value) {
      if (missing(value)) {
        private$.quantity
      } else {
        stop(messages$errorPropertyReadOnly("quantity"))
      }
    },

    #' @field simId Identifier of the simulation associated with the mapped
    #'   quantity.
    simId = function(value) {
      if (missing(value)) {
        private$.simId
      } else {
        stop(messages$errorPropertyReadOnly("simId"))
      }
    },

    #' @field scaling Specifies scaling for output mapping: linear (default) or
    #'   logarithmic.
    scaling = function(value) {
      if (missing(value)) {
        private$.scaling
      } else {
        ospsuite.utils::validateIsCharacter(value)
        ospsuite.utils::validateEnumValue(value, ScalingOptions)
        private$.scaling <- value
      }
    },

    #' @field dataSetStructure Which observed points of the mapping share a
    #'   deviation from the simulated curve, one of [`DataSetStructures`], or
    #'   `NULL` (default) when not declared. The `hessian` confidence intervals
    #'   use it, see
    #'   `vignette("confidence-intervals")`.
    dataSetStructure = function(value) {
      if (missing(value)) {
        private$.dataSetStructure
      } else {
        if (!is.null(value)) {
          ospsuite.utils::validateIsCharacter(value)
          ospsuite.utils::validateIsOfLength(value, 1)
          ospsuite.utils::validateEnumValue(value, DataSetStructures)
        }
        private$.dataSetStructure <- value
      }
    },

    #' @field transformResultsFunction A function to preprocess simulated
    #'   results (time and observation values) before residual calculation. It
    #'   takes numeric vectors `xVals` and `yVals`, and returns a named list
    #'   with keys `xVals` and `yVals`.
    transformResultsFunction = function(value) {
      if (missing(value)) {
        private$.transformResultsFunction
      } else {
        if (!is.function(value)) {
          stop(messages$errorNotAFunction())
        }
        private$.transformResultsFunction <- value
      }
    }
  ),
  private = list(
    .quantity = NULL,
    .simId = NULL,
    .observedDataSets = NULL,
    .transformResultsFunction = NULL,
    .dataTransformations = NULL,
    .dataWeights = NULL,
    .subjectCount = NULL,
    .scaling = NULL,
    .dataSetStructure = NULL,
    # Everything set for a data set is stored under its name, so the stored
    # names must change together with the name of the data set
    .followRenamedDataSets = function(stopOnDuplicates = TRUE) {
      oldNames <- names(private$.observedDataSets)
      newNames <- vapply(
        private$.observedDataSets,
        function(dataSet) dataSet$name,
        "",
        USE.NAMES = FALSE
      )
      if (all(newNames == oldNames)) {
        return(invisible())
      }
      duplicates <- unique(newNames[duplicated(newNames)])
      if (length(duplicates) > 0) {
        if (!stopOnDuplicates) {
          return(invisible())
        }
        stop(
          messages$errorDuplicateDataSetNames(
            oldNames[newNames %in% duplicates],
            duplicates
          ),
          call. = FALSE
        )
      }
      rename <- function(values) {
        if (!is.null(values)) {
          names(values) <- newNames[match(names(values), oldNames)]
        }
        values
      }
      private$.observedDataSets <- rename(private$.observedDataSets)
      private$.dataWeights <- rename(private$.dataWeights)
      private$.subjectCount <- rename(private$.subjectCount)
      private$.dataTransformations <- lapply(
        private$.dataTransformations,
        rename
      )
    },
    # A replaced or removed data set must not keep the count of the old one
    .dropSubjectCount = function(label) {
      private$.subjectCount <- private$.subjectCount[
        names(private$.subjectCount) != label
      ]
    },
    .validateLabels = function(labels, message) {
      if (
        length(labels) == 0 ||
          any(!labels %in% names(private$.observedDataSets)) ||
          anyDuplicated(labels) > 0
      ) {
        # The error names the setter the user called, not this helper
        stop(simpleError(message, call = sys.call(-1)))
      }
    }
  ),
  public = list(
    #' @description Initialize a new instance of the class.
    #' @param quantity An object of the type `Quantity`.
    #' @return A new `PIOutputMapping` object.
    initialize = function(quantity) {
      ospsuite.utils::validateIsOfType(quantity, "Quantity")
      private$.quantity <- quantity
      private$.simId <- .getSimulationContainer(quantity)$id
      private$.observedDataSets <- list()
      private$.dataTransformations <- list()
      private$.scaling <- "lin"
    },

    #' @description Adds or updates observed data using `DataSet` objects.
    #' @details Replaces any existing dataset with the same label. A replaced
    #'   data set keeps its weights and transformations, and loses its subject
    #'   count. Its weights are removed with a warning when the number of
    #'   y-values changed and the call passes no new weights for it.
    #' @param data A `DataSet` object or a list thereof, matching the simulation
    #'   quantity dimensions.
    #' @param weights `NULL` (default) to set no weights, or weights that are
    #'   passed to `$setDataWeights()` and take the same forms. One unnamed
    #'   number applies to the data sets of this call and keeps the weights of
    #'   the data sets that the mapping already holds.
    #'
    #' @export
    addObservedDataSets = function(data, weights = NULL) {
      ospsuite.utils::validateIsOfType(data, "DataSet")
      data <- ospsuite.utils::toList(data)
      private$.followRenamedDataSets()

      newLabels <- sapply(data, `[[`, "name")
      if (length(private$.dataWeights) > 0) {
        existingLabels <- names(private$.dataWeights)
        if (any(!newLabels %in% existingLabels)) {
          warning(messages$warningDataWeightsPresent())
        }
      }

      # Warns also when the new weights are rejected at the end of the call
      droppedLabels <- character()
      on.exit(
        for (label in setdiff(droppedLabels, names(private$.dataWeights))) {
          warning(messages$warningDataWeightsDropped(label))
        }
      )

      for (idx in seq_along(data)) {
        # Verify if the data's dimension can match the quantity's dimension in
        # this `OUtputMapping`
        tryConvert <- function() {
          ospsuite::toBaseUnit(
            quantityOrDimension = private$.quantity,
            values = 1,
            unit = data[[idx]]$yUnit,
            molWeight = data[[idx]]$molWeight
          )
        }
        result <- try(tryConvert(), silent = TRUE)

        if (inherits(result, "try-error")) {
          result <- try(
            {
              data[[idx]]$molWeight <- ospsuite::getMolWeightFor(
                private$.quantity,
                unit = "g/mol"
              )
              tryConvert()
            },
            silent = TRUE
          )

          if (inherits(result, "try-error")) {
            stop(messages$errorUnitConversion(
              private$.quantity$name,
              data[[idx]]$name
            ))
          }
        }

        label <- data[[idx]]$name
        if (
          label %in%
            names(private$.dataWeights) &&
            length(private$.dataWeights[[label]]) != length(data[[idx]]$yValues)
        ) {
          private$.dataWeights[[label]] <- NULL
          droppedLabels <- c(droppedLabels, label)
        }
        private$.dropSubjectCount(label)
        private$.observedDataSets[[label]] <- data[[idx]]
      }

      # Handle optional weights
      if (!is.null(weights)) {
        if (
          is.numeric(weights) && is.null(names(weights)) && length(weights) == 1
        ) {
          labels <- unique(newLabels)
          weights <- stats::setNames(rep(weights, length(labels)), labels)
        }
        self$setDataWeights(weights)
      }

      return(invisible(self))
    },

    #' @description Removes specified observed data series, together with its
    #'   weights, transformations and subject count.
    #' @param label The label of the observed data series to remove.
    removeObservedDataSet = function(label) {
      if (!is.character(label) || length(label) != 1 || is.na(label)) {
        stop(messages$errorDataSetLabel())
      }
      # Removing one of two data sets with the same name repairs the mapping
      private$.followRenamedDataSets(stopOnDuplicates = FALSE)
      dataSetNames <- names(private$.observedDataSets)
      private$.validateLabels(
        label,
        messages$errorDataSetNames("label", label, dataSetNames)
      )
      private$.dropSubjectCount(label)
      private$.dataWeights <- private$.dataWeights[
        names(private$.dataWeights) != label
      ]
      private$.dataTransformations <- lapply(
        private$.dataTransformations,
        function(values) values[names(values) != label]
      )
      private$.observedDataSets[[label]] <- NULL
      invisible(self)
    },

    #' @description Sets offsets and factors that transform the observed data
    #'   before they are compared with the simulation. The x-values become
    #'   `(x + xOffset) * xFactor` and the y-values `(y + yOffset) * yFactor`,
    #'   with offsets in the units of the data set.
    #'
    #' @param labels Deprecated. Names of the observed data sets that the values
    #'   apply to. Name the values by data set instead, for example `xOffsets = c(studyA = 0.5)`.
    #' @param xOffsets,yOffsets,xFactors,yFactors `NULL` (default) to keep the
    #'   current values, one unnamed number for every observed data set, or a
    #'   numeric vector named by observed data sets. Named values change only
    #'   the named data sets and keep the values of the others. One unnamed
    #'   number reaches the data sets present at the call, not data sets added
    #'   later. All values must be finite.
    setDataTransformations = function(
      labels = NULL,
      xOffsets = NULL,
      yOffsets = NULL,
      xFactors = NULL,
      yFactors = NULL
    ) {
      if (!is.null(labels)) {
        ospsuite.utils::validateIsString(labels)
        lifecycle::deprecate_warn(
          when = "2.4.0",
          what = "PIOutputMapping$setDataTransformations(labels)",
          details = "Name the values by data set instead, for example `xOffsets = c(studyA = 0.5)`."
        )
      }

      dataSetNames <- names(self$observedDataSets)
      values <- list(
        xOffsets = xOffsets,
        yOffsets = yOffsets,
        xFactors = xFactors,
        yFactors = yFactors
      )
      transformations <- private$.dataTransformations
      for (key in names(values)) {
        value <- values[[key]]
        if (is.null(value)) {
          next
        }
        if (
          !is.numeric(value) || length(value) == 0 || !all(is.finite(value))
        ) {
          stop(messages$errorTransformationValues(key))
        }
        if (!is.null(labels)) {
          if (length(value) == 1) {
            value <- rep(value, length(labels))
          }
          ospsuite.utils::validateIsSameLength(value, labels)
          names(value) <- labels
        }
        valueNames <- names(value)
        if (is.null(valueNames) && length(value) == 1) {
          valueNames <- dataSetNames
        }
        private$.validateLabels(
          valueNames,
          messages$errorDataSetNames(key, valueNames, dataSetNames)
        )
        transformations[[key]][valueNames] <- unname(value)
      }
      private$.dataTransformations <- transformations
      invisible(self)
    },

    #' @description Assigns weights to observed data sets for residual weighting
    #'   during parameter identification.
    #'
    #' @param weights One of the following forms:
    #'   - one unnamed number, which applies to every y-value of every observed
    #'   data set present at the call,
    #'   - a numeric vector named by observed data sets, where each number
    #'   applies to every y-value of the named data set,
    #'   - a list named by observed data sets, where each element is one number
    #'   or a numeric vector with one weight per y-value of the named data set.
    #'
    #'   Named values change only the named data sets and keep the weights of
    #'   the others. All weights must be finite and not negative.
    #'
    #'   To apply both dataset-level and point-level weights, multiply them
    #'   beforehand and provide the combined result as a single numeric vector
    #'   per dataset.
    setDataWeights = function(weights) {
      dataSetNames <- names(self$observedDataSets)
      if (length(dataSetNames) == 0) {
        stop(messages$errorNoObservedDataSets())
      }

      if (is.numeric(weights)) {
        if (is.null(names(weights)) && length(weights) == 1) {
          weights <- rep(weights, length(dataSetNames))
          names(weights) <- dataSetNames
        }
        weights <- as.list(weights)
      }
      if (!is.list(weights) || length(weights) == 0) {
        stop(messages$errorWeightsValues())
      }
      private$.validateLabels(
        names(weights),
        messages$errorWeightsNames(dataSetNames)
      )

      newWeights <- list()
      for (label in names(weights)) {
        value <- weights[[label]]
        yLength <- length(private$.observedDataSets[[label]]$yValues)
        if (
          !is.numeric(value) ||
            (length(value) == 0 && yLength > 0) ||
            !all(is.finite(value)) ||
            any(value < 0)
        ) {
          stop(messages$errorWeightsValues())
        }
        if (length(value) == 1) {
          value <- rep(value, yLength)
        }
        if (length(value) != yLength) {
          stop(messages$errorWeightsVectorLengthMismatch(
            label,
            yLength,
            length(value)
          ))
        }
        newWeights[[label]] <- value
      }
      private$.dataWeights[names(newWeights)] <- newWeights

      invisible(self)
    },

    #' @description Sets the number of subjects behind the aggregated data
    #'   sets of this mapping (data sets with `yErrorType` and error values).
    #'   Bootstrap confidence intervals redraw the means of aggregated data
    #'   from the reported mean and `SD / sqrt(n)`, so they need this number
    #'   for every aggregated data set and stop without it. See
    #'   `vignette("confidence-intervals")`.
    #'
    #' @param n A positive whole number, or a named vector of them. One unnamed
    #'   number applies to every observed data set of the mapping. Names must
    #'   match the names of the observed data sets, and set the number of each
    #'   named data set while keeping the others.
    setSubjectCount = function(n) {
      dataSetNames <- names(self$observedDataSets)
      if (length(dataSetNames) == 0) {
        stop(messages$errorNoObservedDataSetsForSubjectCount())
      }
      ospsuite.utils::validateIsNumeric(n)
      if (
        any(!is.finite(n) | n < 1 | n != round(n) | n > .Machine$integer.max)
      ) {
        stop(messages$errorSubjectCount(n))
      }

      labels <- names(n)
      if (is.null(labels) && length(n) == 1) {
        labels <- dataSetNames
      }
      private$.validateLabels(
        labels,
        messages$errorDataSetNames("n", labels, dataSetNames)
      )

      private$.subjectCount[labels] <- as.integer(n)
      invisible(self)
    },

    #' @description Prints a summary of the PIOutputMapping.
    print = function() {
      private$.followRenamedDataSets(stopOnDuplicates = FALSE)
      ospsuite.utils::ospPrintClass(self)
      ospsuite.utils::ospPrintItems(
        list(
          "Output path" = private$.quantity$path,
          "Observed data labels" = names(private$.observedDataSets),
          "Scaling" = private$.scaling
        ),
        print_empty = TRUE
      )
      dataSetNames <- names(private$.observedDataSets)
      if (length(dataSetNames) > 0) {
        weightSummaries <- lapply(dataSetNames, function(dataSetName) {
          .summarizeDataSetWeights(private$.dataWeights[[dataSetName]])
        })
        names(weightSummaries) <- dataSetNames
        ospsuite.utils::ospPrintItems(
          weightSummaries,
          title = "Data set weights"
        )
      }
      invisible(self)
    }
  )
)

#' Summarize the weights of one data set for printing
#'
#' @param weights Numeric vector of the weights of the data set, or `NULL`
#'   when none are set.
#' @return A string: the default weight, the one weight of all points, or the
#'   range of the weights with their number.
#' @keywords internal
#' @noRd
.summarizeDataSetWeights <- function(weights) {
  if (is.null(weights)) {
    return("1 (default)")
  }
  if (length(unique(weights)) == 1) {
    return(format(weights[[1]]))
  }
  sprintf(
    "%s to %s (%d values)",
    format(min(weights)),
    format(max(weights)),
    length(weights)
  )
}
