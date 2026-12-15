#' @title PIResult
#' @docType class
#' @description Structured output of a parameter identification task, including
#' optimization results, confidence intervals and parameter metadata.
#'
#' @keywords internal
#' @format NULL
PIResult <- R6::R6Class(
  "PIResult",
  cloneable = TRUE,
  private = list(
    # Named list of all result components (optimization, CI)
    .result = NULL,
    # Detailed cost structure from objective function evaluation
    .costDetails = NULL,
    # Flattened `PIParameters` metadata
    .parameters = NULL
  ),
  public = list(
    #' @description Initializes a `PIResult` instance. For internal use only.
    #'
    #'   This constructor is used internally by the parameter identification
    #'   workflow to store and standardize results from optimization and
    #'   confidence interval estimation.
    #'
    #' @param optimResult A named list containing optimization results.
    #'   Typically produced internally by `Optimizer$run()` and includes fields
    #'   such as `par`, `value`, `startValues`, `elapsed`, `convergence`, etc.
    #' @param ciResult (Optional) A named list of confidence interval results,
    #'   returned by `Optimizer$estimateCI()`. Contains fields like `sd`, `cv`,
    #'   `lowerCI`, `upperCI`, `ciType`, `elapsed`, and `details`.
    #' @param costDetails (Optional) The cost details of the best evaluation,
    #'   a `modelCost` object as returned by the objective function. See
    #'   `toList()`.
    #' @param configuration (Optional) The `PIConfiguration` object used during
    #'   parameter identification, read for the CI method when `ciResult` is
    #'   `NULL`.
    #' @param piParameters (Optional) A list of `PIParameter` objects used in
    #'   the optimization. If not provided, default parameter names will be
    #'   generated automatically.
    #'
    #' @return A `PIResult` object containing optimization results, confidence
    #'   interval estimates (if available) and parameter metadata (if
    #'   available).
    #'
    #' @keywords internal
    #
    # Internal structure of `PIResult` ----
    #
    # Stored in private$.result:
    # - finalParameters: numeric vector (optimized parameter values)
    # - objectiveValue: numeric (final cost)
    # - initialParameters: numeric vector
    # - convergence: logical
    # - convergenceMessage: character (why the optimizer stopped)
    # - algorithm: character
    # - elapsed: numeric (seconds)
    # - iterations: integer
    # - fnEvaluations: integer
    #
    # If CI is estimated (ciResult):
    # - sd, cv: numeric vectors, filled by the hessian and bootstrap methods
    # - se, rse: numeric vectors, filled by the profile likelihood method
    # - lowerCI: numeric vector
    # - upperCI: numeric vector
    # - ciType: character vector
    # - ciMethod: character
    # - ciElapsed: numeric
    # - ciError: error object or NULL
    # - ciDetails: list (e.g. covariance matrix, bootstrap samples)
    initialize = function(
      optimResult,
      ciResult = NULL,
      costDetails = NULL,
      configuration = NULL,
      piParameters = NULL
    ) {
      if (!is.null(costDetails)) {
        .validateModelCost(costDetails)
      }
      private$.costDetails <- costDetails

      # Validate and extract parameter metadata (optional)
      private$.parameters <- tryCatch(
        {
          if (!is.null(piParameters)) {
            do.call(
              rbind,
              lapply(seq_along(piParameters), function(i) {
                piParameters[[i]]$toDataFrame(group = as.character(i))
              })
            )
          } else {
            NULL
          }
        },
        error = function(e) {
          warning(messages$warnParameterMetadata(e$message))
          NULL
        }
      )

      paramNames <- tryCatch(
        if (!is.null(private$.parameters)) {
          dplyr::distinct(private$.parameters, group, .keep_all = TRUE)$name
        } else {
          paste0("par", seq_along(optimResult$par))
        },
        error = function(e) {
          paste0("par", seq_along(optimResult$par))
        }
      )

      # Construct results list
      ciResult <- ciResult %||% list()

      private$.result <- list(
        finalParameters = optimResult$par,
        objectiveValue = optimResult$value,
        initialParameters = optimResult$startValues,
        convergence = is.finite(optimResult$value) &&
          isTRUE(optimResult$convergence),
        convergenceMessage = optimResult$convergenceMessage,
        algorithm = optimResult$algorithm,
        elapsed = optimResult$elapsed,
        iterations = optimResult$iterations,
        fnEvaluations = optimResult$fnEvaluations,
        ciMethod = ciResult$method %||% configuration$ciMethod,
        ciElapsed = ciResult$elapsed %||% NA_real_,
        ciError = ciResult$error,
        ciDetails = ciResult$details %||% list(),
        sd = ciResult$sd %||% rep(NA_real_, length(optimResult$par)),
        cv = ciResult$cv %||% rep(NA_real_, length(optimResult$par)),
        se = ciResult$se %||% rep(NA_real_, length(optimResult$par)),
        rse = ciResult$rse %||% rep(NA_real_, length(optimResult$par)),
        lowerCI = ciResult$lowerCI %||% rep(NA_real_, length(optimResult$par)),
        upperCI = ciResult$upperCI %||% rep(NA_real_, length(optimResult$par)),
        ciType = ciResult$ciType %||%
          rep(NA_character_, length(optimResult$par)),
        paramNames = paramNames
      )
    },
    #' @description Export PIResult to a `data.frame`.
    #'
    #' @return A data frame with the following columns:
    #'
    #' - `group`: Parameter group identifier
    #' - `name`: Parameter name
    #' - `path`: Full parameter path
    #' - `unit`: Unit of the parameter
    #' - `estimate`: Estimated parameter value after optimization
    #' - `sd` and `cv`: Standard deviation and coefficient of variation of
    #'   the estimate, for the hessian and bootstrap methods
    #' - `se` and `rse`: Standard error, the half-width of the interval
    #'   divided by the quantile that belongs to its boundary, and relative
    #'   standard error, for the profile likelihood method
    #' - `lowerCI`: Lower confidence bound
    #' - `upperCI`: Upper confidence bound
    #' - `ciType`: Type of confidence interval ("two-sided", "one-sided", or "failed")
    #' - `initialValue`: Initial parameter value used for optimization
    toDataFrame = function() {
      x <- private$.result

      if (is.null(private$.parameters)) {
        stop(messages$errorParameterMetadataMissing())
      }
      params <- private$.parameters
      group_idx <- as.integer(params$group)
      data.frame(
        group = params$group,
        name = params$name,
        path = params$path,
        unit = params$unit,
        estimate = x$finalParameters[group_idx],
        if (identical(x$ciMethod, "PL")) {
          list(se = x$se[group_idx], rse = x$rse[group_idx])
        } else {
          list(sd = x$sd[group_idx], cv = x$cv[group_idx])
        },
        lowerCI = x$lowerCI[group_idx],
        upperCI = x$upperCI[group_idx],
        ciType = x$ciType[group_idx],
        initialValue = x$initialParameters[group_idx],
        stringsAsFactors = FALSE
      )
    },
    #' @description Returns the full internal result list.
    #' @return A named list containing all result values and `costDetails`,
    #'   a `modelCost` object: `modelCost` (the total cost),
    #'   `negLogLikelihood` (the negative log-likelihood of the residuals as
    #'   the cost weights them, on the scale of the output mapping. Compare
    #'   it only between fits with the same scaling, weights and BLQ method,
    #'   and not for a robust method or PK targets. With `blqMethod = "m3"`
    #'   `residualDetails` and the sums of squares hold the quantified
    #'   observations only, `M3Contribution` is the sum of `-2 ln`
    #'   of the probabilities that the BLQ observations lie below their LLOQ,
    #'   and half of it is part of `negLogLikelihood`),
    #'   `objectiveType`, `errorModel` (`constant` when the residual spread is
    #'   estimated from the residuals, `dataError` when it is measured),
    #'   `costVariables` (one row with `nObservations`,
    #'   `M3Contribution`, `rawSSR`, `weightedSSR` and `sumLogSigma`) and
    #'   `residualDetails`, a data frame with one row per observed point and these columns:
    #'   - `index`: number of the output mapping, in the order of the output
    #'     mappings of the task.
    #'   - `dataSet`: name of the observed data set.
    #'   - `x`: time of the observation.
    #'   - `yObserved`, `ySimulated`: observed value and simulated value at
    #'     that time, on the scale of the output mapping (`lin` or `log`).
    #'   - `rawResiduals`: `ySimulated - yObserved`.
    #'   - `scaleFactor`: 1, or 1 divided by the number of observations of the
    #'     output mapping when `scaleVar` in `objectiveFunctionOptions` is
    #'     `TRUE`.
    #'   - `errorWeights`: 1 divided by the standard deviation of the observed value on the scale of the output mapping, converted from the reported SD or GSD, with `residualWeightingMethod = "error"`, otherwise 1 (also for points without a usable error value).
    #'   - `userWeights`: the data weights of the output mapping (see
    #'     `PIOutputMapping$setDataWeights()`), otherwise 1.
    #'   - `robustWeights`: the weights of the `robustMethod` (`"huber"` or
    #'     `"bisquare"`), otherwise 1.
    #'   - `totalWeights`: `errorWeights * userWeights * robustWeights`.
    #'   - `weightedResiduals`: `rawResiduals * scaleFactor * totalWeights`.
    #'     The sum of their squares is `weightedSSR`.
    toList = function() {
      c(
        private$.result,
        list(
          costDetails = private$.costDetails
        )
      )
    },
    #' @description Prints a summary of `PIResult`
    print = function() {
      ospsuite.utils::ospPrintClass(self)

      # Summary metadata
      x <- private$.result
      metaSummary <- list(
        "Algorithm" = x$algorithm,
        "CI Method" = x$ciMethod,
        "Convergence" = x$convergence,
        "Convergence message" = x$convergenceMessage,
        "Objective value" = .formatValues(x$objectiveValue),
        "Iterations" = x$iterations,
        "Function evaluations" = x$fnEvaluations,
        "Elapsed (optimization)" = paste0(.formatValues(x$elapsed), " s"),
        "Elapsed (CI)" = if (is.null(x$ciElapsed) || is.na(x$ciElapsed)) {
          NA
        } else {
          paste0(.formatValues(x$ciElapsed), " s")
        }
      )

      ospsuite.utils::ospPrintItems(metaSummary, title = "Optimization Summary")

      # Parameters table
      uncertainty <- if (identical(x$ciMethod, "PL")) {
        c(SE = "se", RSE = "rse")
      } else {
        c(SD = "sd", CV = "cv")
      }
      paramSummaries <- lapply(seq_along(x$paramNames), function(i) {
        paste0(
          "Estimate = ",
          .formatValues(x$finalParameters[i]),
          ", ",
          names(uncertainty)[[1]],
          " = ",
          .formatValues(x[[uncertainty[[1]]]][i]),
          ", ",
          names(uncertainty)[[2]],
          " = ",
          .formatValues(x[[uncertainty[[2]]]][i]),
          ", ",
          "CI = [",
          .formatValues(x$lowerCI[i]),
          ", ",
          .formatValues(x$upperCI[i]),
          "]"
        )
      })
      names(paramSummaries) <- x$paramNames

      ospsuite.utils::ospPrintItems(
        paramSummaries,
        title = "Parameter Estimates"
      )
    }
  )
)
