#' @title Optimizer Class
#'
#' @description Internal class for handling optimization in parameter
#'   identification. Provides a unified interface for different optimization
#'   algorithms and supports multiple methods for estimating parameter
#'   uncertainty.
#'
#' @keywords internal
#' @noRd
Optimizer <- R6::R6Class(
  "Optimizer",
  cloneable = FALSE,
  active = list(
    #' @field algorithm Optimization algorithm name. Read only. See
    #' [`ospsuite.parameteridentification::Algorithms`] for a list of supported
    #' algorithms.
    algorithm = function(value) {
      if (missing(value)) {
        private$.configuration$algorithm
      } else {
        stop(messages$errorPropertyReadOnly("algorithm"))
      }
    },
    #' @field ciMethod Confidence interval estimation method. Read only. See
    #' [`ospsuite.parameteridentification::CIMethods`] for a list of supported
    #' methods.
    ciMethod = function(value) {
      if (missing(value)) {
        private$.configuration$ciMethod
      } else {
        stop(messages$errorPropertyReadOnly("ciMethod"))
      }
    }
  ),
  private = list(
    # `PIConfiguration` object instance
    .configuration = NULL,
    # Print optimization status messages
    .verbose = NULL,

    # Hooke-Jeeves optimization using dfoptim::hjkb
    .runHJKB = function(
      par,
      fn,
      lower,
      upper,
      controlOptim,
      fixedParams = NULL
    ) {
      dfoptim::hjkb(
        par = par,
        fn = if (!is.null(fixedParams)) {
          function(p) fn(private$.updateFixedParams(p, fixedParams))
        } else {
          fn
        },
        lower = lower,
        upper = upper,
        control = controlOptim
      )
    },

    # BOBYQA optimization using nloptr::bobyqa
    .runBOBYQA = function(
      par,
      fn,
      lower,
      upper,
      controlOptim,
      fixedParams = NULL
    ) {
      # nloptr evaluates fn at x0 before NLopt starts counting, so `iter`
      # undercounts the evaluations actually run
      nCalls <- 0
      result <- nloptr::bobyqa(
        x0 = par,
        fn = function(p) {
          nCalls <<- nCalls + 1
          if (!is.null(fixedParams)) {
            p <- private$.updateFixedParams(p, fixedParams)
          }
          fn(p)
        },
        lower = lower,
        upper = upper,
        control = controlOptim
      )
      result$nCalls <- nCalls
      result
    },

    # Differential Evolution optimization using DEoptim::DEoptim
    .runDEoptim = function(
      par,
      fn,
      lower,
      upper,
      controlOptim,
      fixedParams = NULL
    ) {
      if (is.null(controlOptim$initialpop)) {
        controlOptim$initialpop <- .deoptimInitialPopulation(
          par,
          lower,
          upper,
          controlOptim$NP
        )
        controlOptim$NP <- nrow(controlOptim$initialpop)
      }
      DEoptim::DEoptim(
        fn = if (!is.null(fixedParams)) {
          function(p) fn(private$.updateFixedParams(p, fixedParams))
        } else {
          fn
        },
        lower = lower,
        upper = upper,
        control = controlOptim
      )
    },

    # Estimate confidence intervals using Hessian matrix approximation
    .estimateHessianCI = function(
      par,
      fn,
      lower,
      upper,
      controlCI,
      dataSetStructure = NULL
    ) {
      result <- private$.initializeCIResult()

      epsilon <- controlCI$epsilon %||% pmax(1e-8, pmin(1e-4, 0.1 * abs(par)))
      upperLevel <- 1 - (1 - controlCI$confLevel) / 2

      methodArgs <- purrr::compact(
        list(
          eps = epsilon,
          r = controlCI$r,
          d = controlCI$d
        )
      )

      cost <- fn(p = par, costOnly = FALSE)
      costVariables <- if (is.list(cost)) cost$costVariables else NULL
      isMle <- is.list(cost) && identical(cost$objectiveType, "mle")
      missingFields <- setdiff(
        c("weightedSSR", "nObservations"),
        names(costVariables)
      )
      if (length(missingFields) > 0) {
        stop(messages$errorHessianCostVariables(missingFields))
      }
      nObs <- .nWeightedObservations(cost)
      dof <- max(1, nObs - length(par)) # ensure DoF ≥ 1
      sigma2 <- costVariables[["weightedSSR"]] / dof
      quantile <- stats::qt(upperLevel, dof)

      structure <- intersect(c("replicates", "groups"), dataSetStructure)
      m3Contribution <- costVariables[["M3Contribution"]]
      isCensored <- isTRUE(is.finite(m3Contribution) && m3Contribution != 0)
      # The censored observations have no residuals, so the variance of a
      # declared structure would miss them
      if (length(structure) > 0 && isCensored) {
        result$error <- messages$ciEstimationError(
          "Covariance matrix calculation",
          messages$errorDataSetStructureCensored(structure)
        )
        return(result)
      }

      # Under maximum likelihood the sum of squares is differentiated instead
      # of the likelihood wherever both give the same covariance: for a
      # declared structure, whose variance is empirical, and for an estimated
      # residual spread without censored observations, where the likelihood
      # is n / 2 * log(SSR / n). The logarithm is far from quadratic over the
      # step of the numerical Hessian, the sum of squares is not.
      isSpreadMeasured <- identical(cost$errorModel, "dataError")
      useSumOfSquares <- !isMle ||
        length(structure) > 0 ||
        (!isSpreadMeasured && !isCensored)
      hessianFn <- fn
      if (isMle && useSumOfSquares) {
        hessianFn <- function(p) {
          fn(p, costOnly = FALSE)$costVariables$weightedSSR
        }
      }

      # Compute the Hessian matrix numerically
      hess <- tryCatch(
        {
          numDeriv::hessian(hessianFn, x = par, method.args = methodArgs)
        },
        error = function(e) {
          result$error <<- messages$ciEstimationError(
            "Hessian calculation",
            e$message
          )
          NULL
        }
      )

      if (!is.null(hess)) {
        # Invert Hessian to obtain covariance matrix
        covMat <- tryCatch(
          {
            if ("groups" %in% dataSetStructure) {
              jacobian <- numDeriv::jacobian(
                function(p) {
                  fn(p, costOnly = FALSE)$residualDetails$weightedResiduals
                },
                x = par,
                method.args = methodArgs
              )
              clustered <- .clusterRobustCovariance(
                hess,
                jacobian,
                cost$residualDetails,
                dataSetStructure
              )
              quantile <- stats::qt(upperLevel, clustered$dof)
              clustered$covMat
            } else {
              if ("replicates" %in% dataSetStructure) {
                variance <- .replicateResidualVariance(
                  cost$residualDetails,
                  dataSetStructure,
                  length(par)
                )
                sigma2 <- variance$sigma2
                quantile <- stats::qt(upperLevel, variance$dof)
              }
              if (useSumOfSquares) {
                # Cov(θ) = σ² * (H / 2)^(-1), with σ² = SSR / (n - p)
                sigma2 * solve(hess / 2)
              } else if (isSpreadMeasured) {
                # The standard deviations are measured, so the inverse
                # Hessian of the likelihood is the covariance
                quantile <- stats::qnorm(upperLevel)
                solve(hess)
              } else {
                # Censored observations under an estimated spread. The
                # likelihood holds the concentrated σ² = SSR / n, so its
                # inverse Hessian is scaled to n - p degrees of freedom.
                nObs / dof * solve(hess)
              }
            }
          },
          error = function(e) {
            if (is.null(result$error)) {
              result$error <<- messages$ciEstimationError(
                "Covariance matrix calculation",
                e$message
              )
            }
            NULL
          }
        )

        # Compute standard errors and CIs
        if (!is.null(covMat)) {
          # Check if covariance matrix is positive definite
          eigenValues <- tryCatch(
            eigen(covMat, symmetric = TRUE, only.values = TRUE)$values,
            error = function(e) NA_real_
          )

          if (any(is.na(eigenValues)) || any(eigenValues <= 0)) {
            result$error <- messages$ciEstimationError(
              "Covariance matrix validity check",
              "Covariance matrix is not positive definite."
            )
          } else {
            result$details$hessian <- hess
            result$details$covMat <- covMat
            result$details$eigen <- eigenValues

            result$sd <- sqrt(diag(covMat))
            result$cv <- ifelse(par == 0, NA_real_, result$sd / abs(par))
            # An edge stops at a parameter bound, but never passes the
            # estimate when a bound was moved after the fit
            result$lowerCI <- pmax(pmin(lower, par), par - quantile * result$sd)
            result$upperCI <- pmin(pmax(upper, par), par + quantile * result$sd)

            # Compute correlation matrix
            corMat <- tryCatch(
              covMat / (result$sd %o% result$sd),
              error = function(e) NA_real_
            )
            result$details$corMat <- corMat
          }
        }
      }

      return(result)
    },

    # Estimate confidence intervals using Profile Likelihood method.
    .estimateCIProfileLikelihood = function(
      par,
      fn,
      controlCI,
      optimizer,
      resetFn = NULL
    ) {
      result <- private$.initializeCIResult()

      cost <- fn(p = par, costOnly = FALSE)
      costAtEstimate <- if (is.list(cost)) cost$modelCost else cost
      isMle <- is.list(cost) && identical(cost$objectiveType, "mle")
      confLevel <- controlCI$confLevel

      if (isMle && identical(cost$errorModel, "dataError")) {
        # The standard deviations are measured, so the likelihood ratio
        # follows the chi-square distribution
        controlCI$costThreshold <- costAtEstimate +
          stats::qchisq(confLevel, df = 1) / 2
        quantile <- stats::qnorm(1 - (1 - confLevel) / 2)
      } else {
        nObs <- if (is.list(cost)) cost$costVariables[["nObservations"]]
        if (is.null(nObs)) {
          stop(messages$errorProfileLikelihoodCostVariables())
        }
        nObs <- .nWeightedObservations(cost)
        # The residual spread is estimated, so the sum of squares may rise
        # by the factor 1 + F / (n - p), which the likelihood holds as
        # n / 2 * log(SSR / n)
        dof <- max(1, nObs - length(par))
        fQuantile <- stats::qf(confLevel, 1, dof)
        controlCI$costThreshold <- if (isMle) {
          costAtEstimate + nObs / 2 * log1p(fQuantile / dof)
        } else {
          costAtEstimate * (1 + fQuantile / dof)
        }
        quantile <- sqrt(fQuantile)
      }

      lowerCI <- rep(NA_real_, length(par))
      upperCI <- rep(NA_real_, length(par))
      paramHistory <- NULL

      # Loop over each parameter for profiling
      for (p in seq_along(par)) {
        message(messages$statusProfileLikelihood(p, par[p]))

        lowerResult <- private$.computeProfileCI(
          par,
          fn,
          optimizer,
          p,
          -1,
          controlCI,
          resetFn
        )
        upperResult <- private$.computeProfileCI(
          par,
          fn,
          optimizer,
          p,
          1,
          controlCI,
          resetFn
        )

        lowerCI[p] <- lowerResult$ci
        upperCI[p] <- upperResult$ci

        paramHistory <- rbind(
          paramHistory,
          lowerResult$paramHistory,
          upperResult$paramHistory
        )
      }

      # Compute standard errors and CIs
      names(result)[names(result) == "sd"] <- "se"
      names(result)[names(result) == "cv"] <- "rse"
      result$lowerCI <- lowerCI
      result$upperCI <- upperCI
      result$se <- (upperCI - lowerCI) / (2 * quantile)
      result$rse <- result$se / abs(par)
      result$details$paramHistory <- as.data.frame(paramHistory)

      return(result)
    },

    # Profile likelihood confidence interval estimation for one parameter
    .computeProfileCI = function(
      par,
      fn,
      optimizer,
      p,
      direction,
      controlCI,
      resetFn = NULL
    ) {
      ci <- par[p]

      epsilon <- controlCI$epsilon
      if (is.null(epsilon)) {
        epsilon <- pmax(1e-8, 0.01 * abs(par[p]))
      } else if (length(epsilon) > 1) {
        epsilon <- epsilon[p]
      }

      costThreshold <- controlCI$costThreshold
      maxIter <- controlCI$maxIter

      # Set parameter bounds for optimization
      lower <- par - ((maxIter + 1) * epsilon)
      upper <- par + ((maxIter + 1) * epsilon)

      paramHistory <- vector("list", maxIter)

      for (i in seq_len(maxIter)) {
        newPar <- par
        newPar[p] <- par[p] + direction * epsilon * i

        fixedParams <- list(idx = p, values = newPar[p])

        if (!is.null(resetFn)) {
          resetFn()
        }

        # A single parameter leaves nothing to re-optimize
        costNew <- if (length(par) == 1) {
          fn(newPar)
        } else {
          optimizer$run(
            par = newPar,
            fn = fn,
            lower = lower,
            upper = upper,
            fixedParams = fixedParams
          )$value
        }
        paramHistory[[i]] <- c(p, i, newPar[p], costNew)

        # Stop when cost threshold is crossed
        if (costNew > costThreshold) {
          if (i == 1) {
            warning(messages$plFirstStepWarning(p, epsilon))
          }
          break
        }
        ci <- newPar[p]
      }

      # If max iterations reached without threshold, set CI to Inf
      if (i == controlCI$maxIter && costNew < costThreshold) {
        warning(messages$plMaxiterWarning(p))
        ci <- Inf * direction
      }

      paramHistory <- do.call(rbind, paramHistory[1:i])
      colnames(paramHistory) <- c("Parameter", "Iteration", "Value", "Cost")

      return(list(ci = ci, paramHistory = paramHistory))
    },

    # Estimate confidence intervals using Bootstrap method.
    .estimateBootstrapCI = function(
      par,
      lower,
      upper,
      controlCI,
      replicate
    ) {
      result <- private$.initializeCIResult()

      nBootstrap <- controlCI$nBootstrap %||% 100

      # Set global seed to ensure reproducible seedVector generation
      seed <- controlCI$seed %||% sample(1e6, 1)
      set.seed(seed)
      seedVector <- sample(1e6, nBootstrap)

      bootstrapResults <- matrix(nrow = nBootstrap, ncol = length(par))

      # Bootstrap loop
      for (i in seq_len(nBootstrap)) {
        message(messages$statusBootstrap(i, nBootstrap))

        # Re-optimize with the data of the replicate
        optimResult <- self$run(
          par = par,
          fn = replicate(seedVector[i]),
          lower = lower,
          upper = upper
        )

        bootstrapResults[i, ] <- optimResult$par
      }

      bootstrapResults <- bootstrapResults[
        stats::complete.cases(bootstrapResults),
        ,
        drop = FALSE
      ]

      # Compute standard errors and CIs
      lowerLevel <- (1 - controlCI$confLevel) / 2
      upperLevel <- (1 + controlCI$confLevel) / 2
      result$lowerCI <- apply(
        bootstrapResults,
        2,
        stats::quantile,
        probs = lowerLevel,
        na.rm = TRUE,
        type = 9
      )
      result$upperCI <- apply(
        bootstrapResults,
        2,
        stats::quantile,
        probs = upperLevel,
        na.rm = TRUE,
        type = 9
      )

      # Estimate falls outside [lower, upper], switch to a one-sided bound
      lowerConflicts <- result$lowerCI > par
      upperConflicts <- result$upperCI < par

      result$lowerCI[lowerConflicts] <- NA_real_
      result$upperCI[upperConflicts] <- NA_real_

      result$ciType <- ifelse(
        lowerConflicts & upperConflicts,
        "failed",
        ifelse(
          lowerConflicts | upperConflicts,
          "one-sided",
          "two-sided"
        )
      )

      result$sd <- apply(bootstrapResults, 2, function(x) {
        stats::sd(.stabilizeBootstrapCV(x), na.rm = TRUE)
      })
      result$cv <- result$sd / abs(par)

      # Compute correlation matrix
      result$details$bootstrapResults <- bootstrapResults
      result$details$corMat <- cor(bootstrapResults)

      return(result)
    },

    # Update fixed parameters in the parameter vector
    .updateFixedParams = function(par, fixedParams) {
      if (is.null(fixedParams)) {
        return(par)
      }
      if (length(fixedParams$idx) >= length(par)) {
        stop(messages$fixedParamError("fixed"))
      }
      if (length(fixedParams$idx) != length(fixedParams$values)) {
        stop(messages$fixedParamError("length"))
      }

      par[fixedParams$idx] <- fixedParams$values

      return(par)
    },

    # Wraps the objective function so that it returns `modelCost`, or the whole
    # cost object with `costOnly = FALSE`
    .preprocessFn = function(fn, fixedParams) {
      # If fn is already pre-processed, return it to prevent infinite recursion
      if (inherits(fn, "preprocessedFn")) {
        return(fn)
      }

      wrappedFn <- function(p, ..., costOnly = TRUE) {
        result <- fn(p, ...)

        if (!costOnly || !is.list(result)) {
          return(result)
        }

        if (!"modelCost" %in% names(result)) {
          stop(messages$objectiveFnOutputError("modelCost"))
        }

        return(result$modelCost)
      }

      class(wrappedFn) <- "preprocessedFn"
      return(wrappedFn)
    },

    # Formats the optimization output into a standardized result structure
    .formatOptimizationOutput = function(optimResult, controlOptim = list()) {
      baseResult <- list(
        par = NULL,
        value = NULL,
        convergence = NULL,
        convergenceMessage = NULL,
        iterations = NULL,
        fnEvaluations = NULL,
        algorithm = private$.configuration$algorithm,
        elapsed = NULL
      )

      if (private$.configuration$algorithm == "HJKB") {
        baseResult$par <- optimResult$par
        baseResult$value <- optimResult$value
        # hjkb flags a stop exactly at maxfeval as converged, and its last step
        # can overshoot maxfeval, so both its flag and the loop state must agree
        nSteps <- floor(log2(1 / (controlOptim$tol %||% 1e-6)))
        stopReason <- if (
          optimResult$niter >= nSteps && optimResult$convergence == 0
        ) {
          "tol"
        } else if (optimResult$feval >= (controlOptim$maxfeval %||% Inf)) {
          "maxfeval"
        } else {
          "target"
        }
        baseResult$convergence <- stopReason == "tol"
        baseResult$convergenceMessage <- messages$convergenceHJKB(stopReason)
        baseResult$iterations <- optimResult$niter
        baseResult$fnEvaluations <- optimResult$feval
      } else if (private$.configuration$algorithm == "BOBYQA") {
        baseResult$par <- optimResult$par
        baseResult$value <- optimResult$value
        # NLopt codes 5 (maxeval) and 6 (maxtime) are positive but not converged
        baseResult$convergence <- optimResult$convergence %in% 1:4
        baseResult$convergenceMessage <- optimResult$message
        baseResult$iterations <- optimResult$iter
        baseResult$fnEvaluations <- optimResult$nCalls
      } else if (private$.configuration$algorithm == "DEoptim") {
        bestvalit <- optimResult$member$bestvalit
        lastN <- min(5, length(bestvalit))
        values <- tail(bestvalit, lastN)
        # multiplied out instead of divided, so a best value of 0 gives no NaN
        baseResult$convergence <- lastN > 1 &&
          all(is.finite(values)) &&
          all(abs(diff(values)) <= 1e-5 * abs(tail(values, lastN - 1)))
        baseResult$convergenceMessage <- messages$convergenceDEoptim(
          optimResult$optim$iter,
          controlOptim$itermax %||% DEoptim::DEoptim.control()$itermax,
          lastN,
          baseResult$convergence
        )
        baseResult$par <- unname(optimResult$optim$bestmem)
        baseResult$value <- optimResult$optim$bestval
        baseResult$iterations <- optimResult$optim$iter
        baseResult$fnEvaluations <- optimResult$optim$nfeval
      }

      if (!is.finite(baseResult$value)) {
        baseResult$convergence <- FALSE
        baseResult$convergenceMessage <- paste(
          baseResult$convergenceMessage,
          messages$objectiveValueNotFinite()
        )
      }

      return(baseResult)
    },

    # Initialize confidence interval (CI) result list
    .initializeCIResult = function() {
      list(
        sd = NULL,
        cv = NULL,
        lowerCI = NULL,
        upperCI = NULL,
        error = NULL,
        method = private$.configuration$ciMethod,
        elapsed = NULL,
        details = list()
      )
    }
  ),
  public = list(
    #' @description Initialize an Optimizer instance for parameter estimation.
    #'
    #' @param configuration `PIConfiguration` for additional settings. For
    #'   details on creating a `PIConfiguration` object, see
    #'   [`ospsuite.parameteridentification::PIConfiguration`].
    initialize = function(configuration) {
      ospsuite.utils::validateIsOfType(configuration, "PIConfiguration")

      private$.configuration <- configuration
      private$.verbose <- TRUE
    },

    #' @description Run optimization process using the selected algorithm
    #' @param par Numeric vector of initial parameter values
    #' @param fn Objective function to be minimized
    #' @param lower Numeric vector of lower parameter bounds
    #' @param upper Numeric vector of upper parameter bounds
    #' @param fixedParams Optional list with fixed parameters containing two
    #'   elements:
    #' - **`idx`**: Numeric vector specifying indices of parameters to fix
    #' - **`values`**: Numeric vector with corresponding fixed values
    #' @return List with optimization results including parameter estimates,
    #'   cost, and residuals
    run = function(par, fn, lower, upper, fixedParams = NULL) {
      ospsuite.utils::validateIsNumeric(par)
      ospsuite.utils::validateIsNumeric(lower)
      ospsuite.utils::validateIsNumeric(upper)
      ospsuite.utils::validateIsOfType(fixedParams, "list", TRUE)
      ospsuite.utils::validateIsIncluded(
        names(fixedParams),
        c("idx", "values"),
        TRUE
      )
      if (!inherits(fn, "preprocessedFn")) {
        ospsuite.utils::validateIsOfType(fn, "function", FALSE)
      }

      fn <- private$.preprocessFn(fn)
      algorithm <- private$.configuration$algorithm
      algorithmOptions <- private$.configuration$algorithmOptions %||%
        AlgorithmDefaults[[algorithm]]

      optimizeFn <- switch(
        algorithm,
        "HJKB" = private$.runHJKB,
        "BOBYQA" = private$.runBOBYQA,
        "DEoptim" = private$.runDEoptim,
        stop(messages$optimizationAlgorithm(algorithm, error = TRUE))
      )

      if (private$.verbose) {
        message(messages$optimizationAlgorithm(algorithm, par, FALSE))
      }

      startTime <- proc.time()
      rawResult <- optimizeFn(
        par = par,
        fn = fn,
        lower = lower,
        upper = upper,
        controlOptim = algorithmOptions,
        fixedParams = fixedParams
      )
      elapsedTime <- proc.time() - startTime

      optimResult <- private$.formatOptimizationOutput(
        rawResult,
        algorithmOptions
      )
      optimResult$elapsed <- elapsedTime[["elapsed"]]

      optimResult$par <- private$.updateFixedParams(
        optimResult$par,
        fixedParams
      )

      return(optimResult)
    },

    #' @description Estimate confidence intervals using the selected method
    #'   (Hessian, Profile Likelihood, Bootstrap).
    #'
    #' @param par Numeric vector of parameter values for confidence interval
    #'   estimation.
    #' @param fn Objective function used for parameter estimation. The
    #'   Hessian method needs a value with `costVariables$weightedSSR` and
    #'   `costVariables$nObservations`, as the objective function of
    #'   `ParameterIdentification` returns, and stops otherwise. Its formula
    #'   follows the `objectiveType` and `errorModel` tags of that value. So
    #'   does the boundary of the profile likelihood method, which needs
    #'   `costVariables$nObservations` unless the value is tagged `mle` with
    #'   the error model `dataError`.
    #' @param lower Numeric vector of lower parameter bounds.
    #' @param upper Numeric vector of upper parameter bounds.
    #' @param optimizer Optional instance of Optimizer used during profile
    #'   likelihood CI estimation.
    #' @param replicate Function of one argument, the seed of a bootstrap
    #'   replicate, that returns the objective function of that replicate.
    #'   Required with `ciMethod = "bootstrap"`, unused otherwise.
    #' @param resetFn Optional function without arguments, called before each
    #'   profile likelihood step. Unused by the other CI methods.
    #' @param dataSetStructure `NULL` (default), or a character vector with the
    #'   data set structure of each output mapping (see [`DataSetStructures`]),
    #'   `NA` where not declared. Used by the Hessian method, which then reads
    #'   the `residualDetails` table of the `modelCost` object that `fn`
    #'   returns (see `.calculateCostMetrics()`). The table has one row per
    #'   observed point, and the method needs its columns `index` (the number
    #'   of the output mapping), `dataSet` (the data set name), `x` (the time),
    #'   `totalWeights` and `weightedResiduals` (the weighted differences
    #'   between simulation and observation, whose sum of squares is the cost).
    #' @return List with confidence interval results including lower and upper
    #'   bounds, standard errors, coefficient of variation, and method details.
    estimateCI = function(
      par,
      fn,
      lower,
      upper,
      optimizer = NULL,
      replicate = NULL,
      resetFn = NULL,
      dataSetStructure = NULL
    ) {
      ospsuite.utils::validateIsNumeric(par)
      ospsuite.utils::validateIsNumeric(lower)
      ospsuite.utils::validateIsNumeric(upper)
      ospsuite.utils::validateIsOfType(optimizer, "Optimizer", TRUE)
      ospsuite.utils::validateIsOfType(replicate, "function", TRUE)
      ospsuite.utils::validateIsOfType(resetFn, "function", TRUE)
      if (!inherits(fn, "preprocessedFn")) {
        ospsuite.utils::validateIsOfType(fn, "function", FALSE)
      }
      ciMethod <- private$.configuration$ciMethod
      if (ciMethod == "bootstrap" && is.null(replicate)) {
        stop(messages$errorBootstrapReplicateMissing())
      }

      private$.verbose <- FALSE

      fn <- private$.preprocessFn(fn)
      ciOptions <- modifyList(
        CIDefaults[[ciMethod]],
        private$.configuration$ciOptions %||% list(),
        keep.null = TRUE
      )
      optimizer <- optimizer %||% self

      estimateCIFn <- switch(
        ciMethod,
        "hessian" = private$.estimateHessianCI,
        "PL" = private$.estimateCIProfileLikelihood,
        "bootstrap" = private$.estimateBootstrapCI,
        stop(messages$ciMethod(ciMethod, error = TRUE))
      )

      allowedArgs <- names(formals(estimateCIFn))
      argsList <- list(
        par = par,
        fn = fn,
        lower = lower,
        upper = upper,
        controlCI = ciOptions,
        optimizer = optimizer,
        replicate = replicate,
        resetFn = resetFn,
        dataSetStructure = dataSetStructure
      )
      filteredArgs <- argsList[intersect(names(argsList), allowedArgs)]

      message(messages$ciMethod(ciMethod, par, FALSE))

      startTime <- proc.time()
      rawResult <- do.call(estimateCIFn, filteredArgs)
      elapsedTime <- proc.time() - startTime

      rawResult$elapsed <- elapsedTime[["elapsed"]]

      private$.verbose <- TRUE

      return(rawResult)
    }
  )
)

#' Initial population of DEoptim with the start values
#'
#' @description DEoptim samples its initial population uniformly within the
#'   bounds and never evaluates the start values. This population is sampled
#'   the same way, with the start values as its first member.
#'
#' @param par Numeric vector of start values.
#' @param lower,upper Numeric vectors of the parameter bounds.
#' @param NP Population size. `NULL`, `NA` or a value below 4 gives the
#'   default of DEoptim, ten times the number of parameters.
#'
#' @return A matrix with `NP` rows and one column per parameter.
#' @keywords internal
#' @noRd
.deoptimInitialPopulation <- function(par, lower, upper, NP) {
  if (is.null(NP) || is.na(NP) || NP < 4) {
    NP <- 10L * length(lower)
  }
  NP <- as.integer(NP)
  population <- matrix(
    stats::runif(
      NP * length(lower),
      min = rep(lower, each = NP),
      max = rep(upper, each = NP)
    ),
    nrow = NP
  )
  population[1, ] <- par
  population
}
