# Simulate data
xVals <- seq(1, 10, length.out = 10)
trueParams <- c(5, 0.3, 0.5)

set.seed(2203)
yObs <- trueParams[1] *
  exp(-trueParams[2] * xVals) +
  trueParams[3] +
  rnorm(length(xVals), mean = 0, sd = 0.2)

# Function to simulate y from parameters
fnSimulate <- function(p) {
  ySim <- p[1] * exp(-p[2] * xVals) + p[3]
  return(ySim)
}

# Objective Function: sum of squared residuals (SSR)
fnObjective <- function(p) {
  ySim <- fnSimulate(p)
  SSR <- sum((yObs - ySim)^2)
  list(modelCost = SSR)
}

# Initial parameter values
parTest <- c(4.8, 0.3, 0.48)

# Bounds
lowerTest <- c(0, 0, 0)
upperTest <- c(10, 10, 1)


test_that("Optimizer can be created and reflects current configuration", {
  piConfig <- PIConfiguration$new()
  expect_silent(optimizer <- Optimizer$new(piConfig))
  expect_equal(optimizer$algorithm, "BOBYQA")
  expect_s3_class(optimizer, "R6")

  piConfig$algorithm <- "HJKB"
  expect_equal(optimizer$algorithm, "HJKB")

  piConfig$algorithm <- "DEoptim"
  expect_equal(optimizer$algorithm, "DEoptim")
})

test_that("Optimizer reflects the CI method from configuration", {
  piConfig <- PIConfiguration$new()
  optimizer <- Optimizer$new(piConfig)
  expect_equal(optimizer$ciMethod, "hessian")

  piConfig$ciMethod <- "PL"
  expect_equal(optimizer$ciMethod, "PL")

  piConfig$ciMethod <- "bootstrap"
  expect_equal(optimizer$ciMethod, "bootstrap")
})

test_that("Optimizer read-only fields cannot be modified directly", {
  piConfig <- PIConfiguration$new()
  optimizer <- Optimizer$new(piConfig)

  expect_error(optimizer$algorithm <- "DEoptim", "readonly")
  expect_error(optimizer$ciMethod <- "PL", "readonly")
})

test_that("Optimizer creation fails if configuration is invalid", {
  expect_error(
    Optimizer$new("notAConfig"),
    messages$errorWrongType("configuration", "character", "PIConfiguration"),
    fixed = TRUE
  )
})

test_that("Optimizer fails when `fn` is not a function", {
  piConfig <- PIConfiguration$new()
  optimizer <- Optimizer$new(piConfig)
  expect_error(
    optimizer$run(par = parTest, fn = 1, lower = lowerTest, upper = upperTest),
    messages$errorWrongType("fn", "numeric", "function"),
    fixed = TRUE
  )
})

test_that("Optimizer fails when objective function output lacks modelCost", {
  fnObjectiveWrong <- function(p) {
    ySim <- fnSimulate(p)
    SSR <- sum((yObs - ySim)^2)
    list(ssr = SSR)
  }

  piConfig <- PIConfiguration$new()
  optimizer <- Optimizer$new(piConfig)
  suppressMessages(
    expect_error(
      optimizer$run(
        par = parTest,
        fn = fnObjectiveWrong,
        lower = lowerTest,
        upper = upperTest
      ),
      messages$objectiveFnOutputError("modelCost")
    )
  )
})

test_that("It can print default optimizer", {
  piConfig <- PIConfiguration$new()
  optimizer <- Optimizer$new(piConfig)
  expect_snapshot(print(optimizer))
})

test_that("Optimizer returns correct parameters for BOBYQA", {
  piConfig <- PIConfiguration$new()
  optimizer <- Optimizer$new(piConfig)
  expect_message(
    expect_no_error(
      optResult <- optimizer$run(
        par = parTest,
        fn = fnObjective,
        lower = lowerTest,
        upper = upperTest
      )
    ),
    messages$optimizationAlgorithm(piConfig$algorithm, par = parTest),
    fixed = TRUE
  )
  # NLopt reports SUCCESS or XTOL_REACHED depending on platform rounding
  expect_match(optResult$convergenceMessage, "^NLOPT_(SUCCESS|XTOL_REACHED):")
  optResult$convergenceMessage <- "NLOPT_SUCCESS: Generic success return value."
  optResult$elapsed <- 0L
  optResult$iterations <- 100L
  optResult$fnEvaluations <- 100L
  expect_snapshot_value(optResult, style = "deparse", tolerance = 1e-4)
})

test_that("BOBYQA stopped at maxeval is reported as not converged", {
  nCalls <- 0
  fnCounted <- function(p) {
    nCalls <<- nCalls + 1
    fnObjective(p)
  }
  piConfig <- PIConfiguration$new()
  piConfig$algorithmOptions <- list(maxeval = 3)
  optimizer <- Optimizer$new(piConfig)
  optResult <- suppressMessages(
    optimizer$run(
      par = parTest,
      fn = fnCounted,
      lower = lowerTest,
      upper = upperTest
    )
  )
  expect_identical(optResult$convergence, FALSE)
  expect_match(optResult$convergenceMessage, "NLOPT_MAXEVAL_REACHED")
  expect_equal(optResult$fnEvaluations, nCalls)
})

test_that("BOBYQA convergence is a single logical when nloptr fails", {
  piConfig <- PIConfiguration$new()
  optimizer <- Optimizer$new(piConfig)
  optResult <- optimizer$.__enclos_env__$private$.formatOptimizationOutput(
    list(
      par = parTest,
      value = Inf,
      convergence = -1L,
      message = "NLOPT_FAILURE: Generic failure code.",
      iter = 0L,
      nCalls = 2
    )
  )
  expect_identical(optResult$convergence, FALSE)
  expect_identical(
    optResult$convergenceMessage,
    "NLOPT_FAILURE: Generic failure code. The objective value is not finite."
  )
})

test_that("HJKB stopped at maxfeval reports why it stopped", {
  piConfig <- PIConfiguration$new()
  piConfig$algorithm <- "HJKB"
  piConfig$algorithmOptions <- list(maxfeval = 3)
  optimizer <- Optimizer$new(piConfig)
  optResult <- suppressWarnings(suppressMessages(
    optimizer$run(
      par = parTest,
      fn = fnObjective,
      lower = lowerTest,
      upper = upperTest
    )
  ))
  expect_identical(optResult$convergence, FALSE)
  expect_snapshot(cat(optResult$convergenceMessage))
})

test_that("HJKB reports the stop reason at its limits", {
  runHJKB <- function(options) {
    piConfig <- PIConfiguration$new()
    piConfig$algorithm <- "HJKB"
    piConfig$algorithmOptions <- options
    suppressWarnings(suppressMessages(
      Optimizer$new(piConfig)$run(
        par = parTest,
        fn = fnObjective,
        lower = lowerTest,
        upper = upperTest
      )
    ))
  }
  atMaxfeval <- runHJKB(list(maxfeval = 1))
  pastTarget <- runHJKB(list(target = 0))
  # with tol = 0.1 an unlimited run needs 37 evaluations, so its last step
  # overshoots maxfeval = 36
  overshotLastStep <- runHJKB(list(tol = 0.1, maxfeval = 36))
  expect_identical(atMaxfeval$convergence, FALSE)
  expect_identical(pastTarget$convergence, FALSE)
  expect_identical(overshotLastStep$convergence, FALSE)
  expect_snapshot({
    cat(atMaxfeval$convergenceMessage)
    cat(pastTarget$convergenceMessage)
    cat(overshotLastStep$convergenceMessage)
  })
})

test_that("DEoptim with a single generation is not converged", {
  piConfig <- PIConfiguration$new()
  piConfig$algorithm <- "DEoptim"
  piConfig$algorithmOptions <- list(itermax = 1, trace = FALSE)
  optResult <- suppressMessages(
    Optimizer$new(piConfig)$run(
      par = parTest,
      fn = fnObjective,
      lower = lowerTest,
      upper = upperTest
    )
  )
  expect_identical(optResult$convergence, FALSE)
})

test_that("A non-finite objective value is not converged and says why", {
  piConfig <- PIConfiguration$new()
  piConfig$algorithm <- "DEoptim"
  piConfig$algorithmOptions <- list(itermax = 2, trace = FALSE)
  optResult <- suppressMessages(
    Optimizer$new(piConfig)$run(
      par = parTest,
      fn = function(p) Inf,
      lower = lowerTest,
      upper = upperTest
    )
  )
  expect_identical(optResult$convergence, FALSE)
  expect_snapshot(cat(optResult$convergenceMessage))
})

test_that("DEoptim with a constant zero objective counts as converged", {
  piConfig <- PIConfiguration$new()
  piConfig$algorithm <- "DEoptim"
  piConfig$algorithmOptions <- list(itermax = 3, trace = FALSE)
  optResult <- suppressMessages(
    Optimizer$new(piConfig)$run(
      par = parTest,
      fn = function(p) 0,
      lower = lowerTest,
      upper = upperTest
    )
  )
  expect_identical(optResult$convergence, TRUE)
})

test_that("DEoptim reports generations used against itermax", {
  piConfig <- PIConfiguration$new()
  piConfig$algorithm <- "DEoptim"
  piConfig$algorithmOptions <- list(itermax = 3, trace = FALSE)
  optimizer <- Optimizer$new(piConfig)
  set.seed(2203)
  optResult <- suppressMessages(
    optimizer$run(
      par = parTest,
      fn = fnObjective,
      lower = lowerTest,
      upper = upperTest
    )
  )
  expect_snapshot(cat(optResult$convergenceMessage))
})

test_that("Optimizer output has correct structure and values for HJKB", {
  piConfig <- PIConfiguration$new()
  piConfig$algorithm <- "HJKB"
  optimizer <- Optimizer$new(piConfig)
  expect_message(
    expect_no_error(
      optResult <- optimizer$run(
        par = parTest,
        fn = fnObjective,
        lower = lowerTest,
        upper = upperTest
      )
    ),
    messages$optimizationAlgorithm(piConfig$algorithm, par = parTest),
    fixed = TRUE
  )
  optResult$elapsed <- 0
  optResult$fnEvaluations <- NA_real_
  expect_snapshot_value(optResult, style = "deparse", tolerance = 1e-4)
})

test_that("Optimizer output has correct structure and values for DEoptim", {
  piConfig <- PIConfiguration$new()
  piConfig$algorithm <- "DEoptim"
  optimizer <- Optimizer$new(piConfig)
  tmp <- utils::capture.output(
    expect_message(
      expect_no_error(
        optResult <- optimizer$run(
          par = parTest,
          fn = fnObjective,
          lower = lowerTest,
          upper = upperTest
        )
      ),
      messages$optimizationAlgorithm(piConfig$algorithm, par = parTest),
      fixed = TRUE
    )
  )
  optResult$elapsed <- 0
  optResult$fnEvaluations <- NA_real_
  expect_snapshot_value(optResult, style = "deparse", tolerance = 1e-4)
})

test_that(".deoptimInitialPopulation() puts the start values in the first row", {
  population <- .deoptimInitialPopulation(parTest, lowerTest, upperTest, NA)
  expect_identical(dim(population), c(30L, 3L))
  expect_identical(population[1, ], parTest)
  for (idx in seq_along(parTest)) {
    expect_true(all(population[, idx] >= lowerTest[idx]))
    expect_true(all(population[, idx] <= upperTest[idx]))
  }
  expect_identical(
    nrow(.deoptimInitialPopulation(parTest, lowerTest, upperTest, 8)),
    8L
  )
  expect_identical(
    nrow(.deoptimInitialPopulation(parTest, lowerTest, upperTest, NULL)),
    30L
  )
  # DEoptim truncates a fractional population size
  expect_identical(
    dim(.deoptimInitialPopulation(parTest, lowerTest, upperTest, 8.5)),
    c(8L, 3L)
  )
  # DEoptim replaces a population size below 4 with its default
  expect_identical(
    nrow(.deoptimInitialPopulation(parTest, lowerTest, upperTest, 3)),
    30L
  )
})

test_that("DEoptim starts from the start values unless initialpop is given", {
  passedControl <- NULL
  local_mocked_bindings(
    DEoptim = function(fn, lower, upper, control) {
      passedControl <<- control
      stop("captured")
    },
    .package = "DEoptim"
  )
  piConfig <- PIConfiguration$new()
  piConfig$algorithm <- "DEoptim"
  optimizer <- Optimizer$new(piConfig)
  runCaptured <- function() {
    try(
      suppressMessages(optimizer$run(
        par = parTest,
        fn = fnObjective,
        lower = lowerTest,
        upper = upperTest
      )),
      silent = TRUE
    )
  }

  runCaptured()
  expect_identical(passedControl$initialpop[1, ], parTest)
  expect_identical(passedControl$NP, 30L)

  userPopulation <- matrix(
    c(1, 2, 3, 4, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8),
    nrow = 4
  )
  piConfig$algorithmOptions <- list(NP = 4, initialpop = userPopulation)
  runCaptured()
  expect_identical(passedControl$initialpop, userPopulation)
})

test_that("Optimizer works when objective function returns numeric cost", {
  fnObjectiveNumeric <- function(p) {
    ySim <- fnSimulate(p)
    sum((yObs - ySim)^2)
  }

  piConfig <- PIConfiguration$new()
  optimizer <- Optimizer$new(piConfig)
  expect_message(
    expect_no_error(
      optResult <- optimizer$run(
        par = parTest,
        fn = fnObjectiveNumeric,
        lower = lowerTest,
        upper = upperTest
      )
    )
  )
  expect_type(optResult$value, "double")
})

test_that("Optimizer works with fixed parameter", {
  fixedPar <- list(idx = 1, values = 5)
  piConfig <- PIConfiguration$new()
  optimizer <- Optimizer$new(piConfig)
  suppressMessages(
    expect_no_error(
      optResult <- optimizer$run(
        par = parTest,
        fn = fnObjective,
        lower = lowerTest,
        upper = upperTest,
        fixedParams = fixedPar
      )
    )
  )
  expect_snapshot_value(optResult$par, style = "deparse", tolerance = 1e-4)
})

test_that("Optimizer works with two fixed parameters", {
  fixedPar <- list(idx = c(1, 3), values = c(5, 0.68))
  piConfig <- PIConfiguration$new()
  optimizer <- Optimizer$new(piConfig)
  suppressMessages(
    expect_no_error(
      optResult <- optimizer$run(
        par = parTest,
        fn = fnObjective,
        lower = lowerTest,
        upper = upperTest,
        fixedParams = fixedPar
      )
    )
  )
  expect_snapshot_value(optResult$par, style = "deparse", tolerance = 1e-4)
})

test_that("Optimizer fails when idx and values length mismatch", {
  fixedPar <- list(idx = c(1), values = c(5, 0.68))
  piConfig <- PIConfiguration$new()
  optimizer <- Optimizer$new(piConfig)
  suppressMessages(
    expect_error(
      optimizer$run(
        par = parTest,
        fn = fnObjective,
        lower = lowerTest,
        upper = upperTest,
        fixedParams = fixedPar
      ),
      messages$fixedParamError(error = "length"),
      fixed = TRUE
    )
  )
})

test_that("Optimizer fails when idx is larger than parameter length", {
  fixedPar <- list(idx = c(1, 2, 3, 4), values = c(5, 0.3, 0.7, 1))
  piConfig <- PIConfiguration$new()
  optimizer <- Optimizer$new(piConfig)
  suppressMessages(
    expect_error(
      optimizer$run(
        par = parTest,
        fn = fnObjective,
        lower = lowerTest,
        upper = upperTest,
        fixedParams = fixedPar
      ),
      messages$fixedParamError(error = "fixed")
    )
  )
})


# estimateCI

# Simulate data
xVals <- seq(-5, 5, length.out = 20)
trueParams <- c(1, -2, 3)

# Quadratic function to simulate y-values
fnSimulate <- function(p) {
  p[1] * xVals^2 + p[2] * xVals + p[3]
}

# Generate noisy observed data
set.seed(2203)
yObs <- fnSimulate(trueParams) + rnorm(length(xVals), mean = 0, sd = 1)

# Objective Function: sum of squared residuals (SSR)
fnObjective <- function(p) {
  ySim <- fnSimulate(p)
  SSR <- sum((yObs - ySim)^2)

  list(
    modelCost = SSR,
    costVariables = list(
      weightedSSR = SSR,
      nObservations = length(yObs)
    )
  )
}

# Initial parameter values
parTest <- c(0.8, -1.5, 2.5)

# Parameter bounds
lowerTest <- c(-10, -10, -10)
upperTest <- c(10, 10, 10)


test_that("Optimizer estimates confidence intervals using Hessian", {
  piConfig <- PIConfiguration$new()
  piConfig$algorithm <- "HJKB"
  optimizer <- Optimizer$new(piConfig)
  suppressMessages(
    optResult <- optimizer$run(
      par = parTest,
      fn = fnObjective,
      lower = lowerTest,
      upper = upperTest
    )
  )
  expect_message(
    expect_no_error(
      ciResult <- optimizer$estimateCI(
        par = optResult$par,
        fn = fnObjective,
        lower = lowerTest,
        upper = upperTest
      )
    ),
    messages$ciMethod(piConfig$ciMethod, optResult$par),
    fixed = TRUE
  )

  ciResult$elapsed <- NA_real_
  expect_snapshot_value(ciResult, style = "deparse", tolerance = 1e-4)
})

test_that("Optimizer estimates confidence intervals using profile likelihood method", {
  piConfig <- PIConfiguration$new()
  piConfig$algorithm <- "HJKB"
  piConfig$ciMethod <- "PL"
  optimizer <- Optimizer$new(piConfig)
  suppressMessages(
    optResult <- optimizer$run(
      par = parTest,
      fn = fnObjective,
      lower = lowerTest,
      upper = upperTest
    )
  )
  suppressMessages(
    expect_message(
      expect_no_error(
        ciResult <- optimizer$estimateCI(
          par = optResult$par,
          fn = fnObjective,
          lower = lowerTest,
          upper = upperTest
        )
      ),
      messages$ciMethod(piConfig$ciMethod, optResult$par),
      fixed = TRUE
    )
  )
  ciResult$elapsed <- NA_real_
  ciResult$details$paramHistory <- ciResult$details$paramHistory[1:5, ]
  expect_snapshot_value(ciResult, style = "deparse", tolerance = 1e-4)
})

test_that("Profile likelihood calls resetFn once per step", {
  piConfig <- PIConfiguration$new()
  piConfig$algorithm <- "HJKB"
  piConfig$ciMethod <- "PL"
  piConfig$ciOptions <- list(maxIter = 2)
  optimizer <- Optimizer$new(piConfig)
  resets <- 0
  # Two steps rarely cross the cost threshold, so maxIter warnings are expected
  suppressWarnings(suppressMessages(
    ciResult <- optimizer$estimateCI(
      par = parTest,
      fn = fnObjective,
      lower = lowerTest,
      upper = upperTest,
      resetFn = function() resets <<- resets + 1
    )
  ))
  expect_equal(resets, nrow(ciResult$details$paramHistory))
})


# Replicate factory for bootstrap: each seed picks one observed data set
makeReplicateBootstrap <- function(yObsList) {
  force(yObsList)
  function(seed) {
    set.seed(seed)
    selectedData <- yObsList[[sample.int(length(yObsList), 1L)]]
    function(p) list(modelCost = sum((selectedData - fnSimulate(p))^2))
  }
}

test_that("Optimizer estimates confidence intervals using bootstrap method", {
  # Generate observed data for bootstrap
  set.seed(1000)
  nDatasets <- 100
  yObsList <- replicate(
    nDatasets,
    fnSimulate(trueParams) + stats::rnorm(length(xVals), sd = 1),
    simplify = FALSE
  )

  replicateBootstrap <- makeReplicateBootstrap(yObsList)

  piConfig <- PIConfiguration$new()
  piConfig$algorithm <- "HJKB"
  piConfig$ciMethod <- "bootstrap"
  ciOptions <- CIDefaults[["bootstrap"]]
  ciOptions$seed <- 1803
  ciOptions$nBootstrap <- 20
  piConfig$ciOptions <- ciOptions
  optimizer <- Optimizer$new(piConfig)

  suppressMessages(
    optResult <- optimizer$run(
      par = parTest,
      fn = fnObjective,
      lower = lowerTest,
      upper = upperTest
    )
  )
  suppressMessages(
    expect_message(
      expect_no_error(
        ciResult <- optimizer$estimateCI(
          par = optResult$par,
          fn = fnObjective,
          lower = lowerTest,
          upper = upperTest,
          replicate = replicateBootstrap
        )
      ),
      messages$ciMethod(piConfig$ciMethod, optResult$par),
      fixed = TRUE
    )
  )
  ciResult$elapsed <- NA_real_
  ciResult$details$bootstrapResults <- ciResult$details$bootstrapResults[1:5, ]
  expect_snapshot_value(ciResult, style = "deparse", tolerance = 1e-4)
})

test_that("Optimizer estimates bootstrap CI and returns one-sided bound", {
  # Use sparse data and small nBootstrap to induce skewed bootstrap CIs
  set.seed(1000)
  nDatasets <- 10
  yObsList <- replicate(
    nDatasets,
    fnSimulate(trueParams) + stats::rnorm(length(xVals), sd = 1),
    simplify = FALSE
  )

  replicateBootstrap <- makeReplicateBootstrap(yObsList)

  piConfig <- PIConfiguration$new()
  piConfig$algorithm <- "HJKB"
  piConfig$ciMethod <- "bootstrap"
  ciOptions <- CIDefaults[["bootstrap"]]
  ciOptions$seed <- 1803
  ciOptions$nBootstrap <- 10
  piConfig$ciOptions <- ciOptions
  optimizer <- Optimizer$new(piConfig)

  suppressMessages(
    optResult <- optimizer$run(
      par = parTest,
      fn = fnObjective,
      lower = lowerTest,
      upper = upperTest
    )
  )
  suppressMessages(
    expect_message(
      expect_no_error(
        ciResult <- optimizer$estimateCI(
          par = optResult$par,
          fn = fnObjective,
          lower = lowerTest,
          upper = upperTest,
          replicate = replicateBootstrap
        )
      ),
      messages$ciMethod(piConfig$ciMethod, optResult$par),
      fixed = TRUE
    )
  )
  expect_equal(ciResult$ciType, c("two-sided", "one-sided", "two-sided"))
  expect_equal(ciResult$lowerCI, c(0.971, NA, 2.659), tolerance = 0.01)
})

test_that("estimateCI() with the bootstrap method evaluates the function of replicate(seed) per replicate", {
  piConfig <- PIConfiguration$new()
  piConfig$ciMethod <- "bootstrap"
  piConfig$ciOptions <- list(seed = 1803L, nBootstrap = 3L)
  optimizer <- Optimizer$new(piConfig)
  set.seed(1000)
  yObsList <- replicate(
    3,
    fnSimulate(trueParams) + stats::rnorm(length(xVals), sd = 1),
    simplify = FALSE
  )
  replicateBootstrap <- makeReplicateBootstrap(yObsList)
  seeds <- integer()
  replicateFn <- function(seed) {
    seeds <<- c(seeds, seed)
    replicateBootstrap(seed)
  }
  suppressMessages(
    ciResult <- optimizer$estimateCI(
      par = parTest,
      fn = fnObjective,
      lower = lowerTest,
      upper = upperTest,
      replicate = replicateFn
    )
  )
  expect_identical(seeds, .withSeed(1803L, sample(1e6, 3L)))
  expect_equal(nrow(ciResult$details$bootstrapResults), 3L)
})

test_that("estimateCI() with the bootstrap method stops without replicate", {
  piConfig <- PIConfiguration$new()
  piConfig$ciMethod <- "bootstrap"
  optimizer <- Optimizer$new(piConfig)
  expect_snapshot(
    optimizer$estimateCI(
      par = parTest,
      fn = fnObjective,
      lower = lowerTest,
      upper = upperTest
    ),
    error = TRUE
  )
  # The optimizer is left as it was found, so the next run prints its start
  expect_message(
    optimizer$run(
      par = parTest,
      fn = fnObjective,
      lower = lowerTest,
      upper = upperTest
    ),
    messages$optimizationAlgorithm(piConfig$algorithm, parTest, FALSE),
    fixed = TRUE
  )
  expect_snapshot(
    optimizer$estimateCI(
      par = parTest,
      fn = fnObjective,
      lower = lowerTest,
      upper = upperTest,
      replicate = 1
    ),
    error = TRUE,
    transform = scrubCallerName
  )
})


# Hessian CI method.args tests

test_that("Hessian CI uses r from ciOptions to control number of iterations", {
  piConfig <- PIConfiguration$new()
  piConfig$ciOptions <- list(r = 2L)
  optimizer <- Optimizer$new(piConfig)

  evalCount <- 0L
  fnCounting <- function(p) {
    evalCount <<- evalCount + 1L
    fnObjective(p)
  }

  suppressMessages(
    ciResult <- optimizer$estimateCI(
      par = parTest,
      fn = fnCounting,
      lower = lowerTest,
      upper = upperTest
    )
  )

  # r=2 with N=3: 26 hessian evals + 1 cost eval = 27 total
  # (default r=4: 50 hessian evals + 1 cost eval = 51 total)
  expect_equal(evalCount, 27L)
  expect_null(ciResult$error)
})

test_that("Hessian CI reports a failed Hessian calculation", {
  local_mocked_bindings(
    hessian = function(...) stop("function evaluation failed"),
    .package = "numDeriv"
  )
  optimizer <- Optimizer$new(PIConfiguration$new())
  suppressMessages(
    ciResult <- optimizer$estimateCI(
      par = parTest,
      fn = fnObjective,
      lower = lowerTest,
      upper = upperTest
    )
  )
  expect_snapshot(ciResult$error)
  expect_true(all(is.na(ciResult$sd)))
})

test_that("Hessian CI reports a singular Hessian", {
  local_mocked_bindings(
    hessian = function(...) matrix(0, 3, 3),
    .package = "numDeriv"
  )
  optimizer <- Optimizer$new(PIConfiguration$new())
  suppressMessages(
    ciResult <- optimizer$estimateCI(
      par = parTest,
      fn = fnObjective,
      lower = lowerTest,
      upper = upperTest
    )
  )
  expect_snapshot(ciResult$error)
  expect_true(all(is.na(ciResult$sd)))
})

test_that("Hessian CI stops when the objective function value has no cost variables", {
  optimizer <- Optimizer$new(PIConfiguration$new())
  evalCount <- 0L
  fnScalar <- function(p) {
    evalCount <<- evalCount + 1L
    fnObjective(p)$modelCost
  }
  expect_snapshot(
    optimizer$estimateCI(
      par = parTest,
      fn = fnScalar,
      lower = lowerTest,
      upper = upperTest
    ),
    error = TRUE
  )
  expect_equal(evalCount, 1L)
})

# Hessian CI with a declared data set structure

# Four data sets measured at the same five times, around the line 2 + 0.5 x
replicateTimes <- c(1, 2, 4, 8, 12)
replicateValues <- rbind(
  rat1 = c(2.9, 2.8, 4.5, 5.6, 8.4),
  rat2 = c(2.1, 3.4, 3.6, 6.5, 7.7),
  rat3 = c(2.6, 3.1, 4.2, 6.1, 8.3),
  rat4 = c(2.3, 3.2, 4.4, 5.8, 7.9)
)

# A `modelCost`-like value of a model for the replicate data, with one weight
# per data set
fnReplicates <- function(predict, weights = rep(1, nrow(replicateValues))) {
  function(p) {
    totalWeights <- rep(weights, each = 5)
    residuals <- totalWeights *
      as.vector(t(
        matrix(predict(p), nrow(replicateValues), 5, byrow = TRUE) -
          replicateValues
      ))
    list(
      modelCost = sum(residuals^2),
      costVariables = data.frame(
        nObservations = length(residuals),
        weightedSSR = sum(residuals^2)
      ),
      residualDetails = data.frame(
        index = 1,
        x = rep(replicateTimes, times = nrow(replicateValues)),
        dataSet = rep(rownames(replicateValues), each = 5),
        totalWeights = totalWeights,
        weightedResiduals = residuals
      )
    )
  }
}

hessianCI <- function(
  par,
  fn,
  dataSetStructure = NULL,
  lower = par - 10,
  upper = par + 10,
  ciOptions = NULL
) {
  configuration <- PIConfiguration$new()
  configuration$ciOptions <- ciOptions
  optimizer <- Optimizer$new(configuration)
  suppressMessages(optimizer$estimateCI(
    par = par,
    fn = fn,
    lower = lower,
    upper = upper,
    dataSetStructure = dataSetStructure
  ))
}

pooledLineFit <- lm(
  as.vector(t(replicateValues)) ~ rep(replicateTimes, times = 4)
)
fnLine <- fnReplicates(function(p) p[1] + p[2] * replicateTimes)

test_that("Hessian CI under least squares equals the t interval of a linear fit", {
  ciResult <- hessianCI(par = unname(coef(pooledLineFit)), fn = fnLine)
  expect_null(ciResult$error)
  expect_equal(
    cbind(ciResult$lowerCI, ciResult$upperCI),
    unname(confint(pooledLineFit)),
    tolerance = 1e-6
  )
})

test_that("Hessian CI does not count observations with a weight of zero", {
  fn <- fnReplicates(
    function(p) p[1] + p[2] * replicateTimes,
    weights = c(1, 1, 1, 0)
  )
  lineFit <- lm(
    as.vector(t(replicateValues[1:3, ])) ~ rep(replicateTimes, times = 3)
  )
  ciResult <- hessianCI(par = unname(coef(lineFit)), fn = fn)
  expect_null(ciResult$error)
  expect_equal(
    cbind(ciResult$lowerCI, ciResult$upperCI),
    unname(confint(lineFit)),
    tolerance = 1e-6
  )
})

test_that("Hessian CI keeps one degree of freedom with as many parameters as observations", {
  # Two observations and two parameters, with residuals that leave no
  # degree of freedom
  fnTwoPoints <- function(p) {
    residuals <- c(p[1] + p[2] - 2.6, p[1] + 2 * p[2] - 2.9) + c(0.1, -0.1)
    list(
      modelCost = sum(residuals^2),
      costVariables = data.frame(
        nObservations = 2,
        weightedSSR = sum(residuals^2)
      )
    )
  }
  ciResult <- hessianCI(par = c(2.3, 0.3), fn = fnTwoPoints)
  expect_null(ciResult$error)
  expect_true(all(is.finite(c(ciResult$lowerCI, ciResult$upperCI))))
})

test_that("Hessian CI stays inside the parameter bounds", {
  par <- unname(coef(pooledLineFit))
  ciResult <- hessianCI(par, fnLine, lower = par - 1e-3, upper = par + 1e-3)
  expect_equal(ciResult$lowerCI, par - 1e-3)
  expect_equal(ciResult$upperCI, par + 1e-3)
})

test_that("Hessian CI contains an estimate outside the parameter bounds", {
  par <- unname(coef(pooledLineFit))
  ciResult <- hessianCI(par, fnLine, lower = par - 10, upper = par - 1e-3)
  expect_true(all(ciResult$lowerCI < par))
  expect_equal(ciResult$upperCI, par)
})

test_that("Hessian CI reports no CV for an estimate of zero", {
  centered <- replicateValues - mean(replicateValues)
  fnCentered <- function(p) {
    residuals <- as.vector(p[1] - centered)
    list(
      modelCost = sum(residuals^2),
      costVariables = data.frame(
        nObservations = length(residuals),
        weightedSSR = sum(residuals^2)
      )
    )
  }
  # The default step of a parameter of zero is too small for a derivative
  ciResult <- hessianCI(
    par = 0,
    fn = fnCentered,
    ciOptions = list(epsilon = 1e-3)
  )
  expect_null(ciResult$error)
  expect_true(is.na(ciResult$cv))
  expect_true(all(is.finite(c(ciResult$lowerCI, ciResult$upperCI))))
})

test_that("Hessian CI for replicates equals the CI of a fit to the means", {
  meanFit <- lm(colMeans(replicateValues) ~ replicateTimes)
  ciResult <- hessianCI(
    par = unname(coef(meanFit)),
    fn = fnReplicates(function(p) p[1] + p[2] * replicateTimes),
    dataSetStructure = "replicates"
  )
  expect_null(ciResult$error)
  expect_equal(
    cbind(ciResult$lowerCI, ciResult$upperCI),
    unname(confint(meanFit)),
    tolerance = 1e-6
  )
})

test_that("Hessian CI for replicates with unequal weights equals the CI of a fit to the weighted means", {
  weights <- c(1, 0.5, 0.2, 0.5)
  weightedMeans <- colSums(weights^2 * replicateValues) / sum(weights^2)
  meanFit <- lm(weightedMeans ~ replicateTimes)
  ciResult <- hessianCI(
    par = unname(coef(meanFit)),
    fn = fnReplicates(function(p) p[1] + p[2] * replicateTimes, weights),
    dataSetStructure = "replicates"
  )
  expect_null(ciResult$error)
  expect_equal(
    cbind(ciResult$lowerCI, ciResult$upperCI),
    unname(confint(meanFit)),
    tolerance = 1e-6
  )
})

test_that("Hessian CI for groups equals the t interval of the group means", {
  groupMeans <- rowMeans(replicateValues)
  ciResult <- hessianCI(
    par = mean(replicateValues),
    fn = fnReplicates(function(p) rep(p[1], 5)),
    dataSetStructure = "groups"
  )
  expect_null(ciResult$error)
  expect_equal(
    c(ciResult$lowerCI, ciResult$upperCI),
    as.vector(t.test(groupMeans)$conf.int),
    tolerance = 1e-6
  )
})

test_that("Hessian CI is unchanged for independent and undeclared data sets", {
  fn <- fnReplicates(function(p) p[1] + p[2] * replicateTimes)
  par <- unname(coef(lm(colMeans(replicateValues) ~ replicateTimes)))
  undeclared <- hessianCI(par, fn)
  for (structure in list("independent", NA_character_)) {
    declared <- hessianCI(par, fn, dataSetStructure = structure)
    expect_equal(declared$lowerCI, undeclared$lowerCI)
    expect_equal(declared$upperCI, undeclared$upperCI)
  }
})

test_that("Hessian CI for groups equals the sandwich covariance of a line", {
  design <- cbind(1, rep(replicateTimes, times = nrow(replicateValues)))
  lineFit <- lm.fit(design, as.vector(t(replicateValues)))
  groupScores <- rowsum(
    design * lineFit$residuals,
    rep(rownames(replicateValues), each = 5)
  )
  bread <- solve(crossprod(design))
  covMat <- bread %*% crossprod(groupScores) %*% bread * 4 / 3
  ciResult <- hessianCI(
    par = unname(lineFit$coefficients),
    fn = fnReplicates(function(p) p[1] + p[2] * replicateTimes),
    dataSetStructure = "groups"
  )
  expect_null(ciResult$error)
  expect_equal(ciResult$details$covMat, covMat, tolerance = 1e-6)
  expect_equal(
    ciResult$upperCI - ciResult$lowerCI,
    2 * qt(0.975, df = 3) * sqrt(diag(covMat)),
    tolerance = 1e-6
  )
})

test_that("Hessian CI for replicates reports too few time points", {
  ciResult <- hessianCI(
    par = c(2, 0.5, 0, 0, 0),
    fn = fnReplicates(function(p) {
      as.vector(outer(replicateTimes, 0:4, `^`) %*% p)
    }),
    dataSetStructure = "replicates"
  )
  expect_snapshot(ciResult$error)
  expect_null(ciResult$sd)
})

test_that("Hessian CI for groups reports censored observations", {
  fnCensored <- function(p) {
    cost <- fnReplicates(function(p) rep(p[1], 5))(p)
    cost$costVariables$M3Contribution <- 1.5
    cost
  }
  ciResult <- hessianCI(
    par = mean(replicateValues),
    fn = fnCensored,
    dataSetStructure = "groups"
  )
  expect_snapshot(ciResult$error)
  expect_null(ciResult$sd)
})

# Hessian CI under maximum likelihood

# The cost of `fn` as a maximum-likelihood objective would return it, with the
# likelihood of the error model as the minimized quantity
asMle <- function(fn, errorModel) {
  function(p) {
    cost <- fn(p)
    n <- cost$costVariables$nObservations
    ssr <- cost$costVariables$weightedSSR
    cost$modelCost <- switch(
      errorModel,
      constant = n / 2 * log(ssr / n),
      dataError = ssr / 2
    )
    cost$objectiveType <- "mle"
    cost$errorModel <- errorModel
    cost
  }
}

test_that("Hessian CI under mle with the constant model equals the least-squares interval", {
  par <- unname(coef(pooledLineFit))
  lsq <- hessianCI(par, fnLine)
  mle <- hessianCI(par, asMle(fnLine, "constant"))
  expect_null(mle$error)
  expect_equal(mle$details$covMat, lsq$details$covMat, tolerance = 1e-5)
  expect_equal(mle$lowerCI, lsq$lowerCI, tolerance = 1e-5)
  expect_equal(mle$upperCI, lsq$upperCI, tolerance = 1e-5)
})

test_that("Hessian CI under mle does not change with the unit of the data", {
  fnScaled <- function(scale) {
    function(p) {
      cost <- fnLine(p / scale)
      cost$costVariables$weightedSSR <- cost$costVariables$weightedSSR *
        scale^2
      cost
    }
  }
  par <- unname(coef(pooledLineFit))
  relativeWidth <- function(scale) {
    ciResult <- hessianCI(
      par * scale,
      asMle(fnScaled(scale), "constant"),
      lower = par * scale - 10 * scale,
      upper = par * scale + 10 * scale
    )
    (ciResult$upperCI - ciResult$lowerCI) / (par * scale)
  }
  expect_equal(relativeWidth(1000), relativeWidth(1), tolerance = 1e-5)
})

test_that("Hessian CI under mle with measured errors is the inverse Hessian with the normal quantile", {
  design <- cbind(1, rep(replicateTimes, times = nrow(replicateValues)))
  par <- unname(coef(pooledLineFit))
  ciResult <- hessianCI(par, asMle(fnLine, "dataError"))
  expect_null(ciResult$error)
  expect_equal(
    ciResult$details$covMat,
    solve(crossprod(design)),
    tolerance = 1e-6
  )
  expect_equal(
    ciResult$upperCI - par,
    qnorm(0.975) * sqrt(diag(solve(crossprod(design)))),
    tolerance = 1e-6
  )
})

test_that("Hessian CI with censored observations is that of the censored likelihood", {
  x <- c(1, 2, 3, 4, 5, 6, 7, 8)
  y <- c(8.2, 6.7, 6.1, 4.6, 4.1, 2.8, 1, 1)
  lloq <- 1.5
  isCensored <- y <= lloq
  quantified <- x[!isCensored]
  errorSd <- 0.3
  cv <- 0.2
  fnCensored <- function(method) {
    function(p, ...) {
      terms <- .costKernel(
        simulatedX = x,
        simulatedY = p[1] + p[2] * x,
        observedX = x,
        observedY = y,
        userWeights = rep(NA_real_, 8),
        yErrorValues = rep(errorSd, 8),
        yErrorType = rep("ArithmeticStdDev", 8),
        residualWeightingMethod = method,
        robustMethod = "none",
        scaleVar = FALSE,
        index = 1L,
        lloq = rep(lloq, 8),
        blqMethod = "m3",
        scaling = "lin",
        cv = cv,
        observedYLinear = y,
        lloqLinear = rep(lloq, 8),
        censored = isCensored,
        lloqHalf = rep(lloq / 2, 8),
        lloqHalfLinear = rep(lloq / 2, 8)
      )
      .finalizeObjective(.combineCostTerms(list(terms), method), "mle")
    }
  }
  # The negative log-likelihood written out, with the standard deviation of
  # the quantified observations estimated (`none`) or measured (`error`)
  negLogLikelihood <- function(p, method) {
    residuals <- y[!isCensored] - p[1] - p[2] * quantified
    sigma <- if (method == "none") sqrt(mean(residuals^2)) else errorSd
    sigmaCensored <- if (method == "none") sigma else cv * lloq
    predicted <- p[1] + p[2] * x[isCensored]
    -sum(dnorm(residuals, sd = sigma, log = TRUE)) -
      sum(pnorm(lloq, predicted, sigmaCensored, log.p = TRUE))
  }
  n <- length(quantified)
  for (method in c("none", "error")) {
    par <- optim(
      c(9, -1),
      function(p) negLogLikelihood(p, method),
      control = list(reltol = 1e-14)
    )$par
    covMat <- solve(optimHess(
      par,
      function(p) negLogLikelihood(p, method),
      control = list(ndeps = rep(1e-4, 2))
    ))
    quantile <- qnorm(0.975)
    if (method == "none") {
      covMat <- covMat * n / (n - 2)
      quantile <- qt(0.975, df = n - 2)
    }
    ciResult <- hessianCI(
      par,
      fnCensored(method),
      ciOptions = utils::modifyList(CIOptions_hessian, list(d = 0.001))
    )
    expect_null(ciResult$error)
    expect_equal(ciResult$details$covMat, covMat, tolerance = 1e-3)
    expect_equal(
      ciResult$upperCI - par,
      quantile * sqrt(diag(covMat)),
      tolerance = 1e-3
    )
  }
})

test_that("Hessian CI reports an infinite cost at the estimate", {
  fnFailed <- function(p) {
    cost <- asMle(fnLine, "constant")(p)
    cost$modelCost <- Inf
    cost$costVariables$weightedSSR <- Inf
    cost
  }
  ciResult <- hessianCI(unname(coef(pooledLineFit)), fnFailed)
  expect_snapshot(ciResult$error)
  expect_null(ciResult$sd)
})

test_that("Hessian CI for replicates and groups under mle equals the least-squares one", {
  par <- unname(coef(pooledLineFit))
  for (structure in c("replicates", "groups")) {
    lsq <- hessianCI(par, fnLine, dataSetStructure = structure)
    for (errorModel in c("constant", "dataError")) {
      mle <- hessianCI(
        par,
        asMle(fnLine, errorModel),
        dataSetStructure = structure
      )
      expect_null(mle$error)
      expect_equal(mle$details$covMat, lsq$details$covMat, tolerance = 1e-6)
      expect_equal(mle$lowerCI, lsq$lowerCI, tolerance = 1e-6)
      expect_equal(mle$upperCI, lsq$upperCI, tolerance = 1e-6)
    }
  }
})

test_that("Hessian CI for a declared structure under mle reports censored observations", {
  evalCount <- 0L
  fnCensored <- function(p) {
    evalCount <<- evalCount + 1L
    cost <- asMle(fnLine, "constant")(p)
    cost$costVariables$M3Contribution <- 1.5
    cost
  }
  par <- unname(coef(pooledLineFit))
  for (structure in c("replicates", "groups")) {
    ciResult <- hessianCI(par, fnCensored, dataSetStructure = structure)
    expect_snapshot(ciResult$error)
    expect_null(ciResult$sd)
  }
  # Known from the cost at the estimate, before any derivative
  expect_identical(evalCount, 2L)
})

test_that("Hessian CI for a declared structure does not report a failed cost as censored", {
  fnFailed <- function(p) {
    cost <- asMle(fnLine, "constant")(p)
    cost$modelCost <- Inf
    cost$costVariables$weightedSSR <- Inf
    cost$costVariables$M3Contribution <- Inf
    cost
  }
  ciResult <- hessianCI(
    unname(coef(pooledLineFit)),
    fnFailed,
    dataSetStructure = "replicates"
  )
  expect_snapshot(ciResult$error)
  expect_null(ciResult$sd)
})

# Profile likelihood CI by objective type

profileCI <- function(par, fn, epsilon, maxIter = 200, resetFn = NULL) {
  configuration <- PIConfiguration$new()
  configuration$ciMethod <- "PL"
  configuration$ciOptions <- list(epsilon = epsilon, maxIter = maxIter)
  optimizer <- Optimizer$new(configuration)
  suppressMessages(optimizer$estimateCI(
    par = par,
    fn = fn,
    lower = par - 10,
    upper = par + 10,
    resetFn = resetFn
  ))
}

# A profile ends at its last step inside the boundary, so each bound lies up
# to one step inside the exact one
expect_within_one_step <- function(ciResult, lower, upper, epsilon) {
  expect_true(all(ciResult$lowerCI - lower >= 0))
  expect_true(all(ciResult$lowerCI - lower <= epsilon))
  expect_true(all(upper - ciResult$upperCI >= 0))
  expect_true(all(upper - ciResult$upperCI <= epsilon))
}

lineStandardErrors <- unname(summary(pooledLineFit)$coefficients[,
  "Std. Error"
])
# A sixteenth puts the boundary, 2.1 standard errors out, between two steps
lineEpsilon <- lineStandardErrors / 16

test_that("Profile likelihood CI under least squares equals the t interval of a linear fit", {
  ciResult <- profileCI(unname(coef(pooledLineFit)), fnLine, lineEpsilon)
  expect_within_one_step(
    ciResult,
    unname(confint(pooledLineFit)[, 1]),
    unname(confint(pooledLineFit)[, 2]),
    lineEpsilon
  )
  expect_true(all(abs(ciResult$se - lineStandardErrors) <= lineEpsilon))
})

test_that("Profile likelihood CI does not count observations with a weight of zero", {
  fn <- fnReplicates(
    function(p) p[1] + p[2] * replicateTimes,
    weights = c(1, 1, 1, 0)
  )
  lineFit <- lm(
    as.vector(t(replicateValues[1:3, ])) ~ rep(replicateTimes, times = 3)
  )
  epsilon <- unname(summary(lineFit)$coefficients[, "Std. Error"]) / 16
  ciResult <- profileCI(unname(coef(lineFit)), fn, epsilon)
  expect_within_one_step(
    ciResult,
    unname(confint(lineFit)[, 1]),
    unname(confint(lineFit)[, 2]),
    epsilon
  )
})

test_that("Profile likelihood CI under mle with the constant model equals the least-squares interval", {
  par <- unname(coef(pooledLineFit))
  lsq <- profileCI(par, fnLine, lineEpsilon)
  mle <- profileCI(par, asMle(fnLine, "constant"), lineEpsilon)
  expect_equal(mle$lowerCI, lsq$lowerCI)
  expect_equal(mle$upperCI, lsq$upperCI)
  expect_equal(mle$se, lsq$se)
})

test_that("Profile likelihood CI does not change with the unit of the data", {
  fnScaled <- function(scale) {
    function(p) {
      cost <- fnLine(p / scale)
      cost$modelCost <- cost$modelCost * scale^2
      cost$costVariables$weightedSSR <- cost$modelCost
      cost
    }
  }
  par <- unname(coef(pooledLineFit))
  width <- function(scale, asObjective) {
    ciResult <- profileCI(
      par * scale,
      asObjective(fnScaled(scale)),
      lineEpsilon * scale
    )
    (ciResult$upperCI - ciResult$lowerCI) / scale
  }
  expect_equal(width(1000, identity), width(1, identity))
  asConstantMle <- function(fn) asMle(fn, "constant")
  expect_equal(width(1000, asConstantMle), width(1, asConstantMle))
})

# Half the squared distance to 10 in units of a known standard deviation of 1
fnKnownSpread <- function(p) {
  list(
    modelCost = 0.5 * (p - 10)^2,
    objectiveType = "mle",
    errorModel = "dataError"
  )
}

test_that("Profile likelihood CI under mle with measured errors ends at a rise of half the chi-square quantile", {
  ciResult <- profileCI(10, fnKnownSpread, epsilon = 0.01, maxIter = 300)
  expect_within_one_step(
    ciResult,
    10 - qnorm(0.975),
    10 + qnorm(0.975),
    epsilon = 0.01
  )
  expect_equal(ciResult$se, 1, tolerance = 0.01)
})

test_that("Profile likelihood CI profiles a single parameter under least squares", {
  meanFit <- lm(as.vector(replicateValues) ~ 1)
  epsilon <- unname(summary(meanFit)$coefficients[, "Std. Error"]) / 16
  ciResult <- profileCI(
    unname(coef(meanFit)),
    fnReplicates(function(p) rep(p[1], 5)),
    epsilon
  )
  expect_within_one_step(
    ciResult,
    confint(meanFit)[1],
    confint(meanFit)[2],
    epsilon
  )
})

test_that("Profile likelihood CI keeps one degree of freedom with as many parameters as observations", {
  # One observation of 3 and one parameter, with a residual of 0.2 that
  # leaves no degree of freedom
  fnOnePoint <- function(p) {
    ssr <- (p - 3)^2 + 0.2^2
    list(
      modelCost = ssr,
      costVariables = list(nObservations = 1, weightedSSR = ssr)
    )
  }
  halfWidth <- 0.2 * sqrt(qf(0.95, 1, 1))
  ciResult <- profileCI(3, fnOnePoint, epsilon = 0.1)
  expect_within_one_step(ciResult, 3 - halfWidth, 3 + halfWidth, epsilon = 0.1)
})

test_that("Profile likelihood CI stops when the objective function value has no observation count", {
  fnScalar <- function(p) fnObjective(p)$modelCost
  expect_snapshot(profileCI(parTest, fnScalar, epsilon = 0.1), error = TRUE)
})

test_that("Profile likelihood calls resetFn once per step with a single parameter", {
  resets <- 0
  # Two steps do not cross the cost threshold, so maxIter warnings are expected
  ciResult <- suppressWarnings(profileCI(
    10,
    fnKnownSpread,
    epsilon = 0.01,
    maxIter = 2,
    resetFn = function() resets <<- resets + 1
  ))
  expect_equal(resets, 4)
  expect_equal(nrow(ciResult$details$paramHistory), 4L)
})

test_that("Profile likelihood CI warns when the first step passes the boundary", {
  # The boundary lies 1.96 from the estimate, closer than one step
  expect_snapshot(
    ciResult <- profileCI(10, fnKnownSpread, epsilon = 5)
  )
  expect_equal(c(ciResult$lowerCI, ciResult$upperCI), c(10, 10))
})

test_that("Profile likelihood CI warns for a fit without residuals", {
  fnPerfectFit <- function(p) {
    ssr <- (p - 3)^2
    list(
      modelCost = ssr,
      costVariables = list(nObservations = 5, weightedSSR = ssr)
    )
  }
  expect_snapshot(
    ciResult <- profileCI(3, fnPerfectFit, epsilon = 0.1)
  )
  expect_equal(c(ciResult$lowerCI, ciResult$upperCI), c(3, 3))
})
