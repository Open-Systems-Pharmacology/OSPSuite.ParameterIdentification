test_that(".errorModelFor maps the residual weighting method to an error model", {
  expect_equal(.errorModelFor("none"), "constant")
  expect_equal(.errorModelFor("error"), "dataError")
})

test_that(".errorModelFor rejects an unrecognized weighting method", {
  expect_snapshot(error = TRUE, .errorModelFor("geometric"))
})

test_that(".negLogLikelihood concentrates the scale under the constant model", {
  # NLL = (N/2) log(2 pi) + sumLogSigma + N log(c) + N/2,
  # with c = sqrt(weightedSSR / N).
  # N = 4, weightedSSR = 8, sumLogSigma = 0  =>  c = sqrt(2)
  #   2 * log(2 pi) + 0 + 4 * log(sqrt(2)) + 2
  expected <- 2 * log(2 * pi) + 4 * log(sqrt(2)) + 2
  expect_equal(
    .negLogLikelihood(
      weightedSSR = 8,
      nObservations = 4,
      sumLogSigma = 0,
      errorModel = "constant"
    ),
    expected
  )
})

test_that(".negLogLikelihood carries sumLogSigma into the constant model", {
  # Same as above with sumLogSigma = 1.5, which enters additively.
  expected <- 2 * log(2 * pi) + 1.5 + 4 * log(sqrt(2)) + 2
  expect_equal(
    .negLogLikelihood(
      weightedSSR = 8,
      nObservations = 4,
      sumLogSigma = 1.5,
      errorModel = "constant"
    ),
    expected
  )
})

test_that(".negLogLikelihood takes sigma as known under the data-error model", {
  # NLL = (N/2) log(2 pi) + sumLogSigma + weightedSSR / 2.
  # N = 4, weightedSSR = 8, sumLogSigma = 1.5
  expected <- 2 * log(2 * pi) + 1.5 + 4
  expect_equal(
    .negLogLikelihood(
      weightedSSR = 8,
      nObservations = 4,
      sumLogSigma = 1.5,
      errorModel = "dataError"
    ),
    expected
  )
})

test_that(".negLogLikelihood handles a single observation", {
  # N = 1, weightedSSR = 3, sumLogSigma = 0  =>  c = sqrt(3)
  expected <- 0.5 * log(2 * pi) + log(sqrt(3)) + 0.5
  expect_equal(
    .negLogLikelihood(
      weightedSSR = 3,
      nObservations = 1,
      sumLogSigma = 0,
      errorModel = "constant"
    ),
    expected
  )
})

test_that(".negLogLikelihood returns zero when no observation carries information", {
  # N = 0 is reached when every observation has a weight of zero. Returning 0
  # leaves the censored contribution as the whole value.
  expect_equal(
    .negLogLikelihood(
      weightedSSR = 0,
      nObservations = 0,
      sumLogSigma = 0,
      errorModel = "constant"
    ),
    0
  )
  expect_equal(
    .negLogLikelihood(
      weightedSSR = 0,
      nObservations = 0,
      sumLogSigma = 0,
      errorModel = "dataError"
    ),
    0
  )
})

test_that(".negLogLikelihood stays finite for an exact fit", {
  # weightedSSR = 0 would give N log(0) = -Inf, so the scale is
  # floored at .Machine$double.xmin.
  floored <- sqrt(.Machine$double.xmin)
  expected <- log(2 * pi) + 2 * log(floored) + 1
  expect_equal(
    .negLogLikelihood(
      weightedSSR = 0,
      nObservations = 2,
      sumLogSigma = 0,
      errorModel = "constant"
    ),
    expected
  )
  expect_true(is.finite(
    .negLogLikelihood(
      weightedSSR = 0,
      nObservations = 2,
      sumLogSigma = 0,
      errorModel = "constant"
    )
  ))
})

test_that(".negLogLikelihood follows the fit for residuals far below one", {
  # 100 residuals with a root mean square of 1e-9, as for pmol/l data in
  # µmol/l: c = 1e-9
  expect_equal(
    .negLogLikelihood(
      weightedSSR = 100 * 1e-18,
      nObservations = 100,
      sumLogSigma = 0,
      errorModel = "constant"
    ),
    50 * log(2 * pi) + 100 * log(1e-9) + 50
  )
})

test_that(".negLogLikelihood rejects an unrecognized error model", {
  expect_snapshot(
    error = TRUE,
    .negLogLikelihood(
      weightedSSR = 8,
      nObservations = 4,
      sumLogSigma = 0,
      errorModel = "proportional"
    )
  )
})

# A cost object with a weighted SSR of 8 over 4 observations
leastSquaresCost <- function() {
  .newModelCost(
    modelCost = 8,
    negLogLikelihood = 7.062019,
    nObservations = 4,
    weightedSSR = 8
  )
}

test_that(".finalizeObjective leaves a least-squares cost unchanged", {
  cost <- leastSquaresCost()
  expect_identical(.finalizeObjective(cost, "lsq"), cost)
})

test_that(".finalizeObjective minimizes the likelihood under mle", {
  cost <- leastSquaresCost()
  finalized <- .finalizeObjective(cost, "mle")
  expect_identical(finalized$modelCost, 7.062019)
  expect_identical(finalized$objectiveType, "mle")
  finalized$modelCost <- cost$modelCost
  finalized$objectiveType <- cost$objectiveType
  expect_identical(finalized, cost)
})

test_that(".finalizeObjective keeps the infinite cost of a failed evaluation", {
  finalized <- .finalizeObjective(.createErrorCostStructure(), "mle")
  expect_identical(finalized$modelCost, Inf)
})

test_that(".finalizeObjective rejects an unknown objective type", {
  expect_snapshot(
    error = TRUE,
    .finalizeObjective(leastSquaresCost(), "nll")
  )
})
