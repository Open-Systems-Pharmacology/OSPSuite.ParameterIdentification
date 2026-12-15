#' Select the error model implied by a residual weighting method
#'
#' `none` leaves the absolute residual spread unmeasured, so the scale is
#' concentrated. `error` measures it per observation, so the scale is fixed.
#'
#' @param residualWeightingMethod One of `residualWeightingOptions`.
#' @return An `ErrorModels` value.
#' @keywords internal
#' @noRd
.errorModelFor <- function(residualWeightingMethod) {
  switch(
    residualWeightingMethod,
    "none" = ErrorModels$constant,
    "error" = ErrorModels$dataError,
    stop(messages$errorUnknownErrorModelSource(residualWeightingMethod))
  )
}

#' Negative log-likelihood from aggregated sufficient statistics
#'
#' Implements the Gaussian negative log-likelihood with the residual standard
#' deviation written as a known shape times a scale, `sigma_i = c / (s * w_i)`.
#' Under `constant` the scale is unknown and is concentrated at its
#' maximum-likelihood value. Under `dataError` it is measured, so `c = 1`.
#'
#' @param weightedSSR Aggregated weighted sum of squared residuals.
#' @param nObservations Aggregated observation count.
#' @param sumLogSigma Aggregated `-sum(log(s * w_i))`.
#' @param errorModel An `ErrorModels` value.
#' @return A numeric scalar.
#' @keywords internal
#' @noRd
.negLogLikelihood <- function(
  weightedSSR,
  nObservations,
  sumLogSigma,
  errorModel
) {
  ospsuite.utils::validateEnumValue(errorModel, ErrorModels)
  # No observation carries likelihood information. Returning zero leaves any
  # censored contribution as the whole objective.
  if (nObservations == 0) {
    return(0)
  }

  gaussianConstant <- nObservations / 2 * log(2 * pi)

  switch(
    errorModel,
    "constant" = {
      # An exact fit drives the concentrated scale to zero, where the
      # log-likelihood is unbounded. The smallest positive number keeps the
      # value finite without binding for small residuals.
      scaleSquared <- max(weightedSSR / nObservations, .Machine$double.xmin)
      gaussianConstant +
        sumLogSigma +
        nObservations * log(sqrt(scaleSquared)) +
        nObservations / 2
    },
    "dataError" = gaussianConstant + sumLogSigma + weightedSSR / 2
  )
}

#' Write the minimized quantity of the objective type into the cost
#'
#' The only place that reads the objective type. Least squares minimizes the
#' weighted sum of squared residuals that the cost already holds, and maximum
#' likelihood minimizes its negative log-likelihood.
#'
#' @param cost A `modelCost` object.
#' @param objectiveType An `ObjectiveTypes` value.
#' @return The `modelCost` object, under `mle` with `negLogLikelihood` as
#'   `modelCost` and the `objectiveType` tag `"mle"`.
#' @keywords internal
#' @noRd
.finalizeObjective <- function(cost, objectiveType) {
  ospsuite.utils::validateEnumValue(objectiveType, ObjectiveTypes)
  if (objectiveType == "mle") {
    cost$modelCost <- cost$negLogLikelihood
    cost$objectiveType <- objectiveType
  }
  cost
}

#' Number of observations that inform the residual spread
#'
#' An observation with a weight of zero has no share in the sum of squares, so
#' it gives no degree of freedom.
#'
#' @param cost A `modelCost` object.
#' @return The number of residuals with a weight other than zero.
#' @keywords internal
#' @noRd
.nWeightedObservations <- function(cost) {
  cost$costVariables[["nObservations"]] -
    sum(cost$residualDetails$totalWeights == 0, na.rm = TRUE)
}
