#' Test observed values against their LLOQ
#'
#' The definition of "below the limit of quantification" (BLQ) for removal and
#' substitution. `.prepareObservedData()` reads it once for the censored flag
#' of each observation, `.calculateCostMetrics()` for its data frame and
#' `PIObservations$resample()` for the means it redraws. The M3 contribution
#' (`.calculateCensoredContribution()`) still applies its own rule. A value at
#' the LLOQ counts as BLQ, because aggregated data commonly record a BLQ time
#' point at the LLOQ itself.
#'
#' @param yValues Numeric vector of observed values.
#' @param lloq Numeric vector of the LLOQ of each value, on the same scale.
#' @return Logical vector, never `NA`: a value or an LLOQ that is `NA` is not
#'   BLQ.
#' @keywords internal
#' @noRd
.isBlqValues <- function(yValues, lloq) {
  !is.na(lloq) & !is.na(yValues) & yValues <= lloq
}

#' Observations kept by `blqRemove`
#'
#' @param name,xValues,yValues Data set name, time and value of each
#'   observation.
#' @param censored Logical vector, `TRUE` for a BLQ observation (see
#'   `.prepareObservedData()`).
#' @param blqRemove A `BLQRemoveModes` value. `trailingSingle` keeps, per data
#'   set, the earliest of the BLQ observations after its last quantified
#'   observation, and removes the others of that run. Missing values are
#'   neither quantified nor removed.
#' @return Logical vector, `TRUE` for an observation that enters the
#'   objective, in the order of the input.
#' @keywords internal
#' @noRd
.blqKeepMask <- function(name, xValues, yValues, censored, blqRemove) {
  switch(
    blqRemove,
    none = rep(TRUE, length(yValues)),
    always = !censored,
    trailingSingle = {
      keep <- rep(TRUE, length(yValues))
      groups <- split(seq_along(yValues), addNA(factor(name), ifany = TRUE))
      for (rows in groups) {
        rows <- rows[order(xValues[rows])]
        quantified <- !censored[rows] & !is.na(yValues[rows])
        lastQuantified <- max(c(0L, which(quantified)))
        trailing <- rows[seq_along(rows) > lastQuantified & censored[rows]]
        keep[trailing[-1]] <- FALSE
      }
      keep
    },
    ospsuite.utils::validateEnumValue(blqRemove, BLQRemoveModes)
  )
}

#' Substitute BLQ observed values by `blqMethod`
#'
#' Replaces the BLQ observed values with the LLOQ (`lloq`) or the midpoint of
#' the BLQ interval (`lloqHalf`). The simulated values are never changed.
#' `none` and `m3` return the values unchanged, `m3` is scored by the censored
#' contribution.
#'
#' @param observedValues Numeric vector of observed values on the scale of the
#'   cost.
#' @param lloq Numeric vector of the LLOQ of each value on the same scale, the
#'   natural log of the LLOQ under log scaling.
#' @param lloqHalf Numeric vector of the midpoint of the BLQ interval of each
#'   value on the same scale. It is half the LLOQ unless the data set has a y
#'   offset (see `.prepareObservedData()`).
#' @param censored Logical vector, `TRUE` for a BLQ observation (see
#'   `.prepareObservedData()`).
#' @param blqMethod A `BLQMethods` value.
#' @return `observedValues` with the BLQ values substituted.
#' @keywords internal
#' @noRd
.applyBlqSubstitution <- function(
  observedValues,
  lloq,
  lloqHalf,
  censored,
  blqMethod
) {
  target <- switch(
    blqMethod,
    none = return(observedValues),
    m3 = return(observedValues),
    lloq = lloq,
    lloqHalf = lloqHalf,
    ospsuite.utils::validateEnumValue(blqMethod, BLQMethods)
  )
  ospsuite.utils::validateIsSameLength(observedValues, lloq, lloqHalf, censored)
  observedValues[censored] <- target[censored]
  observedValues
}
