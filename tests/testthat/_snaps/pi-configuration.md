# PIConfiguration instance prints without errors

    Code
      print(piConfiguration)
    Output
      <PIConfiguration>
        * Optimization algorithm: BOBYQA
        * Confidence interval method: hessian
        * Objective type: lsq
        * Residual weighting method: none
        * Robust residual calculation method: none
        * BLQ removal mode: none
        * BLQ handling method: lloqHalf
        * Print feedback after each function evaluation: FALSE

# objectiveType accepts mle and rejects other values

    Code
      piConfiguration$objectiveType <- "nll"
    Condition
      Error in `ospsuite.utils::validateEnumValue()`:
      ! nll is not a valid value in `ObjectiveTypes`.
      All valid values can be found using `ObjectiveTypes`
      Did you mean one of these: mle ?

# mle rejects robust weighting, whichever field is set second

    Code
      piConfiguration$objectiveType <- "mle"
    Condition
      Error:
      ! `objectiveType = "mle"` cannot be combined with `robustMethod` "huber".
      Robust weights change with the fit, so the weighted residuals are not a likelihood.
      Set `robustMethod = "none"`, or use `objectiveType = "lsq"`.

---

    Code
      piConfiguration$objectiveFunctionOptions <- list(robustMethod = "bisquare")
    Condition
      Error:
      ! `objectiveType = "mle"` cannot be combined with `robustMethod` "bisquare".
      Robust weights change with the fit, so the weighted residuals are not a likelihood.
      Set `robustMethod = "none"`, or use `objectiveType = "lsq"`.

# mle rejects scaleVar with error weighting, whichever field is set second

    Code
      piConfiguration$objectiveType <- "mle"
    Condition
      Error:
      ! `objectiveType = "mle"` cannot be combined with `scaleVar = TRUE` while `residualWeightingMethod = "error"`.
      A measured standard deviation cannot be rescaled by the number of observations.
      Set `scaleVar = FALSE`, or use `residualWeightingMethod = "none"`.

---

    Code
      piConfiguration$objectiveFunctionOptions <- list(residualWeightingMethod = "error")
    Condition
      Error:
      ! `objectiveType = "mle"` cannot be combined with `scaleVar = TRUE` while `residualWeightingMethod = "error"`.
      A measured standard deviation cannot be rescaled by the number of observations.
      Set `scaleVar = FALSE`, or use `residualWeightingMethod = "none"`.

---

    Code
      piConfiguration$objectiveFunctionOptions <- list(scaleVar = TRUE)
    Condition
      Error:
      ! `objectiveType = "mle"` cannot be combined with `scaleVar = TRUE` while `residualWeightingMethod = "error"`.
      A measured standard deviation cannot be rescaled by the number of observations.
      Set `scaleVar = FALSE`, or use `residualWeightingMethod = "none"`.

# objectiveFunctionOptions rejects invalid scaleVar

    Code
      piConfiguration$objectiveFunctionOptions$scaleVar <- "yes"
    Condition
      Error in `ospsuite.utils::validateIsOption()`:
      ! Option validation failed:
      
      scaleVar : `<caller>()`: argument "x" is of type <character>, but expected <logical>!

# objectiveFunctionType stops with an error naming objectiveType

    Code
      piConfiguration$objectiveFunctionOptions$objectiveFunctionType <- "m3"
    Condition
      Error:
      ! `objectiveFunctionType` has been removed from objectiveFunctionOptions.
      Use `objectiveType` to select "lsq" or "mle" scoring.
      For the M3 method set `blqMethod = "m3"`.

---

    Code
      piConfiguration$objectiveFunctionOptions <- list(objectiveFunctionType = "lsq")
    Condition
      Error:
      ! `objectiveFunctionType` has been removed from objectiveFunctionOptions.
      Use `objectiveType` to select "lsq" or "mle" scoring.
      For the M3 method set `blqMethod = "m3"`.

# blqRemove accepts valid modes and rejects invalid ones

    Code
      piConfiguration$blqRemove <- "sometimes"
    Condition
      Error in `ospsuite.utils::validateEnumValue()`:
      ! sometimes is not a valid value in `BLQRemoveModes`.
      All valid values can be found using `BLQRemoveModes`

# blqRemove and blqMethod reject more than one value

    Code
      piConfiguration$blqRemove <- c("none", "always")
    Condition
      Error in `ospsuite.utils::validateIsOfLength()`:
      ! `<caller>()`: Object should be of length 1, but is of length 2 instead.

---

    Code
      piConfiguration$blqMethod <- c("m3", "none")
    Condition
      Error in `ospsuite.utils::validateIsOfLength()`:
      ! `<caller>()`: Object should be of length 1, but is of length 2 instead.

# blqMethod accepts all four methods and rejects invalid ones

    Code
      piConfiguration$blqMethod <- "censored"
    Condition
      Error in `ospsuite.utils::validateEnumValue()`:
      ! censored is not a valid value in `BLQMethods`.
      All valid values can be found using `BLQMethods`

# blqOptions rejects a cv outside (0, 1]

    Code
      piConfiguration$blqOptions$cv <- 0
    Condition
      Error in `ospsuite.utils::validateIsOption()`:
      ! Option validation failed:
      
      cv : `<caller>()`: Value(s) out of the allowed range [2.22044604925031e-16, 1].

---

    Code
      piConfiguration$blqOptions$cv <- 1.5
    Condition
      Error in `ospsuite.utils::validateIsOption()`:
      ! Option validation failed:
      
      cv : `<caller>()`: Value(s) out of the allowed range [2.22044604925031e-16, 1].

# objectiveFunctionOptions stops on the removed keys linScaleCV and logScaleSD

    Code
      piConfiguration$objectiveFunctionOptions$logScaleSD <- 0.1
    Condition
      Error:
      ! Option `logScaleSD` was removed. Set the coefficient of variation of BLQ observations with `blqOptions$cv` instead.

---

    Code
      piConfiguration$objectiveFunctionOptions <- list(linScaleCV = 0.2)
    Condition
      Error:
      ! Option `linScaleCV` was removed. Set the coefficient of variation of BLQ observations with `blqOptions$cv` instead.

# blqOptions warns and ignores unknown keys

    Code
      piConfiguration$blqOptions <- list(unknownKey = "x")
    Condition
      Warning:
      Unknown option for blqOptions: "unknownKey". Ignored.

# blqOptions and objectiveFunctionOptions stop on elements without a name

    Code
      piConfiguration$blqOptions <- list(0.3)
    Condition
      Error:
      ! Every element of blqOptions must be named.

---

    Code
      piConfiguration$objectiveFunctionOptions <- list(scaleVar = TRUE, "huber")
    Condition
      Error:
      ! Every element of objectiveFunctionOptions must be named.

# blqRemove always and blqMethod m3 are rejected in either order

    Code
      piConfiguration$blqMethod <- "m3"
    Condition
      Error:
      ! `blqRemove = "always"` removes every BLQ observation, so `blqMethod = "m3"` has nothing to censor. Choose another `blqRemove` or `blqMethod`.

---

    Code
      piConfiguration$blqRemove <- "always"
    Condition
      Error:
      ! `blqRemove = "always"` removes every BLQ observation, so `blqMethod = "m3"` has nothing to censor. Choose another `blqRemove` or `blqMethod`.

# blqMethod m3 needs objectiveType mle in either order

    Code
      piConfiguration$blqMethod <- "m3"
    Condition
      Error:
      ! `blqMethod = "m3"` needs `objectiveType = "mle"`, but `objectiveType` is "lsq". Censored observations are scored by their likelihood, which least squares does not have. Set `objectiveType` first.

---

    Code
      piConfiguration$objectiveType <- "lsq"
    Condition
      Error:
      ! `objectiveType = "lsq"` cannot score the censored observations of `blqMethod = "m3"`. Choose another `blqMethod` first.

