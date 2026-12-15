# observedData of PIObjective is read-only

    Code
      objective$observedData <- NULL
    Condition
      Error:
      ! Property $observedData is readonly

# PIObjective validates its options

    Code
      PIObjective$new(priv$.model, data, options, "censored", BLQOptions)
    Condition
      Error in `ospsuite.utils::validateEnumValue()`:
      ! censored is not a valid value in `BLQMethods`.
      All valid values can be found using `BLQMethods`

---

    Code
      PIObjective$new(priv$.model, data, options, "m3", list(cv = 0))
    Condition
      Error in `ospsuite.utils::validateIsOption()`:
      ! Option validation failed:
      
      cv : `<caller>()`: Value(s) out of the allowed range [2.22044604925031e-16, 1].

---

    Code
      PIObjective$new(priv$.model, data, options, "m3", BLQOptions)
    Condition
      Error in `ospsuite.utils::validateIsOption()`:
      ! Option validation failed:
      
      robustMethod : "tukey" not allowed.
      Allowed values: "none", "huber", and "bisquare".

# log scaling stops for an LLOQ that is not positive, for every blqMethod

    Code
      lloqObjective(mapping, "none")
    Condition
      Error:
      ! Log scaling needs a positive LLOQ, but the transformed LLOQ of data sets "toZero" and "below" of the output mapping for "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" is not positive. Change the LLOQ or the y offset, or use linear scaling.

---

    Code
      lloqObjective(mapping, "lloqHalf")
    Condition
      Error:
      ! Log scaling needs a positive LLOQ, but the transformed LLOQ of data sets "toZero" and "below" of the output mapping for "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" is not positive. Change the LLOQ or the y offset, or use linear scaling.

# lloqHalf with log scaling stops for a midpoint that is not positive

    Code
      lloqObjective(mapping, "lloqHalf")
    Condition
      Error:
      ! `blqMethod = "lloqHalf"` with log scaling needs a positive midpoint of the BLQ interval, but it is not positive for data set "shifted" of the output mapping for "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)". Change the LLOQ or the y offset, choose another `blqMethod` or use linear scaling.

# log scaling stops for a data set without BLQ values

    Code
      lloqObjective(quantified, "lloq")
    Condition
      Error:
      ! Log scaling needs a positive LLOQ, but the transformed LLOQ of data set "quantified" of the output mapping for "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" is not positive. Change the LLOQ or the y offset, or use linear scaling.

# log scaling stops when blqRemove removes the BLQ values

    Code
      lloqObjective(mapping, "lloqHalf", blqRemove = "always")
    Condition
      Error:
      ! `blqMethod = "lloqHalf"` with log scaling needs a positive midpoint of the BLQ interval, but it is not positive for data set "shifted" of the output mapping for "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)". Change the LLOQ or the y offset, choose another `blqMethod` or use linear scaling.

# log scaling checks a data set that blqRemove removes completely

    Code
      lloqObjective(mapping, "lloqHalf", blqRemove = "always")
    Condition
      Error:
      ! `blqMethod = "lloqHalf"` with log scaling needs a positive midpoint of the BLQ interval, but it is not positive for data set "removed" of the output mapping for "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)". Change the LLOQ or the y offset, choose another `blqMethod` or use linear scaling.

# mle stops for a data weight of zero and lsq does not

    Code
      taskObjective(errorTask("mle", dataWeights = c(1, 0, 1)))
    Condition
      Error:
      ! "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" has a data weight of zero or less, which `objectiveType = "mle"` cannot represent.
      A weight of zero means an infinite residual standard deviation, not an excluded observation.
      Remove the observation from the data set instead.

---

    Code
      taskObjective(errorTask("mle", dataWeights = c(1, 0, 1),
      residualWeightingMethod = "none"))
    Condition
      Error:
      ! "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" has a data weight of zero or less, which `objectiveType = "mle"` cannot represent.
      A weight of zero means an infinite residual standard deviation, not an excluded observation.
      Remove the observation from the data set instead.

# mle with error weighting stops for observations without a usable error value

    Code
      taskObjective(errorTask("mle", yErrorValues = c(0.5, 0, 0)))
    Condition
      Error:
      ! `objectiveType = "mle"` with `residualWeightingMethod = "error"` needs a usable error value for every observation, and "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" has 2 observations without one.
      Supply the error values, or set `residualWeightingMethod = "none"` to estimate one residual standard deviation.

---

    Code
      taskObjective(errorTask("mle", yErrorValues = c(0.5, Inf, 0.5)))
    Condition
      Error:
      ! `objectiveType = "mle"` with `residualWeightingMethod = "error"` needs a usable error value for every observation, and "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" has 1 observation without one.
      Supply the error values, or set `residualWeightingMethod = "none"` to estimate one residual standard deviation.

# mle checks the error values of BLQ observations after their substitution

    Code
      taskObjective(task)
    Condition
      Error:
      ! `objectiveType = "mle"` with `residualWeightingMethod = "error"` needs a usable error value for every observation, and "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" has 1 observation without one.
      Supply the error values, or set `residualWeightingMethod = "none"` to estimate one residual standard deviation.

# mle with error weighting stops for values of zero or below on the log scale

    Code
      suppressWarnings(taskObjective(errorTask("mle", yOffset = -5, scaling = "log")))
    Condition
      Error:
      ! `objectiveType = "mle"` with `residualWeightingMethod = "error"` needs a usable error value for every observation, and "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" has 2 observations without one.
      Supply the error values, or set `residualWeightingMethod = "none"` to estimate one residual standard deviation.

# mle with m3 and error weighting needs no error value for censored observations

    Code
      taskObjective(task)
    Condition
      Error:
      ! `objectiveType = "mle"` with `residualWeightingMethod = "error"` needs a usable error value for every observation, and "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" has 1 observation without one.
      Supply the error values, or set `residualWeightingMethod = "none"` to estimate one residual standard deviation.

# mle with m3 and error weighting stops for a censored observation with an LLOQ of zero

    Code
      suppressWarnings(taskObjective(task))
    Condition
      Error:
      ! `blqMethod = "m3"` with error weighting and linear scaling takes the standard deviation of a censored observation as `blqOptions$cv` times its LLOQ, but the output mapping for "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" has censored observations with an LLOQ of 0. Change the y offset or use `residualWeightingMethod = "none"`.

# mle with m3 without error weighting needs a quantified observation

    Code
      taskObjective(censoredTask(c(1, 1, 1)))
    Condition
      Error:
      ! `blqMethod = "m3"` without error weighting estimates the residual standard deviation from the quantified observations, but every observation is below its LLOQ. Use `residualWeightingMethod = "error"` or another `blqMethod`.

