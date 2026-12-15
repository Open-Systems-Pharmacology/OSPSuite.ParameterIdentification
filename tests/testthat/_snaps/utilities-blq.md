# an unknown blqRemove stops at the default arm

    Code
      keepMask(blqVectors(), "sometimes")
    Condition
      Error in `ospsuite.utils::validateEnumValue()`:
      ! sometimes is not a valid value in `BLQRemoveModes`.
      All valid values can be found using `BLQRemoveModes`

# an unrecognized method errors at the default switch arm

    Code
      .applyBlqSubstitution(1, lloq = 0.5, lloqHalf = 0.25, censored = TRUE,
        "sometimes")
    Condition
      Error in `ospsuite.utils::validateEnumValue()`:
      ! sometimes is not a valid value in `BLQMethods`.
      All valid values can be found using `BLQMethods`

# a length-mismatched lloq errors instead of silently corrupting observed values

    Code
      .applyBlqSubstitution(c(0.3, 0.2), lloq = 0.5, lloqHalf = c(0.2, 0.2),
      censored = c(TRUE, TRUE), "lloqHalf")
    Condition
      Error in `ospsuite.utils::validateIsSameLength()`:
      ! Arguments "observedValues, lloq, lloqHalf, censored" must have the same length, but they don't!

# a length-mismatched half value errors

    Code
      .applyBlqSubstitution(c(0.3, 0.2), lloq = c(0.5, 0.5), lloqHalf = 0.25,
      censored = c(TRUE, TRUE), "lloqHalf")
    Condition
      Error in `ospsuite.utils::validateIsSameLength()`:
      ! Arguments "observedValues, lloq, lloqHalf, censored" must have the same length, but they don't!

