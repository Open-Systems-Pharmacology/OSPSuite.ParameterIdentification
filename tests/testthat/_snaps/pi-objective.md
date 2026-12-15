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

