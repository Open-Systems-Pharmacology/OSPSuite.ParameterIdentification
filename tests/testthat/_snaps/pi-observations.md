# PIObservations validates its input and is read-only

    Code
      PIObservations$new(list(1))
    Condition
      Error in `ospsuite.utils::validateIsOfType()`:
      ! `<caller>()`: argument "outputMappings" is of type <list>, but expected <PIOutputMapping>!

---

    Code
      data$observedData <- NULL
    Condition
      Error:
      ! Property $observedData is readonly

---

    Code
      data$outputMappings <- NULL
    Condition
      Error:
      ! Property $outputMappings is readonly

# blqRemove that removes every observation of a mapping stops

    Code
      PIObservations$new(list(blqMapping(c(0.1, 0.2))), "always")
    Condition
      Error:
      ! `blqRemove = "always"` removes every observed value of the output mapping for "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)", because all are below the LLOQ. Choose another `blqRemove`.

# run() stops on a mapping that blqRemove empties

    Code
      task$run()
    Condition
      Error:
      ! `blqRemove = "always"` removes every observed value of the output mapping for "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)", because all are below the LLOQ. Choose another `blqRemove`.

# estimateCI() stops on a mapping that blqRemove empties

    Code
      task$estimateCI()
    Condition
      Error:
      ! `blqRemove = "always"` removes every observed value of the output mapping for "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)", because all are below the LLOQ. Choose another `blqRemove`.

# data weights that no longer match their data set stop

    Code
      PIObservations$new(list(mapping), "none")
    Condition
      Error:
      ! Weights for 'blq' must have length 6 matching y-values, but got 4.

# resample() draws means again that leave m3 without a quantified one

    Code
      cat(messages$warningReplicatesRedrawn(2, 20, "path", "none"))
    Output
      The means of 2 of 20 bootstrap replicates were drawn again for "path", because all of them were at or below the LLOQ and `blqMethod = "m3"` needs a quantified observation. The confidence intervals can be biased.

