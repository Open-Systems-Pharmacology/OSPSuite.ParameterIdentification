# replicates must share their time points

    Code
      .validateDataSetStructures(list(mapping), nPar = 1)
    Condition
      Error in `.validateDataSetStructures()`:
      ! The data sets of output mapping "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" are declared as "replicates" but do not share their time points. Every data set must have each time point exactly once.

# a declared structure needs at least two data sets

    Code
      .validateDataSetStructures(list(mapping), nPar = 1)
    Condition
      Error in `.validateDataSetStructures()`:
      ! The data set structure "replicates" of output mapping "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" needs at least two observed data sets.

---

    Code
      .validateDataSetStructures(list(mapping), nPar = 1)
    Condition
      Error in `.validateDataSetStructures()`:
      ! The data set structure "subjects" of output mapping "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" needs at least two observed data sets.

# a declared structure stops on LLOQ values

    Code
      .validateDataSetStructures(list(mapping), nPar = 1)
    Condition
      Error in `.validateDataSetStructures()`:
      ! The data set structure "replicates" of output mapping "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" does not support data sets with LLOQ values. Remove the declaration to estimate the confidence intervals without it.

---

    Code
      .validateDataSetStructures(list(mapping), nPar = 1)
    Condition
      Error in `.validateDataSetStructures()`:
      ! The data set structure "subjects" of output mapping "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" does not support data sets with LLOQ values. Remove the declaration to estimate the confidence intervals without it.

# replicates and subjects cannot be combined in one task

    Code
      .validateDataSetStructures(mappings, nPar = 1)
    Condition
      Error in `.validateDataSetStructures()`:
      ! The data set structures "replicates" and "subjects" cannot be combined in one task.

# a declared structure stops on data weights of 0

    Code
      .validateDataSetStructures(list(mapping), nPar = 1)
    Condition
      Error in `.validateDataSetStructures()`:
      ! The data set structure "replicates" of output mapping "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" does not support data weights of 0. Remove the data sets or observations with a weight of 0, or remove the declaration.

---

    Code
      .validateDataSetStructures(list(mapping), nPar = 1)
    Condition
      Error in `.validateDataSetStructures()`:
      ! The data set structure "subjects" of output mapping "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" does not support data weights of 0. Remove the data sets or observations with a weight of 0, or remove the declaration.

# a task of subjects needs more subjects than fitted parameters

    Code
      .validateDataSetStructures(mappings, nPar = 2)
    Condition
      Error in `.validateDataSetStructures()`:
      ! The "subjects" confidence intervals need more subjects than fitted parameters, where every observation of an output mapping that is not declared as "subjects" counts like a subject. Found 2 for 2 fitted parameters.

# several data sets without a declared structure warn for hessian and PL

    Code
      .warnDataSetStructures(mappings, "hessian")
    Condition
      Warning in `.warnDataSetStructures()`:
      Output mappings with several data sets and no declared structure: "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)". The "hessian" confidence intervals treat all their observations as independent, which can make the intervals too narrow. Declare the structure with PIOutputMapping$dataSetStructure, see `vignette("confidence-intervals")`.

---

    Code
      .warnDataSetStructures(mappings, "PL")
    Condition
      Warning in `.warnDataSetStructures()`:
      Output mappings with several data sets and no declared structure: "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)". The "PL" confidence intervals treat all their observations as independent, which can make the intervals too narrow. Declare the structure with PIOutputMapping$dataSetStructure, see `vignette("confidence-intervals")`.

# PL warns that it ignores replicates and subjects

    Code
      .warnDataSetStructures(mappings, "PL")
    Condition
      Warning in `.warnDataSetStructures()`:
      The "PL" confidence intervals ignore the declared data set structure "replicates" and treat all observations as independent. Use `ciMethod = "hessian"` to account for it.

---

    Code
      .warnDataSetStructures(mappings, "PL")
    Condition
      Warning in `.warnDataSetStructures()`:
      The "PL" confidence intervals ignore the declared data set structure "subjects" and treat all observations as independent. Use `ciMethod = "hessian"` to account for it.

# the replicate variance stops without residual degrees of freedom

    Code
      .replicateResidualVariance(mixedResidualDetails(), structures = c("replicates",
        NA), nPar = 7)
    Condition
      Error in `.replicateResidualVariance()`:
      ! The "replicates" confidence intervals need more time points than fitted parameters, where every observation of an output mapping that is not declared as "replicates" counts like a time point. Found 7 for 7 fitted parameters.

# the cluster-robust covariance stops with too few subjects

    Code
      .clusterRobustCovariance(hessian = 2 * crossprod(design), jacobian = design,
      residualDetails = details, structures = c("subjects", "subjects"))
    Condition
      Error in `.clusterRobustCovariance()`:
      ! The "subjects" confidence intervals need more subjects than fitted parameters, where every observation of an output mapping that is not declared as "subjects" counts like a subject. Found 2 for 2 fitted parameters.

# the cluster-robust covariance stops when one subject has residuals

    Code
      .clusterRobustCovariance(hessian = matrix(2 * nrow(details)), jacobian = matrix(
        1, nrow(details)), residualDetails = details, structures = c("subjects", NA))
    Condition
      Error in `.clusterRobustCovariance()`:
      ! The "subjects" confidence intervals need at least two subjects with observations that enter the cost. Found 1.

# the cluster-robust covariance stops when the estimate is no minimum

    Code
      .clusterRobustCovariance(hessian = matrix(-10), jacobian = matrix(1, nrow(
        details)), residualDetails = details, structures = c("subjects", NA))
    Condition
      Error in `.clusterRobustCovariance()`:
      ! The Hessian is not positive definite, so the "subjects" confidence intervals cannot be calculated. The estimate may not be a minimum of the objective function, or a parameter may not be identifiable.

# the cluster-robust covariance stops with a flat direction

    Code
      .clusterRobustCovariance(hessian = diag(c(2, 0)), jacobian = cbind(1, details$x),
      residualDetails = details, structures = c("subjects", NA))
    Condition
      Error in `.clusterRobustCovariance()`:
      ! The Hessian is not positive definite, so the "subjects" confidence intervals cannot be calculated. The estimate may not be a minimum of the objective function, or a parameter may not be identifiable.

