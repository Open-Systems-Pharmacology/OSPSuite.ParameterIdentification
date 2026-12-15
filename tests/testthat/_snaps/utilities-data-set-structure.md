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
      ! The data set structure "groups" of output mapping "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" needs at least two observed data sets.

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
      ! The data set structure "groups" of output mapping "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" does not support data sets with LLOQ values. Remove the declaration to estimate the confidence intervals without it.

# replicates and groups cannot be combined in one task

    Code
      .validateDataSetStructures(mappings, nPar = 1)
    Condition
      Error in `.validateDataSetStructures()`:
      ! The output mappings of one task cannot combine the data set structures "replicates" and "groups" in PIOutputMapping$dataSetStructure.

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
      ! The data set structure "groups" of output mapping "Organism|PeripheralVenousBlood|Aciclovir|Plasma (Peripheral Venous Blood)" does not support data weights of 0. Remove the data sets or observations with a weight of 0, or remove the declaration.

# a task of groups needs more groups than fitted parameters

    Code
      .validateDataSetStructures(mappings, nPar = 2)
    Condition
      Error in `.validateDataSetStructures()`:
      ! The "groups" confidence intervals need more groups than fitted parameters, where every observation of an output mapping that is not declared as "groups" counts as a group of its own. Found 2 for 2 fitted parameters.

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

# PL warns that it ignores replicates and groups

    Code
      .warnDataSetStructures(mappings, "PL")
    Condition
      Warning in `.warnDataSetStructures()`:
      The "PL" confidence intervals ignore the data set structure "replicates" declared with PIOutputMapping$dataSetStructure and treat all observations as independent. Use `ciMethod = "hessian"` to account for it.

---

    Code
      .warnDataSetStructures(mappings, "PL")
    Condition
      Warning in `.warnDataSetStructures()`:
      The "PL" confidence intervals ignore the data set structure "groups" declared with PIOutputMapping$dataSetStructure and treat all observations as independent. Use `ciMethod = "hessian"` to account for it.

# the replicate variance stops without residual degrees of freedom

    Code
      .replicateResidualVariance(mixedResidualDetails(), structures = c("replicates",
        NA), nPar = 7)
    Condition
      Error in `.replicateResidualVariance()`:
      ! The "replicates" confidence intervals need more time points than fitted parameters, where every observation of an output mapping that is not declared as "replicates" counts like a time point. Found 7 for 7 fitted parameters.

# the cluster-robust covariance stops with too few groups

    Code
      .clusterRobustCovariance(hessian = 2 * crossprod(design), jacobian = design,
      residualDetails = details, structures = c("groups", "groups"))
    Condition
      Error in `.clusterRobustCovariance()`:
      ! The "groups" confidence intervals need more groups than fitted parameters, where every observation of an output mapping that is not declared as "groups" counts as a group of its own. Found 2 for 2 fitted parameters.

# the cluster-robust covariance stops when one group has residuals

    Code
      .clusterRobustCovariance(hessian = matrix(2 * nrow(details)), jacobian = matrix(
        1, nrow(details)), residualDetails = details, structures = c("groups", NA))
    Condition
      Error in `.clusterRobustCovariance()`:
      ! The "groups" confidence intervals need at least two groups with observations that enter the cost. Found 1.

# the cluster-robust covariance stops when the estimate is no minimum

    Code
      .clusterRobustCovariance(hessian = matrix(-10), jacobian = matrix(1, nrow(
        details)), residualDetails = details, structures = c("groups", NA))
    Condition
      Error in `.clusterRobustCovariance()`:
      ! The Hessian is not positive definite, so the "groups" confidence intervals cannot be calculated. The estimate may not be a minimum of the objective function, or a parameter may not be identifiable.

# the cluster-robust covariance stops with a flat direction

    Code
      .clusterRobustCovariance(hessian = diag(c(2, 0)), jacobian = cbind(1, details$x),
      residualDetails = details, structures = c("groups", NA))
    Condition
      Error in `.clusterRobustCovariance()`:
      ! The Hessian is not positive definite, so the "groups" confidence intervals cannot be calculated. The estimate may not be a minimum of the objective function, or a parameter may not be identifiable.

