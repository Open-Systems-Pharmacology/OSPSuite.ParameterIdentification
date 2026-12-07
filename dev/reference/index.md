# Package index

## Parameter identification workflow

Main classes for running parameter identification

- [`ParameterIdentification`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/ParameterIdentification.md)
  : ParameterIdentification
- [`PIConfiguration`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/PIConfiguration.md)
  : PIConfiguration
- [`PIOutputMapping`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/PIOutputMapping.md)
  : PIOutputMapping
- [`PKOutputMapping`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/PKOutputMapping.md)
  : PKOutputMapping
- [`PIParameters`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/PIParameters.md)
  : PIParameters
- [`PIResult`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/PIResult.md)
  : PIResult

## Diagnostics

- [`plotOFVProfiles()`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/plotOFVProfiles.md)
  : Plot Objective Function Value (OFV) Profiles

## Configuration options

- [`Algorithms`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/Algorithms.md)
  : Optimization Algorithms
- [`AlgorithmOptions_HJKB`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/AlgorithmOptions.md)
  [`AlgorithmOptions_BOBYQA`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/AlgorithmOptions.md)
  [`AlgorithmOptions_DEoptim`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/AlgorithmOptions.md)
  [`AlgorithmDefaults`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/AlgorithmOptions.md)
  : Algorithm Options for Optimization Algorithms
- [`ObjectiveFunctionOptions`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/ObjectiveFunctionOptions.md)
  : Objective Function Options for Model Fit Assessment
- [`residualWeightingOptions`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/residualWeightingOptions.md)
  : Residual Weighting Methods for Cost Function
- [`robustMethodOptions`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/robustMethodOptions.md)
  : Robust Weighting Methods for Cost Function
- [`ScalingOptions`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/ScalingOptions.md)
  : Scaling Options for Output Mapping
- [`DataSetStructures`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/DataSetStructures.md)
  : Structures of the Observed Data Sets of an Output Mapping
- [`CIMethods`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/CIMethods.md)
  : Confidence Interval Estimation Methods
- [`CIOptions_hessian`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/CIOptions.md)
  [`CIOptions_PL`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/CIOptions.md)
  [`CIOptions_bootstrap`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/CIOptions.md)
  [`CIDefaults`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/CIOptions.md)
  : Confidence Interval Estimation Options

## Internal functions

- [`plot(`*`<modelCost>`*`)`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/plot.modelCost.md)
  : Plot Model Cost Residuals

## Miscelaneous

- [`getOSPSuitePISetting()`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/getOSPSuitePISetting.md)
  : Get the value of a global ospsuite.parameteridentification setting.

- [`ospsuitePIRSettingNames`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/ospsuitePIRSettingNames.md)
  :

  Names of the settings stored in piEnv Can be used with
  [`getOSPSuitePISetting()`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/getOSPSuitePISetting.md)
