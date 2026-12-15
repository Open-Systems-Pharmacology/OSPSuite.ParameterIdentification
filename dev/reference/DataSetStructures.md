# Structures of the Observed Data Sets of an Output Mapping

Which observed points of a `PIOutputMapping` share a deviation from the
simulated curve, set with `PIOutputMapping$dataSetStructure`. The
`hessian` confidence intervals depend on it, see
[`vignette("confidence-intervals")`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/articles/confidence-intervals.md).

## Usage

``` r
DataSetStructures
```

## Details

Available structures:

- **`independent`**: Every observation is independent of all others,
  within a data set and between the data sets of the mapping.

- **`replicates`**: The data sets are replicate measurements of one
  curve and share their time points. Points at the same time share a
  deviation from the simulated curve.

- **`groups`**: Each data set is one group, usually one subject or one
  study. The points of one data set share a deviation from the simulated
  curve, and different data sets are independent. Data sets with the
  same name on several output mappings with `"groups"` structure form
  one group.
