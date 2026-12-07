# Structures of the Observed Data Sets of an Output Mapping

How several observed data sets on one `PIOutputMapping` relate to each
other, set with `PIOutputMapping$dataSetStructure`. The `hessian`
confidence intervals depend on it, see
[`vignette("confidence-intervals")`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/articles/confidence-intervals.md).

## Usage

``` r
DataSetStructures
```

## Details

Available structures:

- **`independent`** – Every observation is independent of all others.

- **`replicates`** – The data sets are replicate measurements of one
  curve and share their time points.

- **`subjects`** – Each data set is a different subject.
