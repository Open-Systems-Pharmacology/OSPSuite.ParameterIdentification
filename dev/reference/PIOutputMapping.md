# PIOutputMapping

Establishes connections between simulated quantities and corresponding
observed data sets. Utilized within `ParameterIdentification` instances
to align and compare simulation outputs with empirical data.

## Active bindings

- `observedDataSets`:

  A named list containing `DataSet` objects for comparison with
  simulation outcomes. Stops if a data set was renamed after it was
  added, because its weights, transformations and subject count are kept
  under the name it was added with.

- `dataTransformations`:

  A list with the numeric vectors `xOffsets`, `yOffsets`, `xFactors` and
  `yFactors`. Each vector has one value per observed data set, named by
  the data set and in the order of `observedDataSets`. A data set
  without transformations has offsets of 0 and factors of 1.

- `dataWeights`:

  A named list of y-value weights that holds the data sets with weights,
  `NULL` when no data set has weights.

- `subjectCount`:

  Named integer vector with the number of subjects behind each observed
  data set, `NULL` until set with `$setSubjectCount()`.

- `quantity`:

  Simulation quantities to be aligned with observed data values.

- `simId`:

  Identifier of the simulation associated with the mapped quantity.

- `scaling`:

  Specifies scaling for output mapping: linear (default) or logarithmic.

- `dataSetStructure`:

  How the observed data sets of the mapping relate to each other, one of
  [`DataSetStructures`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/reference/DataSetStructures.md),
  or `NULL` (default) when not declared. The `hessian` confidence
  intervals use it, see
  [`vignette("confidence-intervals")`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/articles/confidence-intervals.md).
  With `"subjects"`, data sets with the same name on several output
  mappings count as one subject.

- `transformResultsFunction`:

  A function to preprocess simulated results (time and observation
  values) before residual calculation. It takes numeric vectors `xVals`
  and `yVals`, and returns a named list with keys `xVals` and `yVals`.

## Methods

### Public methods

- [`PIOutputMapping$new()`](#method-PIOutputMapping-initialize)

- [`PIOutputMapping$addObservedDataSets()`](#method-PIOutputMapping-addObservedDataSets)

- [`PIOutputMapping$removeObservedDataSet()`](#method-PIOutputMapping-removeObservedDataSet)

- [`PIOutputMapping$setDataTransformations()`](#method-PIOutputMapping-setDataTransformations)

- [`PIOutputMapping$setDataWeights()`](#method-PIOutputMapping-setDataWeights)

- [`PIOutputMapping$setSubjectCount()`](#method-PIOutputMapping-setSubjectCount)

- [`PIOutputMapping$print()`](#method-PIOutputMapping-print)

- [`PIOutputMapping$clone()`](#method-PIOutputMapping-clone)

------------------------------------------------------------------------

### `PIOutputMapping$new()`

Initialize a new instance of the class.

#### Usage

    PIOutputMapping$new(quantity)

#### Arguments

- `quantity`:

  An object of the type `Quantity`.

#### Returns

A new `PIOutputMapping` object.

------------------------------------------------------------------------

### `PIOutputMapping$addObservedDataSets()`

Adds or updates observed data using `DataSet` objects.

#### Usage

    PIOutputMapping$addObservedDataSets(data, weights = NULL)

#### Arguments

- `data`:

  A `DataSet` object or a list thereof, matching the simulation quantity
  dimensions.

- `weights`:

  `NULL` (default) to set no weights, or weights that are passed to
  `$setDataWeights()` and take the same forms. One unnamed number
  applies to the data sets of this call and keeps the weights of the
  data sets that the mapping already holds.

#### Details

Replaces any existing dataset with the same label. A replaced data set
keeps its weights and transformations, and loses its subject count. Its
weights are removed with a warning when the number of y-values changed
and the call passes no new weights for it. Warns when a data set with a
new name is added after weights or transformations were set, because the
new data set has none.

------------------------------------------------------------------------

### `PIOutputMapping$removeObservedDataSet()`

Removes specified observed data series, together with its weights,
transformations and subject count.

#### Usage

    PIOutputMapping$removeObservedDataSet(label)

#### Arguments

- `label`:

  The label of the observed data series to remove.

------------------------------------------------------------------------

### `PIOutputMapping$setDataTransformations()`

Sets offsets and factors that transform the observed data before they
are compared with the simulation. The x-values become
`(x + xOffset) * xFactor` and the y-values `(y + yOffset) * yFactor`,
with offsets in the units of the data set.

#### Usage

    PIOutputMapping$setDataTransformations(
      xOffsets = NULL,
      yOffsets = NULL,
      xFactors = NULL,
      yFactors = NULL
    )

#### Arguments

- `xOffsets, yOffsets, xFactors, yFactors`:

  `NULL` (default) to keep the current values, one unnamed number for
  every observed data set, or a numeric vector named by observed data
  sets. Named values change only the named data sets and keep the values
  of the others. One unnamed number reaches the data sets present at the
  call, not data sets added later. All values must be finite.

------------------------------------------------------------------------

### `PIOutputMapping$setDataWeights()`

Assigns weights to observed data sets for residual weighting during
parameter identification.

#### Usage

    PIOutputMapping$setDataWeights(weights)

#### Arguments

- `weights`:

  One of the following forms:

  - one unnamed number, which applies to every y-value of every observed
    data set present at the call,

  - a numeric vector named by observed data sets, where each number
    applies to every y-value of the named data set,

  - a list named by observed data sets, where each element is one number
    or a numeric vector with one weight per y-value of the named data
    set.

  Named values change only the named data sets and keep the weights of
  the others. All weights must be finite and not negative.

  To apply both dataset-level and point-level weights, multiply them
  beforehand and provide the combined result as a single numeric vector
  per dataset.

------------------------------------------------------------------------

### `PIOutputMapping$setSubjectCount()`

Sets the number of subjects behind the aggregated data sets of this
mapping (data sets with `yErrorType` and error values). Bootstrap
confidence intervals redraw the means of aggregated data from the
reported mean and `SD / sqrt(n)`, so they need this number for every
aggregated data set and stop without it. See
[`vignette("confidence-intervals")`](https://www.open-systems-pharmacology.org/OSPSuite.ParameterIdentification/dev/articles/confidence-intervals.md).

#### Usage

    PIOutputMapping$setSubjectCount(n)

#### Arguments

- `n`:

  A positive whole number, or a named vector of them. One unnamed number
  applies to every observed data set of the mapping. Names must match
  the names of the observed data sets, and set the number of each named
  data set while keeping the others.

------------------------------------------------------------------------

### `PIOutputMapping$print()`

Prints a summary of the PIOutputMapping.

#### Usage

    PIOutputMapping$print()

------------------------------------------------------------------------

### `PIOutputMapping$clone()`

The objects of this class are cloneable with this method.

#### Usage

    PIOutputMapping$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
