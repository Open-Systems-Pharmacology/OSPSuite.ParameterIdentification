#' Optimization Algorithms
#'
#' Optimization algorithms supported by optimization routines, available for use
#' in the `ParameterIdentification` class. These algorithms are configured via
#' the `PIConfiguration` class.
#'
#' @export
#' @name Algorithms
#' @details Supported algorithms include:
#' - **`HJKB`**: Hooke-Jeeves algorithm from the \pkg{dfoptim} package.
#' - **`BOBYQA`**: BOBYQA algorithm from the \pkg{nloptr} package.
#' - **`DEoptim`**: Differential evolution algorithm from the \pkg{DEoptim}
#'   package, suitable for stochastic global optimization.
#'
#'   These algorithms can be specified and configured within the
#'   `PIConfiguration` class to tailor the parameter identification process to
#'   specific needs.
Algorithms <- ospsuite.utils::enum(c(
  "HJKB",
  "BOBYQA",
  "DEoptim"
))

#' Algorithm Options for Optimization Algorithms
#'
#' Default options for various optimization algorithms used within the package.
#' These algorithms are configured via the `PIConfiguration` class.
#'
#' @section AlgorithmOptions_HJKB: Default options for the `HJKB` algorithm. See
#'   [dfoptim::hjkb()] for more details on the options.
#'
#' @section AlgorithmOptions_BOBYQA: Default options for the `BOBYQA` algorithm.
#'   See [nloptr::nl.opts()] for more details on the options.
#'
#' @section AlgorithmOptions_DEoptim: Default options for the `DEoptim`
#'   algorithm. See [DEoptim::DEoptim.control()] for more details on the
#'   options.
#'
#' @name AlgorithmOptions
#' @rdname AlgorithmOptions
#' @format NULL
#' @export
AlgorithmOptions_HJKB <- ospsuite.utils::enum(list(
  tol = 1e-06,
  maxfeval = Inf,
  maximize = FALSE,
  target = Inf,
  info = FALSE
))

#' @rdname AlgorithmOptions
#' @format NULL
#' @export
AlgorithmOptions_BOBYQA <- ospsuite.utils::enum(
  nloptr::nl.opts() |>
    (\(x) x[names(x) != "algorithm"])()
)

#' @rdname AlgorithmOptions
#' @format NULL
#' @export
AlgorithmOptions_DEoptim <- ospsuite.utils::enum(
  modifyList(
    DEoptim::DEoptim.control(),
    list(trace = FALSE)
  )
)

#' @rdname AlgorithmOptions
#' @format NULL
#' @export
AlgorithmDefaults <- list(
  HJKB = AlgorithmOptions_HJKB,
  BOBYQA = AlgorithmOptions_BOBYQA,
  DEoptim = AlgorithmOptions_DEoptim
)

#' Confidence Interval Estimation Methods
#'
#' Confidence interval estimation methods supported in the
#' `ParameterIdentification` class. These methods are configured via the
#' `PIConfiguration` class.
#'
#' @export
#' @name CIMethods
#' @details Supported methods:
#' - **`hessian`**: Hessian-based approximation using the Fisher Information Matrix.
#' - **`PL`**: Profile likelihood estimation, iterating over each parameter.
#' - **`bootstrap`**: Bootstrap resampling to estimate parameter uncertainty.
#'
#'   These methods can be specified and configured within the `PIConfiguration`
#'   class to customize confidence interval estimation.
CIMethods <- ospsuite.utils::enum(c(
  "hessian",
  "PL",
  "bootstrap"
))

#' Confidence Interval Estimation Options
#'
#' Default options for various confidence interval estimation methods used
#' within the package. These methods are configured via the `PIConfiguration`
#' class.
#'
#' @format A list containing default settings for confidence interval estimation
#'   methods.
#'
#' @section CIOptions_hessian: Default options for the **`hessian`** method.
#'   The Hessian matrix is computed via [numDeriv::hessian()] using the
#'   Richardson method (the only supported method). The `r` and `d` options map
#'   directly to `method.args` of that function.
#'
#' - **`epsilon`**: Numerical step size for numerical differentiation. Default
#'   is `NULL`, which applies an adaptive step size based on the parameter
#'   values.
#' - **`confLevel`**: Confidence level for interval estimation. Default is `0.95`
#'   (95% confidence intervals).
#' - **`r`**: Number of Richardson iterations. Controls the trade-off between
#'   accuracy and computation time: approximately `(N^2 + N)*r` objective
#'   function evaluations are performed, where `N` is the number of free
#'   parameters.
#'   Must be at least `2`. Default is `NULL`, which uses `numDeriv`'s default
#'   of `4`.
#' - **`d`**: Fractional step size. Smaller values reduce the step size relative
#'   to the parameter value. Default is `NULL`, which uses `numDeriv`'s default
#'   of `0.1`.
#'
#' @section CIOptions_PL: Default options for the **`PL`** (Profile Likelihood)
#'   method.
#'
#' - **`epsilon`**: Numerical step size for profile likelihood adjustments.
#'   Default is `NULL`, which applies an adaptive step size.
#' - **`confLevel`**: Confidence level for interval estimation. Default is `0.95`
#'   (95% confidence intervals).
#' - **`maxIter`**: Maximum number of iterations for likelihood profiling.
#'   Default is `100`.
#'
#' @section CIOptions_bootstrap: Default options for the **`bootstrap`** method.
#'
#' - **`nSamples`**: Number of bootstrap resampling iterations. Default is `1000`.
#' - **`confLevel`**: Confidence level for interval estimation. Default is `0.95`
#'   (95% confidence intervals).
#' - **`seed`**: Random seed for reproducibility. Default is `NULL`.
#'
#' @name CIOptions
#' @rdname CIOptions
#' @format NULL
#' @export
CIOptions_hessian <- ospsuite.utils::enum(list(
  epsilon = NULL,
  confLevel = 0.95,
  r = NULL,
  d = NULL
))

#' @rdname CIOptions
#' @format NULL
#' @export
CIOptions_PL <- ospsuite.utils::enum(list(
  epsilon = NULL, # vector or scalar / length not validated
  confLevel = 0.95,
  maxIter = 1000
))

#' @rdname CIOptions
#' @format NULL
#' @export
CIOptions_bootstrap <- ospsuite.utils::enum(list(
  nBootstrap = 100,
  confLevel = 0.95,
  seed = NULL
))

#' @rdname CIOptions
#' @format NULL
#' @export
CIDefaults <- list(
  hessian = CIOptions_hessian,
  PL = CIOptions_PL,
  bootstrap = CIOptions_bootstrap
)

#' Objective Function Options for Model Fit Assessment
#'
#' Default settings for objective function options in model fit analysis,
#' pivotal for calculating error and fit. These configurations enable tailored
#' analysis approaches, pivotal in the `ParameterIdentification` process for
#' optimizing parameter values against observed data. These options are
#' configured via the `PIConfiguration` class.
#'
#' @export
#' @name ObjectiveFunctionOptions
#' @details Settings include:
#' - **`residualWeightingMethod`**: Method for residual weighting. Default is
#'   `none`.
#' - **`robustMethod`**: Method for robust outlier handling. Default is `none`
#'   (standard analysis).
#' - **`scaleVar`**: Whether residual scaling is applied. Default is `FALSE`.
#'
#'   These options are configurable in `PIConfiguration` and define how the
#'   objective function of `ParameterIdentification` calculates the model cost.
ObjectiveFunctionOptions <- ospsuite.utils::enum(list(
  residualWeightingMethod = "none",
  robustMethod = "none",
  scaleVar = FALSE
))

#' Scaling Options for Output Mapping
#'
#' Scaling options applicable to output mappings, impacting how simulation
#' results are compared to observed data.
#'
#' @export
#' @name ScalingOptions
#' @details Available scaling options:
#' - **`lin`**: Linear scaling (default).
#' - **`log`**: Logarithmic scaling, used when data spans several orders of
#'   magnitude.
ScalingOptions <- ospsuite.utils::enum(c(
  "lin",
  "log"
))

#' BLQ Removal Modes
#'
#' Modes selecting which below-limit-of-quantification (BLQ) observations enter
#' the objective function.
#'
#' @export
#' @name BLQRemoveModes
#' @details The available modes are:
#' - **`none`**: Keep all BLQ observations (default).
#' - **`always`**: Remove all BLQ observations (Beal M1, PK-Sim "Always").
#' - **`trailingSingle`**: Keep the first point of each trailing BLQ run per
#'   dataset and remove the rest (Beal M6 when combined with `lloqHalf`). With
#'   `blqMethod = "m3"` the kept first point of each trailing run is censored.
#'
#' `always` cannot be combined with `blqMethod = "m3"`, since no BLQ
#' observation would be left to censor.
#'
#' @seealso The `error-calculation` vignette for the Beal (2001) method taxonomy.
BLQRemoveModes <- ospsuite.utils::enum(c(
  "none",
  "always",
  "trailingSingle"
))

#' Objective Types
#'
#' Scoring modes of the objective function, set with
#' `PIConfiguration$objectiveType`.
#'
#' @export
#' @name ObjectiveTypes
#' @details The available types are:
#' - **`lsq`** - Least squares. Minimizes the weighted sum of squared residuals.
#'   The default.
#' - **`mle`** - Maximum likelihood. Minimizes the negative log-likelihood of
#'   the observed data under normally distributed residuals. With
#'   `residualWeightingMethod = "none"` one residual standard deviation is
#'   estimated from the fit, and with `"error"` the standard deviations are
#'   taken from the error values of the observed data.
#'
#' @seealso The `error-calculation` vignette.
#' @examples
#' ObjectiveTypes$mle
ObjectiveTypes <- ospsuite.utils::enum(c(
  "lsq",
  "mle"
))

#' Residual Error Models
#'
#' Rules defining the residual standard deviation of the negative
#' log-likelihood. Selected from `residualWeightingMethod` rather than
#' configured directly.
#'
#' @keywords internal
#' @noRd
ErrorModels <- ospsuite.utils::enum(c(
  "constant",
  "dataError"
))

#' BLQ Handling Methods
#'
#' Methods selecting how the retained BLQ observations contribute to the cost.
#'
#' @export
#' @name BLQMethods
#' @details The available methods are:
#' - **`none`**: Use the BLQ value as stored, with no special handling.
#' - **`lloq`**: Substitute the observed value with the LLOQ. Unlike in the
#'   PK-Sim default, simulated values below the LLOQ are not changed.
#' - **`lloqHalf`**: Substitute the observed value with half the LLOQ (Beal M5).
#'   For a data set with a y offset, this is the midpoint between the
#'   transformed value of zero and the transformed LLOQ.
#' - **`m3`**: Treat the BLQ observation as censored (Beal M3). It has no
#'   residual and contributes the probability that the value lies below its
#'   LLOQ to the likelihood. Needs `objectiveType = "mle"`.
#'
#' @seealso The `error-calculation` vignette for the Beal (2001) method taxonomy.
BLQMethods <- ospsuite.utils::enum(c(
  "none",
  "lloq",
  "lloqHalf",
  "m3"
))

#' BLQ Options for Censored Data Handling
#'
#' Default parameters consumed by the `m3` BLQ method to derive the standard
#' deviation of a censored observation with
#' `residualWeightingMethod = "error"`. Configured via the `blqOptions` field
#' of `PIConfiguration`.
#'
#' @export
#' @name BLQOptions
#' @details Settings include:
#' - **`cv`**: Coefficient of variation of a measurement at the LLOQ, a number
#'   greater than 0 and at most 1. Default is `0.2`. Under linear scaling the
#'   standard deviation of a censored observation is `cv` times its LLOQ, under
#'   logarithmic scaling it is `sqrt(log(1 + cv^2))`. It is read only with
#'   `residualWeightingMethod = "error"`, where a censored observation has no
#'   measured standard deviation. With `"none"` the censored observations
#'   share the residual standard deviation estimated from the fit.
BLQOptions <- ospsuite.utils::enum(list(
  cv = 0.2
))

#' Structures of the Observed Data Sets of an Output Mapping
#'
#' Which observed points of a `PIOutputMapping` share a deviation from the
#' simulated curve, set with `PIOutputMapping$dataSetStructure`. The `hessian`
#' confidence intervals depend on it, see `vignette("confidence-intervals")`.
#'
#' @export
#' @name DataSetStructures
#' @details Available structures:
#' - **`independent`**: Every observation is independent of all others, within
#'   a data set and between the data sets of the mapping.
#' - **`replicates`**: The data sets are replicate measurements of one curve
#'   and share their time points. Points at the same time share a deviation
#'   from the simulated curve.
#' - **`groups`**: Each data set is one group, usually one subject or one
#'   study. The points of one data set share a deviation from the simulated
#'   curve, and different data sets are independent. Data sets with the same
#'   name on several output mappings with `"groups"` structure form one group.
DataSetStructures <- ospsuite.utils::enum(c(
  "independent",
  "replicates",
  "groups"
))

#' Residual Weighting Methods for Cost Function
#'
#' Methods for weighting residuals in the model cost function, affecting how
#' discrepancies between simulations and observed data are evaluated.
#'
#' @export
#' @name residualWeightingOptions
#' @details The methods include:
#' - **`none`**: No weighting applied, treating all residuals equally.
#' - **`error`**: Weights based on error estimates for the dependent variable
#'   in observed data.
residualWeightingOptions <- ospsuite.utils::enum(c(
  "none",
  "error"
))

#' Robust Weighting Methods for Cost Function
#'
#' Robust weighting methods to address outliers in the cost function calculation
#' during parameter optimization.
#'
#' @export
#' @name robustMethodOptions
#' @details The available methods are:
#' - **`none`**: No robust weighting applied.
#' - **`huber`**: Huber weighting for moderate outliers.
#' - **`bisquare`**: Bisquare (Tukey's biweight) weighting for severe outliers.
robustMethodOptions <- ospsuite.utils::enum(c(
  "none",
  "huber",
  "bisquare"
))
