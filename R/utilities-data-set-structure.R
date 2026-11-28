#' The declared data set structures of the output mappings
#'
#' @param outputMappings A list of `PIOutputMapping` objects.
#' @return A character vector with one structure per output mapping, `NA`
#'   where none is declared.
#' @keywords internal
#' @noRd
.dataSetStructures <- function(outputMappings) {
  vapply(
    outputMappings,
    function(mapping) mapping$dataSetStructure %||% NA_character_,
    character(1)
  )
}

#' Validate the declared data set structures
#'
#' @description Stops when the task combines `"replicates"` and `"subjects"`,
#'   when an output mapping declared as one of them has fewer than two data
#'   sets, LLOQ values, data weights of 0, or replicates that do not share
#'   their time points, or when a task of only `"subjects"` mappings has no
#'   more subjects than fitted parameters.
#'
#' @inheritParams .dataSetStructures
#' @param nPar Number of fitted parameters.
#' @return The output mappings, invisibly.
#' @keywords internal
#' @noRd
.validateDataSetStructures <- function(outputMappings, nPar) {
  structures <- .dataSetStructures(outputMappings)
  if (all(c("replicates", "subjects") %in% structures)) {
    stop(messages$errorDataSetStructuresMixed())
  }
  for (mapping in outputMappings[structures %in% c("replicates", "subjects")]) {
    structure <- mapping$dataSetStructure
    path <- mapping$quantity$path
    if (length(mapping$observedDataSets) < 2) {
      stop(messages$errorDataSetStructureSingle(structure, path))
    }
    observed <- .prepareObservedData(mapping)
    # TODO: allow LLOQ values once the handling of values below the LLOQ is
    # final. The mean of replicates and the residual of a subject are not
    # defined for censored values.
    if (observed$hasLloq) {
      stop(messages$errorDataSetStructureLloq(structure, path))
    }
    # A weight of 0 removes the residual but not the data set, which would
    # still count as a replicate or as a subject
    if (any(unlist(mapping$dataWeights) == 0)) {
      stop(messages$errorDataSetStructureZeroWeights(structure, path))
    }
    keep <- .finiteValues(observed$xValues, observed$yValues)
    if (
      structure == "replicates" &&
        any(table(observed$name[keep], observed$xValues[keep]) != 1)
    ) {
      stop(messages$errorReplicateTimePoints(path))
    }
  }
  if (length(structures) > 0 && all(structures %in% "subjects")) {
    nSubjects <- length(unique(unlist(lapply(
      outputMappings,
      function(mapping) names(mapping$observedDataSets)
    ))))
    if (nSubjects <= nPar) {
      stop(messages$errorSubjectsTooFew(nSubjects, nPar))
    }
  }
  invisible(outputMappings)
}

#' Warn about data set structures the confidence intervals do not use
#'
#' @description For the `hessian` and `PL` methods, warns about output
#'   mappings with several data sets and no declared structure. For `PL`, also
#'   warns that `"replicates"` and `"subjects"` are ignored.
#'
#' @inheritParams .dataSetStructures
#' @param ciMethod The confidence interval method.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
.warnDataSetStructures <- function(outputMappings, ciMethod) {
  if (!ciMethod %in% c("hessian", "PL")) {
    return(invisible())
  }
  structures <- .dataSetStructures(outputMappings)
  isUndeclared <- is.na(structures) &
    vapply(
      outputMappings,
      function(mapping) length(mapping$observedDataSets) > 1,
      logical(1)
    )
  if (any(isUndeclared)) {
    paths <- vapply(
      outputMappings[isUndeclared],
      function(mapping) mapping$quantity$path,
      character(1)
    )
    warning(messages$warningDataSetStructureUndeclared(paths, ciMethod))
  }
  isIgnored <- structures %in% c("replicates", "subjects")
  if (ciMethod == "PL" && any(isIgnored)) {
    warning(messages$warningDataSetStructureIgnored(unique(structures[
      isIgnored
    ])))
  }
  invisible()
}

#' Residual variance when data sets are replicates of one curve
#'
#' @description The residual variance of a fit to the mean per time point. The
#'   residuals of an output mapping declared as `"replicates"` enter as their
#'   mean per time point, weighted by the number of replicates, and each time
#'   point counts as one observation. On a shared time grid, the covariance
#'   `sigma2 * solve(hessian / 2)` of the pooled fit then equals the covariance
#'   of a fit to the means. Stops when the time points and the observations of
#'   the other output mappings do not exceed the fitted parameters.
#'
#' @param residualDetails The `residualDetails` of a `modelCost` object.
#' @param structures The data set structure of each output mapping, `NA` when
#'   not declared.
#' @param nPar Number of fitted parameters.
#' @return A list with `sigma2` and its degrees of freedom `dof`.
#' @keywords internal
#' @noRd
.replicateResidualVariance <- function(residualDetails, structures, nPar) {
  residuals <- residualDetails$weightedResiduals
  isReplicate <- structures[residualDetails$index] %in% "replicates"
  timePoint <- interaction(
    residualDetails$index[isReplicate],
    residualDetails$x[isReplicate],
    drop = TRUE
  )
  means <- tapply(residuals[isReplicate], timePoint, mean)
  sizes <- tapply(residuals[isReplicate], timePoint, length)
  dof <- sum(!isReplicate) + length(means) - nPar
  if (dof <= 0) {
    stop(messages$errorReplicateTimePointsTooFew(dof + nPar, nPar))
  }
  list(
    sigma2 = (sum(residuals[!isReplicate]^2) + sum(sizes * means^2)) / dof,
    dof = dof
  )
}

#' Cluster-robust covariance when data sets are different subjects
#'
#' @description The sandwich covariance of the pooled fit. Each data set of an
#'   output mapping declared as `"subjects"` is one cluster, every other
#'   observation is a cluster of its own. Data sets with the same name on
#'   several output mappings are one subject. The small-sample factor
#'   `G / (G - 1)` counts all clusters `G`, the subjects and the single
#'   observations, while the degrees of freedom count only the subjects. Stops
#'   when the Hessian is not positive definite, when fewer than two subjects
#'   have residuals, or when the clusters do not exceed the fitted parameters,
#'   because the covariance is singular then.
#'
#' @param hessian Hessian of the sum of squared weighted residuals.
#' @param jacobian Jacobian of the weighted residuals, one row per observation.
#' @inheritParams .replicateResidualVariance
#' @return A list with `covMat` and the degrees of freedom `dof`, the number of
#'   subjects minus one.
#' @keywords internal
#' @noRd
.clusterRobustCovariance <- function(
  hessian,
  jacobian,
  residualDetails,
  structures
) {
  if (any(eigen(hessian, symmetric = TRUE, only.values = TRUE)$values <= 0)) {
    stop(messages$errorHessianNotPositiveDefinite())
  }
  isSubject <- structures[residualDetails$index] %in% "subjects"
  nSubjects <- length(unique(residualDetails$dataSet[isSubject]))
  if (nSubjects < 2) {
    stop(messages$errorSubjectsWithoutResiduals(nSubjects))
  }
  cluster <- as.character(seq_along(isSubject))
  cluster[isSubject] <- paste("dataSet", residualDetails$dataSet[isSubject])
  scores <- rowsum(jacobian * residualDetails$weightedResiduals, cluster)
  bread <- solve(hessian / 2)
  nClusters <- nrow(scores)
  if (nClusters <= ncol(jacobian)) {
    stop(messages$errorSubjectsTooFew(nClusters, ncol(jacobian)))
  }
  list(
    covMat = bread %*%
      crossprod(scores) %*%
      bread *
      nClusters /
      (nClusters - 1),
    dof = nSubjects - 1
  )
}
