# A mapping with one data set per element of `times`, named rat1, rat2, ...
structuredMapping <- function(
  structure = NULL,
  times = list(c(1, 2, 4), c(1, 2, 4)),
  lloq = NULL
) {
  mapping <- PIOutputMapping$new(quantity = testQuantity())
  for (idx in seq_along(times)) {
    dataSet <- ospsuite::DataSet$new(name = paste0("rat", idx))
    dataSet$setValues(xValues = times[[idx]], yValues = 10 / times[[idx]])
    dataSet$yDimension <- ospsuite::ospDimensions$`Concentration (mass)`
    dataSet$yUnit <- "mg/l"
    if (!is.null(lloq)) {
      dataSet$LLOQ <- lloq
    }
    mapping$addObservedDataSets(dataSet)
  }
  mapping$dataSetStructure <- structure
  mapping
}

# .validateDataSetStructures

test_that("valid and undeclared data set structures pass the validation", {
  mappings <- list(
    structuredMapping(),
    structuredMapping("independent", times = list(c(1, 2), c(3, 4, 5))),
    structuredMapping("replicates"),
    structuredMapping(times = list(c(1, 2)))
  )
  expect_silent(.validateDataSetStructures(mappings, nPar = 1))
  expect_silent(.validateDataSetStructures(
    list(structuredMapping("subjects")),
    nPar = 1
  ))
})

test_that("subjects may have different time points", {
  mapping <- structuredMapping("subjects", times = list(c(1, 2, 4), c(1, 3)))
  expect_silent(.validateDataSetStructures(list(mapping), nPar = 1))
})

test_that("replicates must share their time points", {
  mapping <- structuredMapping(
    "replicates",
    times = list(c(1, 2, 4), c(1, 3, 4))
  )
  expect_snapshot(
    .validateDataSetStructures(list(mapping), nPar = 1),
    error = TRUE
  )
})

test_that("a declared structure needs at least two data sets", {
  for (structure in c("replicates", "subjects")) {
    mapping <- structuredMapping(structure, times = list(c(1, 2, 4)))
    expect_snapshot(
      .validateDataSetStructures(list(mapping), nPar = 1),
      error = TRUE
    )
  }
})

test_that("a declared structure stops on LLOQ values", {
  for (structure in c("replicates", "subjects")) {
    mapping <- structuredMapping(structure, lloq = 0.5)
    expect_snapshot(
      .validateDataSetStructures(list(mapping), nPar = 1),
      error = TRUE
    )
  }
})

test_that("replicates and subjects cannot be combined in one task", {
  mappings <- list(
    structuredMapping("replicates"),
    structuredMapping("subjects")
  )
  expect_snapshot(
    .validateDataSetStructures(mappings, nPar = 1),
    error = TRUE
  )
})

test_that("a declared structure stops on data weights of 0", {
  for (structure in c("replicates", "subjects")) {
    mapping <- structuredMapping(structure)
    mapping$setDataWeights(c(rat2 = 0))
    expect_snapshot(
      .validateDataSetStructures(list(mapping), nPar = 1),
      error = TRUE
    )
  }
})

test_that("a task of subjects needs more subjects than fitted parameters", {
  mappings <- list(structuredMapping("subjects"), structuredMapping("subjects"))
  expect_silent(.validateDataSetStructures(mappings, nPar = 1))
  expect_snapshot(
    .validateDataSetStructures(mappings, nPar = 2),
    error = TRUE
  )
})

# .warnDataSetStructures

test_that("several data sets without a declared structure warn for hessian and PL", {
  mappings <- list(structuredMapping(), structuredMapping("independent"))
  expect_snapshot(.warnDataSetStructures(mappings, "hessian"))
  expect_snapshot(.warnDataSetStructures(mappings, "PL"))
  expect_silent(.warnDataSetStructures(mappings, "bootstrap"))
})

test_that("a declared structure or a single data set does not warn for hessian", {
  mappings <- list(
    structuredMapping("independent"),
    structuredMapping("replicates"),
    structuredMapping(times = list(c(1, 2, 4)))
  )
  expect_silent(.warnDataSetStructures(mappings, "hessian"))
})

test_that("PL warns that it ignores replicates and subjects", {
  for (structure in c("replicates", "subjects")) {
    mappings <- list(structuredMapping(structure))
    expect_snapshot(.warnDataSetStructures(mappings, "PL"))
  }
})

# Mapping 1 holds two data sets at the times 1, 2 and 4, mapping 2 holds four
# observations of one data set
mixedResidualDetails <- function(secondDataSet = rep("pool", 4)) {
  data.frame(
    index = rep(c(1, 2), times = c(6, 4)),
    dataSet = c(rep(c("rat1", "rat2"), each = 3), secondDataSet),
    x = c(1, 2, 4, 1, 2, 4, 1, 2, 3, 5),
    totalWeights = 1,
    weightedResiduals = c(0.4, -0.2, 0.6, 0.2, 0.4, -0.2, 0.5, -0.3, 0.1, -0.5)
  )
}

# .replicateResidualVariance

test_that("the replicate variance counts single observations of other mappings", {
  # Means per time point 0.3, 0.1 and 0.2 of two replicates each, and the
  # squared residuals of the second mapping: (2 * 0.14 + 0.6) / (4 + 3 - 2)
  for (structure in list("independent", NA_character_)) {
    variance <- .replicateResidualVariance(
      mixedResidualDetails(),
      structures = c("replicates", structure),
      nPar = 2
    )
    expect_equal(variance, list(sigma2 = 0.176, dof = 5))
  }
})

test_that("the replicate variance leaves out a time point with only weights of 0", {
  # Both replicates at time 4 have the weight 0, as a robust method can give.
  # The means 0.3 and 0.1 remain: (2 * 0.1 + 0.6) / (4 + 2 - 2)
  details <- mixedResidualDetails()
  details$totalWeights[c(3, 6)] <- 0
  details$weightedResiduals[c(3, 6)] <- 0
  variance <- .replicateResidualVariance(
    details,
    structures = c("replicates", NA),
    nPar = 2
  )
  expect_equal(variance, list(sigma2 = 0.2, dof = 4))
})

test_that("the replicate variance stops without residual degrees of freedom", {
  expect_snapshot(
    .replicateResidualVariance(
      mixedResidualDetails(),
      structures = c("replicates", NA),
      nPar = 7
    ),
    error = TRUE
  )
})

# .clusterRobustCovariance

test_that("the cluster-robust covariance counts other observations as clusters", {
  details <- mixedResidualDetails()
  design <- cbind(1, details$x)
  scores <- design * details$weightedResiduals
  # Two subjects and four single observations are six clusters
  clusterScores <- rbind(
    colSums(scores[1:3, ]),
    colSums(scores[4:6, ]),
    scores[7:10, ]
  )
  bread <- solve(crossprod(design))
  clustered <- .clusterRobustCovariance(
    hessian = 2 * crossprod(design),
    jacobian = design,
    residualDetails = details,
    structures = c("subjects", NA)
  )
  expect_equal(
    clustered$covMat,
    bread %*% crossprod(clusterScores) %*% bread * 6 / 5
  )
  expect_equal(clustered$dof, 1)
})

test_that("data sets with the same name on two mappings are one subject", {
  details <- mixedResidualDetails(c("rat1", "rat1", "rat2", "rat2"))
  clustered <- .clusterRobustCovariance(
    hessian = matrix(2 * nrow(details)),
    jacobian = matrix(1, nrow(details)),
    residualDetails = details,
    structures = c("subjects", "subjects")
  )
  # The residuals sum to 1 for rat1 and to 0 for rat2: (1 / 10)^2 * 1 * 2 / 1
  expect_equal(clustered$covMat, matrix(0.02))
  expect_equal(clustered$dof, 1)
})

test_that("the cluster-robust covariance stops with too few subjects", {
  details <- mixedResidualDetails(c("rat1", "rat1", "rat2", "rat2"))
  design <- cbind(1, details$x)
  expect_snapshot(
    .clusterRobustCovariance(
      hessian = 2 * crossprod(design),
      jacobian = design,
      residualDetails = details,
      structures = c("subjects", "subjects")
    ),
    error = TRUE
  )
})

test_that("the cluster-robust covariance stops when one subject has residuals", {
  # rat2 lost all of its observations before the residuals were built
  details <- mixedResidualDetails()[-(4:6), ]
  expect_snapshot(
    .clusterRobustCovariance(
      hessian = matrix(2 * nrow(details)),
      jacobian = matrix(1, nrow(details)),
      residualDetails = details,
      structures = c("subjects", NA)
    ),
    error = TRUE
  )
})

test_that("the cluster-robust covariance stops when the estimate is no minimum", {
  details <- mixedResidualDetails()
  expect_snapshot(
    .clusterRobustCovariance(
      hessian = matrix(-10),
      jacobian = matrix(1, nrow(details)),
      residualDetails = details,
      structures = c("subjects", NA)
    ),
    error = TRUE
  )
})

test_that("the cluster-robust covariance stops with a flat direction", {
  details <- mixedResidualDetails()
  expect_snapshot(
    .clusterRobustCovariance(
      hessian = diag(c(2, 0)),
      jacobian = cbind(1, details$x),
      residualDetails = details,
      structures = c("subjects", NA)
    ),
    error = TRUE
  )
})
