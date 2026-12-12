context("Robust Linear Regression -- Verification project")

# Reference outputs reproduce the canonical MASS::rlm worked example on
# Brownlee's (1965) stack-loss data, as published in Venables & Ripley (2002)
# "Modern Applied Statistics with S" (4th ed., Springer) and in the MASS
# package's own rlm() help page. JASP's RegressionLinearRobust calls
# MASS::rlm() directly with Huber psi, so the coefficient table, residual
# scale, and degrees of freedom match the rlm output cell-for-cell.

.initVerifiedRegressionRobustOptions <- function() {
  options <- list()
  options$dependent  <- ""
  options$covariates <- list()
  options$factors    <- list()
  options$estimationMethod    <- "huber"
  options$coefficientEstimate <- TRUE
  options$coefficientCi       <- FALSE
  options$coefficientCiLevel  <- 0.95
  options$residualVsFittedPlot <- FALSE
  options$residualQqPlot       <- FALSE
  options$weightsPlot          <- FALSE
  options$descriptivesTable    <- FALSE
  options$descriptivesTrimProportion <- 0.2
  return(options)
}

# MASS::rlm(stack.loss ~ ., data = stackloss) with default Huber psi.
# Published coefficients (Venables & Ripley 2002, Table 6.5; ?MASS::rlm):
#   (Intercept) -41.0265, Air.Flow 0.8294, Water.Temp 0.9261, Acid.Conc. -0.1278
# Published residual scale = 2.4407 on 17 df (n - p = 21 - 4).
test_that("rlm Huber matches MASS reference (Brownlee's stackloss data)", {
  options <- .initVerifiedRegressionRobustOptions()
  options$dependent <- "stack.loss"
  options$covariates <- c("Air.Flow", "Water.Temp", "Acid.Conc.")

  set.seed(1)
  results <- jaspTools::runAnalysis("RegressionLinearRobust", "stackloss.csv", options)

  snapshotTableNode <- results[["results"]][["coefficientTable"]]
  coefTable <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "rlm-huber-matches-mass-reference-brownlee-s-stackloss-data-coefficient")

  snapshotTableNode <- results[["results"]][["modelSummaryTable"]]
  summaryTable <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "rlm-huber-matches-mass-reference-brownlee-s-stackloss-data-model-summary")
})
