context("Robust ANCOVA -- Verification project")

# Reference outputs reproduce the WRS2 ANCOVA worked example from the package
# vignette (Mair & Wilcox, 2020, doi:10.3758/s13428-019-01246-w). The vignette
# uses fr1 = fr2 = 0.3 with six user-specified evaluation points; JASP exposes
# only WRS2's defaults (fr1 = fr2 = 1, evaluation points chosen by WRS2). The
# locked expected values therefore match JASP's default-options run, not the
# bespoke 6-point vignette table.

.initVerifiedAncovaRobustOptions <- function() {
  options <- list()
  options$dependent       <- ""
  options$fixedFactors    <- ""
  options$covariates      <- ""
  options$robustMethod    <- "trimmedMeans"
  options$trimProportion  <- 0.2
  options$bootstrapSamples <- 599
  options$descriptivesTable <- FALSE
  options$descriptivePlotHorizontalAxis <- ""
  options$descriptivePlotSeparateLines  <- ""
  options$descriptivePlotSeparatePlot   <- ""
  options$descriptivePlotErrorBar       <- FALSE
  options$descriptivePlotErrorBarType   <- "ci"
  options$descriptivePlotCiLevel        <- 0.95
  options$rainCloudHorizontalAxis    <- ""
  options$rainCloudSeparatePlots     <- ""
  options$rainCloudHorizontalDisplay <- FALSE
  options$rainCloudYAxisLabel        <- ""
  return(options)
}

# WRS2 vignette: ancova(Posttest ~ Pretest + Group, ...) on the Electric Company
# data. Verified table at JASP defaults (no fr1/fr2 override, default eval pts).
test_that("ancova matches WRS2 vignette (Electric Company data, JASP defaults)", {
  options <- .initVerifiedAncovaRobustOptions()
  options$dependent <- "Posttest"
  options$fixedFactors <- "Group"
  options$covariates <- "Pretest"

  set.seed(1)
  results <- jaspTools::runAnalysis("AncovaRobust", "electric.csv", options)

  snapshotTableNode <- results[["results"]][["ancovaRobustTable"]]
  resultTable <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "ancova-matches-wrs2-vignette-electric-company-data-jasp-defaults")
})
