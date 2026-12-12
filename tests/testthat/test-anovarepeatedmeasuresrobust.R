context("Robust Repeated Measures ANOVA")

# Reference tables captured via jaspTools::makeTestTable on debug.csv with
# set.seed(1).

# debug.csv has no native wide-format RM columns, so we treat three correlated
# scale variables (contNormal, contcor1, contcor2) as 3 levels of a single RM
# factor. This is enough to exercise the analysis pipeline.

.initRMRobustOptions <- function() {
  options <- list()
  options$repeatedMeasuresFactors <- list()
  options$repeatedMeasuresCells   <- list()
  options$betweenSubjectFactors   <- list()
  options$robustMethod    <- "trimmedMeans"
  options$trimProportion  <- 0.2
  options$bootstrapSamples <- 599
  options$descriptivesTable <- FALSE
  options$postHocTerms <- list()
  options$postHocCorrectionHochberg   <- TRUE
  options$postHocCorrectionBonferroni <- FALSE
  options$postHocCorrectionHolm       <- FALSE
  options$postHocCi <- FALSE
  options$postHocCiLevel <- 0.95
  options$postHocSignificanceFlag <- FALSE
  options$descriptivePlotHorizontalAxis <- ""
  options$descriptivePlotSeparateLines  <- ""
  options$descriptivePlotSeparatePlot   <- ""
  options$descriptivePlotErrorBar       <- FALSE
  options$descriptivePlotErrorBarType   <- "ci"
  options$descriptivePlotCiLevel        <- 0.95
  options$normalizeErrorBarsDescriptives <- TRUE
  options$rainCloudHorizontalAxis    <- ""
  options$rainCloudSeparatePlots     <- ""
  options$rainCloudHorizontalDisplay <- FALSE
  options$rainCloudYAxisLabel        <- ""
  return(options)
}

# ---- Pure within (rmanova) -----------------------------------------------

test_that("Robust RM ANOVA (within only, trimmed means) main table matches", {
  options <- .initRMRobustOptions()
  options$repeatedMeasuresFactors <- list(
    list(name = "RMfactor", levels = c("L1", "L2", "L3"))
  )
  options$repeatedMeasuresCells <- c("contNormal", "contcor1", "contcor2")
  options$robustMethod   <- "trimmedMeans"
  options$trimProportion <- 0.2
  options$descriptivesTable <- TRUE
  options$postHocTerms <- "RMfactor"
  options$postHocCorrectionHochberg   <- TRUE
  options$postHocCorrectionBonferroni <- TRUE
  options$postHocCorrectionHolm       <- TRUE

  set.seed(1)
  results <- jaspTools::runAnalysis("AnovaRepeatedMeasuresRobust", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["rmRobustTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-rm-anova-within-only-trimmed-means-main-rm-robust")

  snapshotTableNode <- results[["results"]][["descriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-rm-anova-within-only-trimmed-means-main-descriptives")

  snapshotTableNode <- results[["results"]][["rmRobustPostHocContainer"]][["collection"]][["rmRobustPostHocContainer_RMfactor"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-rm-anova-within-only-trimmed-means-main-r-mfactor")
})

# ---- Pure within, bootstrap (rmanovab) -----------------------------------

test_that("Robust RM ANOVA (within bootstrap) main table matches", {
  options <- .initRMRobustOptions()
  options$repeatedMeasuresFactors <- list(
    list(name = "RMfactor", levels = c("L1", "L2", "L3"))
  )
  options$repeatedMeasuresCells <- c("contNormal", "contcor1", "contcor2")
  options$robustMethod    <- "trimmedMeansBootstrap"
  options$trimProportion  <- 0.2
  options$bootstrapSamples <- 199

  localRobustFixtureSeed(1)
  results <- jaspTools::runAnalysis("AnovaRepeatedMeasuresRobust", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["rmRobustTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-rm-anova-within-bootstrap-main")
})

# ---- Mixed design (bwtrim) ------------------------------------------------

test_that("Robust RM ANOVA (mixed, trimmed means) main table matches", {
  options <- .initRMRobustOptions()
  options$repeatedMeasuresFactors <- list(
    list(name = "RMfactor", levels = c("L1", "L2", "L3"))
  )
  options$repeatedMeasuresCells   <- c("contNormal", "contcor1", "contcor2")
  options$betweenSubjectFactors   <- "facGender"
  options$robustMethod   <- "trimmedMeans"
  options$trimProportion <- 0.2
  options$descriptivesTable <- TRUE

  set.seed(1)
  results <- jaspTools::runAnalysis("AnovaRepeatedMeasuresRobust", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["rmRobustTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-rm-anova-mixed-trimmed-means-main-rm-robust")

  snapshotTableNode <- results[["results"]][["descriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-rm-anova-mixed-trimmed-means-main-descriptives")
})

# ---- Mixed design bootstrap (sppba/sppbb/sppbi) --------------------------

test_that("Robust RM ANOVA (mixed bootstrap) main table matches", {
  options <- .initRMRobustOptions()
  options$repeatedMeasuresFactors <- list(
    list(name = "RMfactor", levels = c("L1", "L2", "L3"))
  )
  options$repeatedMeasuresCells <- c("contNormal", "contcor1", "contcor2")
  options$betweenSubjectFactors <- "facGender"
  options$robustMethod    <- "trimmedMeansBootstrap"
  options$trimProportion  <- 0.2
  options$bootstrapSamples <- 199

  localRobustFixtureSeed(1)
  results <- jaspTools::runAnalysis("AnovaRepeatedMeasuresRobust", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["rmRobustTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-rm-anova-mixed-bootstrap-main")
})
