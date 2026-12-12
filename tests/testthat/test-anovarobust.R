context("Robust ANOVA")

# Reference tables captured via jaspTools::makeTestTable on debug.csv with
# set.seed(1). Plot snapshots are created on first run -- inspect manually
# before accepting.

.initAnovaRobustOptions <- function() {
  options <- list()
  options$dependent       <- ""
  options$fixedFactors    <- list()
  options$robustMethod    <- "trimmedMeans"
  options$trimProportion  <- 0.2
  options$bootstrapSamples <- 599
  options$descriptivesTable <- FALSE
  options$effectSizeTable   <- FALSE
  options$postHocTerms <- list()
  options$postHocCorrectionHochberg   <- TRUE
  options$postHocCorrectionBonferroni <- FALSE
  options$postHocCorrectionHolm       <- FALSE
  options$postHocCi <- TRUE
  options$postHocCiLevel <- 0.95
  options$postHocSignificanceFlag <- FALSE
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

# ---- One-way, trimmed means ----------------------------------------------

test_that("Robust ANOVA (trimmed means, one-way) main table matches", {
  options <- .initAnovaRobustOptions()
  options$dependent       <- "contNormal"
  options$fixedFactors    <- "facFive"
  options$robustMethod    <- "trimmedMeans"
  options$trimProportion  <- 0.2
  options$descriptivesTable <- TRUE
  options$effectSizeTable   <- TRUE
  options$postHocTerms <- "facFive"
  options$postHocCorrectionHochberg   <- TRUE
  options$postHocCorrectionBonferroni <- TRUE
  options$postHocCorrectionHolm       <- TRUE
  options$postHocCi <- TRUE
  options$postHocCiLevel <- 0.95
  options$postHocSignificanceFlag <- TRUE

  localRobustFixtureSeed(1)
  results <- jaspTools::runAnalysis("AnovaRobust", "debug.csv", options)

  # Main ANOVA table
  snapshotTableNode <- results[["results"]][["anovaRobustTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-anova-trimmed-means-one-way-main-anova-robust")

  # Descriptives
  snapshotTableNode <- results[["results"]][["descriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-anova-trimmed-means-one-way-main-descriptives")

  # Effect sizes (pairwise akp.effect)
  snapshotTableNode <- results[["results"]][["effectSizeTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-anova-trimmed-means-one-way-main-effect-size")

  # Post hoc
  snapshotTableNode <- results[["results"]][["postHocContainer"]][["collection"]][["postHocContainer_facFive"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-anova-trimmed-means-one-way-main-fac-five")
})

# ---- One-way, bootstrap trimmed means ------------------------------------

test_that("Robust ANOVA (bootstrap one-way) main table matches", {
  options <- .initAnovaRobustOptions()
  options$dependent       <- "contNormal"
  options$fixedFactors    <- "facFive"
  options$robustMethod    <- "trimmedMeansBootstrap"
  options$trimProportion  <- 0.2
  options$bootstrapSamples <- 199
  options$postHocTerms <- "facFive"

  localRobustFixtureSeed(1)
  results <- jaspTools::runAnalysis("AnovaRobust", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["anovaRobustTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-anova-bootstrap-one-way-main-anova-robust")

  snapshotTableNode <- results[["results"]][["postHocContainer"]][["collection"]][["postHocContainer_facFive"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-anova-bootstrap-one-way-main-fac-five")
})

# ---- One-way, medians ----------------------------------------------------

test_that("Robust ANOVA (medians) main table matches", {
  options <- .initAnovaRobustOptions()
  options$dependent      <- "contNormal"
  options$fixedFactors   <- "facFive"
  options$robustMethod   <- "medians"

  set.seed(1)
  results <- jaspTools::runAnalysis("AnovaRobust", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["anovaRobustTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-anova-medians-main")
})

# ---- Two-way, trimmed means ----------------------------------------------

test_that("Robust ANOVA (two-way trimmed means) main table matches", {
  options <- .initAnovaRobustOptions()
  options$dependent      <- "contNormal"
  options$fixedFactors   <- c("facGender", "facExperim")
  options$robustMethod   <- "trimmedMeans"
  options$trimProportion <- 0.2
  options$descriptivesTable <- TRUE

  set.seed(1)
  results <- jaspTools::runAnalysis("AnovaRobust", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["anovaRobustTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-anova-two-way-trimmed-means-main-anova-robust")

  snapshotTableNode <- results[["results"]][["descriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-anova-two-way-trimmed-means-main-descriptives")
})

# ---- Plots (raincloud + descriptives plot, one-way) ----------------------

test_that("Robust ANOVA descriptives and raincloud plots match", {
  options <- .initAnovaRobustOptions()
  options$dependent    <- "contNormal"
  options$fixedFactors <- "facFive"
  options$robustMethod <- "trimmedMeans"
  options$descriptivePlotHorizontalAxis <- "facFive"
  options$descriptivePlotErrorBar       <- TRUE
  options$descriptivePlotErrorBarType   <- "ci"
  options$descriptivePlotCiLevel        <- 0.95
  options$rainCloudHorizontalAxis <- "facFive"

  set.seed(1)
  results <- jaspTools::runAnalysis("AnovaRobust", "debug.csv", options)

  descPlotName <- results[["results"]][["descriptivesPlotContainer"]][["collection"]][["descriptivesPlotContainer_plot_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[descPlotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "anovarobust-descriptives")

  rainPlotName <- results[["results"]][["rainCloudContainer"]][["collection"]][["rainCloudContainer_rainCloud_"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[rainPlotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "anovarobust-raincloud")
})
