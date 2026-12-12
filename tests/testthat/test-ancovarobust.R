context("Robust ANCOVA")

# Reference tables captured via jaspTools::makeTestTable on debug.csv with
# set.seed(1).

.initAncovaRobustOptions <- function() {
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

# ---- Robust ANCOVA, trimmed means -----------------------------------------

test_that("Robust ANCOVA (trimmed means) main table matches", {
  options <- .initAncovaRobustOptions()
  options$dependent      <- "contNormal"
  options$fixedFactors   <- "contBinom"
  options$covariates     <- "contGamma"
  options$robustMethod   <- "trimmedMeans"
  options$trimProportion <- 0.2
  options$descriptivesTable <- TRUE

  set.seed(1)
  results <- jaspTools::runAnalysis("AncovaRobust", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["ancovaRobustTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-ancova-trimmed-means-main-ancova-robust")

  snapshotTableNode <- results[["results"]][["descriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-ancova-trimmed-means-main-descriptives")
})

# ---- Robust ANCOVA, bootstrap --------------------------------------------

test_that("Robust ANCOVA (bootstrap) main table matches", {
  options <- .initAncovaRobustOptions()
  options$dependent       <- "contNormal"
  options$fixedFactors    <- "contBinom"
  options$covariates      <- "contGamma"
  options$robustMethod    <- "trimmedMeansBootstrap"
  options$trimProportion  <- 0.2
  options$bootstrapSamples <- 199

  localRobustFixtureSeed(1)
  results <- jaspTools::runAnalysis("AncovaRobust", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["ancovaRobustTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-ancova-bootstrap-main")
})

# ---- Robust ANCOVA descriptives plot --------------------------------------

test_that("Robust ANCOVA descriptives plot matches", {
  options <- .initAncovaRobustOptions()
  options$dependent    <- "contNormal"
  options$fixedFactors <- "contBinom"
  options$covariates   <- "contGamma"
  options$descriptivePlotHorizontalAxis <- "contGamma"
  options$descriptivePlotErrorBar       <- TRUE
  options$descriptivePlotErrorBarType   <- "ci"
  options$descriptivePlotCiLevel        <- 0.95

  set.seed(1)
  results <- jaspTools::runAnalysis("AncovaRobust", "debug.csv", options)

  plotName <- results[["results"]][["descriptivesPlotContainer"]][["collection"]][[1]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "ancovarobust-descriptives")
})

# ---- Robust ANCOVA descriptives with missing values -----------------------

test_that("Robust ANCOVA descriptives use only the rows the model uses", {
  # rows 3 (group A) and 6 (group B) have no x and row 10 (group B) has no y;
  # WRS2::ancova drops all three, so the descriptives must use 15 complete rows per group.
  # Expected values computed in base R on those rows: trimmed mean and Winsorized SD with
  # floor(0.2 * 15) = 3 values trimmed or Winsorized at each end, MAD = 1.4826 * median |x - median|.
  dataset <- data.frame(
    y = c(6.4, 8.1, 14, 7.9, 8.6, 15, 8.4, 7.4, 3.9, NA, 7.8, 6.3, 6.5, 5.8, 8.6, 6, 6,
          7.1, 7.2, 7.8, 9.5, 7.9, 8.3, 7.4, 6.5, 5.9, 9.2, 6.2, 8.1, 6.4, 9, 7.7, 7.5),
    x = c(8.9, 11.1, NA, 10.8, 8.8, NA, 11.7, 10.5, 10.9, 9.5, 9.1, 8.3, 10, 7.4, 11.2, 8.5, 7.1,
          10.7, 9.1, 9.3, 13.1, 11.2, 11, 9.9, 8.8, 6.6, 9.5, 8.7, 9.8, 9.8, 10.2, 9.8, 8.1),
    g = factor(c("A", "B", "A", "A", "B", "B", "A", "B", "A", "B", "B", "A", "B", "A", "B", "A", "B",
                 "A", "B", "A", "B", "A", "B", "A", "B", "A", "B", "A", "B", "A", "B", "A", "B"))
  )
  options <- .initAncovaRobustOptions()
  options$dependent      <- "y"
  options$fixedFactors   <- "g"
  options$covariates     <- "x"
  options$robustMethod   <- "trimmedMeans"
  options$trimProportion <- 0.2
  options$descriptivesTable <- TRUE

  set.seed(1)
  results <- jaspTools::runAnalysis("AncovaRobust", dataset, options)

  snapshotTableNode <- results[["results"]][["descriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-ancova-descriptives-use-only-the-rows-the-model-uses")
})
