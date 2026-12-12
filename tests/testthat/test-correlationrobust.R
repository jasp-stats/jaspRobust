context("Robust Correlation")

# Reference tables captured via jaspTools::makeTestTable on debug.csv with
# set.seed(1). Plot snapshots are created on first run -- inspect manually
# before accepting.

.initCorrelationRobustOptions <- function() {
  options <- list()
  options$variables           <- list()
  options$correlationMethod   <- "percentageBend"
  options$trimProportion      <- 0.2
  options$alternative         <- "twoSided"
  options$sampleSize          <- FALSE
  options$significanceFlagged <- FALSE
  options$descriptivesTable   <- FALSE
  options$scatterPlot         <- FALSE
  return(options)
}

# ---- Percentage bend, two-sided ------------------------------------------

test_that("Robust correlation (percentage bend, two-sided) main table matches", {
  options <- .initCorrelationRobustOptions()
  options$variables           <- c("contNormal", "contGamma", "contcor1", "contcor2")
  options$correlationMethod   <- "percentageBend"
  options$trimProportion      <- 0.2
  options$alternative         <- "twoSided"
  options$sampleSize          <- TRUE
  options$significanceFlagged <- TRUE
  options$descriptivesTable   <- TRUE

  set.seed(1)
  results <- jaspTools::runAnalysis("CorrelationRobust", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["correlationTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-correlation-percentage-bend-two-sided-main")

  snapshotTableNode <- results[["results"]][["descriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-correlation-percentage-bend-two-sided-main-descriptives")
})

# ---- Winsorized, one-sided greater ---------------------------------------

test_that("Robust correlation (Winsorized, greater) main table matches", {
  options <- .initCorrelationRobustOptions()
  options$variables           <- c("contNormal", "contcor1", "contcor2")
  options$correlationMethod   <- "winsorized"
  options$trimProportion      <- 0.2
  options$alternative         <- "greater"
  options$sampleSize          <- TRUE
  options$significanceFlagged <- TRUE

  set.seed(1)
  results <- jaspTools::runAnalysis("CorrelationRobust", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["correlationTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-correlation-winsorized-greater-main")
})

# ---- Winsorized, one-sided less, custom trim -----------------------------

test_that("Robust correlation (Winsorized, less, trim 0.1) main table matches", {
  options <- .initCorrelationRobustOptions()
  options$variables         <- c("contNormal", "contcor1")
  options$correlationMethod <- "winsorized"
  options$trimProportion    <- 0.1
  options$alternative       <- "less"

  set.seed(1)
  results <- jaspTools::runAnalysis("CorrelationRobust", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["correlationTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-correlation-winsorized-less-trim-0-1-main")
})

# ---- Scatter plots --------------------------------------------------------

test_that("Robust correlation scatter plot matches", {
  options <- .initCorrelationRobustOptions()
  options$variables         <- c("contNormal", "contcor1")
  options$correlationMethod <- "percentageBend"
  options$trimProportion    <- 0.2
  options$alternative       <- "twoSided"
  options$scatterPlot       <- TRUE

  set.seed(1)
  results <- jaspTools::runAnalysis("CorrelationRobust", "debug.csv", options)

  plotName <- results[["results"]][["scatterPlotContainer"]][["collection"]][["scatterPlotContainer_contNormal-contcor1"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "corrobust-scatter-contnormal-contcor1")
})
