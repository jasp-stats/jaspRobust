context("Robust Linear Regression")

# Reference tables captured via jaspTools::makeTestTable on debug.csv with
# set.seed(1). Plot snapshots are created on first run -- inspect manually
# before accepting.

.initRegressionRobustOptions <- function() {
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

# ---- Huber M-estimation --------------------------------------------------

test_that("Robust regression (Huber) coefficient table matches", {
  options <- .initRegressionRobustOptions()
  options$dependent  <- "contNormal"
  options$covariates <- c("contGamma", "contcor1")
  options$factors    <- "facGender"
  options$estimationMethod   <- "huber"
  options$coefficientEstimate <- TRUE
  options$coefficientCi       <- TRUE
  options$coefficientCiLevel  <- 0.95
  options$descriptivesTable   <- TRUE
  options$descriptivesTrimProportion <- 0.2

  set.seed(1)
  results <- jaspTools::runAnalysis("RegressionLinearRobust", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["coefficientTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-regression-huber-coefficient")

  snapshotTableNode <- results[["results"]][["modelSummaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-regression-huber-coefficient-model-summary")

  snapshotTableNode <- results[["results"]][["descriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-regression-huber-coefficient-descriptives")
})

# ---- Bisquare M-estimation -----------------------------------------------

test_that("Robust regression (Bisquare) coefficient table matches", {
  options <- .initRegressionRobustOptions()
  options$dependent  <- "contNormal"
  options$covariates <- "contGamma"
  options$estimationMethod    <- "bisquare"
  options$coefficientEstimate <- TRUE
  options$coefficientCi       <- TRUE
  options$coefficientCiLevel  <- 0.95

  set.seed(1)
  results <- jaspTools::runAnalysis("RegressionLinearRobust", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["coefficientTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-regression-bisquare-coefficient")
})

# ---- MM-estimation -------------------------------------------------------

test_that("Robust regression (MM) coefficient table matches", {
  options <- .initRegressionRobustOptions()
  options$dependent  <- "contNormal"
  options$covariates <- "contGamma"
  options$estimationMethod    <- "mm"
  options$coefficientEstimate <- TRUE
  options$coefficientCi       <- TRUE
  options$coefficientCiLevel  <- 0.99

  set.seed(1)
  results <- jaspTools::runAnalysis("RegressionLinearRobust", "debug.csv", options)

  snapshotTableNode <- results[["results"]][["coefficientTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-regression-mm-coefficient")

  snapshotTableNode <- results[["results"]][["modelSummaryTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-regression-mm-coefficient-model-summary")
})

# ---- Diagnostic plots ----------------------------------------------------

test_that("Robust regression diagnostic plots match", {
  options <- .initRegressionRobustOptions()
  options$dependent  <- "contNormal"
  options$covariates <- "contGamma"
  options$estimationMethod     <- "huber"
  options$residualVsFittedPlot <- TRUE
  options$residualQqPlot       <- TRUE
  options$weightsPlot          <- TRUE

  set.seed(1)
  results <- jaspTools::runAnalysis("RegressionLinearRobust", "debug.csv", options)

  plotName <- results[["results"]][["residualVsFittedPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "regrobust-resvfitted")

  plotName <- results[["results"]][["residualQqPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "regrobust-qq")

  plotName <- results[["results"]][["weightsPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "regrobust-weights")
})

# ---- Descriptives with missing values -------------------------------------

test_that("Robust regression descriptives use only the rows the model uses", {
  # rows 3 and 6 have no x and row 10 has no y; MASS::rlm drops all three,
  # so the descriptives must use the same 30 complete rows.
  # Expected values computed in base R on those 30 rows: trimmed mean and Winsorized SD with
  # floor(0.2 * 30) = 6 values trimmed or Winsorized at each end, MAD = 1.4826 * median |x - median|.
  dataset <- data.frame(
    y = c(6.4, 8.1, 14, 7.9, 8.6, 15, 8.4, 7.4, 3.9, NA, 7.8, 6.3, 6.5, 5.8, 8.6, 6, 6,
          7.1, 7.2, 7.8, 9.5, 7.9, 8.3, 7.4, 6.5, 5.9, 9.2, 6.2, 8.1, 6.4, 9, 7.7, 7.5),
    x = c(8.9, 11.1, NA, 10.8, 8.8, NA, 11.7, 10.5, 10.9, 9.5, 9.1, 8.3, 10, 7.4, 11.2, 8.5, 7.1,
          10.7, 9.1, 9.3, 13.1, 11.2, 11, 9.9, 8.8, 6.6, 9.5, 8.7, 9.8, 9.8, 10.2, 9.8, 8.1)
  )
  options <- .initRegressionRobustOptions()
  options$dependent  <- "y"
  options$covariates <- "x"
  options$descriptivesTable <- TRUE

  set.seed(1)
  results <- jaspTools::runAnalysis("RegressionLinearRobust", dataset, options)

  snapshotTableNode <- results[["results"]][["descriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-regression-descriptives-use-only-the-rows-the-model-uses")
})

test_that("Robust regression descriptives drop rows with a missing factor value", {
  # rows 1, 2 and 4 have no g as well; MASS::rlm drops these 3 and rows 3, 6 and 10, leaving 27 rows.
  # Expected values computed in base R on those 27 rows, as in the test above (floor(0.2 * 27) = 5).
  dataset <- data.frame(
    y = c(6.4, 8.1, 14, 7.9, 8.6, 15, 8.4, 7.4, 3.9, NA, 7.8, 6.3, 6.5, 5.8, 8.6, 6, 6,
          7.1, 7.2, 7.8, 9.5, 7.9, 8.3, 7.4, 6.5, 5.9, 9.2, 6.2, 8.1, 6.4, 9, 7.7, 7.5),
    x = c(8.9, 11.1, NA, 10.8, 8.8, NA, 11.7, 10.5, 10.9, 9.5, 9.1, 8.3, 10, 7.4, 11.2, 8.5, 7.1,
          10.7, 9.1, 9.3, 13.1, 11.2, 11, 9.9, 8.8, 6.6, 9.5, 8.7, 9.8, 9.8, 10.2, 9.8, 8.1),
    g = factor(c(NA, NA, "A", NA, "B", "B", "A", "B", "A", "B", "B", "A", "B", "A", "B", "A", "B",
                 "A", "B", "A", "B", "A", "B", "A", "B", "A", "B", "A", "B", "A", "B", "A", "B"))
  )
  options <- .initRegressionRobustOptions()
  options$dependent  <- "y"
  options$covariates <- "x"
  options$factors    <- "g"
  options$descriptivesTable <- TRUE

  set.seed(1)
  results <- jaspTools::runAnalysis("RegressionLinearRobust", dataset, options)

  snapshotTableNode <- results[["results"]][["descriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "robust-regression-descriptives-drop-rows-with-a-missing-factor-value")
})
