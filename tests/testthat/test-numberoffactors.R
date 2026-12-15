context("Number of Factors/Components")

# NOTE on expected values:
# The parallel analysis tests were moved here from the pre-split EFA/PCA tests.
# There, fa.parallel ran multiple times per analysis (different RNG path) with
# the session seed; here it runs once with setSeed = TRUE. Real-data eigenvalues
# (val1) are unchanged; simulated-data values (val2) and the parallel analysis
# suggestion were regenerated.

defaultOptions <- list(
  variables = list(),
  dataType = "raw",
  sampleSize = 200,
  eigenvalueMethod = "principalComponents",
  parallelAnalysisIterations = 20,
  parallelAnalysisThreshold = "percentile95",
  eigenvalueThreshold = 1,
  correlationMatrix = "pearson",
  parallelAnalysisTable = TRUE,
  mapTable = TRUE,
  screePlot = TRUE,
  screePlotParallelAnalysis = TRUE,
  naAction = "pairwise",
  plotWidth = 480,
  plotHeight = 320,
  setSeed = TRUE,
  seed = 1
)


# PC-based parallel analysis on Pearson correlations
options <- defaultOptions
options$variables <- c("contcor1", "contcor2", "facFifty", "facFive", "contNormal", "debMiss1")

results <- jaspTools::runAnalysis("numberOfFactors", "test.csv", options, makeTests = F)

test_that("Summary table results match (PC-based)", {
  table <- results[["results"]][["nofContainer"]][["collection"]][["nofContainer_summaryTable"]]
  jaspTools::expect_snapshot_table(table, "summary-table-results-match-pc-based")
})

test_that("MAP table results match", {
  table <- results[["results"]][["nofContainer"]][["collection"]][["nofContainer_mapTable"]]
  jaspTools::expect_snapshot_table(table, "map")
})

test_that("Parallel Analysis table stars match the summary count (PC-based, 95th percentile)", {
  container <- results[["results"]][["nofContainer"]][["collection"]]
  table     <- container[["nofContainer_parallelTable"]]
  starred   <- grepl("*", sapply(table[["data"]], `[[`, "col"), fixed = TRUE)
  realEigen <- sapply(table[["data"]], `[[`, "val1")
  simEigen  <- sapply(table[["data"]], `[[`, "val2")
  # the stars must follow from the displayed columns (first-failure rule)
  expected  <- cumprod(realEigen > simEigen) == 1
  testthat::expect_identical(starred, expected)
  testthat::expect_equal(sum(starred), container[["nofContainer_summaryTable"]][["data"]][[1]][["n"]])
  testthat::expect_identical(table[["schema"]][["fields"]][[3]][["title"]], "Simulated data 95th percentile eigenvalues")
})

percentile95Eigen <- sapply(results[["results"]][["nofContainer"]][["collection"]][["nofContainer_parallelTable"]][["data"]],
                            `[[`, "val2")

test_that("Scree plot matches (PC-based)", {
  plotName <- results[["results"]][["nofContainer"]][["collection"]][["nofContainer_screePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "scree-plot-pc")
})

# mean threshold: the simulation does not depend on the threshold, so the simulated means
# equal the values displayed before the threshold option existed; only the stars follow the mean rule
options$parallelAnalysisThreshold <- "mean"
results <- jaspTools::runAnalysis("numberOfFactors", "test.csv", options, makeTests = F)

test_that("Summary table results match (PC-based, mean)", {
  table <- results[["results"]][["nofContainer"]][["collection"]][["nofContainer_summaryTable"]]
  jaspTools::expect_snapshot_table(table, "summary-table-results-match-pc-based-mean")
})

test_that("Parallel Analysis table results match (PC-based, mean)", {
  table <- results[["results"]][["nofContainer"]][["collection"]][["nofContainer_parallelTable"]]
  jaspTools::expect_snapshot_table(table, "parallel-analysis-table-results-match-pc-based-mean")
})

test_that("Default threshold displays the 95th percentile, not the mean", {
  meanEigen <- sapply(results[["results"]][["nofContainer"]][["collection"]][["nofContainer_parallelTable"]][["data"]],
                      `[[`, "val2")
  testthat::expect_false(isTRUE(all.equal(percentile95Eigen, meanEigen)))
})


# FA-based parallel analysis
options <- defaultOptions
options$eigenvalueMethod <- "factors"
options$variables <- c("contcor1", "contcor2", "facFifty", "facFive", "contNormal", "debMiss1")

results <- jaspTools::runAnalysis("numberOfFactors", "test.csv", options, makeTests = F)

test_that("Summary and Parallel Analysis tables use FA basis", {
  summaryData <- results[["results"]][["nofContainer"]][["collection"]][["nofContainer_summaryTable"]][["data"]]
  testthat::expect_length(summaryData, 3L)
  testthat::expect_true(grepl("FA-based", summaryData[[1]][["method"]]))

  parallelData <- results[["results"]][["nofContainer"]][["collection"]][["nofContainer_parallelTable"]][["data"]]
  testthat::expect_length(parallelData, 6L)
  testthat::expect_true(all(grepl("^Factor", sapply(parallelData, `[[`, "col"))))
})

faEigenvalues <- sapply(results[["results"]][["nofContainer"]][["collection"]][["nofContainer_parallelTable"]][["data"]],
                        `[[`, "val1")


# FA-based, simulated data overlay hidden: real data series must stay on the factor eigenvalues
options <- defaultOptions
options$eigenvalueMethod <- "factors"
options$screePlotParallelAnalysis <- FALSE
options$variables <- c("contcor1", "contcor2", "facFifty", "facFive", "contNormal", "debMiss1")

results <- jaspTools::runAnalysis("numberOfFactors", "test.csv", options, makeTests = F)

test_that("Scree plot keeps factor eigenvalues when parallel analysis overlay is hidden (FA-based)", {
  plotName <- results[["results"]][["nofContainer"]][["collection"]][["nofContainer_screePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]

  # Older runners retain the recipe in state. Inspect the realized series.
  if (jaspGraphs::isJaspPlotRecipe(testPlot))
    testPlot <- jaspGraphs::materializeJaspPlotRecipe(testPlot)

  testthat::expect_identical(unique(as.character(testPlot[["data"]][["type"]])), "Data")
  testthat::expect_equal(testPlot[["data"]][["ev"]], faEigenvalues, tolerance = 1e-6)
  testthat::expect_identical(testPlot[["labels"]][["x"]], "Factor")
})


# FA-based on two uncorrelated variables: fa.parallel suggests 0 factors,
# the summary must report 0 and no row may be starred
options <- defaultOptions
options$eigenvalueMethod <- "factors"
options$variables <- c("contNormal", "contGamma")

results <- jaspTools::runAnalysis("numberOfFactors", "test.csv", options, makeTests = F)

test_that("Zero parallel-analysis suggestion is not forced to one", {
  summaryData <- results[["results"]][["nofContainer"]][["collection"]][["nofContainer_summaryTable"]][["data"]]
  testthat::expect_identical(summaryData[[1]][["method"]], "Parallel analysis (FA-based)")
  testthat::expect_equal(summaryData[[1]][["n"]], 0)

  parallelData <- results[["results"]][["nofContainer"]][["collection"]][["nofContainer_parallelTable"]][["data"]]
  testthat::expect_false(any(grepl("*", sapply(parallelData, `[[`, "col"), fixed = TRUE)))
})


# PC-based parallel analysis on polychoric/tetrachoric correlations
options <- defaultOptions
options$variables <- c("contcor1", "contcor2", "facFifty", "facFive", "contNormal", "debMiss1")
options$variables.types <- list("scale", "scale", "scale", "ordinal", "scale", "scale")
options$correlationMatrix <- "polychoricTetrachoric"
options$parallelAnalysisThreshold <- "mean"

results <- jaspTools::runAnalysis("numberOfFactors", "test.csv", options, makeTests = F)

test_that("Parallel Analysis table results match with poly cor (mean)", {
  table <- results[["results"]][["nofContainer"]][["collection"]][["nofContainer_parallelTable"]]
  jaspTools::expect_snapshot_table(table, "parallel-analysis-table-results-match-with-poly-cor-mean")
})


# eigenvalue threshold affects only the summary table
options <- defaultOptions
options$variables <- c("contcor1", "contcor2", "facFifty", "facFive", "contNormal", "debMiss1")
options$eigenvalueThreshold <- 0.8

results <- jaspTools::runAnalysis("numberOfFactors", "test.csv", options, makeTests = F)

test_that("Eigenvalue criterion respects the threshold", {
  table <- results[["results"]][["nofContainer"]][["collection"]][["nofContainer_summaryTable"]]
  jaspTools::expect_snapshot_table(table, "eigenvalue-criterion-respects-the-threshold")
})


# Holzinger-Swineford data (9 variables, 301 cases): MAP suggests 2 components,
# all values equal the reference from EFA.dimensions::MAP (v0.1.9.2)
options <- defaultOptions
options$variables <- c("x1", "x2", "x3", "x4", "x5", "x6", "x7", "x8", "x9")

results <- jaspTools::runAnalysis("numberOfFactors", testthat::test_path("holzingerswineford.csv"), options, makeTests = F)

test_that("MAP results match EFA.dimensions (Holzinger-Swineford)", {
  summaryData <- results[["results"]][["nofContainer"]][["collection"]][["nofContainer_summaryTable"]][["data"]]
  testthat::expect_identical(summaryData[[3]][["method"]], "Velicer's MAP")
  testthat::expect_equal(summaryData[[3]][["n"]], 2)

  snapshotTableNode <- results[["results"]][["nofContainer"]][["collection"]][["nofContainer_mapTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "map-results-match-efa-dimensions-holzinger-swineford")
})


# MAP values must equal psych::vss for 1 or more components; 0 components is added on top
test_that("MAP values match psych::vss", {
  corMatrix <- as.matrix(psych::Thurstone)
  mapValues <- jaspFactor:::.nofMapValues(corMatrix)
  vssMap    <- suppressMessages(psych::vss(corMatrix, n = 8, n.obs = 213, plot = FALSE)$map)

  testthat::expect_equal(mapValues[-1], vssMap, tolerance = 1e-8)
  testthat::expect_equal(jaspFactor:::.nofMapSuggested(mapValues), 3)
})


test_that("Analysis does not crash without variables", {
  options <- defaultOptions
  results <- jaspTools::runAnalysis("numberOfFactors", "test.csv", options)
  testthat::expect_identical(results[["status"]], "complete")
})
