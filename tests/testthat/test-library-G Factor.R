context("Library: G Factor")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

libraryExamplePath <- function(filename) {
  path <- testthat::test_path("..", "..", "inst", "examples", filename)
  if (file.exists(path))
    return(path)

  system.file("examples", filename, package = "jaspFactor", mustWork = TRUE)
}

test_that("exploratoryFactorAnalysis (analysis 2) results match", {

  # Load from JASP example file
  jaspFile <- libraryExamplePath("G Factor.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[2]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("exploratoryFactorAnalysis", dataset, opts)

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-eigen")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_fitTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-fit")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-goodness-of-fit")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-loadings")

  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_path"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_path-diagram")

})

test_that("principalComponentAnalysis (analysis 3) results match", {

  # Load from JASP example file
  jaspFile <- libraryExamplePath("G Factor.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[3]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("principalComponentAnalysis", dataset, opts)

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-eigen")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-goodness-of-fit")

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-loadings")

})

