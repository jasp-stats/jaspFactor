context("Library: Mental Ability")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

libraryExamplePath <- function(filename) {
  path <- testthat::test_path("..", "..", "inst", "examples", filename)
  if (file.exists(path))
    return(path)

  system.file("examples", filename, package = "jaspFactor", mustWork = TRUE)
}

test_that("confirmatoryFactorAnalysis results match", {

  # Load from JASP example file
  jaspFile <- libraryExamplePath("Mental Ability.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", dataset, opts)

  snapshotTableNode <- results[["results"]][["estimates"]][["collection"]][["estimates_fc"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "estimates-fc")

  snapshotTableNode <- results[["results"]][["estimates"]][["collection"]][["estimates_fl1"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "estimates-fl1")

  snapshotTableNode <- results[["results"]][["estimates"]][["collection"]][["estimates_fv"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "estimates-fv")

  snapshotTableNode <- results[["results"]][["estimates"]][["collection"]][["estimates_rv"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "estimates-rv")

  snapshotTableNode <- results[["results"]][["maincontainer"]][["collection"]][["maincontainer_cfatab"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, cfaSnapshotName("cfatab"))

  snapshotTableNode <- results[["results"]][["maincontainer"]][["collection"]][["maincontainer_fits"]][["collection"]][["maincontainer_fits_incrits"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fits-incrits")

  snapshotTableNode <- results[["results"]][["maincontainer"]][["collection"]][["maincontainer_fits"]][["collection"]][["maincontainer_fits_indices"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "fits-indices")

  snapshotTableNode <- results[["results"]][["maincontainer"]][["collection"]][["maincontainer_fits"]][["collection"]][["maincontainer_fits_others"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, cfaSnapshotName("fits-others"))

  plotName <- results[["results"]][["plots"]][["collection"]][["plots_pathplot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_model-plot")

})

