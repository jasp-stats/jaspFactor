context("Exploratory Factor Analysis -- Verification project")

# does not test
# - error handling
# - orthogonal rotation

## Testing Questionnaire data
defaultOptions <- list(
  variables = list(),
  sampleSize = 200,
  manualNumberOfFactors = 1,
  factoringMethod = "minimumResidual",
  rotationMethodOrthogonal = "none",
  rotationMethodOblique = "promax",
  loadingsDisplayLimit = 0,
  factorStructure = FALSE,
  factorCorrelations = FALSE,
  fitIndices = FALSE,
  residualMatrix = FALSE,
  pathDiagram = FALSE,
  antiImageCorrelationMatrix = FALSE,
  kaiserMeyerOlkinTest = FALSE,
  bartlettTest = FALSE,
  mardiaTest = FALSE,
  scoreSavedToData = FALSE,
  scoreSavedToDataPrefix = "",
  dataType = "raw",
  rotationMethod = "orthogonal",
  baseDecompositionOn = "correlationMatrix",
  loadingOrder = "variables",
  naAction = "pairwise",
  plotWidth = 480,
  plotHeight = 320
)
options <- defaultOptions
options$rotationMethod <- "orthogonal"
options$rotationMethodOrthogonal <- "varimax"
options$kaiserMeyerOlkinTest <- TRUE
options$bartlettTest <- TRUE
options$variables <- c(paste("Question", 1:9, sep="_0"), paste("Question", 10:23, sep="_"))
options$manualNumberOfFactors <- 4
options$factoringMethod <- "principalAxis"
options$loadingsDisplayLimit <- 0.4
options$rotationMethodOblique <- "oblimin"

set.seed(1)
results <- jaspTools::runAnalysis("exploratoryFactorAnalysis", testthat::test_path("EFA.csv"), options, makeTests = F)


# https://jasp-stats.github.io/jasp-verification-project/factor.html#exploratory-factor-analysis
test_that("Kaiser-Meyer-Olkin test match R, SPSS, SAS, MiniTab", {

  resultTable <- results$results$modelContainer$collection$modelContainer_kmoTable
  jaspTools::expect_snapshot_table(resultTable, "kaiser-meyer-olkin-test-match-r-spss-sas-mini-tab")
})


# https://jasp-stats.github.io/jasp-verification-project/factor.html#exploratory-factor-analysis
test_that("Bartlett's test match R, SPSS, SAS, MiniTab", {

  resultTable <- results$results$modelContainer$collection$modelContainer_bartlettTable
  jaspTools::expect_snapshot_table(resultTable, "bartlett-s-test-match-r-spss-sas-mini-tab")
})

# https://jasp-stats.github.io/jasp-verification-project/factor.html#exploratory-factor-analysis
test_that("Chi-squared Test table results match R, SPSS, SAS, MiniTab", {

  resultTable <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]]
  jaspTools::expect_snapshot_table(resultTable, "chi-squared-test-table-results-match-r-spss-sas-mini-tab")
})



# https://jasp-stats.github.io/jasp-verification-project/factor.html#exploratory-factor-analysis
test_that("Factor Loadings table results match R, SPSS, SAS, MiniTab", {

  resultTable <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]]
  jaspTools::expect_snapshot_table(resultTable, "factor-loadings-table-results-match-r-spss-sas-mini-tab")
})

# https://jasp-stats.github.io/jasp-verification-project/factor.html#exploratory-factor-analysis
test_that("Factor Characteristics table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]]
  jaspTools::expect_snapshot_table(table, "factor-characteristics")
})


options <- defaultOptions
options$factoringMethod <- "minimumResidual"
options$loadingsDisplayLimit <- 0.4
options$factorCorrelations <- TRUE
options$fitIndices <- TRUE
options$pathDiagram <- TRUE
options$factorStructure <- TRUE
options$manualNumberOfFactors <- 2
options$rotationMethodOblique <- "geominQ"
options$rotationMethod <- "oblique"
options$variables <- list("contWide", "contcor1", "contcor2", "facFifty", "contExpon",
                          "debCollin1", "debEqual1")
set.seed(1)
results <- jaspTools::runAnalysis("exploratoryFactorAnalysis", "test.csv", options, makeTests = F)



test_that("Factor Correlations table results match", {

  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_correlationTable"]]
  # The two tested psych and GPArotation versions shift the geominQ
  # solution. Only the rotated fields vary across these packages.
  jaspTools::expect_snapshot_table(table, "factor-correlations",
                                   columns = list("Factor 1" = list(rtol = 1e-5), "Factor 2" = list(rtol = 1e-5)))
})

test_that("Factor Characteristics table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]]
  jaspTools::expect_snapshot_table(table, "factor-characteristics-2",
                                   columns = list("sslR" = list(rtol = 8e-8), "propR" = list(rtol = 8e-8), "cumpR" = list(rtol = 8e-8)))
})

test_that("Additional fit indices table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_fitTable"]]
  jaspTools::expect_snapshot_table(table, "additional-fit-indices")
})

test_that("Chi-squared Test table results match", {

  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]]
  jaspTools::expect_snapshot_table(table, "chi-squared-test")
})

test_that("Factor Loadings table results match", {

  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]]
  jaspTools::expect_snapshot_table(table, "factor-loadings",
                                   columns = list("c1" = list(rtol = 7e-8), "c2" = list(rtol = 7e-8)))
})

test_that("Path Diagram plot matches", {
  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_path"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "path-diagram")
})

test_that("Factor Loadings (Structure Matrix) table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_structureTable"]]
  jaspTools::expect_snapshot_table(table, "factor-loadings-structure-matrix")
})

test_that("Missing values works", {
  options <- defaultOptions
  options$variables <- list("contNormal", "contGamma", "contcor1", "debMiss30")
  options$factorCorrelations <- TRUE

  options$naAction <- "pairwise"
  results <- jaspTools::runAnalysis("exploratoryFactorAnalysis", "test.csv", options)

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "pairwise")

  options$naAction <- "listwise"
  results <- jaspTools::runAnalysis("exploratoryFactorAnalysis", "test.csv", options)

  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "listwise")
})

