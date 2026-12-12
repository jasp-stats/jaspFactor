context("Principal Component Analysis -- Verification project")

# does not test
# - error handling
# - oblique rotation
# - slider

defaultOptions <- list(
  variables = list(),
  sampleSize = 200,
  manualNumberOfComponents = 1,
  rotationMethodOrthogonal = "none",
  rotationMethodOblique = "promax",
  loadingsDisplayLimit = 0,
  componentCorrelations = FALSE,
  componentStructure = FALSE,
  residualMatrix = FALSE,
  pathDiagram = FALSE,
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
## Testing Questionnaire data

# https://jasp-stats.github.io/jasp-verification-project/factor.html
# 4 components as previously suggested by PC-based parallel analysis
options <- defaultOptions
options$PCPrefix <- ""
options$loadingsDisplayLimit <- 0.4
options$rotationMethodOrthogonal <- "varimax"
options$variables <- c(paste("Question", 1:9, sep="_0"), paste("Question", 10:23, sep="_"))
options$manualNumberOfComponents <- 4
options$rotationMethod <- "orthogonal"
options$baseDecompositionOn <- "correlationMatrix"
options$naAction <- "pairwise"

set.seed(1)
results <- jaspTools::runAnalysis("principalComponentAnalysis", "PCA.csv", options)

# https://jasp-stats.github.io/jasp-verification-project/factor.html
test_that("Chi-squared Test table results match R, SPSS, SAS, MiniTab", {
  resultsTable <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]]
  jaspTools::expect_snapshot_table(resultsTable, "chi-squared-test-table-results-match-r-spss-sas-mini-tab")
})


# https://jasp-stats.github.io/jasp-verification-project/factor.html
test_that("Component Loadings table results match R, SPSS, SAS, MiniTab", {
  resultsTable <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]]
  jaspTools::expect_snapshot_table(resultsTable, "component-loadings-table-results-match-r-spss-sas-mini-tab")
})

# https://jasp-stats.github.io/jasp-verification-project/factor.html
#' the values presented here are slightly different from the SPSS, SAS, and Minitab values
#' the reason for this is the optimization that just runs a bit shorter with the psych package we use for JASP
#' adjusting the optimization (define a later breakpoint) results in the SPSS values
test_that("Component Characteristics table results match R, SPSS, SAS, MiniTab", {
  resultsTable <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]]
  jaspTools::expect_snapshot_table(resultsTable, "component-characteristics-table-results-match-r-spss-sas-mini-tab")
})
