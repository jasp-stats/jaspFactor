context("Exploratory Factor Analysis")

# does not test
# - error handling
# - orthogonal rotation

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
options$factoringMethod <- "minimumResidual"
options$loadingsDisplayLimit <- 0.4
options$factorCorrelations <- TRUE
options$fitIndices <- TRUE
options$pathDiagram <- TRUE
options$factorStructure <- TRUE
options$residualMatrix <- TRUE
options$manualNumberOfFactors <- 2
options$rotationMethodOblique <- "geominQ"
options$rotationMethod <- "oblique"
options$loadingOrder <- "variables"
options$variables <- c("contWide", "contcor1", "contcor2", "facFifty", "contExpon",
                          "debCollin1", "debEqual1")
set.seed(1)
results <- jaspTools::runAnalysis("exploratoryFactorAnalysis", "test.csv", options, makeTests = F)

test_that("Loadings table is titled as pattern matrix with an oblique rotation", {
  testthat::expect_identical(results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]][["title"]],
                             "Factor Loadings (Pattern Matrix)")
})

test_that("Factor Correlations table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_correlationTable"]]
  # The two tested psych and GPArotation versions shift the geominQ
  # solution. Only the rotated fields vary across these packages.
  jaspTools::expect_snapshot_table(table, "factor-correlations",
                                   columns = list("Factor 1" = list(rtol = 1e-5), "Factor 2" = list(rtol = 1e-5)))
})

test_that("Factor Characteristics table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]]
  jaspTools::expect_snapshot_table(table, "factor-characteristics",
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

test_that("Residual Matrix table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualTable"]]
  jaspTools::expect_snapshot_table(table, "residual-matrix")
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
  options$variables <- c("contNormal", "contGamma", "contcor1", "debMiss30")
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



options$loadingOrder <- "variables"

test_that("loadingOrder sort the factor loadings table", {

  options <- defaultOptions
  options$manualNumberOfFactors <- 3 # as previously suggested by parallel analysis
  options$rotationMethodOrthogonal <- "varimax"
  options$loadingsDisplayLimit <- 0.2
  options$variables <- paste0("x", 1:9)

  reference <- list(
    size = list(
      0.859092745287366, "", "", 0.246269423771584, "x5", 0.832032514222841,
      "", "", 0.27206434823954, "x4", 0.798985079015342, 0.213747389751454,
      "", 0.308644745749111, "x6", 0.279356098904291, 0.612821903382293,
      "", 0.523245992219826, "x1", "", 0.659769507411633, "", 0.546549851738645,
      "x3", "", 0.493809804203504, "", 0.744772821204617, "x2", "",
      0.414642352102081, 0.521227164426046, 0.539538616482869, "x9",
      "", "", 0.709321543667037, 0.481445404925259, "x7", "", "",
      0.698776373366381, 0.479827748357628, "x8"
    ),
    variables = list(
      0.279356098904291, 0.612821903382293, "", 0.523245992219826, "x1",
      "", 0.493809804203504, "", 0.744772821204617, "x2", "", 0.659769507411633,
      "", 0.546549851738645, "x3", 0.832032514222841, "", "", 0.27206434823954,
      "x4", 0.859092745287366, "", "", 0.246269423771584, "x5", 0.798985079015342,
      0.213747389751454, "", 0.308644745749111, "x6", "", "", 0.709321543667037,
      0.481445404925259, "x7", "", "", 0.698776373366381, 0.479827748357628,
      "x8", "", 0.414642352102081, 0.521227164426046, 0.539538616482869,
      "x9"
    )
  )

  for (loadingOrder in c("size", "variables")) {
    options$loadingOrder <- loadingOrder

    set.seed(123)
    results <- runAnalysis("exploratoryFactorAnalysis", "holzingerswineford.csv", options)

    table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]][["data"]]
    jaspTools::expect_equal_tables(table, reference[[loadingOrder]], label = sprintf("loadingOrder = %s", loadingOrder))
  }

})

test_that("Estimation options do not crash", {
  options <- defaultOptions
  options$variables <- paste0("Q0", 1:9)

  for(factoringMethod in c("minimumResidual",
                           "maximumLikelihood",
                           "principalAxis",
                           "ordinaryLeastSquares",
                           "weightedLeastSquares",
                           "generalizedLeastSquares",
                           "minimumChiSquare",
                           "minimumRank")) {
    options$factoringMethod <- factoringMethod
    results <- runAnalysis("exploratoryFactorAnalysis", testthat::test_path("Fear of Statistics.csv"), options)
    testthat::expect(is.null(results[["results"]][["error"]]),
                     sprintf("Estimation with method '%s' crashes", factoringMethod))
  }
})


# 3 factors as previously suggested by PC-based parallel analysis
options <- defaultOptions
options$manualNumberOfFactors <- 3
options$factoringMethod <- "minimumResidual"
options$loadingsDisplayLimit <- 0.1
options$factorCorrelations <- TRUE
options$rotationMethodOrthogonal <- "none"
options$rotationMethod <- "orthogonal"
options$variables <- paste0("x", 1:9)
set.seed(1)
results <- runAnalysis("exploratoryFactorAnalysis", testthat::test_path("holzingerswineford.csv"), options, makeTests = F)

test_that("Factor Characteristics table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]]
  jaspTools::expect_snapshot_table(table, "factor-characteristics-2")
})

test_that("Chi-squared Test table results match with 3 factors", {

  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]]
  jaspTools::expect_snapshot_table(table, "chi-squared-test-table-results-match-with-3-factors")
})

test_that("Factor Loadings table results match with 3 factors", {

  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]]
  jaspTools::expect_snapshot_table(table, "factor-loadings-table-results-match-with-3-factors")
})

test_that("Factor correlations are not shown with an orthogonal rotation", {
  testthat::expect_identical(results[["status"]], "complete")
  collection <- results[["results"]][["modelContainer"]][["collection"]]
  testthat::expect_length(collection[["modelContainer_loadingsTable"]][["data"]], 9L)
  testthat::expect_null(collection[["modelContainer_correlationTable"]])
  testthat::expect_identical(collection[["modelContainer_loadingsTable"]][["title"]], "Factor Loadings")
  footnotes <- sapply(collection[["modelContainer_eigenTable"]][["footnotes"]], `[[`, "text")
  testthat::expect_false(any(grepl("take the factor correlations into account", unlist(footnotes), fixed = TRUE)))
})

# 2 factors as previously suggested by PC-based parallel analysis
options <- defaultOptions
options$manualNumberOfFactors <- 2
options$loadingsDisplayLimit <- 0.1
options$baseDecompositionOn <- "polychoricTetrachoricCorrelationMatrix"
options$mardiaTest <- TRUE
options$kaiserMeyerOlkinTest <- TRUE
options$antiImageCorrelationMatrix <- TRUE
options$rotationMethod <- "oblique"
options$factoringMethod <- "minimumResidual"
options$variables <- c("contcor1", "contcor2", "facFifty", "facFive","contNormal", "debMiss1")
options$variables.types <- list("scale", "scale", "scale", "ordinal", "scale", "scale")

set.seed(1)
results <- runAnalysis("exploratoryFactorAnalysis", "test.csv", options, makeTests = F)

test_that("Factor Characteristics table results match", {
  snapshotTableNode <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]]
  table <- snapshotTableNode[["data"]]
  # psych 2.6.9 redistributes up to 0.00696% between the two promax
  # factors. The total explained variance agrees to machine precision.
  rotated <- vapply(snapshotTableNode$data, `[[`, numeric(1L), "sslR")
  expect_equal(sum(rotated), 2.466837109366326, tolerance = 1e-8)
  jaspTools::expect_snapshot_table(snapshotTableNode, "factor-characteristics-3",
                                   columns = list(sslR = list(rtol = 8e-5), propR = list(rtol = 8e-5),
                                                  cumpR = list(rtol = 6e-5)))
  footnotes <- sapply(results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]][["footnotes"]], `[[`, "text")
  testthat::expect_true(any(grepl("take the factor correlations into account", footnotes, fixed = TRUE)))
})

test_that("Mardia's Test of Multivariate Normality table results match with poly cor", {

  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_mardiaTable"]]
  jaspTools::expect_snapshot_table(table, "mardia-s-test-of-multivariate-normality-table-results-match-with-poly-cor")
})

# might have to change this once psych is updated on CRAN so the diagonals are replced with MSA values
test_that("Anti-Image Correlation Matrix table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_antiMatrix"]]
  jaspTools::expect_snapshot_table(table, "anti-image-correlation-matrix")
})

test_that("Kaiser-Meyer-Olkin Test table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_kmoTable"]]
  jaspTools::expect_snapshot_table(table, "kaiser-meyer-olkin-test")
})


# variance covariance matrix input
dt <- read.csv(testthat::test_path("holzingerswineford.csv"))
cdt <- as.data.frame(cov(dt[, 7:15]))
options <- list(
  scoreSavedToData = FALSE,
  scoreSavedToDataPrefix = "FA",
  baseDecompositionOn = "correlationMatrix",
  bartlettTest = FALSE,
  dataType = "varianceCovariance",
  factorCorrelations = FALSE,
  loadingOrder = "variables",
  factorStructure = FALSE,
  factoringMethod = "minimumResidual",
  fitIndices = FALSE,
  kaiserMeyerOlkinTest = FALSE,
  loadingsDisplayLimit = 0.1,
  manualNumberOfFactors = 1,
  mardiaTest = FALSE,
  naAction = "pairwise",
  rotationMethodOblique = "promax",
  rotationMethodOrthogonal = "none",
  pathDiagram = FALSE,
  plotHeight = 320,
  plotWidth = 480,
  residualMatrix = FALSE,
  rotationMethod = "orthogonal",
  sampleSize = 200,
  antiImageCorrelationMatrix = FALSE,
  variables = c("x1", "x2", "x3", "x4", "x5", "x6", "x7", "x8", "x9")
)

set.seed(1)
results <- runAnalysisOnMatrix("exploratoryFactorAnalysis", cdt, options)

test_that("Factor Characteristics table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]]
   jaspTools::expect_snapshot_table(table, "factor-characteristics-4")
})

test_that("Chi-squared Test table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]]
  jaspTools::expect_snapshot_table(table, "chi-squared-test-2")
})

test_that("Factor Loadings table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]]
  jaspTools::expect_snapshot_table(table, "factor-loadings-2")
})

# Bartlett's test with variance-covariance matrix input

test_that("Bartlett's test uses the entered sample size with variance-covariance matrix input", {
  # every correlation is 0.5 (standard deviations 1 to 4), so det(R) = 0.5^3 * (1 + 3 * 0.5) = 0.3125;
  # Bartlett (1951): chi2 = -(n - 1 - (2p + 5) / 6) * log(det(R)) with df = p(p - 1) / 2 = 6
  sds <- 1:4
  covMatrix <- as.data.frame(0.5 * outer(sds, sds) + diag(0.5 * sds^2))
  colnames(covMatrix) <- c("x1", "x2", "x3", "x4")
  options <- defaultOptions
  options$variables <- colnames(covMatrix)
  options$dataType <- "varianceCovariance"
  options$bartlettTest <- TRUE
  options$sampleSize <- 12
  results <- runAnalysisOnMatrix("exploratoryFactorAnalysis", covMatrix, options)
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_bartlettTable"]][["data"]]
  chisq <- -(12 - 1 - (2 * 4 + 5) / 6) * log(0.3125)
  jaspTools::expect_equal_tables(table, list(chisq, 6, pchisq(chisq, 6, lower.tail = FALSE)))
  # as JASP prints them (dp:3): 10.274 and .114; before this fix, which used n = 100 for every sample size, 112.632 and < .001
  expect_identical(sprintf("%.3f", c(table[[1]][["chisq"]], table[[1]][["pval"]])), c("10.274", "0.114"))

  options$sampleSize <- 300
  results <- runAnalysisOnMatrix("exploratoryFactorAnalysis", covMatrix, options)
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_bartlettTable"]][["data"]]
  chisq <- -(300 - 1 - (2 * 4 + 5) / 6) * log(0.3125)
  jaspTools::expect_equal_tables(table, list(chisq, 6, pchisq(chisq, 6, lower.tail = FALSE)))
})

test_that("Bartlett's test on raw data equals the test on its covariance matrix with the same sample size", {
  dataset <- data.frame(a = c(2, 4, 3, 7, 5, 6, 9, 8),
                        b = c(1, 3, 2, 5, 6, 4, 8, 9),
                        c = c(5, 3, 4, 2, 6, 1, 3, 2))
  options <- defaultOptions
  options$variables <- c("a", "b", "c")
  options$bartlettTest <- TRUE
  rawResults <- jaspTools::runAnalysis("exploratoryFactorAnalysis", dataset, options, makeTests = FALSE)
  rawTable <- rawResults[["results"]][["modelContainer"]][["collection"]][["modelContainer_bartlettTable"]][["data"]]

  options$dataType <- "varianceCovariance"
  options$sampleSize <- nrow(dataset)
  matrixResults <- runAnalysisOnMatrix("exploratoryFactorAnalysis", as.data.frame(cov(dataset)), options)
  matrixTable <- matrixResults[["results"]][["modelContainer"]][["collection"]][["modelContainer_bartlettTable"]][["data"]]

  # 8 complete rows, p = 3: chi2 = -(8 - 1 - 11 / 6) * log(det(cor(dataset))), df = 3
  chisq <- -(8 - 1 - 11 / 6) * log(det(cor(dataset)))
  jaspTools::expect_equal_tables(rawTable,    list(chisq, 3, pchisq(chisq, 3, lower.tail = FALSE)))
  jaspTools::expect_equal_tables(matrixTable, list(chisq, 3, pchisq(chisq, 3, lower.tail = FALSE)))
})

test_that("Bartlett's test with variance-covariance matrix input gives an error when there are more variables than observations", {
  # 4 variables and a sample size of 3: the same check and message as for raw data (.pcaCheckErrors)
  sds <- 1:4
  covMatrix <- as.data.frame(0.5 * outer(sds, sds) + diag(0.5 * sds^2))
  colnames(covMatrix) <- c("x1", "x2", "x3", "x4")
  options <- defaultOptions
  options$variables <- colnames(covMatrix)
  options$dataType <- "varianceCovariance"
  options$bartlettTest <- TRUE
  options$sampleSize <- 3
  results <- runAnalysisOnMatrix("exploratoryFactorAnalysis", covMatrix, options)
  bartlettTable <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_bartlettTable"]]
  expect_identical(bartlettTable[["error"]][["errorMessage"]], "Data not valid: there are more variables than observations")
  expect_length(bartlettTable[["data"]], 0L)
})

test_that("Bartlett's test with variance-covariance matrix input gives an error with fewer than 3 cases", {
  # 2 variables and a sample size of 2: Bartlett's chi2 = -(2 - 1 - 9 / 6) * log(1 - 0.5^2) would be negative;
  # the same minimum of 3 cases and message as for raw data (.pcaCheckErrors)
  covMatrix <- data.frame(x1 = c(1, 1), x2 = c(1, 4))
  options <- defaultOptions
  options$variables <- colnames(covMatrix)
  options$dataType <- "varianceCovariance"
  options$bartlettTest <- TRUE
  options$sampleSize <- 2
  results <- runAnalysisOnMatrix("exploratoryFactorAnalysis", covMatrix, options)
  bartlettTable <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_bartlettTable"]]
  expect_identical(bartlettTable[["error"]][["errorMessage"]], "Not enough valid cases (2) to run this analysis")
  expect_length(bartlettTable[["data"]], 0L)
})
