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
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_correlationTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(1, -0.0736228, "Factor 1", -0.0736228, 1, "Factor 2"))
})

test_that("Factor Characteristics table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Factor 1", 0.211560139237578, 0.215203868463381, 0.211560139237578,
                                      0.215203868463381, 1.48092097466305, 1.50642707924367, "Factor 2",
                                      0.366100386048402, 0.366966592875577, 0.154540246810824, 0.151762724412196,
                                      1.08178172767577, 1.06233907088537))
})

test_that("Additional fit indices table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_fitTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(-32.7898349547043, 1, 0, "0 - 0.065", 0.0303448017639664, 1.20127892716092
                                 ))
})
test_that("Chi-squared Test table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(4.05152653321549, 8, "Model", 0.85244487039262))
})

test_that("Factor Loadings table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list("", "", 0.951432334368898, "contWide", 0.654092561077089, "",
                           0.57413710933047, "contcor1", 1.00020594814694, "", -0.00255707470903843,
                           "contcor2", "", "", 0.953108905280117, "facFifty", "", 0.997800455330077,
                           0.00428892032601724, "contExpon", "", "", 0.998135387367175,
                           "debCollin1", "", "", 0.958751715702742, "debEqual1"))
})

test_that("Residual Matrix table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("contWide", 0.951432334370607, 0.0112373371683486, -0.00454295818756886,
                                      -0.0148706449107472, -0.00519428394442353, -0.125257443372847,
                                      0.020275526281743, "contcor1", 0.0112373371683486, 0.57413710932081,
                                      0.00471350991178054, 0.0263330466494297, -0.0127263359328001,
                                      0.00285880595202862, 0.0382189272536737, "contcor2", -0.00454295818756886,
                                      0.00471350991178077, -0.0025570747054946, -0.0178203074176956,
                                      0.0108200520284527, 0.0172047845713419, -0.0387548561505903,
                                      "facFifty", -0.0148706449107472, 0.0263330466494297, -0.0178203074176956,
                                      0.9531089052801, 0.0141245292541732, -0.00176631106058231, -0.0632960313074266,
                                      "contExpon", -0.00519428394442353, -0.0127263359328001, 0.0108200520284527,
                                      0.0141245292541732, 0.00428892032584216, 0.0201554960330016,
                                      0.00347754876308279, "debCollin1", -0.125257443372847, 0.00285880595202862,
                                      0.0172047845713419, -0.00176631106058231, 0.0201554960330016,
                                      0.998135387367303, 0.00898031463684731, "debEqual1", 0.020275526281743,
                                      0.0382189272536737, -0.0387548561505903, -0.0632960313074266,
                                      0.00347754876308276, 0.00898031463684731, 0.958751715702019
                                 ))
})

test_that("Path Diagram plot matches", {
  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_path"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "path-diagram")
})

test_that("Factor Loadings (Structure Matrix) table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_structureTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list("", "", "contWide", 0.651914307711847, "", "contcor1", 1.00118914256335,
                           "", "contcor2", "", "", "facFifty", "", 0.997852981864278, "contExpon",
                           "", "", "debCollin1", "", "", "debEqual1"))
})

test_that("Missing values works", {
  options <- defaultOptions
  options$variables <- c("contNormal", "contGamma", "contcor1", "debMiss30")
  options$factorCorrelations <- TRUE

  options$naAction <- "pairwise"
  results <- jaspTools::runAnalysis("exploratoryFactorAnalysis", "test.csv", options)
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]][["data"]]
  jaspTools::expect_equal_tables(table, list("Model", 1.42781053334818, 2L, 0.489727939944839), label = "pairwise")

  options$naAction <- "listwise"
  results <- jaspTools::runAnalysis("exploratoryFactorAnalysis", "test.csv", options)
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]][["data"]]
  jaspTools::expect_equal_tables(table, list("Model", 0.491396758561133, 2L, 0.782158104440787), label = "listwise")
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
    results <- runAnalysis("exploratoryFactorAnalysis", "Fear of Statistics.csv", options)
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
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Factor 1", 0.314163998816934, 0.314163998816934, 2.8274759893524,
                                      "Factor 2", 0.449126711506193, 0.13496271268926, 1.21466441420334,
                                      "Factor 3", 0.539738017727469, 0.090611306221276, 0.815501755991485
                                 ))
})

test_that("Chi-squared Test table results match with 3 factors", {

  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(22.5550491736693, 12, "Model", 0.0317499059313278))
})

test_that("Factor Loadings table results match with 3 factors", {

  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.57552287197933, 0.16858001566767, 0.342210768279291, 0.523245992219849,
                                      "x1", 0.308426854688606, "", 0.388394269653172, 0.744772821204661,
                                      "x2", 0.400354070864591, 0.30942956544643, 0.444319828761981,
                                      0.546549851738708, "x3", 0.768508957341882, -0.354895458997614,
                                      -0.106671680536983, 0.272064348239582, "x4", 0.750543052745831,
                                      -0.404369058055611, -0.164016362264787, 0.246269423771613, "x5",
                                      0.763025590432945, -0.326669752718025, "", 0.308644745749135,
                                      "x6", 0.307604731575466, 0.432831609311044, -0.486405923245351,
                                      0.481445404925434, "x7", 0.393821088746758, 0.540664836861347,
                                      -0.269738272928661, 0.479827748357475, "x8", 0.504966416074441,
                                      0.453220919172841, "", 0.539538616482753, "x9"))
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
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Factor 1", 0.237444621938795, 0.238183139137491, 0.237444621938795,
                                      0.238183139137491, 1.42466773163277, 1.42909883482494, "Factor 2",
                                      0.411139518227707, 0.411182023092321, 0.173694896288912, 0.17299888395483,
                                      1.04216937773347, 1.03799330372898))
  footnotes <- sapply(results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]][["footnotes"]], `[[`, "text")
  testthat::expect_true(any(grepl("take the factor correlations into account", footnotes, fixed = TRUE)))
})

test_that("Mardia's Test of Multivariate Normality table results match with poly cor", {

  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_mardiaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(3.0201435883819, 56, 0.706100154506541, 49.8323692083014, "Skewness",
                                      3.0201435883819, 56, 0.635010590136702, 51.78632377773, "Small Sample Skewness",
                                      44.9365639232773, 0.119834882997249, -1.55546702109016, "Kurtosis"
                                 ))
})

# might have to change this once psych is updated on CRAN so the diagonals are replced with MSA values
test_that("Anti-Image Correlation Matrix table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_antiMatrix"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("contcor1", 1, "", "", "", "", "", "contcor2", -0.657984850645737,
                                      1, "", "", "", "", "facFifty", -0.0707897707888168, 0.19971424893446,
                                      1, "", "", "", "facFive", -0.0333887919581817, -0.0581760551284757,
                                      -0.129703921537719, 1, "", "", "contNormal", -0.223870987183178,
                                      0.139339768605635, 0.126683690677884, -0.131651354480395, 1,
                                      "", "debMiss1", 0.17345946187078, -0.0731362735186656, 0.00567413704057278,
                                      0.142797986754177, -0.26988982715786, 1))
})

test_that("Kaiser-Meyer-Olkin Test table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_kmoTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Overall MSA", 0.472338374588124, "contcor1", 0.490151695858873,
                                      "contcor2", 0.49029987989214, "facFifty", 0.473417708976819,
                                      "facFive", 0.515909446356412, "contNormal", 0.364284277677057,
                                      "debMiss1", 0.421070371345991))
})


# variance covariance matrix input
# this test fails because the columnIndexInData function does not play well with jaspTools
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
results <- runAnalysis("exploratoryFactorAnalysis", cdt, options, makeTests = F)

test_that("Factor Characteristics table results match", {
  skip("Skip test because columnIndexInData does not play nice with jaspTools yet")
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]][["data"]]
   jaspTools::expect_equal_tables(table,
                                 list("Factor 1", 0.292468690109419, 0.292468690109419, 2.63221821098477
                                 ))
})

test_that("Chi-squared Test table results match", {
  skip("Skip test because columnIndexInData does not play nice with jaspTools yet")
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(235.832782509408, 27, "Model", 3.1571356942318e-35))
})

test_that("Factor Loadings table results match", {
  skip("Skip test because columnIndexInData does not play nice with jaspTools yet")

  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.558950485489651, 0.687574354770883, "x1", 0.30045377286727,
                                      0.909727530369823, "x2", 0.365159382803395, 0.866658625150644,
                                      "x3", 0.761746187230209, 0.41974274624024, "x4", 0.723809404128654,
                                      0.476099946494923, "x5", 0.768996689601407, 0.408644091382077,
                                      "x6", 0.25910333096785, 0.932865463881365, "x7", 0.339140545375525,
                                      0.884983690482392, "x8", 0.467453266437421, 0.781487443696986,
                                      "x9"))
})

# Bartlett's test with variance-covariance matrix input
# jaspBase:::columnIndexInData() needs the data set loaded in JASP; this stand-in returns the column's
# position in the matrix given to runAnalysis(), which is what JASP returns for a matrix entered in that order
runEfaOnMatrix <- function(covMatrix, options) {
  testthat::with_mocked_bindings(
    jaspTools::runAnalysis("exploratoryFactorAnalysis", covMatrix, options, makeTests = FALSE),
    columnIndexInData = function(name) match(jaspBase::decodeColNames(name), colnames(covMatrix)) - 1L,
    .package = "jaspBase"
  )
}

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
  results <- runEfaOnMatrix(covMatrix, options)
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_bartlettTable"]][["data"]]
  chisq <- -(12 - 1 - (2 * 4 + 5) / 6) * log(0.3125)
  jaspTools::expect_equal_tables(table, list(chisq, 6, pchisq(chisq, 6, lower.tail = FALSE)))
  # as JASP prints them (dp:3): 10.274 and .114; before this fix, which used n = 100 for every sample size, 112.632 and < .001
  expect_identical(sprintf("%.3f", c(table[[1]][["chisq"]], table[[1]][["pval"]])), c("10.274", "0.114"))

  options$sampleSize <- 300
  results <- runEfaOnMatrix(covMatrix, options)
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
  matrixResults <- runEfaOnMatrix(as.data.frame(cov(dataset)), options)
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
  results <- runEfaOnMatrix(covMatrix, options)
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
  results <- runEfaOnMatrix(covMatrix, options)
  bartlettTable <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_bartlettTable"]]
  expect_identical(bartlettTable[["error"]][["errorMessage"]], "Not enough valid cases (2) to run this analysis")
  expect_length(bartlettTable[["data"]], 0L)
})
