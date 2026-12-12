context("Principal Component Analysis")

# does not test
# - error handling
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
  mahalanobisOutlier = FALSE,
  mahalanobisOutlierPValue = 0.001,
  mahalanobisOutlierPlot = FALSE,
  scoreSavedToData = FALSE,
  antiImageCorrelationMatrix = FALSE,
  scoreSavedToDataPrefix = "",
  scoreSavedToDataImputation = "none",
  dataType = "raw",
  rotationMethod = "orthogonal",
  baseDecompositionOn = "correlationMatrix",
  loadingOrder = "variables",
  naAction = "pairwise",
  plotWidth = 480,
  plotHeight = 320
)

# 2 components as previously suggested by eigenvalues above 0.95
options <- defaultOptions
options$variables <- c("contNormal", "contGamma", "debCollin1", "contcor1", "facFifty")
options$manualNumberOfComponents <- 2
options$rotationMethodOrthogonal <- "varimax"
options$pathDiagram <- TRUE
options$residualMatrix <- TRUE

set.seed(1)
results <- jaspTools::runAnalysis("principalComponentAnalysis", "test.csv", options)


test_that("Chi-squared Test table results match", {

  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(56.1723464768203, 1, "Model", 6.63887442169672e-14))
})

test_that("Component Loadings table results match", {

  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                      list(0.709068975944499, -0.055882219913321, 0.505901635149421,
                           0.494098364850579, "contNormal", -0.198414056307147,
                           -0.730807163622534, 0.573447248142268, 0.426552751857732,
                           "contGamma", -0.154267640888903, 0.766942636295035,
                           0.611999512392605, 0.388000487607395, "debCollin1",
                           0.613519408318389, 0.258607271436745, 0.443283785223304,
                           0.556716214776696, "contcor1", -0.560112933829558,
                           0.0519207989938901, 0.316422268011319, 0.683577731988681,
                           "facFifty"))
})

test_that("Rotated components are labelled RC, also with an orthogonal rotation", {
  fields <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]][["schema"]][["fields"]]
  testthat::expect_identical(vapply(fields[2:3], `[[`, "", "title"), c("RC1", "RC2"))
})

test_that("Component Characteristics table results match with varimax rotation", {

  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Component 1", 0.251215603687833, 0.269220893232411, 1.25607801843916,
                                      1.34610446616205, 0.251215603687833, 0.269220893232411, "Component 2",
                                      0.490210889783784, 0.490210889783784, 1.19497643047975, 1.10494998275686,
                                      0.238995286095951, 0.220989996551372))
})

test_that("Residual Matrix table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("contNormal", 0.494098364850579, 0.0406497391363535, 0.142790676592631,
                                      -0.259544102254463, 0.287479555208803, "contGamma", 0.0406497391363535,
                                      0.426552751857732, 0.35944859178909, 0.154167617583788, -0.0297744482768839,
                                      "debCollin1", 0.142790676592631, 0.35944859178909, 0.388000487607394,
                                      -0.0764961170814851, -0.137220517578011, "contcor1", -0.259544102254463,
                                      0.154167617583788, -0.0764961170814851, 0.556716214776696, 0.247688236920046,
                                      "facFifty", 0.287479555208803, -0.0297744482768839, -0.137220517578011,
                                      0.247688236920046, 0.683577731988681))
})

test_that("Path Diagram plot matches", {
  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_path"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "path-diagram")
})

rotationOptions <- list(
  "orthogonal" = c("none", "varimax", "quartimax", "bentlerT", "equamax", "geominT"),
  "oblique"    = c("promax", "oblimin", "simplimax", "bentlerQ", "biquartimin", "cluster", "geominQ")
)

# 5 components as previously suggested by eigenvalues above 1
options <- defaultOptions
options$manualNumberOfComponents <- 5
options$variables <- c("contNormal", "contGamma", "contExpon", "contWide", "contNarrow", "contOutlier", "contcor1", "contcor2", "debMiss1", "debCollin1")
jaspTableToRTable <- function(x) do.call(rbind, lapply(x, do.call, what = cbind.data.frame))

allResults <- list(orthogonal = list(
none = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
),
varimax = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpR = c(0.177837969895818, 0.306520426721584, 0.434926113731913, 0.558690416328051, 0.665287427145672),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.77837969895818, 1.28682456825766, 1.28405687010329, 1.23764302596138, 1.06597010817621),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.177837969895818, 0.128682456825766, 0.128405687010329, 0.123764302596138, 0.106597010817621),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
),
quartimax = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpR = c(0.178130846180646, 0.307240842252424, 0.435083430695601, 0.558634778448756, 0.665287427145672),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.78130846180646, 1.29109996071778, 1.27842588443178, 1.23551347753155, 1.06652648696916),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.178130846180646, 0.129109996071778, 0.127842588443178, 0.123551347753155, 0.106652648696916),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
),
bentlerT = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpR = c(0.176362745952805, 0.306703021931096, 0.435942787974185, 0.560164472818831, 0.665287427145673),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.76362745952805, 1.30340275978291, 1.29239766043089, 1.24221684844647, 1.05122954326841),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.176362745952805, 0.130340275978291, 0.129239766043089, 0.124221684844647, 0.105122954326841),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
),
equamax = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpR = c(0.177944040152155, 0.307025349686837, 0.434932877494347, 0.558472391490633, 0.665287427145672),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.77944040152155, 1.29081309534682, 1.2790752780751, 1.23539513996286, 1.06815035655039),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.177944040152155, 0.129081309534682, 0.12790752780751, 0.123539513996286, 0.106815035655039),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
),
geominT = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpR = c(0.178687612657789, 0.307214478508799, 0.435421480703313, 0.558922501202021, 0.665287427145673),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.78687612657788, 1.28526865851011, 1.28207002194513, 1.23501020498708, 1.06364925943652),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.178687612657789, 0.128526865851011, 0.128207002194513, 0.123501020498708, 0.106364925943653),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
)),
oblique = list(promax = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpR = c(0.178063770620728, 0.307275203914387, 0.435359955027816, 0.559100125555478, 0.665287427145672),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.78063770620728, 1.29211433293659, 1.28084751113428, 1.23740170527663, 1.06187301590194),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.178063770620728, 0.129211433293659, 0.128084751113429, 0.123740170527663, 0.106187301590194),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
),
oblimin = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpR = c(0.178064266699675, 0.307137886148764, 0.434885176920807, 0.55857686847834, 0.665287427145673),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.78064266699675, 1.29073619449089, 1.27747290772043, 1.23691691557533, 1.06710558667333),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.178064266699675, 0.129073619449089, 0.127747290772043, 0.123691691557533, 0.106710558667333),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
),
simplimax = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpR = c(0.180087125491656, 0.316270856776448, 0.444053886518846, 0.564672617070967, 0.665287427145673),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.80087125491656, 1.36183731284792, 1.27783029742398, 1.20618730552121, 1.00614810074705),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.180087125491656, 0.136183731284792, 0.127783029742398, 0.120618730552121, 0.100614810074705),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
),
bentlerQ = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpR = c(0.177610996940724, 0.307728202686817, 0.435813993111486, 0.559761864011058, 0.665287427145672),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.77610996940724, 1.30117205746093, 1.2808579042467, 1.23947870899571, 1.05525563134615),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.177610996940724, 0.130117205746093, 0.12808579042467, 0.123947870899571, 0.105525563134615),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
),
biquartimin = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpR = c(0.165658347265737, 0.295950482281138, 0.424227751195743, 0.548282944067767, 0.665287427145673),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.65658347265737, 1.30292135015401, 1.28277268914605, 1.24055192872025, 1.17004483077905),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.165658347265737, 0.130292135015401, 0.128277268914605, 0.124055192872025, 0.117004483077905),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
),
cluster = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpR = c(0.17852896197966, 0.307610899734307, 0.435233804790158, 0.559076151947334, 0.665287427145672),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.7852896197966, 1.29081937754647, 1.2762290505585, 1.23842347157176, 1.06211275198338),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.17852896197966, 0.129081937754647, 0.12762290505585, 0.123842347157176, 0.106211275198338),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
),
geominQ = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpR = c(0.178646355748931, 0.306802818312487, 0.434913837507828, 0.55852912179754, 0.665287427145672),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.78646355748931, 1.28156462563556, 1.28111019195341, 1.23615284289712, 1.06758305348132),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.178646355748931, 0.128156462563556, 0.128111019195341, 0.123615284289712, 0.106758305348132),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
)))

# uncomment the commented code to update the results
# allResults <- list("orthogonal" = list(), "oblique" = list())

test_that("rotation methods match", {
  for (rotationMethod in names(rotationOptions)) {

    options[["rotationMethod"]] <- rotationMethod
    for (rotation in rotationOptions[[rotationMethod]]) {

      if (rotationMethod == "orthogonal") {
        options[["rotationMethodOrthogonal"]] <- rotation
      } else {
        options[["rotationMethodOblique"]] <- rotation
      }

      set.seed(1)
      results <- runAnalysis("principalComponentAnalysis", "test.csv", options, view = FALSE)

      tb <- jaspTableToRTable(results$results$modelContainer$collection$modelContainer_eigenTable$data)

      # allResults[[rotationMethod]][[rotation]] <- tb
      testthat::expect_equal(object = tb, expected = allResults[[rotationMethod]][[rotation]], label = paste(rotationMethod, "-", rotation))

    }
  }
})

# # more readable than dput
# dputAllResults <- function(x) {
#   addCommas <- function(x) {
#     x[1:(length(x) - 1)] <- paste0(x[1:(length(x) - 1)], ",")
#     x
#   }
#   dputDf <- function(df) {
#     tmp <- sapply(df, function(x) paste(capture.output(dput(x)), collapse = ""))
#     columns <- paste(sprintf("  %s = %s", names(df), addCommas(tmp)), collapse = "\n")
#     sprintf("data.frame(\n%s\n)", columns)
#   }
#
#   tmps <- lapply(seq_along(allResults), function(i) {
#     tmp <- paste(names(allResults[[i]]), "=", sapply(allResults[[i]], dputDf))
#     tmp <- addCommas(tmp)
#     tmp <- paste(tmp, collapse = "\n")
#   })
#
#   string <- sprintf("list(%s = list(%s),\n%s = list(%s))", names(allResults[1]), tmps[[1]], names(allResults[2]), tmps[[2]])
#   cat(string)
#   invisible(string)
#
# }
# dputAllResults(allResults)


# results for PCA based on covariance
options <- defaultOptions
options$variables <- c("contNormal", "contGamma", "contcor1", "contcor2")
options$rotationMethodOrthogonal <- "varimax"
options$baseDecompositionOn <- "covarianceMatrix"
set.seed(1)
results <- runAnalysis("principalComponentAnalysis", "test.csv", options)


test_that("Component Characteristics table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Component 1", 0.445242040210262, 0.445242040210261, 2.44912355022028,
                                      2.44912355022028, 0.445242040210262, 0.445242040210261))
})

test_that("Chi-squared Test table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0, 2, "Model", 68.91351))
})

test_that("Component Loadings table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(-0.167424873032004, 0.0280310881097827, 1.09220828001551,
                                      "contNormal", 1.46947969487352, 2.15937057364557,
                                      0.188913286087952, "contGamma", -0.412348047289494,
                                      0.170030912103459, 0.853786529139055, "contcor1",
                                      -0.302805178888101, 0.0916909763614548, 0.916624916670696,
                                      "contcor2"))
})


# results for PCA based on mixed matrix (poly or tetrachoric)
# 1 component as previously suggested by parallel analysis
options <- defaultOptions
options$variables <- c("contNormal", "contGamma", "debCollin1", "contcor1", "facFive")
options$variables.types <- list("scale", "scale", "scale", "scale", "ordinal")
options$manualNumberOfComponents <- 1
options$rotationMethodOrthogonal <- "varimax"
options$baseDecompositionOn <- "polychoricTetrachoricCorrelationMatrix"
set.seed(1)
results <- jaspTools::runAnalysis("principalComponentAnalysis", "test.csv", options)

test_that("Component Characteristics table results match for mixed based", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Component 1", 0.28119928428077, 0.28119928428077, 1.40599642140385,
                                      1.40599642140385, 0.28119928428077, 0.28119928428077))
})

test_that("Chi-squared Test table results match for mixed based", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(21.3878764890033, 5, "Model", 0.000684141884394517))
})

test_that("Component Loadings table results match for mixed based", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.468967752780233, 0.219930753147742, 0.780069246852258,
                                      "contNormal", -0.644079133313335, 0.414837929969657,
                                      0.585162070030343, "contGamma", 0.277117722692202,
                                      0.076794232230112, 0.923205767769888, "debCollin1",
                                      0.624793529702314, 0.390366954757877, 0.609633045242123,
                                      "contcor1", 0.551422298513999, 0.304066551298461,
                                      0.695933448701539, "facFive"))
})


# variance covariance matrix input
dt <- read.csv(testthat::test_path("holzingerswineford.csv"))
cdt <- as.data.frame(cov(dt[, 7:15]))
options <- list(
  scoreSavedToData = FALSE,
  scoreSavedToDataPrefix = "PC",
  scoreSavedToDataImputation = "none",
  baseDecompositionOn = "correlationMatrix",
  bartlettTest = FALSE,
  componentCorrelations = FALSE,
  componentStructure = FALSE,
  loadingOrder = "variables",
  dataType = "varianceCovariance",
  kaiserMeyerOlkinTest = FALSE,
  loadingsDisplayLimit = 0.1,
  manualNumberOfComponents = 1,
  mardiaTest = FALSE,
  mahalanobisOutlier = FALSE,
  mahalanobisOutlierPValue = 0.001,
  mahalanobisOutlierPlot = FALSE,
  naAction = "pairwise",
  rotationMethodOblique = "promax",
  rotationMethodOrthogonal = "none",
  antiImageCorrelationMatrix = FALSE,
  pathDiagram = FALSE,
  plotHeight = 320,
  plotWidth = 480,
  residualMatrix = FALSE,
  rotationMethod = "orthogonal",
  sampleSize = 200,
  variables = c("x1", "x2", "x3", "x4", "x5", "x6", "x7", "x8", "x9")
)

set.seed(1)
results <- runAnalysisOnMatrix("principalComponentAnalysis", cdt, options)

test_that("Component Characteristics table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("Component 1", 0.357371575715301, 3.2163441814377, 0.357371575715301
                                 ))
})

test_that("Chi-squared Test table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(268.944880177337, 27, "Model", 1.0379031932901e-41))
})

test_that("Component Loadings table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(0.658301970425138, 0.433361484265619, 0.566638515734381,
                                      "x1", 0.389685299082607, 0.151854632321101,
                                      0.848145367678899, "x2", 0.477040613001908,
                                      0.227567746453237, 0.772432253546763, "x3",
                                      0.765811755326015, 0.586467644595511, 0.413532355404489,
                                      "x4", 0.737544154070493, 0.543971379203559,
                                      0.456028620796441, "x5", 0.772162747894139,
                                      0.596235309235427, 0.403764690764573, "x6",
                                      0.348796474669525, 0.121658980741889, 0.878341019258111,
                                      "x7", 0.454247183933516, 0.206340504111529,
                                      0.793659495888471, "x8", 0.590666149791766,
                                      0.348886500509829, 0.651113499490171, "x9"))
})


# Adding scores to the data with the polychoric/tetrachoric correlation matrix (jasp-issues#3859)
options <- defaultOptions
options$baseDecompositionOn <- "polychoricTetrachoricCorrelationMatrix"
options$variables <- c("contcor1", "contcor2", "facFifty", "facFive", "contNormal", "debMiss1")
options$variables.types <- list("scale", "scale", "scale", "ordinal", "scale", "scale")
options$manualNumberOfComponents <- 2
options$scoreSavedToData <- TRUE

test_that("Adding scores to the data works with the polychoric/tetrachoric correlation matrix", {
  for (naAction in c("pairwise", "listwise")) {
    options$naAction <- naAction
    set.seed(1)
    results <- runAnalysis("principalComponentAnalysis", "test.csv", options, makeTests = FALSE)
    expect_identical(results[["status"]], "complete", label = paste("naAction =", naAction))
  }
})

# Nominal variables with more than two categories cannot be used with polychoric correlations (jasp-issues#4335)
options <- defaultOptions
options$baseDecompositionOn <- "polychoricTetrachoricCorrelationMatrix"
options$variables <- c("contcor1", "contcor2", "facFive")
options$variables.types <- list("scale", "scale", "nominal")

test_that("Nominal variables with more than two categories give a clear error with the polychoric/tetrachoric correlation matrix", {
  set.seed(1)
  results <- runAnalysis("principalComponentAnalysis", "test.csv", options, makeTests = FALSE)
  expect_identical(results[["status"]], "complete")
  tableError <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]][["error"]][["errorMessage"]]
  expect_match(tableError, "more than two categories")
})

# psych::mixedCor only allows up to 8 categories if there are several ordinal variables (jasp-issues#4005)
options <- defaultOptions
options$baseDecompositionOn <- "polychoricTetrachoricCorrelationMatrix"
options$variables <- c("contcor1", "facFive", "facFifty")
options$variables.types <- list("scale", "ordinal", "ordinal")

test_that("Ordinal variables with more than 8 categories give a clear error with the polychoric/tetrachoric correlation matrix", {
  set.seed(1)
  results <- runAnalysis("principalComponentAnalysis", "test.csv", options, view = FALSE, makeTests = FALSE)
  expect_identical(results[["status"]], "complete")
  tableError <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]][["error"]][["errorMessage"]]
  expect_match(tableError, "more than 8 categories")
})

# a single ordinal variable with more than 8 categories (and no nominal variables) is fine for psych::mixedCor (psych::principal treats such a variable as continuous)
options$variables <- c("contcor1", "contcor2", "facFifty")
options$variables.types <- list("scale", "scale", "ordinal")

test_that("A single ordinal variable with more than 8 categories can be used with the polychoric/tetrachoric correlation matrix", {
  set.seed(1)
  results <- runAnalysis("principalComponentAnalysis", "test.csv", options, view = FALSE, makeTests = FALSE)
  expect_identical(results[["status"]], "complete")
  fitTable <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]]
  expect_null(fitTable[["error"]])
  expect_gt(length(fitTable[["data"]]), 0)
})

# with a nominal variable psych checks the number of categories of the ordinal variables as well
options$variables <- c("contcor1", "facFifty", "facGender")
options$variables.types <- list("scale", "ordinal", "nominal")

test_that("Ordinal variables with more than 8 categories give a clear error if there is also a nominal variable", {
  set.seed(1)
  results <- runAnalysis("principalComponentAnalysis", "test.csv", options, view = FALSE, makeTests = FALSE)
  expect_identical(results[["status"]], "complete")
  tableError <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_goodnessOfFitTable"]][["error"]][["errorMessage"]]
  expect_match(tableError, "more than 8 categories")
})

# Imputing missing values when computing the scores (jasp-issues#4621)
options <- defaultOptions
options$variables <- c("contcor1", "contcor2", "debMiss1", "contNormal", "contGamma")
options$variables.types <- list("scale", "scale", "scale", "scale", "scale")
options$scoreSavedToData <- TRUE
options$naAction <- "pairwise"

test_that("Imputing missing values for the scores works", {
  for (imputation in c("none", "mean", "median")) {
    options$scoreSavedToDataImputation <- imputation
    set.seed(1)
    results <- runAnalysis("principalComponentAnalysis", "test.csv", options, view = FALSE, makeTests = FALSE)
    expect_identical(results[["status"]], "complete", label = paste("imputation =", imputation))
  }
})

# helper for the tests of the imputation of the scores: the scores of the cases without missing values must not change
expectImputationKeepsScores <- function(model, data, baseDecompositionOn, label) {
  scores <- function(imputation, naAction = "pairwise") {
    jaspFactor:::.pcaAndEfaComputeScores(model, data, list(scoreSavedToDataImputation = imputation, naAction = naAction,
                                                           baseDecompositionOn = baseDecompositionOn))
  }
  incomplete    <- !complete.cases(data)
  noObservation <- rowSums(!is.na(data)) == 0
  without       <- scores("none")

  expect_true(all(is.na(without[incomplete, ])), label = paste(label, "without imputation"))
  expect_identical(scores("mean", naAction = "listwise"), without, label = paste(label, "listwise"))

  for (imputation in c("mean", "median")) {
    imputed <- scores(imputation)
    expect_false(anyNA(imputed[!noObservation, ]), label = paste(label, imputation, "all cases with data get a score"))
    expect_true(all(is.na(imputed[noObservation, ])), label = paste(label, imputation, "case without data"))
    expect_equal(unname(imputed[!incomplete, ]), unname(without[!incomplete, ]), label = paste(label, imputation, "complete cases"))
  }
}

simulateScoreData <- function(ordinal = FALSE) {
  set.seed(1)
  latent   <- matrix(rnorm(200 * 2), ncol = 2)
  loadings <- matrix(c(0.8, 0.7, 0.6, 0, 0, 0,
                       0, 0, 0, 0.7, 0.8, 0.6), nrow = 2, byrow = TRUE)
  data <- as.data.frame(latent %*% loadings %*% diag(c(1, 2, 3, 1, 5, 1)) + matrix(rnorm(200 * 6, sd = 0.6), ncol = 6))
  if (ordinal)
    data[] <- lapply(data, function(x) as.integer(cut(x, quantile(x, 0:5 / 5), include.lowest = TRUE)))
  data[c(3, 10), 1] <- NA
  data[c(10, 40), 4] <- NA
  data[120, ]        <- NA # no observed value at all
  return(data)
}

test_that("The scores of cases without missing values do not change when missing values are imputed (PCA)", {
  data <- simulateScoreData()
  expectImputationKeepsScores(suppressWarnings(psych::principal(data, nfactors = 2, rotate = "promax", scores = TRUE)),
                              data, "correlationMatrix", "correlation matrix")
  expectImputationKeepsScores(suppressWarnings(psych::principal(data, nfactors = 2, rotate = "varimax", covar = TRUE, cor = "cov", scores = TRUE)),
                              data, "covarianceMatrix", "covariance matrix")

  dataOrdinal <- simulateScoreData(ordinal = TRUE)
  expectImputationKeepsScores(suppressWarnings(psych::principal(r = dataOrdinal, nfactors = 2, rotate = "promax", scores = TRUE, cor = "mixed")),
                              dataOrdinal, "polychoricTetrachoricCorrelationMatrix", "polychoric")
})

options <- defaultOptions
options$variables <- paste0("x", 1:9)
options$variables.types <- as.list(rep("scale", 9))
options$mahalanobisOutlier <- TRUE
options$mahalanobisOutlierPlot <- TRUE
options$mahalanobisOutlierPValue <- 0.05

test_that("The Mahalanobis outlier table and plot are made", {
  set.seed(1)
  results <- runAnalysis("principalComponentAnalysis", "holzingerswineford.csv", options, view = FALSE, makeTests = FALSE)
  expect_identical(results[["status"]], "complete")
  container <- results[["results"]][["modelContainer"]][["collection"]]
  expect_null(container[["modelContainer_mahalanobisTable"]][["error"]])
  expect_gt(length(container[["modelContainer_mahalanobisTable"]][["data"]]), 0)
  expect_true(all(vapply(container[["modelContainer_mahalanobisTable"]][["data"]], function(row) row[["p"]] < 0.05, logical(1))))
  expect_false(is.null(container[["modelContainer_mahalanobisPlot"]]))
  expect_null(container[["modelContainer_mahalanobisPlot"]][["error"]])
})

test_that("Median imputation for a PCA based on the covariance matrix centres the data and uses the median of the variable", {
  data   <- simulateScoreData()
  fit    <- suppressWarnings(psych::principal(data, nfactors = 2, rotate = "varimax", covar = TRUE, cor = "cov", scores = TRUE))
  scores <- jaspFactor:::.pcaAndEfaComputeScores(fit, data, list(scoreSavedToDataImputation = "median", naAction = "pairwise",
                                                                  baseDecompositionOn = "covarianceMatrix"))

  dataMedian <- data
  for (i in seq_along(dataMedian)) dataMedian[is.na(dataMedian[[i]]), i] <- median(data[[i]], na.rm = TRUE)
  centred  <- sweep(as.matrix(dataMedian), 2, colMeans(data, na.rm = TRUE)) # the data are only centred, not standardized
  expected <- centred %*% fit[["weights"]]
  expected[rowSums(!is.na(data)) == 0, ] <- NA
  expect_equal(unname(scores), unname(expected))
})

# Structure matrix: equals psych::principal()$Structure (= pattern %*% Phi) for an oblique rotation;
# with an orthogonal rotation the structure and correlation tables are not shown (checkboxes disabled in QML)
hsData <- read.csv(testthat::test_path("holzingerswineford.csv"))
hsVars <- paste0("x", 1:9)

options <- defaultOptions
options$variables                <- hsVars
options$manualNumberOfComponents <- 3
options$rotationMethod           <- "oblique"
options$rotationMethodOblique    <- "oblimin"
options$componentStructure       <- TRUE

set.seed(1)
results <- jaspTools::runAnalysis("principalComponentAnalysis", testthat::test_path("holzingerswineford.csv"), options,
                                  makeTests = FALSE, view = FALSE)

test_that("Structure matrix matches psych::principal (oblique)", {
  structureData <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_structureTable"]][["data"]]
  table         <- t(sapply(structureData, function(row) unlist(row[paste0("c", 1:3)])))

  reference <- suppressWarnings(psych::principal(hsData[, hsVars], nfactors = 3, rotate = "oblimin"))
  testthat::expect_equal(unname(table), unname(unclass(reference$Structure)), tolerance = 1e-6)
  testthat::expect_identical(sapply(structureData, `[[`, "var"), hsVars)
  testthat::expect_identical(results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]][["title"]],
                             "Component Loadings (Pattern Matrix)")
})

test_that("Oblique sums of squared loadings add up to the explained variance and have a footnote", {
  eigenTable <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_eigenTable"]]
  footnotes  <- sapply(eigenTable[["footnotes"]], `[[`, "text")
  testthat::expect_true(any(grepl("take the component correlations into account", footnotes, fixed = TRUE)))

  reference <- suppressWarnings(psych::principal(hsData[, hsVars], nfactors = 3, rotate = "oblimin"))
  testthat::expect_equal(sum(sapply(eigenTable[["data"]], `[[`, "eigvR")), sum(reference$communality), tolerance = 1e-6)
})

options$rotationMethod           <- "orthogonal"
options$rotationMethodOrthogonal <- "varimax"
options$componentCorrelations    <- TRUE

set.seed(1)
results <- jaspTools::runAnalysis("principalComponentAnalysis", testthat::test_path("holzingerswineford.csv"), options,
                                  makeTests = FALSE, view = FALSE)

test_that("Structure matrix and component correlations are not shown with an orthogonal rotation", {
  testthat::expect_identical(results[["status"]], "complete")
  collection <- results[["results"]][["modelContainer"]][["collection"]]
  testthat::expect_length(collection[["modelContainer_loadingsTable"]][["data"]], 9L)
  testthat::expect_null(collection[["modelContainer_structureTable"]])
  testthat::expect_null(collection[["modelContainer_correlationTable"]])
  testthat::expect_identical(collection[["modelContainer_loadingsTable"]][["title"]], "Component Loadings")
  footnotes <- sapply(collection[["modelContainer_eigenTable"]][["footnotes"]], `[[`, "text")
  testthat::expect_false(any(grepl("take the component correlations into account", unlist(footnotes), fixed = TRUE)))
})

# covariance-based oblique PCA: the structure matrix holds covariances, which the footnote states
options$rotationMethod      <- "oblique"
options$baseDecompositionOn <- "covarianceMatrix"

set.seed(1)
results <- jaspTools::runAnalysis("principalComponentAnalysis", testthat::test_path("holzingerswineford.csv"), options,
                                  makeTests = FALSE, view = FALSE)

test_that("Structure matrix based on the covariance matrix has a covariance footnote", {
  testthat::expect_identical(results[["status"]], "complete")
  structureTable <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_structureTable"]]
  testthat::expect_length(structureTable[["data"]], 9L)
  footnotes <- vapply(structureTable[["footnotes"]], `[[`, "", "text")
  testthat::expect_true(any(grepl("covariances between the variables and the components", footnotes, fixed = TRUE)))
})

# one component with an oblique selection: psych does not rotate, so no rotation footnote
options$baseDecompositionOn      <- "correlationMatrix"
options$manualNumberOfComponents <- 1
options$rotationMethodOblique    <- "promax"

set.seed(1)
results <- jaspTools::runAnalysis("principalComponentAnalysis", testthat::test_path("holzingerswineford.csv"), options,
                                  makeTests = FALSE, view = FALSE)

test_that("One component with an oblique selection reports no rotation", {
  testthat::expect_identical(results[["status"]], "complete")
  collection    <- results[["results"]][["modelContainer"]][["collection"]]
  loadingsTable <- collection[["modelContainer_loadingsTable"]]
  testthat::expect_length(loadingsTable[["data"]], 9L)
  structureTable <- collection[["modelContainer_structureTable"]]
  testthat::expect_length(structureTable[["data"]], 9L)
  for (tableFootnotes in list(loadingsTable[["footnotes"]], structureTable[["footnotes"]])) {
    footnotes <- vapply(tableFootnotes, `[[`, "", "text")
    testthat::expect_false(any(grepl("promax", footnotes, fixed = TRUE)))
    testthat::expect_true(any(grepl("only one component", footnotes, fixed = TRUE)))
  }
  # psych does not rotate a single component, so it keeps the PC label
  testthat::expect_identical(loadingsTable[["schema"]][["fields"]][[2]][["title"]], "PC1")
  testthat::expect_identical(structureTable[["schema"]][["fields"]][[2]][["title"]], "PC1")
  eigenFootnotes <- unlist(lapply(collection[["modelContainer_eigenTable"]][["footnotes"]], `[[`, "text"))
  testthat::expect_false(any(grepl("take the component correlations into account", eigenFootnotes, fixed = TRUE)))
})


# no rotation: principal components are labelled PC
options <- defaultOptions
options$variables                <- hsVars
options$manualNumberOfComponents <- 2

set.seed(1)
results <- jaspTools::runAnalysis("principalComponentAnalysis", testthat::test_path("holzingerswineford.csv"), options,
                                  makeTests = FALSE, view = FALSE)

test_that("Unrotated components are labelled PC", {
  testthat::expect_identical(results[["status"]], "complete")
  fields <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_loadingsTable"]][["schema"]][["fields"]]
  testthat::expect_identical(vapply(fields[2:3], `[[`, "", "title"), c("PC1", "PC2"))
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
  results <- runAnalysisOnMatrix("principalComponentAnalysis", covMatrix, options)
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_bartlettTable"]][["data"]]
  chisq <- -(12 - 1 - (2 * 4 + 5) / 6) * log(0.3125)
  jaspTools::expect_equal_tables(table, list(chisq, 6, pchisq(chisq, 6, lower.tail = FALSE)))
  # as JASP prints them (dp:3): 10.274 and .114; before this fix, which used n = 100 for every sample size, 112.632 and < .001
  expect_identical(sprintf("%.3f", c(table[[1]][["chisq"]], table[[1]][["pval"]])), c("10.274", "0.114"))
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
  results <- runAnalysisOnMatrix("principalComponentAnalysis", covMatrix, options)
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
  results <- runAnalysisOnMatrix("principalComponentAnalysis", covMatrix, options)
  bartlettTable <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_bartlettTable"]]
  expect_identical(bartlettTable[["error"]][["errorMessage"]], "Not enough valid cases (2) to run this analysis")
  expect_length(bartlettTable[["data"]], 0L)
})
