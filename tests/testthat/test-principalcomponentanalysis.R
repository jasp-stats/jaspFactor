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
  scoreSavedToData = FALSE,
  antiImageCorrelationMatrix = FALSE,
  scoreSavedToDataPrefix = "",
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
                      list(0.709068975944499, -0.055882219913321, 0.494098364850579, "contNormal",
                           -0.198414056307147, -0.730807163622534, 0.426552751857732, "contGamma",
                           -0.154267640888903, 0.766942636295035, 0.388000487607395, "debCollin1",
                           0.613519408318389, 0.258607271436745, 0.556716214776696, "contcor1",
                           -0.560112933829558, 0.0519207989938901, 0.683577731988681, "facFifty"
                      ))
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
  cumpR = c(0.178130863397237, 0.307240773641306, 0.435083496248302, 0.5586347996508, 0.665287427145673),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.78130863397237, 1.29109910244068, 1.27842722606996, 1.23551303402498, 1.06652627494873),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.178130863397237, 0.129109910244068, 0.127842722606996, 0.123551303402498, 0.106652627494873),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
),
bentlerT = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpR = c(0.176362329213628, 0.306701827888419, 0.435942348692587, 0.560164422432712, 0.665287427145673),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.76362329213628, 1.30339498674791, 1.29240520804169, 1.24222073740125, 1.05123004712961),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.176362329213628, 0.130339498674791, 0.129240520804169, 0.124222073740125, 0.105123004712961),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
),
equamax = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpR = c(0.177943966331738, 0.307025178367328, 0.434932862895931, 0.558472350619268, 0.665287427145673),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.77943966331738, 1.29081212035591, 1.27907684528603, 1.23539487723337, 1.06815076526405),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.177943966331738, 0.129081212035591, 0.127907684528603, 0.123539487723337, 0.106815076526405),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
),
geominT = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpR = c(0.178687639832766, 0.307214420247241, 0.435421532224479, 0.5589224778356, 0.665287427145673),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.78687639832766, 1.28526780414475, 1.28207111977238, 1.23500945611121, 1.06364949310073),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.178687639832766, 0.128526780414475, 0.128207111977238, 0.123500945611121, 0.106364949310073),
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
  cumpR = c(0.178064285854369, 0.307137970055765, 0.434885165170813, 0.558576880350163, 0.665287427145673),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.78064285854369, 1.29073684201395, 1.27747195115048, 1.2369171517935, 1.0671054679551),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.178064285854369, 0.129073684201395, 0.127747195115048, 0.12369171517935, 0.10671054679551),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
),
simplimax = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpR = c(0.177822872646198, 0.299323092270499, 0.432354157157896, 0.537595782163466, 0.665287427145673),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.77822872646198, 1.215002196243, 1.33031064887398, 1.0524162500557, 1.27691644982206),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.177822872646198, 0.1215002196243, 0.133031064887398, 0.10524162500557, 0.127691644982206),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
),
bentlerQ = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpR = c(0.177611721040015, 0.307729613245261, 0.435814257108571, 0.55976168573319, 0.665287427145673),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.77611721040015, 1.30117892205246, 1.28084643863311, 1.23947428624618, 1.05525741412483),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.177611721040015, 0.130117892205246, 0.128084643863311, 0.123947428624618, 0.105525741412483),
  propU = c(0.179829636044534, 0.136184771684603, 0.127841188909661, 0.120532027969511, 0.100899802537364)
),
biquartimin = data.frame(
  comp = c("Component 1", "Component 2", "Component 3", "Component 4", "Component 5"),
  cumpR = c(0.165656293026656, 0.295948121147313, 0.424225409975406, 0.548280517386076, 0.665287427145673),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.65656293026656, 1.30291828120657, 1.28277288828093, 1.2405510741067, 1.17006909759597),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.165656293026656, 0.130291828120657, 0.128277288828093, 0.12405510741067, 0.117006909759597),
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
  cumpR = c(0.178646368504373, 0.306802725383896, 0.434913805763398, 0.558529138451582, 0.665287427145673),
  cumpU = c(0.179829636044534, 0.316014407729138, 0.443855596638798, 0.564387624608309, 0.665287427145673),
  eigvR = c(1.78646368504373, 1.28156356879523, 1.28111080379502, 1.23615332688184, 1.06758288694091),
  eigvU = c(1.79829636044534, 1.36184771684604, 1.27841188909661, 1.20532027969511, 1.00899802537364),
  propR = c(0.178646368504373, 0.128156356879523, 0.128111080379502, 0.123615332688184, 0.106758288694091),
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
                                 list(-0.167424873032004, 1.09220828001551, "contNormal", 1.46947969487352,
                                      0.188913286087952, "contGamma", -0.412348047289494, 0.853786529139055,
                                      "contcor1", -0.302805178888101, 0.916624916670696, "contcor2"
                                 ))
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
                                 list(0.468967752780233, 0.780069246852258, "contNormal", -0.644079133313335,
                                      0.585162070030343, "contGamma", 0.277117722692202, 0.923205767769888,
                                      "debCollin1", 0.624793529702314, 0.609633045242123, "contcor1",
                                      0.551422298513999, 0.695933448701539, "facFive"))
})


# variance covariance matrix input
dt <- read.csv(testthat::test_path("holzingerswineford.csv"))
cdt <- as.data.frame(cov(dt[, 7:15]))
options <- list(
  scoreSavedToData = FALSE,
  scoreSavedToDataPrefix = "PC",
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
                                 list(0.658301970425138, 0.566638515734381, "x1", 0.389685299082607,
                                      0.848145367678899, "x2", 0.477040613001908, 0.772432253546763,
                                      "x3", 0.765811755326015, 0.413532355404489, "x4", 0.737544154070493,
                                      0.456028620796441, "x5", 0.772162747894139, 0.403764690764573,
                                      "x6", 0.348796474669525, 0.878341019258111, "x7", 0.454247183933516,
                                      0.793659495888471, "x8", 0.590666149791766, 0.651113499490171,
                                      "x9"))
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
