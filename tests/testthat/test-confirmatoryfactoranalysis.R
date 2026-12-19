context("Confirmatory Factor Analysis")

# 3-factor run
options <- jaspTools::analysisOptions("confirmatoryFactorAnalysis")
options$group <- ""
options$invarianceTesting <- "configural"
options$packageMimiced <- "lavaan"
options$seType <- "standard"
options$estimator <- "default"
options$standardized <- "none"
options$factors <- list(
  list(indicators = list(value = list("x1", "x2", "x3"), types = rep("scale", 3)), name = "Factor1", title = "Factor 1"),
  list(indicators = list(value = list("x4", "x5", "x6"), types = rep("scale", 3)), name = "Factor2", title = "Factor 2"),
  list(indicators = list(value = list("x7", "x8", "x9"), types = rep("scale", 3)), name = "Factor3", title = "Factor 3")
)
options$modelIdentification <- "factorVariance"
options$naAction <- "listwise"
options$kaiserMeyerOlkinTest <- TRUE
options$bartlettTest <- TRUE

set.seed(1)

results <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", testthat::test_path("holzingerswineford.csv"), options)


test_that("[CFA 3-Factor] Factor Covariances table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_fc"]]
  jaspTools::expect_snapshot_table(table, "cfa-3-factor-factor-covariances")
})

test_that("[CFA 3-Factor] Factor loadings table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_fl1"]]
  jaspTools::expect_snapshot_table(table, "cfa-3-factor-factor-loadings")
})

test_that("[CFA 3-Factor] Factor variances table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_fv"]]
  jaspTools::expect_snapshot_table(table, "cfa-3-factor-factor-variances")
})

test_that("[CFA 3-Factor] Residual variances table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_rv"]]
  jaspTools::expect_snapshot_table(table, "cfa-3-factor-residual-variances")
})

test_that("[CFA 3-Factor] Chi-square test table results match", {
  table <- results[["results"]][["maincontainer"]][["collection"]][["maincontainer_cfatab"]]
  jaspTools::expect_snapshot_table(table, cfaSnapshotName("cfa-3-factor-chi-square-test"))
})

test_that("[CFA 3-Factor] Chi-square table footnote reports estimator and test info", {
  footnote <- results[["results"]][["maincontainer"]][["collection"]][["maincontainer_cfatab"]][["footnotes"]][[1]][["text"]]
  testthat::expect_match(footnote, "estimator")
  testthat::expect_match(footnote, "test statistic")
  testthat::expect_match(footnote, "standard error method")
})

test_that("Kaiser-Meyer-Olkin (KMO) test table results match", {
  table <- results[["results"]][["maincontainer"]][["collection"]][["maincontainer_kmo"]]
  jaspTools::expect_snapshot_table(table, "kaiser-meyer-olkin-kmo-test")
})

test_that("Bartlett's test of sphericity table results match", {
  table <- results[["results"]][["maincontainer"]][["collection"]][["maincontainer_bartlett"]]
  jaspTools::expect_snapshot_table(table, "bartlett-s-test-of-sphericity")
})


# Second-order factor
options <- jaspTools::analysisOptions("confirmatoryFactorAnalysis")
options$secondOrder <- list("Factor 1", "Factor 2", "Factor 3")
options$group <- ""
options$invarianceTesting <- "configural"
options$packageMimiced <- "lavaan"
options$seType <- "standard"
options$estimator <- "default"
options$standardized <- "none"
options$factors <- list(
  list(indicators = list(value = list("x1", "x2", "x3"), types = rep("scale", 3)), name = "Factor1", title = "Factor 1"),
  list(indicators = list(value = list("x4", "x5", "x6"), types = rep("scale", 3)), name = "Factor2", title = "Factor 2"),
  list(indicators = list(value = list("x7", "x8", "x9"), types = rep("scale", 3)), name = "Factor3", title = "Factor 3")
)
options$modelIdentification <- "factorVariance"
options$naAction <- "listwise"
set.seed(1)
results <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", testthat::test_path("holzingerswineford.csv"), options)


test_that("[CFA Second order] Factor loadings table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_fl1"]]
  jaspTools::expect_snapshot_table(table, "cfa-second-order-factor-loadings")
})

test_that("[CFA Second order] Second-order factor loadings table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_fl2"]]
  jaspTools::expect_snapshot_table(table, "cfa-second-order-second-order-factor-loadings")
})

test_that("[CFA Second order] Factor variances table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_fv"]]
  jaspTools::expect_snapshot_table(table, "cfa-second-order-factor-variances")
})

test_that("[CFA Second order] Residual variances table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_rv"]]
  jaspTools::expect_snapshot_table(table, "cfa-second-order-residual-variances")
})

test_that("[CFA Second order] Chi-square test table results match", {
  table <- results[["results"]][["maincontainer"]][["collection"]][["maincontainer_cfatab"]]
  jaspTools::expect_snapshot_table(table, cfaSnapshotName("cfa-second-order-chi-square-test"))
})


# factor loadings with bootstrapping are correct
options <- jaspTools::analysisOptions("confirmatoryFactorAnalysis")
options$group <- ""
options$invarianceTesting <- "configural"
options$packageMimiced <- "lavaan"
options$seType <- "bootstrap"
options$bootstrapSamples <- 100
options$estimator <- "default"
options$standardized <- "none"
options$factors <- list(
  list(indicators = list(value = list("x1", "x2", "x3"), types = rep("scale", 3)), name = "Factor1", title = "Factor 1"),
  list(indicators = list(value = list("x4", "x5", "x6"), types = rep("scale", 3)), name = "Factor2", title = "Factor 2"),
  list(indicators = list(value = list("x7", "x8", "x9"), types = rep("scale", 3)), name = "Factor3", title = "Factor 3")
)
options$modelIdentification <- "factorVariance"
options$naAction <- "listwise"
set.seed(1)
results <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", testthat::test_path("holzingerswineford.csv"), options, makeTests = F)

test_that("Factor loadings table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_fl1"]]
  jaspTools::expect_snapshot_table(table, "factor-loadings")
})



options <- jaspTools::analysisOptions("confirmatoryFactorAnalysis")
options$group <- "school"
options$invarianceTesting <- "configural"
options$packageMimiced <- "lavaan"
options$seType <- "standard"
options$estimator <- "default"
options$standardized <- "none"
options$factors <- list(
  list(indicators = list(value = list("x1", "x2", "x3"), types = rep("scale", 3)), name = "Factor1", title = "visual"),
  list(indicators = list(value = list("x4", "x5", "x6"), types = rep("scale", 3)), name = "Factor2", title = "textual"),
  list(indicators = list(value = list("x7", "x8", "x9"), types = rep("scale", 3)), name = "Factor3", title = "speed")
)
options$modelIdentification <- "effectsCoding"
options$residualsCovarying <-  list(c("x7", "x8"))
options$naAction <- "listwise"
options$secondOrder <- list("visual", "textual", "speed")
set.seed(1)
results <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", testthat::test_path("holzingerswineford.csv"), options)


test_that("Factor loadings table results match for multiple groups and effects coding", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_fl1"]]
  jaspTools::expect_snapshot_table(table, "factor-loadings-table-results-match-for-multiple-groups-and-effects-coding")
})

test_that("Second-order factor loadings table results match for multiple groups and effects coding", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_fl2"]]
  jaspTools::expect_snapshot_table(table, "second-order-factor-loadings-table-for-multiple-groups-and-effects-coding")
})

test_that("Factor variances table results match for multiple groups and effects coding", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_fv"]]
  jaspTools::expect_snapshot_table(table, "factor-variances-table-results-match-for-multiple-groups-and-effects-coding")
})

test_that("Residual covariances table results match for multiple groups and effects coding", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_rc"]]
  jaspTools::expect_snapshot_table(table, "residual-covariances-table-results-match-for-multiple-groups-and-effects-coding")
})


test_that("Residual variances table results match for multiple groups and effects coding", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_rv"]]
  jaspTools::expect_snapshot_table(table, "residual-variances-table-results-match-for-multiple-groups-and-effects-coding")
})

test_that("Chi-square test table results match for multiple groups and effects coding", {
  table <- results[["results"]][["maincontainer"]][["collection"]][["maincontainer_cfatab"]]
  jaspTools::expect_snapshot_table(table, cfaSnapshotName("chi-square-test-table-results-match-for-multiple-groups-and-effects-coding"))
})



options <- jaspTools::analysisOptions("confirmatoryFactorAnalysis")
options$packageMimiced <- "lavaan"
options$seType <- "robust"
options$estimator <- "default"
options$factors <- list(
  list(indicators = list(value = list("V1", "V2", "V3", "V4"), types = c("ordinal", rep("scale", 3))), name = "Factor1", title = "Factor 1"),
  list(indicators = list(value = list("V5", "V6", "V7", "V8"), types = c("ordinal", "scale", "scale", "ordinal")), name = "Factor2", title = "Factor 2")
)
options$modelIdentification <- "factorVariance"
options$naAction <- "pairwise"
options$thresholds <- TRUE
options$group <- "gender"
options$fitMeasures <- TRUE
options$heterotraitMonotraitRatio <- TRUE
dt <- read.csv("cavalini_group.csv")
dt[, c("V1", "V5", "V8")] <- lapply(dt[, c("V1", "V5", "V8")], ordered)

set.seed(1)
results <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", dt, options)


test_that("Thresholds table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_Thresholds"]]
  jaspTools::expect_snapshot_table(table, cfaSnapshotName("thresholds"))
})

# On macOS with lavaan 0.7 the scaled model chi-square moved by
# 1.91e-5. Check the derived TLI, RMSEA and close-fit p-value against
# the actual chi-square before allowing for that platform difference.
test_that("Ordinal fit indices agree with the scaled test statistics", {
  output <- results$results$maincontainer$collection
  tests <- output$maincontainer_cfatab$data
  baseline <- tests[[1]]
  fitted <- tests[[2]]
  indices <- output$maincontainer_fits$collection
  tli <- 1 - (fitted$chisq / fitted$df - 1) / (baseline$chisq / baseline$df - 1)
  groups <- length(unique(dt$gender))
  effectiveN <- nrow(dt) - groups
  rmsea <- sqrt((fitted$chisq / fitted$df - 1) * groups / effectiveN)
  closeFit <- pchisq(fitted$chisq, fitted$df, ncp = .05^2 * fitted$df * effectiveN / groups,
                     lower.tail = FALSE)
  other <- indices$maincontainer_fits_others$data
  expect_equal(indices$maincontainer_fits_indices$data[[2]]$value, tli, tolerance = 1e-12)
  expect_equal(other[[1]]$value, rmsea, tolerance = 1e-12)
  expect_lt(abs(other[[4]]$value - closeFit), 1e-13)
})

test_that("Fit indices table results match", {
  table <- results[["results"]][["maincontainer"]][["collection"]][["maincontainer_fits"]][["collection"]][["maincontainer_fits_indices"]]
  precision <- if (utils::packageVersion("lavaan") >= "0.7-0") list(rtol = 4e-8) else list(rtol = 2e-8)
  jaspTools::expect_snapshot_table(table, cfaSnapshotName("fit-indices"), columns = list(value = precision))
})

test_that("Other fit measures table results match", {
  table <- results[["results"]][["maincontainer"]][["collection"]][["maincontainer_fits"]][["collection"]][["maincontainer_fits_others"]]
  precision <- if (utils::packageVersion("lavaan") >= "0.7-0") list(rtol = 1.5e-7, atol = 3e-12) else list(rtol = 5e-8)
  jaspTools::expect_snapshot_table(table, cfaSnapshotName("other-fit-measures"), columns = list(value = precision))
})

test_that("Chi-square test table results match", {
  table <- results[["results"]][["maincontainer"]][["collection"]][["maincontainer_cfatab"]]
  precision <- if (utils::packageVersion("lavaan") >= "0.7-0") list(rtol = 1.3e-7) else list(rtol = 5e-8)
  jaspTools::expect_snapshot_table(table, cfaSnapshotName("chi-square-test"), columns = list(chisq = precision))
})

# htmt must use polychoric correlations for the ordinal indicators, see jasp-issues #4434
test_that("Heterotrait-monotrait ratio table results match for ordinal data", {
  table <- results[["results"]][["resHtmtTable"]]
  jaspTools::expect_snapshot_table(table, "heterotrait-monotrait-ratio-table-results-match-for-ordinal-data",
                                   columns = list("Factor 1" = list(rtol = 5e-8)))
})


# scalar invariance with ordinal data: thresholds must be constrained (equal) across groups
options <- jaspTools::analysisOptions("confirmatoryFactorAnalysis")
options$packageMimiced <- "lavaan"
options$seType <- "robust"
options$estimator <- "default"
options$factors <- list(
  list(indicators = list(value = list("V1", "V2", "V3", "V4"), types = c("ordinal", rep("scale", 3))), name = "Factor1", title = "Factor 1"),
  list(indicators = list(value = list("V5", "V6", "V7", "V8"), types = c("ordinal", "scale", "scale", "ordinal")), name = "Factor2", title = "Factor 2")
)
options$modelIdentification <- "factorVariance"
options$naAction <- "pairwise"
options$thresholds <- TRUE
options$group <- "gender"
options$invarianceTesting <- "scalar"
dt <- read.csv("cavalini_group.csv")
dt[, c("V1", "V5", "V8")] <- lapply(dt[, c("V1", "V5", "V8")], ordered)

set.seed(1)
results <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", dt, options)

test_that("Scalar invariance constrains thresholds across groups for ordinal data", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_Thresholds"]]
  jaspTools::expect_snapshot_table(table, cfaSnapshotName("scalar-invariance-constrains-thresholds-across-groups-for-ordinal-data"))
})


# additional output test
options <- jaspTools::analysisOptions("confirmatoryFactorAnalysis")
options$group <- "sex"
options$invarianceTesting <- "metric"
options$packageMimiced <- "lavaan"
options$seType <- "standard"
options$estimator <- "default"
options$standardized <- "none"
options$factors <- list(
  list(indicators = list(value = list("x1", "x2", "x3"), types = rep("scale", 3)), name = "f1", title = "Factor 1"),
  list(indicators = list(value = list("x4", "x5", "x6"), types = rep("scale", 3)), name = "f2", title = "Factor 2"),
  list(indicators = list(value = list("x7", "x8", "x9"), types = rep("scale", 3)), name = "f3", title = "Factor 3")
)
options$secondOrder <- list("Factor 1", "Factor 2", "Factor 3")
options$modelIdentification <- "factorVariance"
options$naAction <- "listwise"
options$averageVarianceExtracted <- TRUE
options$heterotraitMonotraitRatio <- TRUE
options$reliability <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", testthat::test_path("holzingerswineford.csv"), options, makeTests = F)

test_that("Average variance extracted table results match", {
  table <- results[["results"]][["resAveTable"]]
  jaspTools::expect_snapshot_table(table, "average-variance-extracted")
})

test_that("Heterotrait-monotrait ratio table results match", {
  table <- results[["results"]][["resHtmtTable"]]
  jaspTools::expect_snapshot_table(table, "heterotrait-monotrait-ratio")
})

test_that("Reliability table results match", {
  table <- results[["results"]][["resRelTable"]]
  jaspTools::expect_snapshot_table(table, "reliability")
})


# reliability of a single group second-order model
options <- jaspTools::analysisOptions("confirmatoryFactorAnalysis")
options$packageMimiced <- "lavaan"
options$seType <- "standard"
options$estimator <- "default"
options$standardized <- "none"
options$factors <- list(
  list(indicators = list(value = list("x1", "x2", "x3"), types = rep("scale", 3)), name = "f1", title = "Factor 1"),
  list(indicators = list(value = list("x4", "x5", "x6"), types = rep("scale", 3)), name = "f2", title = "Factor 2"),
  list(indicators = list(value = list("x7", "x8", "x9"), types = rep("scale", 3)), name = "f3", title = "Factor 3")
)
options$secondOrder <- list("Factor 1", "Factor 2", "Factor 3")
options$modelIdentification <- "factorVariance"
options$naAction <- "listwise"
options$reliability <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", testthat::test_path("holzingerswineford.csv"), options, makeTests = F)

test_that("Reliability table results match for a single group second-order model", {
  table <- results[["results"]][["resRelTable"]]
  jaspTools::expect_snapshot_table(table, "reliability-table-results-match-for-a-single-group-second-order-model")
})


# reliability of ordinal items: the Holzinger-Swineford items cut into four ordered categories
# semTools 0.5-8 cannot compute the reliability of ordinal items (fixed in 0.5-9)
hsOrdinal <- read.csv(testthat::test_path("holzingerswineford.csv"))
ordinalItems <- paste0("x", 1:9)
hsOrdinal[ordinalItems] <- lapply(hsOrdinal[ordinalItems], function(x)
  cut(x, stats::quantile(x, 0:4 / 4), include.lowest = TRUE, labels = FALSE, ordered_result = TRUE))

options <- jaspTools::analysisOptions("confirmatoryFactorAnalysis")
options$packageMimiced <- "lavaan"
options$seType <- "standard"
options$estimator <- "default"
options$factors <- list(
  list(indicators = list(value = list("x1", "x2", "x3"), types = rep("ordinal", 3)), name = "f1", title = "Factor 1"),
  list(indicators = list(value = list("x4", "x5", "x6"), types = rep("ordinal", 3)), name = "f2", title = "Factor 2"),
  list(indicators = list(value = list("x7", "x8", "x9"), types = rep("ordinal", 3)), name = "f3", title = "Factor 3")
)
options$modelIdentification <- "factorVariance"
options$naAction <- "pairwise"
options$reliability <- TRUE
set.seed(1)
results <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", hsOrdinal, options, makeTests = F)

test_that("Reliability table results match for ordinal items", {
  skip_if(packageVersion("semTools") == "0.5.8", "semTools 0.5-8 cannot compute the reliability of ordinal items")
  snapshotTableNode <- results[["results"]][["resRelTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "reliability-table-results-match-for-ordinal-items")
})

options$group <- "sex"
set.seed(1)
results <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", hsOrdinal, options, makeTests = F)

test_that("Reliability table results match for ordinal items in multiple groups", {
  skip_if(packageVersion("semTools") == "0.5.8", "semTools 0.5-8 cannot compute the reliability of ordinal items")
  snapshotTableNode <- results[["results"]][["resRelTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "reliability-table-results-match-for-ordinal-items-in-multiple-groups",
                                   columns = list(rel = list(rtol = 2.5e-8)))
})


# a factor with a single indicator has no reliability of its own, its item stays in the total
# (the analysis refuses such factors, so the coefficients are computed directly)
test_that("Reliability coefficients give NA for a single-indicator factor", {
  dt  <- read.csv(testthat::test_path("holzingerswineford.csv"))
  fit <- lavaan::cfa("f1 =~ x1 + x2 + x3\nf2 =~ x4 + x5 + x6\nf3 =~ x7", data = dt, std.lv = TRUE)
  rel <- jaspFactor:::.cfaReliabilityCoefficients(fit, c("f1", "f2", "f3"))
  expect_equal(colnames(rel[["omega"]]), c("f1", "f2", "f3", "total"))
  expect_true(is.na(rel[["omega"]][1, "f3"]))
  expect_true(is.na(rel[["alpha"]][1, "f3"]))
  expect_equal(unname(rel[["omega"]][1, ]), c(0.612740419333928, 0.884740548042782, NA, 0.868649176557865),
               tolerance = 1e-6)
  expect_equal(unname(rel[["alpha"]][1, ]), c(0.626117131884981, 0.882706912875796, NA, 0.722946933580901),
               tolerance = 1e-6)
})


# structural invariance test
options <- jaspTools::analysisOptions("confirmatoryFactorAnalysis")
options$group <- "sex"
options$invarianceTesting <- "structural"

options$factors <- list(
  list(indicators = list(value = list("x1", "x2", "x3"), types = rep("scale", 3)), name = "f1", title = "Factor 1"),
  list(indicators = list(value = list("x4", "x5", "x6"), types = rep("scale", 3)), name = "f2", title = "Factor 2"),
  list(indicators = list(value = list("x7", "x8", "x9"), types = rep("scale", 3)), name = "f3", title = "Factor 3")
)
options$modelIdentification <- "markerVariable"
set.seed(1)
results <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", "holzingerswineford.csv", options)

test_that("Factor Covariances table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_fc"]]
  jaspTools::expect_snapshot_table(table, "factor-covariances")
})

test_that("Factor variances table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_fv"]]
  jaspTools::expect_snapshot_table(table, "factor-variances")
})


# fix manifest intercepts tests
options <- jaspTools::analysisOptions("confirmatoryFactorAnalysis")
options$group <- "sex"
options$meanStructure <- TRUE
options$meanStructureInterceptFixedToZero <- "manifest"

options$factors <- list(
  list(indicators = list(value = list("x1", "x2", "x3"), types = rep("scale", 3)), name = "f1", title = "Factor 1"),
  list(indicators = list(value = list("x4", "x5", "x6"), types = rep("scale", 3)), name = "f2", title = "Factor 2"),
  list(indicators = list(value = list("x7", "x8", "x9"), types = rep("scale", 3)), name = "f3", title = "Factor 3")
)
options$modelIdentification <- "markerVariable"
set.seed(1)
results <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", "holzingerswineford.csv", options)

test_that("Intercepts table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_Intercepts"]]
  jaspTools::expect_snapshot_table(table, "intercepts")
})

test_that("Factor Intercepts table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_Factor Intercepts"]]
  jaspTools::expect_snapshot_table(table, "factor-intercepts")
})


options$meanStructureInterceptFixedToZero <- "meanManifest"
set.seed(1)
results <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", "holzingerswineford.csv", options)

test_that("Factor Intercepts table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_Factor Intercepts"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(4.17946249998224, 7.33554341971368, 5.75750295984796, 1, "Factor 1",
                                      8.61755111714047e-13, 0.805137478195059, 7.15095634692725, 2.67401208793776,
                                      3.38257423864503, 3.02829316329139, 1, "Factor 2", 0, 0.180758972179162,
                                      16.7532107910519, 3.61178718674901, 5.85505485314677, 4.73342101994789,
                                      1, "Factor 3", 2.22044604925031e-16, 0.572272675440052, 8.27126861562646,
                                      5.00292685139523, 6.98910505353057, 5.9960159524629, 2, "Factor 1",
                                      0, 0.506687423289933, 11.833757217676, 2.93332374830556, 3.59818720167768,
                                      3.26575547499162, 2, "Factor 2", 0, 0.169611140463926, 19.2543689409729,
                                      2.91399967225576, 5.16301951397701, 4.03850959311639, 2, "Factor 3",
                                      1.9373391779709e-12, 0.573740094068369, 7.03891820506995))
})

test_that("Intercepts table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_Intercepts"]]
  jaspTools::expect_snapshot_table(table, "intercepts-2")
})


# covariance matrix input
# this test fails because columnIndexInData does not play nice with jaspTools
# 3-factor run
options <- jaspTools::analysisOptions("confirmatoryFactorAnalysis")
options$group <- ""
options$invarianceTesting <- "configural"
options$packageMimiced <- "lavaan"
options$seType <- "standard"
options$estimator <- "default"
options$standardized <- "none"
options$factors <- list(
  list(indicators = list(value = list("x1", "x2", "x3"), types = rep("scale", 3)), name = "Factor1", title = "Factor 1"),
  list(indicators = list(value = list("x4", "x5", "x6"), types = rep("scale", 3)), name = "Factor2", title = "Factor 2"),
  list(indicators = list(value = list("x7", "x8", "x9"), types = rep("scale", 3)), name = "Factor3", title = "Factor 3")
)
options$modelIdentification <- "factorVariance"
options$naAction <- "listwise"
options$dataType <- "varianceCovariance"
options$sampleSize <- 300

dt <- read.csv(testthat::test_path("holzingerswineford.csv"))
covMatrix <- cov(dt[, c("x1", "x2", "x3", "x4", "x5", "x6", "x7", "x8", "x9")])
covMatrix <- as.data.frame(covMatrix)

set.seed(1)
results <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", covMatrix, options, makeTests = F)


test_that("Chi-square test table results match", {
  skip("Skip test because columnIndexInData does not play nice with jaspTools yet")

  table <- results[["results"]][["maincontainer"]][["collection"]][["maincontainer_cfatab"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list(915.798926205035, 36, "Baseline model", "", 85.0221147234242,
                                      24, "Factor model", 9.45493439097334e-09))
})


# factor loadings with bootstrapping, standardization
options <- jaspTools::analysisOptions("confirmatoryFactorAnalysis")
options$group <- ""
options$invarianceTesting <- "configural"
options$packageMimiced <- "lavaan"
options$seType <- "bootstrap"
options$bootstrapSamples <- 100
options$estimator <- "default"
options$standardized <- "all"
options$factors <- list(
  list(indicators = list(value = list("x1", "x2", "x3"), types = rep("scale", 3)), name = "Factor1", title = "Factor 1"),
  list(indicators = list(value = list("x4", "x5", "x6"), types = rep("scale", 3)), name = "Factor2", title = "Factor 2"),
  list(indicators = list(value = list("x7", "x8", "x9"), types = rep("scale", 3)), name = "Factor3", title = "Factor 3")
)
options$modelIdentification <- "factorVariance"
options$naAction <- "listwise"
set.seed(1)
results <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", testthat::test_path("holzingerswineford.csv"), options, makeTests = F)


test_that("Factor Covariances table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_fc"]]
  jaspTools::expect_snapshot_table(table, "factor-covariances-2")
})

test_that("Factor loadings table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_fl1"]]
  jaspTools::expect_snapshot_table(table, "factor-loadings-2")
})

test_that("Factor variances table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_fv"]]
  jaspTools::expect_snapshot_table(table, "factor-variances-2")
})

test_that("Residual variances table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_rv"]]
  jaspTools::expect_snapshot_table(table, "residual-variances")
})

test_that("Chi-square test table results match", {
  table <- results[["results"]][["maincontainer"]][["collection"]][["maincontainer_cfatab"]]
  jaspTools::expect_snapshot_table(table, cfaSnapshotName("chi-square-test-2"))
})


# factor loadings with bootstrapping, standardization and group invariance test
options <- jaspTools::analysisOptions("confirmatoryFactorAnalysis")
options$group <- "school"
options$invarianceTesting <- "scalar"
options$packageMimiced <- "lavaan"
options$seType <- "bootstrap"
options$bootstrapSamples <- 100
options$estimator <- "default"
options$standardized <- "all"
options$modelIdentification <- "markerVariable"
options$factors <- list(
  list(indicators = list(value = list("x1", "x2", "x3"), types = rep("scale", 3)), name = "Factor1", title = "Factor 1"),
  list(indicators = list(value = list("x4", "x5", "x6"), types = rep("scale", 3)), name = "Factor2", title = "Factor 2"),
  list(indicators = list(value = list("x7", "x8", "x9"), types = rep("scale", 3)), name = "Factor3", title = "Factor 3")
)
options$modelIdentification <- "factorVariance"
options$naAction <- "listwise"
set.seed(1)
results <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", testthat::test_path("holzingerswineford.csv"), options, makeTests = F)

test_that("Factor Intercepts table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_Factor Intercepts"]]
  jaspTools::expect_snapshot_table(table, "factor-intercepts-2")
})

test_that("Intercepts table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_Intercepts"]]
  jaspTools::expect_snapshot_table(table, "intercepts-3")
})

test_that("Factor Covariances table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_fc"]]
  jaspTools::expect_snapshot_table(table, "factor-covariances-3")
})

test_that("Factor loadings table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_fl1"]]
  jaspTools::expect_snapshot_table(table, "factor-loadings-3")
})

test_that("Factor variances table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_fv"]]
  jaspTools::expect_snapshot_table(table, "factor-variances-3")
})

test_that("Residual variances table results match", {
  table <- results[["results"]][["estimates"]][["collection"]][["estimates_rv"]]
  jaspTools::expect_snapshot_table(table, "residual-variances-2")
})

test_that("Chi-square test table results match", {
  table <- results[["results"]][["maincontainer"]][["collection"]][["maincontainer_cfatab"]]
  jaspTools::expect_snapshot_table(table, cfaSnapshotName("chi-square-test-3"))
})

test_that("FIML error guard accepts lowercase and uppercase FIML-capable ML estimators", {
  hs <- read.csv(testthat::test_path("holzingerswineford.csv"))
  hsMissing <- hs
  hsMissing$x1[hsMissing$school == "Pasteur"] <- NA_real_

  opts <- jaspTools::analysisOptions("confirmatoryFactorAnalysis")
  opts$factors <- list(
    list(indicators = list(value = list("x1", "x2", "x3"), types = rep("scale", 3)), name = "Factor1", title = "Factor 1"),
    list(indicators = list(value = list("x4", "x5", "x6"), types = rep("scale", 3)), name = "Factor2", title = "Factor 2")
  )
  opts$group <- "school"
  opts$naAction <- "fiml"
  opts$packageMimiced <- "lavaan"

  for (est in c("default", "ml", "ML", "mlr", "mlf")) {
    opts$estimator <- est
    res <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", hsMissing, opts, makeTests = FALSE)
    expect_equal(res[["status"]], "validationError")
    err <- res[["results"]][["errorMessage"]]
    expect_false(grepl("FIML missing data handling only available", err))
    expect_match(err, "The model could not be estimated")
  }

  hsSimple <- hs
  hsSimple$x1[1:10] <- NA_real_
  opts$group <- ""
  opts$estimator <- "mlm"
  resMlm <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", hsSimple, opts, makeTests = FALSE)
  expect_equal(resMlm[["status"]], "validationError")
  expect_match(resMlm[["results"]][["errorMessage"]], "FIML missing data handling only available")
})
