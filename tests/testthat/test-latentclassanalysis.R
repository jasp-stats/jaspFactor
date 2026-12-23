context("Latent Class Analysis")

defaultOptions <- list(
  classificationSavedToData                  = FALSE,
  classificationSavedToDataColumn            = "classAssignment",
  classProbabilitySavedToData                = FALSE,
  classProbabilitySavedToDataPrefix          = "classProb",
  indicators                                 = list(),
  itemResponseProbabilities                  = TRUE,
  itemResponseProbabilitiesPlot              = FALSE,
  itemResponseProbabilitiesPlotLabelRotation = FALSE,
  itemResponseProbabilitiesPlotLegend        = FALSE,
  maxIterations                              = 1000,
  naAction                                   = "include",
  numberOfClasses                            = 2,
  numberOfClassesSavedToData                 = 2,
  numberOfRandomStarts                       = 1,
  plotHeight                                 = 320,
  plotWidth                                  = 480,
  seed                                       = 1
)

options <- defaultOptions
options$indicators <- c("facGender", "facExperim", "facOutlier")

set.seed(1)
results <- jaspTools::runAnalysis("latentClassAnalysis", "test.csv", options, makeTests = FALSE)

test_that("Model Fit table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_fitTable"]]
  jaspTools::expect_snapshot_table(table, "model-fit")
})

test_that("Class Prevalences table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_1"]][["collection"]][["modelContainer_model_1_prevalencesTable"]]
  jaspTools::expect_snapshot_table(table, "class-prevalences")
})

test_that("facExperim table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_1"]][["collection"]][["modelContainer_model_1_probsContainer"]][["collection"]][["modelContainer_model_1_probsContainer_facExperim"]]
  jaspTools::expect_snapshot_table(table, "fac-experim")
})

test_that("facGender table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_1"]][["collection"]][["modelContainer_model_1_probsContainer"]][["collection"]][["modelContainer_model_1_probsContainer_facGender"]]
  jaspTools::expect_snapshot_table(table, "fac-gender")
})

test_that("facOutlier table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_1"]][["collection"]][["modelContainer_model_1_probsContainer"]][["collection"]][["modelContainer_model_1_probsContainer_facOutlier"]]
  jaspTools::expect_snapshot_table(table, "fac-outlier")
})

test_that("Class Prevalences table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_2"]][["collection"]][["modelContainer_model_2_prevalencesTable"]]
  jaspTools::expect_snapshot_table(table, "class-prevalences-2")
})

test_that("facExperim table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_2"]][["collection"]][["modelContainer_model_2_probsContainer"]][["collection"]][["modelContainer_model_2_probsContainer_facExperim"]]
  jaspTools::expect_snapshot_table(table, "fac-experim-2")
})

test_that("facGender table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_2"]][["collection"]][["modelContainer_model_2_probsContainer"]][["collection"]][["modelContainer_model_2_probsContainer_facGender"]]
  jaspTools::expect_snapshot_table(table, "fac-gender-2")
})

test_that("facOutlier table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_2"]][["collection"]][["modelContainer_model_2_probsContainer"]][["collection"]][["modelContainer_model_2_probsContainer_facOutlier"]]
  jaspTools::expect_snapshot_table(table, "fac-outlier-2")
})

# with plotting
options2 <- defaultOptions
options2$indicators                    <- c("facGender", "facExperim", "facOutlier")
options2$itemResponseProbabilitiesPlot <- TRUE

set.seed(1)
results <- jaspTools::runAnalysis("latentClassAnalysis", "test.csv", options2, makeTests = FALSE)

test_that("Model Fit table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_fitTable"]]
  jaspTools::expect_snapshot_table(table, "model-fit-2")
})

test_that("Item-Response Probabilities plot matches", {
  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_1"]][["collection"]][["modelContainer_model_1_itemProbsPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "item-response-probabilities1")
})

test_that("Class Prevalences table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_1"]][["collection"]][["modelContainer_model_1_prevalencesTable"]]
  jaspTools::expect_snapshot_table(table, "class-prevalences-3")
})

test_that("facExperim table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_1"]][["collection"]][["modelContainer_model_1_probsContainer"]][["collection"]][["modelContainer_model_1_probsContainer_facExperim"]]
  jaspTools::expect_snapshot_table(table, "fac-experim-3")
})

test_that("facGender table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_1"]][["collection"]][["modelContainer_model_1_probsContainer"]][["collection"]][["modelContainer_model_1_probsContainer_facGender"]]
  jaspTools::expect_snapshot_table(table, "fac-gender-3")
})

test_that("facOutlier table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_1"]][["collection"]][["modelContainer_model_1_probsContainer"]][["collection"]][["modelContainer_model_1_probsContainer_facOutlier"]]
  jaspTools::expect_snapshot_table(table, "fac-outlier-3")
})

test_that("Item-Response Probabilities plot matches", {
  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_2"]][["collection"]][["modelContainer_model_2_itemProbsPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "item-response-probabilities2")
})

test_that("Class Prevalences table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_2"]][["collection"]][["modelContainer_model_2_prevalencesTable"]]
  jaspTools::expect_snapshot_table(table, "class-prevalences-4")
})

test_that("facExperim table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_2"]][["collection"]][["modelContainer_model_2_probsContainer"]][["collection"]][["modelContainer_model_2_probsContainer_facExperim"]]
  jaspTools::expect_snapshot_table(table, "fac-experim-4")
})

test_that("facGender table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_2"]][["collection"]][["modelContainer_model_2_probsContainer"]][["collection"]][["modelContainer_model_2_probsContainer_facGender"]]
  jaspTools::expect_snapshot_table(table, "fac-gender-4")
})

test_that("facOutlier table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_model_2"]][["collection"]][["modelContainer_model_2_probsContainer"]][["collection"]][["modelContainer_model_2_probsContainer_facOutlier"]]
  jaspTools::expect_snapshot_table(table, "fac-outlier-4")
})

test_that("Modal proportions sum to 1 with missing data under include and listwise", {
  # Two equally common classes with response probabilities 0.2 and 0.8
  # give 65 of each unanimous pattern and 20 of each mixed pattern.
  patterns <- expand.grid(a = 1:2, b = 1:2, c = 1:2)
  df <- patterns[rep(1:8, c(65, rep(20, 6), 65)), ]
  df[] <- lapply(df, factor)
  df$a[seq(5, nrow(df), by = 5)] <- NA

  opts <- defaultOptions
  opts$indicators <- c("a", "b", "c")
  opts$numberOfClasses <- 2
  opts$setSeed <- TRUE

  for (action in c("include", "listwise")) {
    opts$naAction <- action
    res <- jaspTools::runAnalysis("latentClassAnalysis", df, opts, makeTests = FALSE)
    expect_equal(res$status, "complete")
    tables <- res$results$modelContainer$collection
    expectedN <- if (action == "include") 250 else 200
    for (k in 1:2) {
      expect_equal(tables$modelContainer_fitTable$data[[k]]$nobs, expectedN)
      key <- paste0("modelContainer_model_", k)
      tab <- tables[[key]]$collection[[paste0(key, "_prevalencesTable")]]$data
      expect_length(tab, k)
      mp <- vapply(tab, `[[`, numeric(1), "modalProportion")
      expect_true(all(mp >= 0 & mp <= 1))
      expect_equal(sum(mp), 1, tolerance = 1e-12)
    }
  }
})
