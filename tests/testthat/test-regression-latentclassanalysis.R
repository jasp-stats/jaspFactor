#
# Copyright (C) 2013-2025 University of Amsterdam
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.
#

test_that("LCA includes partial responses but skips rows with no indicators", {
  set.seed(42)
  group <- rep(c(0.1, 0.9), 100)
  data <- as.data.frame(replicate(5, factor(rbinom(200, 1, group))))
  data[c(5, 16, 42, 51), ] <- NA
  data[21:30, 2] <- NA
  data$other <- seq_len(nrow(data))

  options <- jaspTools::analysisOptions("latentClassAnalysis")
  options$indicators <- names(data)[1:5]
  options$numberOfClasses <- 2
  options$setSeed <- TRUE
  options$seed <- 42

  for (action in c("include", "listwise")) {
    options$naAction <- action
    results <- jaspTools::runAnalysis("latentClassAnalysis", data, options)
    expect_equal(results$status, "complete")
    tables <- results$results$modelContainer$collection
    fit <- tables$modelContainer_fitTable$data[[2]]
    expectedN <- if (action == "include") 196 else 186
    expect_equal(fit$nobs, expectedN)
    expect_equal(fit$bic, -2 * fit$llik + 11 * log(expectedN))
    model <- tables$modelContainer_model_2$collection
    rows <- model$modelContainer_model_2_prevalencesTable$data
    expect_equal(sum(vapply(rows, `[[`, numeric(1), "proportion")), 1)
  }
})

test_that("LCA identifies original rows for saved class probabilities and assignments", {
  data <- data.frame(a = c(1, NA, NA, 2, 1), b = c(1, NA, 2, 1, NA), id = 1:5)
  options <- list(indicators = c("a", "b"), naAction = "include")
  expect_equal(which(jaspFactor:::.lcaIncludedRows(data, options)), c(1, 3, 4, 5))
  options$naAction <- "listwise"
  expect_equal(which(jaspFactor:::.lcaIncludedRows(data, options)), c(1, 4))
})

test_that("LCA explains when listwise deletion leaves no observations", {
  data <- data.frame(a = factor(c(1, 2, NA, NA)), b = factor(c(NA, NA, 1, 2)))
  options <- jaspTools::analysisOptions("latentClassAnalysis")
  options$indicators <- names(data)
  options$numberOfClasses <- 1
  options$naAction <- "listwise"
  results <- jaspTools::runAnalysis("latentClassAnalysis", data, options)
  expect_equal(results$status, "validationError")
  expect_match(results$results$errorMessage, "No observations remain", fixed = TRUE)
})
