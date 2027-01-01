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

test_that("CFA scores stay on their original rows within each group", {
  data <- lavaan::HolzingerSwineford1939
  data <- data[order(data$id %% 5), ]
  data$x1[c(4, 17)] <- NA
  model <- "visual =~ x1 + x2 + x3"

  for (missing in c("listwise", "fiml")) {
    fit <- lavaan::cfa(model, data = data, group = "school", missing = missing)
    scores <- jaspFactor:::.cfaScoreColumns(fit, nrow(data))
    expected <- lavaan::lavPredict(fit)

    for (group in names(expected)) {
      keep <- data$school == group
      if (missing == "listwise")
        keep <- keep & !is.na(data$x1)

      expect_equal(which(!is.na(scores[[group]][, 1])), which(keep))
      expect_equal(as.numeric(scores[[group]][keep, 1]), as.numeric(expected[[group]][, 1]))
    }
  }
})

test_that("Single-group CFA leaves gaps for omitted observations", {
  data <- lavaan::HolzingerSwineford1939
  data$x1[5] <- NA
  fit <- lavaan::cfa("visual =~ x1 + x2 + x3", data = data, missing = "listwise")
  scores <- jaspFactor:::.cfaScoreColumns(fit, nrow(data))[[1]]
  expect_true(is.na(scores[5, 1]))
  expect_equal(as.numeric(scores[-5, 1]), as.numeric(lavaan::lavPredict(fit)))
})

# The third orthogonal specific factor has just two indicators. Only the product
# of their loadings is identified when the residual variances are free.
.cfaBifactorData <- function() {
  loadings <- cbind(
    c(.48, .53, .44, .60, .47, .51, .45, .56),
    c(.52, .46, .54, rep(0, 5)),
    c(0, 0, 0, .41, .58, .53, 0, 0),
    c(rep(0, 6), .5, .5)
  )
  sigma <- tcrossprod(loadings)
  diag(sigma) <- 1
  set.seed(4735)
  data <- as.data.frame(matrix(rnorm(8000), ncol = 8) %*% chol(sigma))
  names(data) <- paste0("x", 1:8)
  data
}

.cfaBifactorOptions <- function() {
  options <- jaspTools::analysisOptions("confirmatoryFactorAnalysis")
  options$factors <- lapply(1:4, function(i) {
    columns <- paste0("x", list(1:8, 1:3, 4:6, 7:8)[[i]])
    list(indicators = list(value = as.list(columns), types = rep("scale", length(columns))),
         name = paste0("Factor", i), title = paste("Factor", i))
  })
  options$factorsUncorrelated <- TRUE
  options$modelIdentification <- "factorVariance"
  options$packageMimiced <- "mplus"
  options$standardized <- "all"
  options
}

.cfaFootnotes <- function(output) {
  vapply(output[["maincontainer_cfatab"]][["footnotes"]], function(note) note[["text"]], character(1))
}

test_that("CFA warns about an unidentified bifactor model with Mplus mimicry (jasp-issues#4735)", {
  result <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", .cfaBifactorData(), .cfaBifactorOptions())
  expect_identical(result[["status"]], "complete")
  output <- result[["results"]][["maincontainer"]][["collection"]]
  expect_equal(output[["maincontainer_cfatab"]][["data"]][[2]][["df"]], 12)
  expect_true(any(grepl("may not be identified", .cfaFootnotes(output))))
})

test_that("CFA offers the original estimation warnings on request (jasp-issues#4735)", {
  options <- .cfaBifactorOptions()
  options$packageMimiced <- "lavaan"
  data <- .cfaBifactorData()
  result <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", data, options)
  output <- result[["results"]][["maincontainer"]][["collection"]]
  expect_match(output[["maincontainer_warnings"]][["text"]], "Show warnings")
  expect_false(grepl("information matrix", output[["maincontainer_warnings"]][["text"]]))

  options$warnings <- TRUE
  result <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", data, options)
  output <- result[["results"]][["maincontainer"]][["collection"]]
  expect_false(grepl("Show warnings", output[["maincontainer_warnings"]][["text"]]))
  expect_true(any(grepl("may not be identified", .cfaFootnotes(output))))
  expect_match(output[["maincontainer_warnings"]][["text"]], "information matrix")
})

test_that("CFA accounts for equality constraints when checking identification (jasp-issues#4735)", {
  model <- "G =~ x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8
            A =~ x1 + x2 + x3
            B =~ x4 + x5 + x6
            C =~ a*x7 + a*x8"
  fit <- lavaan::cfa(model, data = .cfaBifactorData(), orthogonal = TRUE, std.lv = TRUE)
  expect_false(jaspFactor:::.cfaPossiblyNotIdentified(fit))

  model <- "A =~ x1 + x2 + x3
            B =~ x4 + x5 + x6
            C =~ x7 + x8 + x9"
  fit <- lavaan::cfa(model, data = lavaan::HolzingerSwineford1939, group = "school",
                     group.equal = c("loadings", "intercepts"), effect.coding = "loadings")
  expect_false(jaspFactor:::.cfaPossiblyNotIdentified(fit))
})

test_that("CFA pairs total and hierarchical omega for the same items (jasp-issues#4777)", {
  # Three subscales of the general factor and a separate, unrelated scale.
  set.seed(4777)
  g <- rnorm(500)
  data <- as.data.frame(do.call(cbind, lapply(seq_len(4), function(i) {
    f <- if (i == 4L) rnorm(500) else .7 * g + sqrt(1 - .7^2) * rnorm(500)
    .8 * f + .6 * matrix(rnorm(1500), ncol = 3)
  })))
  names(data) <- paste0("x", 1:12)
  options <- jaspTools::analysisOptions("confirmatoryFactorAnalysis")
  options$factors <- lapply(1:4, function(i) {
    items <- names(data)[3 * (i - 1) + 1:3]
    list(name = paste0("f", i), title = paste("Scale", i),
         indicators = list(value = as.list(items), types = rep("scale", 3)))
  })
  options$secondOrder <- as.list(paste("Scale", 1:3))
  options$modelIdentification <- "factorVariance"
  options$packageMimiced <- "lavaan"
  options$reliability <- TRUE
  results <- jaspTools::runAnalysis("confirmatoryFactorAnalysis", data, options, view = FALSE)
  table <- results$results$resRelTable
  expect_null(table$error)
  expect_length(table$data, 6L)
  rows <- table$data
  names(rows) <- vapply(rows, function(x) x$factor, "")
  expect_true(all(c("All items", "Second-order") %in% names(rows)))

  # Compare to the fitted covariance contributions of the nine selected items.
  model <- "f1 =~ x1 + x2 + x3
            f2 =~ x4 + x5 + x6
            f3 =~ x7 + x8 + x9
            f4 =~ x10 + x11 + x12
            SecondOrder =~ f1 + f2 + f3"
  fit <- lavaan::cfa(model, data = data, std.lv = TRUE)
  est <- lavaan::lavInspect(fit, "est")
  phi <- lavaan::lavInspect(fit, "cov.lv")
  s <- lavaan::lavInspect(fit, "sampstat")$cov
  loadings <- est$lambda[1:9, 1:3]
  total <- sum(loadings %*% phi[1:3, 1:3] %*% t(loadings)) / sum(s[1:9, 1:9])
  hierarchical <- sum(loadings %*% est$beta[1:3, "SecondOrder"])^2 * phi["SecondOrder", "SecondOrder"] /
    sum(s[1:9, 1:9])
  expect_equal(rows[["Second-order"]]$rel, total, tolerance = 1e-5)
  expect_equal(rows[["Second-order"]]$omegaH, hierarchical, tolerance = 1e-5)
  alpha <- function(s) ncol(s) / (ncol(s) - 1) * (1 - sum(diag(s)) / sum(s))
  expect_equal(rows[["Second-order"]]$alpha, alpha(s[1:9, 1:9]), tolerance = 1e-5)
  expect_equal(rows[["All items"]]$rel, sum(est$lambda %*% phi %*% t(est$lambda)) / sum(s), tolerance = 1e-5)
  expect_equal(rows[["All items"]]$alpha, alpha(s), tolerance = 1e-5)
  expect_equal(rows[["All items"]]$omegaH, "")
})
