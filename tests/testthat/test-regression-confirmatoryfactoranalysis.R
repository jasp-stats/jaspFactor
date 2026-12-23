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
