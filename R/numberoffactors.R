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
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.	See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.	If not, see <http://www.gnu.org/licenses/>.
#

numberOfFactorsInternal <- function(jaspResults, dataset, options, ...) {
  jaspResults$addCitation("Revelle, W. (2018) psych: Procedures for Personality and Psychological Research, Northwestern University, Evanston, Illinois, USA, https://CRAN.R-project.org/package=psych Version = 1.8.12.")
  jaspResults$addCitation("Horn, J. L. (1965). A rationale and test for the number of factors in factor analysis. Psychometrika, 30(2), 179-185.")
  jaspResults$addCitation("Glorfeld, L. W. (1995). An improvement on Horn's parallel analysis methodology for selecting the correct number of factors to retain. Educational and Psychological Measurement, 55(3), 377-393.")

  ready   <- length(options$variables) > 1
  # Handle dataset
  dataset <- .pcaAndEfaHandleData(dataset, options, ready)
  .pcaAndEfaDataCovarianceCheck(dataset, options, ready)

  if (ready)
    .pcaCheckErrors(dataset, options, method = "numberOfFactors")

  oldMcCores <- options(mc.cores = 1) # prevent the fa.parallel function using multiple cores by default
  on.exit(options(oldMcCores), add = TRUE)

  container <- .nofContainer(jaspResults)

  # output functions
  .nofSummaryTable(          container, dataset, options, ready)
  .nofParallelAnalysisTable( container, dataset, options, ready)
  .nofMapTable(              container, dataset, options, ready)
  .nofScreePlot(             container, dataset, options, ready)
}


.nofContainer <- function(jaspResults) {
  if (!is.null(jaspResults[["nofContainer"]])) {
    container <- jaspResults[["nofContainer"]]
  } else {
    container <- createJaspContainer()
    container$dependOn(c("variables", "variables.types", "dataType", "sampleSize", "naAction",
                         "correlationMatrix", "eigenvalueMethod", "parallelAnalysisIterations", "setSeed", "seed"))
    jaspResults[["nofContainer"]] <- container
  }

  return(container)
}


# Results functions ----
.nofComputeParallel <- function(container, dataset, options) {

  # Return cached result if available
  if (!is.null(container[["parallelState"]]))
    return(container[["parallelState"]]$object)

  faMethod <- ifelse(options[["eigenvalueMethod"]] == "principalComponents", "pc", "fa")
  nIter    <- options[["parallelAnalysisIterations"]]

  if (.nofUsePolychoric(options)) {
    polyTetraCor <- .efaComputePolyCorMatrix(container, dataset, options)
    if (is.null(polyTetraCor)) return(NULL)
    .setSeedJASP(options)
    parallelResult <- try(psych::fa.parallel(polyTetraCor, plot = FALSE, fa = faMethod, n.obs = nrow(dataset),
                                             n.iter = nIter))
  } else if (options[["dataType"]] == "varianceCovariance") {
    .setSeedJASP(options)
    parallelResult <- try(psych::fa.parallel(cov2cor(as.matrix(dataset)), plot = FALSE, fa = faMethod,
                                             n.obs = options[["sampleSize"]], n.iter = nIter))
  } else {
    .setSeedJASP(options)
    parallelResult <- try(psych::fa.parallel(dataset, plot = FALSE, fa = faMethod, n.iter = nIter))
  }

  if (!isTryError(parallelResult))
    parallelResult <- try(.nofAddParallelThresholds(parallelResult, pcBased = faMethod == "pc"))

  if (isTryError(parallelResult)) {
    errmsg <- gettextf("Parallel analysis failed. Internal error message: %s", .extractErrorMessage(parallelResult))
    container$setError(errmsg)
    parallelResult <- NULL
  }

  container[["parallelState"]] <- createJaspState(parallelResult)
  return(parallelResult)
}


# fa.parallel()$values holds the eigenvalues of every iteration (rows) for every source;
# with sim = TRUE (always the case here) the last nVar columns are the simulated-data eigenvalues
# of the requested type (PC or FA). Both thresholds come from these, so the state does not
# depend on the chosen threshold. The colMeans check guards against a change in the psych layout.
.nofAddParallelThresholds <- function(parallelResult, pcBased) {
  realEigen <- if (pcBased) parallelResult$pc.values else parallelResult$fa.values
  simMean   <- if (pcBased) parallelResult$pc.sim    else parallelResult$fa.sim
  nVar      <- length(realEigen)
  values    <- parallelResult$values
  simEigen  <- values[, ncol(values) - nVar + seq_len(nVar), drop = FALSE]

  if (!isTRUE(all.equal(unname(colMeans(simEigen, na.rm = TRUE)), unname(simMean))))
    stop(gettext("Unexpected layout of the simulated eigenvalues returned by psych::fa.parallel."), call. = FALSE)

  parallelResult$thresholds <- list(
    mean         = unname(colMeans(simEigen, na.rm = TRUE)),
    percentile95 = unname(apply(simEigen, 2, stats::quantile, probs = .95, na.rm = TRUE))
  )
  return(parallelResult)
}

.nofParallelThreshold <- function(parallelResult, threshold) {
  return(parallelResult$thresholds[[threshold]])
}

# same rule as psych::fa.parallel: count the leading real-data eigenvalues that exceed the threshold,
# stopping at the first that does not; all exceed -> all retained; 0 is a valid suggestion
.nofParallelSuggested <- function(parallelResult, pcBased, threshold) {
  realEigen <- if (pcBased) parallelResult$pc.values else parallelResult$fa.values
  count     <- which(!(realEigen > .nofParallelThreshold(parallelResult, threshold)))[1] - 1L
  if (is.na(count))
    count <- length(realEigen)
  return(count)
}

.nofParallelThresholdText <- function(threshold) {
  return(if (threshold == "mean") gettext("mean") else gettext("95th percentile"))
}


.nofCorrelationMatrix <- function(container, dataset, options) {
  if (.nofUsePolychoric(options))
    return(.efaComputePolyCorMatrix(container, dataset, options))

  if (options[["dataType"]] == "varianceCovariance")
    return(cov2cor(as.matrix(dataset)))

  return(cor(dataset, use = "pairwise.complete.obs"))
}


# Velicer's minimum average partial (MAP) test: the average squared partial correlation
# after partialling out the first m = 0, ..., p - 1 principal components from the correlation matrix;
# the m with the lowest value is the suggested number of components.
# psych::vss() returns the same values for m >= 1 but cannot suggest 0 and also fits a model for each m.
.nofMapValues <- function(corMatrix) {
  nVar      <- ncol(corMatrix)
  eig       <- eigen(corMatrix, symmetric = TRUE)
  loadings  <- eig$vectors %*% diag(sqrt(pmax(eig$values, 0)), nrow = nVar)
  mapValues <- rep(NA_real_, nVar)

  for (m in seq_len(nVar) - 1L) {
    partialCov <- if (m == 0L) corMatrix else corMatrix - tcrossprod(loadings[, seq_len(m), drop = FALSE])
    d          <- diag(partialCov)
    if (any(d <= 0)) next

    partialCor <- partialCov / sqrt(outer(d, d))
    diag(partialCor) <- 0
    mapValues[m + 1L] <- sum(partialCor^2) / (nVar * (nVar - 1))
  }

  return(mapValues)
}

# the first value belongs to 0 components
.nofMapSuggested <- function(mapValues) {
  return(which.min(mapValues) - 1L)
}


# Output functions ----
.nofSummaryTable <- function(container, dataset, options, ready) {
  if (!is.null(container[["summaryTable"]])) return()

  summaryTable <- createJaspTable(gettext("Suggested Number of Factors/Components"))
  summaryTable$dependOn(c("eigenvalueThreshold", "parallelAnalysisThreshold"))
  summaryTable$position <- 1
  summaryTable$addColumnInfo(name = "method", title = gettext("Method"),           type = "string")
  summaryTable$addColumnInfo(name = "n",      title = gettext("Suggested number"), type = "integer")
  container[["summaryTable"]] <- summaryTable

  if (!ready || container$getError()) return()

  parallelResult <- .nofComputeParallel(container, dataset, options)
  if (is.null(parallelResult)) return()

  pcBased     <- options[["eigenvalueMethod"]] == "principalComponents"
  eigenValues <- if (pcBased) parallelResult$pc.values else parallelResult$fa.values
  eigType     <- if (pcBased) gettext("principal component") else gettext("factor")

  paLabel <- if (pcBased) gettext("Parallel analysis (PC-based)") else gettext("Parallel analysis (FA-based)")
  paCount <- .nofParallelSuggested(parallelResult, pcBased, options[["parallelAnalysisThreshold"]])

  corMatrix <- .nofCorrelationMatrix(container, dataset, options)
  if (is.null(corMatrix)) return()
  mapCount <- .nofMapSuggested(.nofMapValues(corMatrix))

  summaryTable[["method"]] <- c(paLabel, gettextf("Eigenvalue criterion (above %s)", options[["eigenvalueThreshold"]]), gettext("Velicer's MAP"))
  summaryTable[["n"]]      <- c(paCount, sum(eigenValues > options[["eigenvalueThreshold"]]), mapCount)
  summaryTable$addFootnote(gettextf("Parallel analysis compares against the %s of the simulated eigenvalues.", .nofParallelThresholdText(options[["parallelAnalysisThreshold"]])))
  summaryTable$addFootnote(gettextf("Eigenvalue criterion based on %s eigenvalues.", eigType))
  if (.nofPolychoricFallsBackToPearson(options))
    summaryTable$addFootnote(gettext("Polychoric/tetrachoric correlations require ordinal or nominal variables. No variable is ordinal or nominal, so all results are based on Pearson correlations."))
}

# polychoric/tetrachoric correlations: only for raw data with at least one ordinal or nominal variable
# (with variance-covariance input the input matrix is used, even if polychoric stayed selected)
.nofUsePolychoric <- function(options) {
  return(options[["dataType"]] == "raw" &&
           options[["correlationMatrix"]] == "polychoricTetrachoric" &&
           any(options[["variables.types"]] %in% c("ordinal", "nominal")))
}

# polychoric/tetrachoric selected, but no ordinal or nominal variable: the computations use Pearson correlations
.nofPolychoricFallsBackToPearson <- function(options) {
  return(options[["dataType"]] == "raw" &&
           options[["correlationMatrix"]] == "polychoricTetrachoric" &&
           !.nofUsePolychoric(options))
}


.nofParallelAnalysisTable <- function(container, dataset, options, ready) {
  if (!options[["parallelAnalysisTable"]] || !is.null(container[["parallelTable"]])) return()

  pcBased   <- options[["eigenvalueMethod"]] == "principalComponents"
  threshold <- options[["parallelAnalysisThreshold"]]
  eigTitle  <- if (pcBased) gettext("Real data component eigenvalues") else gettext("Real data factor eigenvalues")
  simTitle  <- if (threshold == "mean") gettext("Simulated data mean eigenvalues") else gettext("Simulated data 95th percentile eigenvalues")

  parallelTable <- createJaspTable(gettext("Parallel Analysis"))
  parallelTable$dependOn(c("parallelAnalysisTable", "parallelAnalysisThreshold"))
  parallelTable$position <- 2
  parallelTable$addColumnInfo(name = "col",  title = "",       type = "string")
  parallelTable$addColumnInfo(name = "val1", title = eigTitle, type = "number", format = "dp:3")
  parallelTable$addColumnInfo(name = "val2", title = simTitle, type = "number", format = "dp:3")
  container[["parallelTable"]] <- parallelTable

  if (!ready || container$getError()) return()

  parallelResult <- .nofComputeParallel(container, dataset, options)
  if (is.null(parallelResult)) return()

  thresholdText <- .nofParallelThresholdText(threshold)
  if (pcBased) {
    rowsName      <- gettext("Component")
    realDataEigen <- parallelResult$pc.values
    footnote      <- gettextf("'*' = %1$s should be retained, as its eigenvalue exceeds the %2$s of the simulated eigenvalues; counting stops at the first eigenvalue that does not. Results from PC-based parallel analysis.", rowsName, thresholdText)
  } else {
    rowsName      <- gettext("Factor")
    realDataEigen <- parallelResult$fa.values
    footnote      <- gettextf("'*' = %1$s should be retained, as its eigenvalue exceeds the %2$s of the simulated eigenvalues; counting stops at the first eigenvalue that does not. Results from FA-based parallel analysis.", rowsName, thresholdText)
  }

  # same count as the summary table
  retained <- seq_along(realDataEigen) <= .nofParallelSuggested(parallelResult, pcBased, threshold)
  firstCol <- ifelse(retained,
                     paste0(rowsName, " ", seq_along(realDataEigen), "*"),
                     paste(rowsName, seq_along(realDataEigen)))

  parallelTable[["col"]]  <- firstCol
  parallelTable[["val1"]] <- realDataEigen
  parallelTable[["val2"]] <- .nofParallelThreshold(parallelResult, threshold)

  parallelTable$addFootnote(message = footnote)
}


.nofMapTable <- function(container, dataset, options, ready) {
  if (!options[["mapTable"]] || !is.null(container[["mapTable"]])) return()

  mapTable <- createJaspTable(gettext("Velicer's Minimum Average Partial (MAP)"))
  mapTable$dependOn("mapTable")
  mapTable$position <- 3
  mapTable$addColumnInfo(name = "col", title = gettext("Components partialled out"),           type = "string")
  mapTable$addColumnInfo(name = "val", title = gettext("Average squared partial correlation"), type = "number", format = "dp:4")
  container[["mapTable"]] <- mapTable

  if (!ready || container$getError()) return()

  corMatrix <- .nofCorrelationMatrix(container, dataset, options)
  if (is.null(corMatrix)) return()

  mapValues <- .nofMapValues(corMatrix)
  suggested <- .nofMapSuggested(mapValues)
  nPartial  <- seq_along(mapValues) - 1L

  mapTable[["col"]] <- ifelse(nPartial == suggested, paste0(nPartial, "*"), nPartial)
  mapTable[["val"]] <- mapValues

  mapTable$addFootnote(gettext("'*' = number of components suggested for retention, i.e., with the lowest average squared partial correlation. MAP is always based on principal components."))
}


.nofScreePlot <- function(container, dataset, options, ready) {
  if (!options[["screePlot"]] || !is.null(container[["screePlot"]])) return()

  scree <- createJaspPlot(title = gettext("Scree plot"), width = 480, height = 320)
  scree$dependOn(c("screePlot", "screePlotParallelAnalysis", "eigenvalueThreshold", "parallelAnalysisThreshold"))
  scree$position <- 4
  container[["screePlot"]] <- scree

  if (!ready || container$getError()) return()

  n_col   <- ncol(dataset)
  pcBased <- options[["eigenvalueMethod"]] == "principalComponents"
  xLabel  <- if (pcBased) gettext("Component") else gettext("Factor")

  # the real data eigenvalues always come from the same source as the x-axis label,
  # so toggling the simulated data overlay only hides that series
  parallelResult <- .nofComputeParallel(container, dataset, options)
  if (is.null(parallelResult)) return()

  realDataEigen <- if (pcBased) parallelResult$pc.values else parallelResult$fa.values

  if (options[["screePlotParallelAnalysis"]]) {
    simLabel <- if (options[["parallelAnalysisThreshold"]] == "mean") gettext("Simulated data (mean)") else gettext("Simulated data (95th percentile)")
    evs <- c(realDataEigen, .nofParallelThreshold(parallelResult, options[["parallelAnalysisThreshold"]]))
    tp  <- rep(c(gettext("Data"), simLabel), each = n_col)
  } else { # do not display parallel analysis
    evs <- realDataEigen
    tp  <- rep(gettext("Data"), each = n_col)
  }

  df <- data.frame(
    id   = rep(seq_len(n_col), length(evs) / n_col),
    ev   = evs,
    type = tp
  )

  # basic scree plot
  plt <-
    ggplot2::ggplot(df, ggplot2::aes(x = id, y = ev, linetype = type, shape = type)) +
    ggplot2::geom_line(na.rm = TRUE) +
    ggplot2::labs(x = xLabel, y = gettext("Eigenvalue")) +
    ggplot2::geom_hline(yintercept = options$eigenvalueThreshold)

  # dynamic function for point size:
  # the plot looks good with size 3 when there are 10 points (3 + log(10) - log(10) = 3)
  # with more points, the size will become logarithmically smaller until a minimum of
  # 3 + log(10) - log(200) = 0.004267726
  # with fewer points, they become bigger to a maximum of 3 + log(10) - log(2) = 4.609438
  pointsize <- 3 + log(10) - log(n_col)
  if (pointsize > 0) {
    plt <- plt + ggplot2::geom_point(na.rm = TRUE, size = max(0, 3 + log(10) - log(n_col)))
  }

  # add axis lines and better breaks
  plt <- plt +
    jaspGraphs::geom_rangeframe() +
    jaspGraphs::themeJaspRaw() +
    ggplot2::scale_x_continuous(breaks = seq(1:n_col))

  # theming with special legend thingy
  plt <- plt +
    ggplot2::theme(
      legend.position      = c(0.99, 0.95),
      legend.justification = c(1, 1),
      legend.text          = ggplot2::element_text(size = 12.5),
      legend.title         = ggplot2::element_blank(),
      legend.key.size      = ggplot2::unit(18, "pt")
    )

  scree$plotObject <- plt
}
