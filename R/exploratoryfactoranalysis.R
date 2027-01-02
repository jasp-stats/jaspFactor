#
# Copyright (C) 2013-2018 University of Amsterdam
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

exploratoryFactorAnalysisInternal <- function(jaspResults, dataset, options, ...) {
  jaspResults$addCitation("Revelle, W. (2018) psych: Procedures for Personality and Psychological Research, Northwestern University, Evanston, Illinois, USA, https://CRAN.R-project.org/package=psych Version = 1.8.12.")


  ready   <- length(options$variables) > 1
  # Handle dataset
  dataset <- .pcaAndEfaHandleData(dataset, options, ready)
  .pcaAndEfaDataCovarianceCheck(dataset, options, ready)


  if (ready)
    .pcaCheckErrors(dataset, options, method = "efa")

  modelContainer <- .efaModelContainer(jaspResults)

  # output functions
  .efaKMOtest(              modelContainer, dataset, options, ready)
  .efaBartlett(             modelContainer, dataset, options, ready)
  .efaCorrelationDeterminant(modelContainer, dataset, options, ready)
  .efaMardia(               modelContainer, dataset, options, ready)
  .efaMahalanobisTable(     modelContainer, dataset, options, ready)
  .efaMahalanobisPlot(      modelContainer, dataset, options, ready)
  .efaAntiImageCorrelation( modelContainer, dataset, options, ready)
  .efaGoodnessOfFitTable(   modelContainer, dataset, options, ready)
  .efaLoadingsTable(        modelContainer, dataset, options, ready)
  .efaStructureTable(       modelContainer, dataset, options, ready)
  .efaSchmidLeimanTables(   modelContainer, dataset, options, ready)
  .efaEigenTable(           modelContainer, dataset, options, ready)
  .efaCorrTable(            modelContainer, dataset, options, ready)
  .efaAdditionalFitTable(   modelContainer, dataset, options, ready)
  .efaResidualTable(        modelContainer,          options, ready)
  .efaPathDiagram(          modelContainer, dataset, options, ready)

  # data saving
  .pcaAndEfaAddScoresToData(jaspResults, modelContainer, dataset, options, ready)
}


.efaModelContainer <- function(jaspResults, options) {
  if (!is.null(jaspResults[["modelContainer"]])) {
    modelContainer <- jaspResults[["modelContainer"]]
  } else {
    modelContainer <- createJaspContainer()
    modelContainer$dependOn(c("rotationMethod", "rotationMethodOrthogonal", "rotationMethodOblique", "variables", "variables.types",
                              "manualNumberOfFactors", "naAction",
                              "baseDecompositionOn", "factoringMethod", "dataType", "sampleSize"))
    jaspResults[["modelContainer"]] <- modelContainer
  }

  return(modelContainer)
}


# Results functions ----
# Modification here: added "cor" argument to the fa function.
# If baseDecompositionOn == polychoricTetrachoricCorrelationMatrix, the fa will be performed computing a tetrachoric or polychoric correlation matrix,
# depending on the number of response categories of the ordinal variables.
.efaComputePolyCorMatrix <- function(modelContainer, dataset, options) {
  # Return cached result if available
  if (!is.null(modelContainer[["polyCorState"]])) {
    return(modelContainer[["polyCorState"]][["object"]])
  }

  polyCorErrmsg <- .pcaAndEfaPolyCorMessage(dataset, options)
  if (!is.null(polyCorErrmsg)) {
    modelContainer$setError(polyCorErrmsg)
    modelContainer[["polyCorState"]] <- createJaspState(NULL)
    return(NULL)
  }

  varTypes <- options$variables.types
  vars <- options$variables
  scales <- vars[varTypes == "scale"]
  ordinals <- vars[varTypes == "ordinal"]
  nominals <- vars[varTypes == "nominal"]

  polyCorResult <- try(psych::mixedCor(dataset, c = scales, p = ordinals, d = nominals))

  if (isTryError(polyCorResult)) {
    errTxt    <- .extractErrorMessage(polyCorResult)
    ordNomCols    <- c(ordinals, nominals)
    numLevels     <- sapply(dataset[, ordNomCols, drop = FALSE], function(x) length(unique(na.omit(x))))
    maxLevels     <- max(numLevels)
    restrictedIdx <- which(numLevels < maxLevels)

    if (length(restrictedIdx) == 0) {
      errmsgPolyCor <- gettextf(
        "Unfortunately, the estimation of the polychoric/tetrachoric correlation matrix failed. This is likely due to a small sample size. Internal error message: %s",
        errTxt)
    } else {
      restrictedNames <- paste(decodeColNames(ordNomCols[restrictedIdx]), collapse = ", ")
      errmsgPolyCor <- gettextf(
        "Unfortunately, the estimation of the polychoric/tetrachoric correlation matrix failed. This might be due to variable(s) %1$s not having the full range of response categories. Internal error message: %2$s",
        restrictedNames, errTxt)
    }
    modelContainer$setError(errmsgPolyCor)
    modelContainer[["polyCorState"]] <- createJaspState(NULL)
    return(NULL)
  }

  modelContainer[["polyCorState"]] <- createJaspState(polyCorResult$rho)
  return(polyCorResult$rho)
}

.efaComputeResults <- function(modelContainer, dataset, options, ready) {

  corMethod <- switch(options[["baseDecompositionOn"]],
                      "correlationMatrix" = "cor",
                      "covarianceMatrix" = "cov",
                      "polychoricTetrachoricCorrelationMatrix" = "mixed")

  factoringMethod <- switch(options[["factoringMethod"]],
                            "minimumResidual"         = "minres",
                            "maximumLikelihood"       = "ml",
                            "principalAxis"           = "pa",
                            "ordinaryLeastSquares"    = "ols",
                            "weightedLeastSquares"    = "wls",
                            "generalizedLeastSquares" = "gls",
                            "minimumChiSquare"        = "minchi",
                            "minimumRank"             = "minrank"
  )

  # pre-compute the mixedCor matrix for non-continuous data, because if not the psych package will try to automatically determine
  # the scaling level, and that is error-prone
  if (any(options$variables.types %in% c("ordinal", "nominal")) && options[["baseDecompositionOn"]] == "polychoricTetrachoricCorrelationMatrix") {
    dtUse <- .efaComputePolyCorMatrix(modelContainer, dataset, options)
    if (is.null(dtUse)) return(NA)
  } else {
    dtUse <- dataset
  }

  efaResult <- try(
    psych::fa(
      r        = dtUse,
      nfactors = options[["manualNumberOfFactors"]],
      rotate   = ifelse(options$rotationMethod == "orthogonal", options$rotationMethodOrthogonal, options$rotationMethodOblique),
      scores   = TRUE,
      covar    = options$baseDecompositionOn == "covarianceMatrix",
      cor      = corMethod,
      fm       = factoringMethod,
      n.obs    = ifelse(options[["dataType"]] == "raw", nrow(dataset), options[["sampleSize"]])
    )
  )

  if (isTryError(efaResult)) {
    errtxt <- .extractErrorMessage(efaResult)
    errcodes <- c("L-BFGS-B needs finite values of 'fn'", "missing value where TRUE/FALSE needed",
                  "reciprocal condition number = 0", "infinite or missing values in 'x'")
    if (errtxt %in% errcodes) {
      errmsg <- gettextf("Estimation failed. Internal error message: %1$s. %2$s", .extractErrorMessage(efaResult),
                         "Try basing the analysis on a different type of matrix or change the factoring method.")
    } else {
      errmsg <- gettextf("Estimation failed. Internal error message: %s", .extractErrorMessage(efaResult))
    }
    modelContainer$setError(errmsg)
  }

  modelContainer[["model"]] <- createJaspState(efaResult)
  return(efaResult)

}

# Output functions ----
.efaKMOtest <- function(modelContainer, dataset, options, ready) {

  if (!options[["kaiserMeyerOlkinTest"]] || !is.null(modelContainer[["kmoTable"]])) return()

  kmoTable <- createJaspTable(gettext("Kaiser-Meyer-Olkin Test"))
  kmoTable$dependOn("kaiserMeyerOlkinTest")
  kmoTable$addColumnInfo(name = "col", title = "", type = "string")
  kmoTable$addColumnInfo(name = "val", title = "MSA", type = "number", format = "dp:3")
  kmoTable$position <- -1
  modelContainer[["kmoTable"]] <- kmoTable

  if (!ready) return()

  # Modification here:
  # If a polychoric/tetrachoric-correlation-based FA is requested, then compute the KMO values
  # based on said correlation matrix:
  # else: analysis carries on as usual
  if (any(options$variables.types %in% c("ordinal", "nominal")) && options[["baseDecompositionOn"]] == "polychoricTetrachoricCorrelationMatrix") {
    polyTetraCor <- .efaComputePolyCorMatrix(modelContainer, dataset, options)
    if (is.null(polyTetraCor)) return()
    kmo <- psych::KMO(polyTetraCor)
  } else {
    if (options[["dataType"]] == "raw")
      kmo <- psych::KMO(dataset)
    else
      kmo <- psych::KMO(cov2cor(as.matrix(dataset)))
  }

  kmoTable[["col"]] <- c(gettext("Overall MSA"), names(kmo$MSAi))
  kmoTable[["val"]] <- c(kmo$MSA, kmo$MSAi)
}

.efaBartlett <- function(modelContainer, dataset, options, ready) {
  if (!options[["bartlettTest"]] || !is.null(modelContainer[["bartlettTable"]])) return()

  bartlettTable <- createJaspTable(gettext("Bartlett's Test"))
  bartlettTable$dependOn("bartlettTest")
  bartlettTable$addColumnInfo(name = "chisq", title = "\u03a7\u00b2", type = "number", format = "dp:3")
  bartlettTable$addColumnInfo(name = "df",    title = gettext("df"), type = "number", format = "dp:3")
  bartlettTable$addColumnInfo(name = "pval",  title = gettext("p"), type = "number", format = "dp:3;p:.001")
  bartlettTable$position <- 0
  modelContainer[["bartlettTable"]] <- bartlettTable

  if (!ready) return()


  if (any(options$variables.types %in% c("ordinal", "nominal")) && options[["baseDecompositionOn"]] == "polychoricTetrachoricCorrelationMatrix") {
    polyTetraCor <- .efaComputePolyCorMatrix(modelContainer, dataset, options)
    if (is.null(polyTetraCor)) return()
    bar <- psych::cortest.bartlett(polyTetraCor, n = nrow(dataset))
  } else if (options[["dataType"]] == "raw") {
    bar <- psych::cortest.bartlett(dataset)
  } else {
    # matrix input: same minimum cases and variables-vs-observations checks as .pcaCheckErrors does for raw data
    if (options[["sampleSize"]] < 3) {
      bartlettTable$setError(gettextf("Not enough valid cases (%i) to run this analysis", options[["sampleSize"]]))
      return()
    }
    if (ncol(dataset) > options[["sampleSize"]]) {
      bartlettTable$setError(gettext("Data not valid: there are more variables than observations"))
      return()
    }
    bar <- psych::cortest.bartlett(cov2cor(as.matrix(dataset)), n = options[["sampleSize"]])
  }

  bartlettTable[["chisq"]] <- bar[["chisq"]]
  bartlettTable[["df"]]    <- bar[["df"]]
  bartlettTable[["pval"]]  <- bar[["p.value"]]
}

.efaCorrelationDeterminant <- function(modelContainer, dataset, options, ready) {
  if (!isTRUE(options[["correlationMatrixDeterminant"]]) || !is.null(modelContainer[["determinantTable"]])) return()

  determinantTable <- createJaspTable(gettext("Correlation Matrix Determinant"))
  determinantTable$dependOn("correlationMatrixDeterminant")
  determinantTable$addColumnInfo(name = "determinant", title = gettext("Determinant"), type = "number", format = "sf:4")
  determinantTable$position <- 0.25
  modelContainer[["determinantTable"]] <- determinantTable

  if (!ready) return()

  if (any(options$variables.types %in% c("ordinal", "nominal")) && options[["baseDecompositionOn"]] == "polyTetrachoricCorrelationMatrix") {
    varTypes <- options$variables.types
    vars <- options$variables
    scales <- vars[varTypes == "scale"]
    ordinals <- vars[varTypes == "ordinal"]
    nominals <- vars[varTypes == "nominal"]
    polyTetraCor <- psych::mixedCor(dataset, c = scales, p = ordinals, d = nominals)
    corMatrix <- polyTetraCor$rho
  } else {
    if (options[["dataType"]] == "raw")
      corMatrix <- stats::cor(dataset, use = "pairwise.complete.obs")
    else
      corMatrix <- stats::cov2cor(as.matrix(dataset))
  }

  determinantTable[["determinant"]] <- det(corMatrix)
}


.efaMardia <- function(modelContainer, dataset, options, ready) {

  if (!options[["mardiaTest"]] || !is.null(modelContainer[["mardiaTable"]])) return()

  mardiaTable <- createJaspTable(gettext("Mardia's Test of Multivariate Normality"))
  mardiaTable$dependOn("mardiaTest")
  mardiaTable$addColumnInfo(name = "tests", title =  "", type = "number", format = "dp:3")
  mardiaTable$addColumnInfo(name = "coefs", title =  gettext("Value"), type = "number", format = "dp:3")
  mardiaTable$addColumnInfo(name = "statistics", title =  gettext("Statistic"), type = "number", format = "dp:3")
  mardiaTable$addColumnInfo(name = "dfs", title =  gettext("df"), type = "integer")
  mardiaTable$addColumnInfo(name = "pval",  title = gettext("p"), type = "number", format = "dp:3;p:.001")
  mardiaTable$position <- 0.5
  modelContainer[["mardiaTable"]] <- mardiaTable

  if (!ready) return()

  mar <- try(psych::mardia(dataset, plot = FALSE), silent = TRUE)
  if (isTryError(mar)) {
    errmsg <- gettextf("Mardia test failed. Internal error message: %s", .extractErrorMessage(mar))
    mardiaTable$setError(errmsg)
    return()
  }

  mardiaHead <- c("Skewness","Small Sample Skewness", "Kurtosis")

  # dfs of the skewness coefficients are calculated via Mardia's formula (1970);
  # package psych doesn't seem to provide them
  k <- length(dataset)
  mardiadfs <- (k * (k + 1) * (k + 2)) / 6

  mardiaTable[["tests"]] <- mardiaHead
  mardiaTable[["coefs"]] <- c(mar[["b1p"]], mar[["b1p"]], mar[["b2p"]])
  mardiaTable[["statistics"]] <- c(mar[["skew"]], mar[["small.skew"]], mar[["kurtosis"]])
  mardiaTable[["dfs"]] <- c(mardiadfs, mardiadfs)
  mardiaTable[["pval"]] <- c(mar[["p.skew"]], mar[["p.small"]], mar[["p.kurt"]])

   mardiaTable$addFootnote(message = gettext("The statistic for skewness is assumed to be Chi^2 distributed and the statistic for kurtosis standard normal."))
}

# Mahalanobis distances (D^2) of the cases without missing values, and their p-values (chi-square distribution)
# Returns an error message if they cannot be computed
.efaMahalanobisResult <- function(dataset, options) {

  if (options[["dataType"]] != "raw")
    return(gettext("The Mahalanobis distances need raw data."))

  x <- as.data.frame(dataset[stats::complete.cases(dataset), , drop = FALSE])
  if (nrow(x) <= ncol(x))
    return(gettext("There are not enough cases without missing values to compute the Mahalanobis distances."))

  distances <- try(psych::outlier(x, plot = FALSE), silent = TRUE)
  if (isTryError(distances))
    return(gettextf("The Mahalanobis distances could not be computed, probably because the variables are linearly dependent. Internal error message: %s",
                    .extractErrorMessage(distances)))

  result <- data.frame(
    case     = rownames(x),
    distance = as.numeric(distances),
    p        = stats::pchisq(as.numeric(distances), df = ncol(x), lower.tail = FALSE),
    stringsAsFactors = FALSE
  )

  return(list(distances = result, nComplete = nrow(x), nTotal = nrow(dataset), df = ncol(x)))
}

.efaMahalanobisTable <- function(modelContainer, dataset, options, ready) {
  if (!isTRUE(options[["mahalanobisOutlier"]]) || !is.null(modelContainer[["mahalanobisTable"]])) return()
  if (options[["dataType"]] != "raw") return() # the control is disabled, the Mahalanobis distances need raw data

  outlierTable <- createJaspTable(gettext("Multivariate Outliers (Mahalanobis Distance)"))
  outlierTable$dependOn(c("mahalanobisOutlier", "mahalanobisOutlierPValue"))
  outlierTable$position <- 0.6
  outlierTable$info <- gettext("Cases that are multivariate outliers: the Mahalanobis distance (D\u00B2) of the case to the centre of the variables, and its p-value from a chi-square distribution with as many degrees of freedom as there are variables.")
  outlierTable$addColumnInfo(name = "case",     title = gettext("Case"), type = "string")
  outlierTable$addColumnInfo(name = "distance", title = "D\u00B2",       type = "number", format = "dp:3")
  outlierTable$addColumnInfo(name = "p",        title = gettext("p"),    type = "number", format = "dp:3;p:.001")
  modelContainer[["mahalanobisTable"]] <- outlierTable

  if (!ready) return()

  result <- .efaMahalanobisResult(dataset, options)
  if (is.character(result)) {
    outlierTable$setError(result)
    return()
  }

  cutoff   <- options[["mahalanobisOutlierPValue"]]
  outliers <- result[["distances"]][result[["distances"]][["p"]] < cutoff, ]
  outliers <- outliers[order(outliers[["distance"]], decreasing = TRUE), ]
  outlierTable$setData(outliers)

  if (result[["nComplete"]] < result[["nTotal"]])
    outlierTable$addFootnote(gettextf("The Mahalanobis distances are based on the %1$i cases without missing values (of %2$i cases).",
                                      result[["nComplete"]], result[["nTotal"]]))
  if (nrow(outliers) == 0)
    outlierTable$addFootnote(gettext("There are no multivariate outliers."))
}

.efaMahalanobisPlot <- function(modelContainer, dataset, options, ready) {
  if (!isTRUE(options[["mahalanobisOutlierPlot"]]) || !is.null(modelContainer[["mahalanobisPlot"]])) return()
  if (options[["dataType"]] != "raw") return() # the control is disabled, the Mahalanobis distances need raw data

  qqPlot <- createJaspPlot(title = gettext("Mahalanobis Distance Q-Q Plot"), width = 480, height = 320)
  qqPlot$dependOn(c("mahalanobisOutlierPlot", "mahalanobisOutlierPValue"))
  qqPlot$position <- 6
  modelContainer[["mahalanobisPlot"]] <- qqPlot

  if (!ready) return()

  result <- .efaMahalanobisResult(dataset, options)
  if (is.character(result)) {
    qqPlot$setError(result)
    return()
  }

  plotObject <- try(.efaMahalanobisQQPlot(result, options[["mahalanobisOutlierPValue"]]), silent = TRUE)
  if (isTryError(plotObject)) {
    qqPlot$setError(gettextf("The plot could not be made. Internal error message: %s", .extractErrorMessage(plotObject)))
    return()
  }
  qqPlot$plotObject <- plotObject
}

.efaMahalanobisQQPlot <- function(result, cutoff) {

  distances <- result[["distances"]][order(result[["distances"]][["distance"]]), ]
  distances[["theoretical"]] <- stats::qchisq(stats::ppoints(nrow(distances)), df = result[["df"]])

  # label the worst outliers
  outliers <- distances[distances[["p"]] < cutoff, ]
  labelled <- utils::tail(outliers, 5)

  plot <- ggplot2::ggplot(distances, ggplot2::aes(x = theoretical, y = distance)) +
    ggplot2::geom_abline(intercept = 0, slope = 1, colour = "grey") +
    ggplot2::geom_point(size = 2) +
    ggplot2::labs(x = gettext("Chi-square quantiles"), y = "Mahalanobis D\u00B2") +
    ggplot2::scale_x_continuous(breaks = jaspGraphs::getPrettyAxisBreaks(distances[["theoretical"]])) +
    ggplot2::scale_y_continuous(breaks = jaspGraphs::getPrettyAxisBreaks(c(distances[["distance"]], distances[["theoretical"]]))) +
    jaspGraphs::geom_rangeframe() +
    jaspGraphs::themeJaspRaw()

  if (nrow(labelled) > 0)
    plot <- plot + ggplot2::geom_text(data = labelled, ggplot2::aes(label = case), hjust = 1.4, size = 3.5)

  return(plot)
}

.efaAntiImageCorrelation <- function(modelContainer, dataset, options, ready) {

  if (!options[["antiImageCorrelationMatrix"]] || !is.null(modelContainer[["antiMatrix"]])) return()

  antiMatrix <- createJaspTable(gettext("Anti-Image Correlation Matrix"))
  antiMatrix$dependOn("antiImageCorrelationMatrix")
  antiMatrix$addColumnInfo(name = "col1", title = "", type = "string")
  antiMatrix$position <- 0.9
  modelContainer[["antiMatrix"]] <- antiMatrix

  if (!ready) return()

  if (any(options$variables.types %in% c("ordinal", "nominal")) && options[["baseDecompositionOn"]] == "polychoricTetrachoricCorrelationMatrix") {
    polyTetraCor <- .efaComputePolyCorMatrix(modelContainer, dataset, options)
    if (is.null(polyTetraCor)) return()
    kmo <- psych::KMO(polyTetraCor)
  } else {
    if (options[["dataType"]] == "raw")
      kmo <- psych::KMO(dataset)
    else
      kmo <- psych::KMO(cov2cor(as.matrix(dataset)))
  }

  imCor <- kmo$Image
  imCor[upper.tri(imCor)] <- NA
  cols <- ncol(imCor)
  antiMatrix[["col1"]] <- options[["variables"]] # fill the rows

  for (i in 1:cols) {
    value <- paste0("value", i)
    antiMatrix$addColumnInfo(name = value, title = options[["variables"]][i], type = "number", format = "dp:3")
    antiMatrix[[value]] <- imCor[, i]
  }

  return()
}

.efaGoodnessOfFitTable <- function(modelContainer, dataset, options, ready) {
  if (!is.null(modelContainer[["goodnessOfFitTable"]])) return()

  goodnessOfFitTable <- createJaspTable(title = gettext("Chi-Squared Test"))
  goodnessOfFitTable$addColumnInfo(name = "model", title = "",                 type = "string")
  goodnessOfFitTable$addColumnInfo(name = "chisq", title = gettext("Value"),   type = "number", format = "dp:3")
  goodnessOfFitTable$addColumnInfo(name = "df",    title = gettext("df"),      type = "integer")
  goodnessOfFitTable$addColumnInfo(name = "p",     title = gettext("p"),       type = "number", format = "dp:3;p:.001")
  goodnessOfFitTable$position <- 1

  modelContainer[["goodnessOfFitTable"]] <- goodnessOfFitTable

  if (!ready) return()

  efaResults <- .efaComputeResults(modelContainer, dataset, options)
  if (modelContainer$getError()) return()

  goodnessOfFitTable[["model"]] <- "Model"
  goodnessOfFitTable[["chisq"]] <- efaResults$STATISTIC
  goodnessOfFitTable[["df"]]    <- efaResults$dof
  goodnessOfFitTable[["p"]]     <- efaResults$PVAL

  if (efaResults$dof < 0)
    goodnessOfFitTable$addFootnote(message = gettext("Degrees of freedom below 0, model is unidentified."), symbol = gettext("<em>Warning:</em>"))
}

.efaLoadingsTable <- function(modelContainer, dataset, options, ready) {

  if (!is.null(modelContainer[["loadingsTable"]]))
    return()

  # with an oblique rotation the loadings are the pattern matrix (see the structure matrix table)
  loadingsTitle <- if (options[["rotationMethod"]] == "oblique") gettext("Factor Loadings (Pattern Matrix)") else gettext("Factor Loadings")
  loadingsTable <- createJaspTable(loadingsTitle)
  loadingsTable$dependOn(c("loadingsDisplayLimit", "loadingOrder"))
  loadingsTable$position <- 2

  loadingsTable$addColumnInfo(name = "var", title = "", type = "string")

  if (!ready || modelContainer$getError()) {
    modelContainer[["loadingsTable"]] <- loadingsTable
    return()
  }

  efaResults <- modelContainer[["model"]][["object"]]
  loads <- loadings(efaResults)

  # pattern and structure matrix only differ for an oblique rotation with more than one factor
  if (options[["rotationMethod"]] == "oblique" && ncol(loads) > 1)
    loadingsTable$title <- gettext("Factor Loadings (Pattern Matrix)")

  for (i in seq_len(ncol(loads))) {
    loadingsTable$addColumnInfo(name = paste0("c", i), title = gettextf("Factor %i", i), type = "number", format = "dp:3")
  }

  loadingsTable$addColumnInfo(name = "h2",  title = gettext("Communality"), type = "number", format = "dp:3")
  loadingsTable$addColumnInfo(name = "uni", title = gettext("Uniqueness"),  type = "number", format = "dp:3")

  # psych does not rotate a single factor
  if (options[["rotationMethod"]] == "orthogonal" && options[["rotationMethodOrthogonal"]] == "none") {
    loadingsTable$addFootnote(message = gettext("No rotation method applied."))
  } else if (ncol(loads) == 1) {
    loadingsTable$addFootnote(message = gettext("No rotation applied, because there is only one factor."))
  } else {
    rotationSelector <- if (options[["rotationMethod"]] == "orthogonal") {
      "rotationMethodOrthogonal"
    } else {
      "rotationMethodOblique"
    }

    message <- gettextf("Applied rotation method is %1$s.", options[[rotationSelector]])
    loadingsTable$addFootnote(message = message)
  }

  if (options[["baseDecompositionOn"]] == "covarianceMatrix")
    loadingsTable$addFootnote(gettext("The analysis is based on the covariance matrix, so the loadings are in the units of the variables, and the communalities and uniquenesses in squared units."))

  loadings <- unclass(loads)
  loadings[abs(loads) < options[["loadingsDisplayLimit"]]] <- NA_real_

  df <- cbind.data.frame(
    var = rownames(loads),
    as.data.frame(loadings),
    h2  = efaResults[["communality"]],
    uni = efaResults[["uniquenesses"]]
  )
  rownames(df) <- NULL
  loadingCols <- paste0("c", seq_len(ncol(loads)))
  colnames(df)[2:(1 + ncol(loads))] <- loadingCols

  # "variables" is the default output
  if (options[["loadingOrder"]] == "size")
    df <- df[do.call(order, c(abs(df[loadingCols]), na.last = TRUE, decreasing = TRUE)), ]

  loadingsTable$setData(df)
  modelContainer[["loadingsTable"]] <- loadingsTable

}

.efaStructureTable <- function(modelContainer, dataset, options, ready) {
  # only for oblique rotations (the checkbox is disabled otherwise, but may still be TRUE)
  if (!options[["factorStructure"]] || options[["rotationMethod"]] != "oblique" || !is.null(modelContainer[["structureTable"]])) return()
  structureTable <- createJaspTable(gettext("Factor Loadings (Structure Matrix)"))
  structureTable$dependOn(c("loadingsDisplayLimit", "factorStructure"))
  structureTable$position <- 2.5
  structureTable$addColumnInfo(name = "var", title = "", type = "string")
  modelContainer[["structureTable"]] <- structureTable

  if (!ready || modelContainer$getError()) return()

  efaResults <- modelContainer[["model"]][["object"]]

  # psych does not rotate a single factor
  if (options$rotationMethod == "orthogonal" && options$rotationMethodOrthogonal == "none") {
    structureTable$addFootnote(message = gettext("No rotation method applied."))
  } else if (efaResults$factors == 1) {
    structureTable$addFootnote(message = gettext("No rotation applied, because there is only one factor."))
  } else {
    rotationSelector <- if (options[["rotationMethod"]] == "orthogonal") {
      "rotationMethodOrthogonal"
    } else {
      "rotationMethodOblique"
    }

    message <- gettextf("Applied rotation method is %1$s.", options[[rotationSelector]])
    structureTable$addFootnote(message = message)
  }

  loads <- efaResults$Structure
  structureTable[["var"]] <- rownames(loads)

  for (i in 1:ncol(loads)) {
    # fix weird "all true" issue
    if (all(abs(loads[, i]) < options$loadingsDisplayLimit)) {
      structureTable$addColumnInfo(name = paste0("c", i), title = gettextf("Factor %i", i), type = "string")
      structureTable[[paste0("c", i)]] <- rep("", nrow(loads))
    } else {
      structureTable$addColumnInfo(name = paste0("c", i), title = gettextf("Factor %i", i), type = "number", format = "dp:3")
      structureTable[[paste0("c", i)]] <- ifelse(abs(loads[, i]) < options$loadingsDisplayLimit, NA, loads[ ,i])
    }
  }
}

# Returns the Schmid-Leiman solution of an oblique factor solution (see psych::schmid), or an error message
.efaSchmidLeimanResult <- function(efaResults, options) {

  if (options[["manualNumberOfFactors"]] < 3)
    return(gettext("The Schmid-Leiman transformation needs at least three factors."))

  # without an oblique rotation there are no factor correlations (psych::schmid would then treat the loadings as data)
  if (options[["rotationMethod"]] != "oblique" || is.null(efaResults[["Phi"]]))
    return(gettext("The Schmid-Leiman transformation needs an oblique rotation."))

  result <- try(suppressMessages(psych::schmid(efaResults, fm = efaResults[["fm"]])))
  if (isTryError(result))
    return(gettextf("The Schmid-Leiman transformation failed. Internal error message: %s", .extractErrorMessage(result)))

  # the uniquenesses of psych::schmid are 1 - h2, which is only right for a correlation matrix
  return(list(solution = result[["sl"]], generalLoadings = as.numeric(result[["gloading"]]), nFactors = ncol(efaResults[["loadings"]]),
              uniquenesses = as.numeric(efaResults[["uniquenesses"]])))
}

.efaSchmidLeimanTables <- function(modelContainer, dataset, options, ready) {
  if (!isTRUE(options[["schmidLeimanTransformation"]]) || !is.null(modelContainer[["schmidLeimanTable"]])) return()
  # only for oblique rotations with at least three factors (the checkbox is disabled otherwise, but may still be TRUE)
  if (options[["rotationMethod"]] != "oblique" || options[["manualNumberOfFactors"]] < 3) return()

  schmidTable <- createJaspTable(gettext("Schmid-Leiman Solution"))
  schmidTable$dependOn("schmidLeimanTransformation")
  schmidTable$position <- 2.6
  schmidTable$info <- gettext("Loadings of the variables on the general factor and on the group factors that are orthogonal to it (residualized), with the communalities (h\u00B2), the uniquenesses (u\u00B2) and the proportion of the common variance that is due to the general factor (p\u00B2).")
  schmidTable$addColumnInfo(name = "var", title = "", type = "string")
  modelContainer[["schmidLeimanTable"]] <- schmidTable

  generalTable <- createJaspTable(gettext("Schmid-Leiman General Factor Loadings"))
  generalTable$dependOn("schmidLeimanTransformation")
  generalTable$position <- 2.7
  generalTable$info <- gettext("Loadings of the first-order factors of the oblique solution on the general factor.")
  generalTable$addColumnInfo(name = "factor", title = "",                        type = "string")
  generalTable$addColumnInfo(name = "g",      title = gettext("General factor"), type = "number", format = "dp:3")
  modelContainer[["schmidLeimanGeneralTable"]] <- generalTable

  if (!ready || modelContainer$getError()) return()

  result <- .efaSchmidLeimanResult(modelContainer[["model"]][["object"]], options)
  if (is.character(result)) {
    schmidTable$setError(result)
    generalTable$setError(result)
    return()
  }

  solution    <- result[["solution"]]
  groupFactor <- seq_len(result[["nFactors"]])

  schmidTable$addColumnInfo(name = "g", title = gettext("General factor"), type = "number", format = "dp:3")
  for (i in groupFactor)
    schmidTable$addColumnInfo(name = paste0("f", i), title = gettextf("Factor %i", i), overtitle = gettext("Residualized Group Factors"), type = "number", format = "dp:3")
  schmidTable$addColumnInfo(name = "h2", title = "h\u00B2", type = "number", format = "dp:3")
  schmidTable$addColumnInfo(name = "u2", title = "u\u00B2", type = "number", format = "dp:3")
  schmidTable$addColumnInfo(name = "p2", title = "p\u00B2", type = "number", format = "dp:3")

  schmidTable[["var"]] <- rownames(solution)
  schmidTable[["g"]]   <- solution[, "g"]
  for (i in groupFactor)
    schmidTable[[paste0("f", i)]] <- solution[, paste0("F", i, "*")]
  schmidTable[["h2"]] <- solution[, "h2"]
  schmidTable[["u2"]] <- result[["uniquenesses"]]
  schmidTable[["p2"]] <- solution[, "p2"]
  schmidTable$addFootnote(gettextf("The Schmid-Leiman transformation is based on the oblique factor solution (rotation method %s).", options[["rotationMethodOblique"]]))
  if (options[["baseDecompositionOn"]] == "covarianceMatrix")
    schmidTable$addFootnote(gettext("The analysis is based on the covariance matrix, so the loadings are in the units of the variables, and the communalities and uniquenesses in squared units."))
  if (isTRUE(any(abs(result[["generalLoadings"]]) >= 0.999, na.rm = TRUE)))
    schmidTable$addFootnote(gettext("The loading of at least one factor on the general factor is (almost) 1, so that factor has (almost) no variance of its own. This can indicate a Heywood case."),
                            symbol = gettext("<em>Warning:</em>"))

  generalTable[["factor"]] <- gettextf("Factor %i", groupFactor)
  generalTable[["g"]]      <- result[["generalLoadings"]]
}

.efaEigenTable <- function(modelContainer, dataset, options, ready) {

  if (!is.null(modelContainer[["eigenTable"]])) return()

  eigenTable <- createJaspTable(gettext("Factor Characteristics"))
  eigenTable$addColumnInfo(name = "comp",       title = "",                    type = "string")
  eigenTable$addColumnInfo(name = "eigenvalue", title = gettext("Eigenvalue"), type = "number")

  # if a rotation is used, the table needs more columns
  rotate <- options[[if (options[["rotationMethod"]] == "orthogonal") "rotationMethodOrthogonal" else "rotationMethodOblique"]]
  if (rotate != "none") {
    overTitleA <- gettext("Unrotated solution")
    overTitleB <- gettext("Rotated solution")
    eigenTable$addColumnInfo(name = "sslU", title = gettext("SumSq. Loadings"),  type = "number", overtitle = overTitleA)
    eigenTable$addColumnInfo(name = "propU", title = gettext("Proportion var."), type = "number", overtitle = overTitleA)
    eigenTable$addColumnInfo(name = "cumpU", title = gettext("Cumulative"),      type = "number", overtitle = overTitleA)
    eigenTable$addColumnInfo(name = "sslR", title = gettext("SumSq. Loadings"),  type = "number", overtitle = overTitleB)
    eigenTable$addColumnInfo(name = "propR", title = gettext("Proportion var."), type = "number", overtitle = overTitleB)
    eigenTable$addColumnInfo(name = "cumpR", title = gettext("Cumulative"),      type = "number", overtitle = overTitleB)
  } else {
    eigenTable$addColumnInfo(name = "sslU", title = gettext("SumSq. Loadings"),  type = "number")
    eigenTable$addColumnInfo(name = "propU", title = gettext("Proportion var."), type = "number")
    eigenTable$addColumnInfo(name = "cumpU", title = gettext("Cumulative"),      type = "number")
  }

  eigenTable$position <- 3

  modelContainer[["eigenTable"]] <- eigenTable

  if (!ready || modelContainer$getError()) return()

  efaResults <- modelContainer[["model"]][["object"]]


  dataEigen  <- efaResults$e.values
  Vaccounted <- efaResults[["Vaccounted"]]
  idx        <- seq_len(efaResults[["factors"]])

  sslUnrotated <- try(.efaUnrotatedSsLoadings(efaResults, options))
  if (isTryError(sslUnrotated)) {
    eigenTable$setError(gettextf("The unrotated solution could not be computed. Internal error message: %s",
                                 .extractErrorMessage(sslUnrotated)))
    return()
  }

  matrixLabel <- switch(options[["baseDecompositionOn"]],
                        "correlationMatrix"                      = gettext("correlation matrix"),
                        "covarianceMatrix"                       = gettext("covariance matrix"),
                        "polychoricTetrachoricCorrelationMatrix" = gettext("polychoric/tetrachoric correlation matrix"))
  eigenTable$addFootnote(gettextf("The eigenvalues are those of the %s.", matrixLabel))

  eigenTable[["comp"]]       <- paste("Factor", idx)
  eigenTable[["eigenvalue"]] <- dataEigen[idx]
  eigenTable[["sslU"]]       <- sslUnrotated[idx]
  eigenTable[["propU"]]      <- sslUnrotated[idx] / sum(dataEigen)
  eigenTable[["cumpU"]]      <- cumsum(sslUnrotated)[idx] / sum(dataEigen)
  if (rotate != "none") {
    eigenTable[["sslR"]] <- Vaccounted["SS loadings", idx]
    eigenTable[["propR"]] <- Vaccounted["Proportion Var", idx]
    eigenTable[["cumpR"]] <- if (efaResults[["factors"]] == 1L) Vaccounted["Proportion Var", idx] else Vaccounted["Cumulative Var", idx]
  }
  # psych: with correlated factors, SS loadings = diag(Phi %*% t(P) %*% P) = column sums of pattern * structure
  if (options[["rotationMethod"]] == "oblique" && efaResults[["factors"]] > 1L)
    eigenTable$addFootnote(gettext("With an oblique rotation, the sums of squared loadings take the factor correlations into account (sum of pattern \u00D7 structure loadings), so they add up to the total explained variance. Proportion var. is this sum divided by the total variance (the number of variables for a correlation matrix)."))
}

# psych::fa only returns the sums of squared loadings of the rotated solution. The extraction does not depend on
# the rotation, so the unrotated solution is refitted from the matrix stored in the result.
.efaUnrotatedSsLoadings <- function(efaResults, options) {
  unrotated <- efaResults

  if (efaResults[["rotation"]] != "none" && efaResults[["factors"]] > 1L) {
    unrotated <- suppressWarnings(psych::fa(
      r        = efaResults[["r"]],
      nfactors = efaResults[["factors"]],
      rotate   = "none",
      scores   = "none",
      covar    = options[["baseDecompositionOn"]] == "covarianceMatrix",
      fm       = efaResults[["fm"]],
      n.obs    = efaResults[["n.obs"]],
      np.obs   = efaResults[["np.obs"]]
    ))
  }

  return(colSums(unclass(unrotated[["loadings"]])^2))
}

.efaCorrTable <- function(modelContainer, dataset, options, ready) {

  # only for oblique rotations (the checkbox is disabled otherwise, but may still be TRUE)
  if (!options[["factorCorrelations"]] || options[["rotationMethod"]] != "oblique" || !is.null(modelContainer[["correlationTable"]])) return()
  correlationTable <- createJaspTable(gettext("Factor Correlations"))
  correlationTable$dependOn("factorCorrelations")
  correlationTable$addColumnInfo(name = "col", title = "", type = "string")
  correlationTable$position <- 4
  modelContainer[["correlationTable"]] <- correlationTable

  if (!ready || modelContainer$getError()) return()

  efaResult <- modelContainer[["model"]][["object"]]

  if (efaResult$factors == 1 || options$rotationMethod == "orthogonal") {
    # no factor correlation matrix when rotation specified uncorrelated factors!
    cors <- diag(efaResult$factors)
  } else {
    cors <- zapsmall(efaResult$Phi)
  }

  dims <- ncol(cors)

  correlationTable[["col"]] <- paste("Factor", 1:dims)

  for (i in 1:dims) {
    thisname <- paste("Factor", i)
    correlationTable$addColumnInfo(name = thisname, title = thisname, type = "number", format = "dp:3")
    correlationTable[[thisname]] <- cors[,i]
  }

}

.efaAdditionalFitTable <- function(modelContainer, dataset, options, ready) {

  if (!options[["fitIndices"]] || !is.null(modelContainer[["fitTable"]])) return()
  fitTable <- createJaspTable(gettext("Additional fit indices"))
  fitTable$dependOn("fitIndices")
  fitTable$addColumnInfo(name = "RMSEA",   title = gettext("RMSEA"), type = "number", format = "dp:3")
  fitTable$addColumnInfo(name = "RMSEAci", title = gettextf("RMSEA 90%% confidence"),   type = "string")
  fitTable$addColumnInfo(name = "SRMR",    title = gettext("SRMR"),   type = "number", format = "dp:3")
  fitTable$addColumnInfo(name = "TLI",     title = gettext("TLI"),   type = "number", format = "dp:3")
  fitTable$addColumnInfo(name = "CFI",     title = gettext("CFI"),   type = "number", format = "dp:3")
  fitTable$addColumnInfo(name = "BIC",     title = gettext("BIC"),   type = "number", format = "dp:3")

  fitTable$position <- 4.5
  modelContainer[["fitTable"]] <- fitTable

  if (!ready || modelContainer$getError()) return()

  efaResults <- modelContainer[["model"]][["object"]]

  # store in obj
  rmsealo <- if (is.null(efaResults$RMSEA[2])) "." else round(efaResults$RMSEA[2], 3)
  rmseahi <- if (is.null(efaResults$RMSEA[3])) "." else round(efaResults$RMSEA[3], 3)

  fitTable[["RMSEA"]]   <- if (is.null(efaResults$RMSEA[1])) NA  else efaResults$RMSEA[1]
  fitTable[["RMSEAci"]] <- paste(rmsealo, "-", rmseahi)
  fitTable[["TLI"]]     <- if (is.null(efaResults$TLI))      NA  else efaResults$TLI
  fitTable[["BIC"]]     <- if (is.null(efaResults$BIC))      NA  else efaResults$BIC

  # SRMR, see Hu and Bentler (1998)
  if (is.null(efaResults$Phi)) {
    phi <- diag(efaResults$factors)
  } else {
    phi <- efaResults$Phi
  }

  impl <- efaResults$loadings[] %*% phi %*% t(efaResults$loadings[]) + diag(diag(efaResults$residual))
  cmat_data <- efaResults$r
  lobs <-  cmat_data[!lower.tri(cmat_data)]
  limp <-  impl[!lower.tri(impl)]
  fitTable[["SRMR"]] <- sqrt(mean((limp - lobs)^2))

  # CFI (see Hu & Bentler, 1998)
  d0 <- efaResults$null.chisq - efaResults$null.dof
  dmod <- efaResults$STATISTIC - efaResults$dof
  fitTable[["CFI"]] <- 1 - (max(dmod, 0) / max(d0, dmod, 0))

}


.efaResidualTable <- function(modelContainer, options, ready) {

  if (!options[["residualMatrix"]] || !is.null(modelContainer[["residualTable"]])) return()
  residualTable <- createJaspTable(gettext("Residual Matrix"))
  residualTable$dependOn("residualMatrix")
  residualTable$addColumnInfo(name = "col1", title = "", type = "string")
  residualTable$position <- 5
  modelContainer[["residualTable"]] <- residualTable

  if (!ready || modelContainer$getError()) return()

  efaResult <- modelContainer[["model"]][["object"]]

  residuals <- efaResult$residual
  cols <- ncol(residuals)
  residualTable[["col1"]] <- options[["variables"]] # fill the rows

  for (i in 1:cols) {
    value <- paste0("value", i)
    residualTable$addColumnInfo(name = value, title = options[["variables"]][i], type = "number", format = "dp:3")
    residualTable[[value]] <- residuals[, i]
  }

}


.efaPathDiagram <- function(modelContainer, dataset, options, ready){
  if (!options[["pathDiagram"]] || !is.null(modelContainer[["path"]])) return()

  # Create plot object
  n_var <- length(options$variables)
  path <- createJaspPlot(title = gettext("Path Diagram"), width = 480, height = ifelse(n_var < 2, 300, 1 + 299 * (n_var / 5)))
  path$dependOn(c("pathDiagram", "loadingsDisplayLimit"))
  path$position <- 7
  modelContainer[["path"]] <- path
  if (!ready || modelContainer$getError()) return()

  # Get result info
  efaResult <- modelContainer[["model"]][["object"]]
  LY <- as.matrix(loadings(efaResult))
  TE <- diag(efaResult$uniqueness)
  # factor correlations as in the Factor Correlations table: Phi, not r.scores (correlations of the estimated
  # factor scores, which differ from Phi and are nonzero even for orthogonal rotations)
  PS <- if (efaResult$factors > 1 && options[["rotationMethod"]] == "oblique") efaResult$Phi

  # Variable names
  # factors, not components: F1, F2, ... (the tables say "Factor 1", ...)
  factors <- paste0("F", seq_len(ncol(LY)))
  labels  <- rownames(LY)

  # Number of variables:
  nFactor    <- length(factors)
  nIndicator <- length(labels)
  nTotal     <- nFactor + nIndicator

  # Make layout:
  # For each manifest, find strongest loading:
  strongest <- apply(abs(LY), 1, which.max)
  ord       <- order(strongest)

  # Reshuffle labels and LY:
  labels <- labels[ord]
  LY     <- LY[ord,]

  # Edgelist:
  # Factor loadings
  E_loadings <- data.frame(
    from   = rep(factors, each = nIndicator),
    to     = rep(labels, nFactor),
    weight = c(LY),
    stringsAsFactors = FALSE
  )

  # Residuals:
  E_resid <- data.frame(
    from   = labels,
    to     = labels,
    weight = diag(TE)[ord]
  )

  # Factor correlations (none for one factor or an orthogonal rotation):
  if (is.null(PS)) {
    E_cor <- data.frame(from = character(0), to = character(0), weight = numeric(0))
  } else {
    E_cor <- data.frame(
      from   = c(factors[col(PS)]),
      to     = c(factors[row(PS)]),
      weight = c(PS),
      stringsAsFactors = FALSE
    )
    E_cor <- E_cor[E_cor$from != E_cor$to, ]
  }

  # Combine everything:
  edge_df <- rbind(E_loadings, E_resid, E_cor)

  # Make the layout:
  sq <- function(x) seq(-1, 1, length.out = x + 2)[-c(1, x + 2)]

  layout_mat <- cbind(
    c(rep(-1, nFactor), rep(1, nIndicator)),
    c(sq(nFactor),      sq(nIndicator))
  )

  # Compute curvature of correlations:
  dist <- numeric(0)
  if (nrow(E_cor) > 0) {
    # Numeric edgelist:
    E_cor_numeric <- cbind(match(E_cor$from, factors), match(E_cor$to, factors))

    # Compute distance:
    dist <- abs(layout_mat[E_cor_numeric[,1], 2] - layout_mat[E_cor_numeric[,2], 2])
    min <- 2
    max <- 8

    # Scale to max:
    dist <- min + dist / (max(dist)) * (max - min)
    if (length(unique(dist)) == 1) {
      dist[] <- mean(c(max, min))
    }

    # Scale to plot width:
    Scale <- sqrt(path$width^2 + path$height^2) / sqrt(480^2 + 300^2)
    dist <- 1 / Scale * dist
  }

  # Curvature:
  curve <- c(rep(0, nrow(E_loadings)), rep(0, nrow(E_resid)), dist)

  # Edge connectpoints:
  ECP <- matrix(NA, nrow(edge_df), 2)
  ECP[nrow(E_loadings) + nrow(E_resid) + seq_len(nrow(E_cor)), 1:2] <- 1.5 * pi
  ECP[seq_len(nrow(E_loadings)), 2] <- 1.5 * pi

  # Loop rotation:
  loopRotation <- 0.5*pi

  # bidirectional:
  bidir <- c(rep(FALSE, nrow(E_loadings) + nrow(E_resid)), rep(TRUE, nrow(E_cor)))

  # Shape:
  shape <- c(rep("circle", nFactor), rep("rectangle", nIndicator))

  # Size:
  size1 <- c(rep(12, nFactor), rep(30, nIndicator))
  size2 <- c(rep(12, nFactor), rep( 7, nIndicator))

  # Plot:
  label.scale.equal <- c(rep(1, nFactor),rep(2, nIndicator))

  path$plotObject <- jaspBase:::.suppressGrDevice(qgraph::qgraph(
    input               = edge_df,
    layout              = layout_mat,
    directed            = TRUE,
    bidirectional       = bidir,
    residuals           = TRUE,
    residScale	        = 10,
    labels              = c(factors,labels),
    curve               = curve,
    curveScale          = FALSE,
    edgeConnectPoints   = ECP,
    loopRotation        = loopRotation,
    shape               = shape,
    vsize               = size1,
    vsize2              = size2,
    label.scale.equal   = label.scale.equal,
    residScale          = 2,
    mar                 = c(5,10,5,12),
    normalize           = FALSE,
    label.fill.vertical = 0.75,
    cut                 = options$loadingsDisplayLimit,
    bg                  = "transparent"
  ))

}

