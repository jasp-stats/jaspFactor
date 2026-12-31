#
# Copyright (C) 2013-2019 University of Amsterdam
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.	If not, see <http://www.gnu.org/licenses/>.
#

principalComponentAnalysisInternal <- function(jaspResults, dataset, options, ...) {

  jaspResults$addCitation("Revelle, W. (2018) psych: Procedures for Personality and Psychological Research, Northwestern University, Evanston, Illinois, USA, https://CRAN.R-project.org/package=psych Version = 1.8.12.")


  ready   <- length(options$variables) > 1

  # handle dataset
  dataset <- .pcaAndEfaHandleData(dataset, options, ready)

  .pcaAndEfaDataCovarianceCheck(dataset, options, ready)


  if (ready)
    .pcaCheckErrors(dataset, options)


  modelContainer <- .pcaModelContainer(jaspResults)

  # output functions
  .pcaGoodnessOfFitTable(   modelContainer, dataset, options, ready)
  .pcaLoadingsTable(        modelContainer, dataset, options, ready)
  .pcaStructureTable(       modelContainer, dataset, options, ready)
  .pcaEigenTable(           modelContainer, dataset, options, ready)
  .pcaCorrTable(            modelContainer, dataset, options, ready)
  .pcaResidualTable(        modelContainer, dataset, options, ready)
  .efaKMOtest(              modelContainer, dataset, options, ready)
  .efaBartlett(             modelContainer, dataset, options, ready)
  .efaMardia(               modelContainer, dataset, options, ready)
  .efaMahalanobisTable(     modelContainer, dataset, options, ready)
  .efaMahalanobisPlot(      modelContainer, dataset, options, ready)
  .efaAntiImageCorrelation( modelContainer, dataset, options, ready)
  .pcaPathDiagram(          modelContainer, dataset, options, ready)

  # data saving
  .pcaAndEfaAddScoresToData(jaspResults, modelContainer, dataset, options, ready)

}

# Preprocessing functions ----

.pcaAndEfaHandleData <- function(dataset, options, ready) {

  if (!ready) return()

  if (options[["dataType"]] == "raw") {
    dataset <- dataset[, unlist(options[["variables"]])] # reorder the columns to equal the order in the variables list, otherwise they will be sorted somewhat alphabetically
    if (options[["naAction"]] == "listwise") {
      dataset <- dataset[complete.cases(dataset), ]
    }
    dataset[] <- lapply(dataset, .pcaAndEfaCoerceToNumeric) # the psych-package wants data to be numeric
    return(dataset)
  } else { # if variance covariance matrix as input
    columnIndices <- sapply(options$variables, jaspBase:::columnIndexInData) + 1 # cpp starts at 0
    # reorder the dataset columns because the columnIndices are determined based on the "unloaded" data,
    # meaning the loaded data columns are ordered somewhat alphabetically
    dataset <- dataset[, names(columnIndices)]
    dataset <- dataset[columnIndices, ]
    dataset[] <- lapply(dataset, .pcaAndEfaCoerceToNumeric)
    rownames(dataset) <- colnames(dataset)
    return(dataset)
  }
}

# Returns an error message if the variable types cannot be used with the polychoric/tetrachoric correlation matrix, else NULL.
# Polychoric correlations need ordered categories, so nominal variables can only be used if they have two categories (tetrachoric).
# psych::mixedCor stops if the ordinal variables have more than 8 categories, where it counts the categories as max - min + 1 over all
# ordinal variables together. It only checks this if there are at least two ordinal variables, or an ordinal and a nominal variable;
# a single ordinal variable without nominal variables is fine.
.pcaAndEfaPolyCorMessage <- function(dataset, options) {

  vars     <- unlist(options[["variables"]])
  varTypes <- unlist(options[["variables.types"]])
  messages <- character(0)

  nominals <- vars[varTypes == "nominal"]
  if (length(nominals) > 0) {
    nLevels <- sapply(dataset[, nominals, drop = FALSE], function(x) length(unique(na.omit(x))))
    tooMany <- nominals[nLevels > 2]
    if (length(tooMany) > 0) {
      messages <- c(messages, gettextf(
        "The polychoric/tetrachoric correlation matrix cannot be computed because the nominal variable(s) %s have more than two categories. Please change the type of these variables to ordinal.",
        paste(decodeColNames(tooMany), collapse = ", ")))
    }
  }

  ordinals      <- vars[varTypes == "ordinal"]
  maxCategories <- 8L
  if (length(ordinals) >= 2 || (length(ordinals) >= 1 && length(nominals) >= 1)) {
    dataOrdinal <- dataset[, ordinals, drop = FALSE]
    nCategories <- function(x) suppressWarnings(diff(range(x, na.rm = TRUE)) + 1)

    if (nCategories(unlist(dataOrdinal, use.names = FALSE)) > maxCategories) {
      tooMany <- ordinals[sapply(dataOrdinal, nCategories) > maxCategories]
      if (length(tooMany) > 0) {
        messages <- c(messages, gettextf(
          "The polychoric/tetrachoric correlation matrix cannot be computed because the ordinal variable(s) %1$s have more than %2$i categories. Please base the analysis on the correlation matrix instead, or change the type of these variables to scale.",
          paste(decodeColNames(tooMany), collapse = ", "), maxCategories))
      } else { # the variables use different codes, e.g., 1-5 and 6-10
        messages <- c(messages, gettextf(
          "The polychoric/tetrachoric correlation matrix cannot be computed because the category codes of the ordinal variable(s) %1$s together span more than %2$i values. Please recode the variables so that they use the same codes, or base the analysis on the correlation matrix instead.",
          paste(decodeColNames(ordinals), collapse = ", "), maxCategories))
      }
    }
  }

  if (length(messages) == 0)
    return(NULL)

  return(paste(messages, collapse = " "))
}

.pcaAndEfaCoerceToNumeric <- function(x) {

  if (is.numeric(x))
    return(as.numeric(x))

  xChar <- as.character(x)
  xNum  <- suppressWarnings(as.numeric(xChar))

  if (is.factor(x) || is.ordered(x)) {
    nonMissing <- !is.na(xChar)

    if (all(!is.na(xNum[nonMissing])))
      return(xNum)

    return(as.numeric(x))
  }

  return(xNum)
}




.pcaAndEfaDataCovarianceCheck <- function(dataset, options, ready, cfa = FALSE) {

  if (!ready) return()

  if (options[["dataType"]] == "raw") {
    return(dataset)
  }

  # possible data matrix?
  if ((nrow(dataset) != ncol(dataset)))
    .quitAnalysis(gettext("Input data does not seem to be a square matrix! Please check the format of the input data."))

  if (!all(dataset[lower.tri(dataset)] == t(dataset)[lower.tri(dataset)]))
    .quitAnalysis(gettext("Input data does not seem to be a symmetric matrix! Please check the format of the input data and possibly the order of the variables."))

  mat <- try(as.matrix(dataset))
  if (inherits(mat, "try-error"))
    .quitAnalysis(gettext("All cells must be numeric."))

  .hasErrors(mat, type = "varCovMatrix", message='default', exitAnalysisIfErrors = TRUE)

  if (anyNA(mat)) {
    inds <- which(is.na(mat))
    mat <- mat[-inds, -inds]
    if (ncol(mat) < 3) {
      .quitAnalysis("Not enough valid columns to run this analysis")
    }
  }

  return(mat)
}

.pcaCheckErrors <- function(dataset, options, method = "pca") {

  customChecks <- list(
    function() {
      if (method == "numberOfFactors") return()

      manualCount <- ifelse(method == "efa", options$manualNumberOfFactors, options$manualNumberOfComponents)

      if (length(options$variables) > 0 && manualCount > length(options$variables)) {
        if (method == "efa")
          return(gettextf("Too many factors requested (%i) for the amount of included variables", manualCount))
        else
          return(gettextf("Too many components requested (%i) for the amount of included variables", manualCount))
      }
    },
    function() {
      if (nrow(dataset) < 3) {
        return(gettextf("Not enough valid cases (%i) to run this analysis", nrow(dataset)))
      }
    },
    function() {
      varianceZero <- sum(apply(dataset, 1, function(row) sd(row, na.rm = TRUE) == 0))
      if (varianceZero == nrow(dataset)) {
        return(gettext("Data not valid: variance is zero in each row"))
      }
    },
    function() {
      P <- ncol(dataset)
      if (P > nrow(dataset)) {
        return(gettext("Data not valid: there are more variables than observations"))
      }

      Np <- colSums(!is.na(dataset))
      error_variables <- names(Np)[Np < P]
      if (length(error_variables) > 0) {
        return(gettextf("Data not valid: too many missing values in variable(s) %s.",
                        paste(error_variables, collapse = ", ")))
      }

      S <- cor(dataset, use = "pairwise.complete.obs")
      if (all(S == 1, na.rm = TRUE)) {
        return(gettext("Data not valid: all variables are collinear"))
      }
    },
    function() {
      if (ncol(dataset) > 0 && nrow(dataset) <= ncol(dataset)) {
        return(gettext("Not more cases than number of variables. Is your data a variance-covariance matrix?"))
      }
    }
  )

  if (options[["dataType"]] == "raw") {
    error <- .hasErrors(dataset = dataset, type = c("infinity", "variance", "varCovData"), custom = customChecks,
                        exitAnalysisIfErrors = TRUE)
  }

  return()
}

.pcaModelContainer <- function(jaspResults, options) {
  if (!is.null(jaspResults[["modelContainer"]])) {
    modelContainer <- jaspResults[["modelContainer"]]
  } else {
    modelContainer <- createJaspContainer()
    modelContainer$dependOn(c("rotationMethod", "rotationMethodOrthogonal", "rotationMethodOblique", "variables", "variables.types",
                              "manualNumberOfComponents", "naAction", "baseDecompositionOn",
                              "dataType", "sampleSize"))
    jaspResults[["modelContainer"]] <- modelContainer
  }

  return(modelContainer)
}


# Results functions ----
.pcaComputeResults <- function(modelContainer, dataset, options, ready) {

  rotate <- options[[if (options[["rotationMethod"]] == "orthogonal") "rotationMethodOrthogonal" else "rotationMethodOblique"]]

  # see https://github.com/jasp-stats/jasp-test-release/issues/1500
  # GPArotation::GPFoblq does
  # Method <- paste("vgQ", method, sep = ".")
  # VgQ <- do.call(Method, append(list(L), methodArgs))
  # where Method is defined in psych... so this only works if you do library(psych) beforehand.
  # to work around this we temporarily assign this function to the global environment, if this rotation method is selected.
  if (rotate == "biquartimin") {
    tmp <- mget("vgQ.bimin", envir = .GlobalEnv, ifnotfound = NA)[[1L]]
    assign(x = "vgQ.bimin", value = psych::vgQ.bimin, envir = .GlobalEnv)
    on.exit({
      if (is.na(tmp)) {
        rm("vgQ.bimin", envir = .GlobalEnv)
      } else {
        # restore whatever was assigned before
        assign("vgQ.bimin", tmp, envir = .GlobalEnv)
      }
    })
  }
  corMethod <- switch(options[["baseDecompositionOn"]],
                      "correlationMatrix" = "cor",
                      "covarianceMatrix" = "cov",
                      "polychoricTetrachoricCorrelationMatrix" = "mixed")
  # pre-compute the mixedCor matrix for non-continuous data, because if not the psych package will try to automatically determine
  # the scaling level, and that is error-prone
  if (any(options$variables.types %in% c("ordinal", "nominal")) && options[["baseDecompositionOn"]] == "polychoricTetrachoricCorrelationMatrix") {
    polyCorErrmsg <- .pcaAndEfaPolyCorMessage(dataset, options)
    if (!is.null(polyCorErrmsg)) {
      modelContainer$setError(polyCorErrmsg)
      modelContainer[["model"]] <- createJaspState(NA)
      return(NA)
    }
    varTypes <- options$variables.types
    vars <- options$variables
    scales <- vars[varTypes == "scale"]
    ordinals <- vars[varTypes == "ordinal"]
    nominals <- vars[varTypes == "nominal"]
    dtUse <- try(psych::mixedCor(dataset, c = scales, p = ordinals, d = nominals)$rho)
  } else {
    dtUse <- dataset
  }


  if (isTryError(dtUse)) {
    errTxt <- .extractErrorMessage(dtUse)
    if (errTxt == "missing value where TRUE/FALSE needed" ||
        errTxt == "attempt to set 'rownames' on an object with no dimensions") {

      numLevels <- sapply(dataset, function(x) length(unique(x)))
      allSameLevels <- length(unique(numLevels)) == 1

      if (allSameLevels) {
        errmsgPolyCor <- gettextf(
          "Unfortunately, the estimation of the polychoric/tetrachoric correlation matrix failed. This is likely due to a small sample size. Internal error message: %s",
          errTxt)
      } else {
        maxLevels <- max(numLevels)
        restrictedLevels <- which(numLevels < maxLevels)
        restricedItems <- decodeColNames(colnames(dataset)[restrictedLevels])
        errmsgPolyCor <- gettextf("Unfortunately, the estimation of the polychoric/tetrachoric correlation matrix failed. This might be due to variable(s) %1$s not having the full range of response categories. Internal error message: %2$s",
                                  restricedItems, errTxt)
      }
    } else {
      errmsgPolyCor <- gettextf("Unfortunately, the estimation of the polychoric/tetrachoric correlation matrix failed. Internal error message: %s",
                                errTxt)
    }
    modelContainer$setError(errmsgPolyCor)

    pcaResult <- NA

  } else {
    pcaResult <- try(
      psych::principal(
        r        = dataset,
        nfactors = options[["manualNumberOfComponents"]],
        rotate   = rotate,
        scores   = TRUE,
        covar    = options$baseDecompositionOn == "covarianceMatrix",
        cor      = corMethod,
        n.obs    = ifelse(options[["dataType"]] == "raw", nrow(dataset), options[["sampleSize"]])
      ))

    if (isTryError(pcaResult)) {
      errmsg <- gettextf("Estimation failed. Internal error message: %s", .extractErrorMessage(pcaResult))
      # when polychoric corr matrix is used, the warning generated here is useful to know for the user
      warns <- warnings()
      warnmsg <- warns[grep("polychoric", warns)]
      if (length(warnmsg) > 0) {
        errmsg <- paste(errmsg, "\n Warning in: ", warnmsg, names(warnmsg))
      }
      modelContainer$setError(errmsg)
    }
  }

  modelContainer[["model"]] <- createJaspState(pcaResult)
  return(pcaResult)
}

# PC = principal (unrotated) component, RC = rotated component, for orthogonal and oblique rotations alike;
# psych does not rotate a single component, so that stays PC. (psych itself names some oblique solutions TC, e.g. oblimin.)
.pcaComponentPrefix <- function(options, nComponents) {
  rotated <- nComponents > 1 && !(options[["rotationMethod"]] == "orthogonal" && options[["rotationMethodOrthogonal"]] == "none")
  return(if (rotated) "RC" else "PC")
}

# Output functions ----
.pcaGoodnessOfFitTable <- function(modelContainer, dataset, options, ready) {
  if (!is.null(modelContainer[["goodnessOfFitTable"]])) return()

  goodnessOfFitTable <- createJaspTable(title = gettext("Chi-Squared Test"))
  goodnessOfFitTable$addColumnInfo(name = "model", title = "",               type = "string")
  goodnessOfFitTable$addColumnInfo(name = "chisq", title = gettext("Value"), type = "number", format = "dp:3")
  goodnessOfFitTable$addColumnInfo(name = "df",    title = gettext("df"),    type = "integer")
  goodnessOfFitTable$addColumnInfo(name = "p",     title = gettext("p"),     type = "number", format = "dp:3;p:.001")
  goodnessOfFitTable$position <- 1

  modelContainer[["goodnessOfFitTable"]] <- goodnessOfFitTable

  if (!ready) return()

  pcaResults <- .pcaComputeResults(modelContainer, dataset, options)
  if (modelContainer$getError()) return()
  goodnessOfFitTable[["model"]] <- "Model"

  goodnessOfFitTable[["chisq"]] <- pcaResults$STATISTIC
  goodnessOfFitTable[["df"]]    <- pcaResults$dof
  goodnessOfFitTable[["p"]]     <- pcaResults$PVAL


  if (pcaResults$dof < 0)
    goodnessOfFitTable$addFootnote(message = gettext("Degrees of freedom below 0, model is unidentified."), symbol = gettext("<em>Warning:</em>"))
}


.pcaLoadingsTable <- function(modelContainer, dataset, options, ready) {

  if (!is.null(modelContainer[["loadingsTable"]])) return()

  # with an oblique rotation the loadings are the pattern matrix (see the structure matrix table)
  loadingsTitle <- if (options[["rotationMethod"]] == "oblique") gettext("Component Loadings (Pattern Matrix)") else gettext("Component Loadings")
  loadingsTable <- createJaspTable(loadingsTitle)
  loadingsTable$dependOn(c("loadingsDisplayLimit", "loadingOrder"))
  loadingsTable$position <- 2
  loadingsTable$addColumnInfo(name = "var", title = "", type = "string")
  modelContainer[["loadingsTable"]] <- loadingsTable

  if (!ready || modelContainer$getError()) return()

  pcaResults <- modelContainer[["model"]][["object"]]
  loads <- loadings(pcaResults)

  coltitle <- .pcaComponentPrefix(options, ncol(loads))
  for (i in seq_len(ncol(loads))) {
    loadingsTable$addColumnInfo(name = paste0("c", i), title = paste0(coltitle, i), type = "number", format = "dp:3")
  }
  loadingsTable$addColumnInfo(name = "h2",  title = gettext("Communality"), type = "number", format = "dp:3")
  loadingsTable$addColumnInfo(name = "uni", title = gettext("Uniqueness"),  type = "number", format = "dp:3")

  # psych does not rotate a single component
  if (options[["rotationMethod"]] == "orthogonal" && options[["rotationMethodOrthogonal"]] == "none") {
    loadingsTable$addFootnote(message = gettext("No rotation method applied."))
  } else if (ncol(loads) == 1) {
    loadingsTable$addFootnote(message = gettext("No rotation applied, because there is only one component."))
  } else {
    loadingsTable$addFootnote(
      message = gettextf("Applied rotation method is %s.",
                         if (options[["rotationMethod"]] == "orthogonal") options[["rotationMethodOrthogonal"]] else options[["rotationMethodOblique"]])
    )
  }

  if (options[["baseDecompositionOn"]] == "covarianceMatrix")
    loadingsTable$addFootnote(gettext("The analysis is based on the covariance matrix, so the loadings are in the units of the variables, and the communalities and uniquenesses in squared units."))

  loadings <- unclass(loads)
  loadings[abs(loads) < options[["loadingsDisplayLimit"]]] <- NA_real_

  df <- cbind.data.frame(
    var = rownames(loads),
    as.data.frame(loadings),
    h2  = pcaResults[["communality"]],
    uni = pcaResults[["uniquenesses"]]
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


# structure matrix = correlations between the variables and the components = pattern %*% Phi;
# rows in the same order as the loadings table. Only for oblique rotations (the checkbox is disabled
# otherwise, but may still be TRUE): with an orthogonal rotation it equals the loadings.
.pcaStructureTable <- function(modelContainer, dataset, options, ready) {
  if (!options[["componentStructure"]] || options[["rotationMethod"]] != "oblique" || !is.null(modelContainer[["structureTable"]])) return()

  structureTable <- createJaspTable(gettext("Component Loadings (Structure Matrix)"))
  structureTable$dependOn(c("loadingsDisplayLimit", "loadingOrder", "componentStructure"))
  structureTable$position <- 2.5
  structureTable$addColumnInfo(name = "var", title = "", type = "string")
  modelContainer[["structureTable"]] <- structureTable

  if (!ready || modelContainer$getError()) return()

  pcaResults <- modelContainer[["model"]][["object"]]
  pattern    <- unclass(loadings(pcaResults))
  correlated <- ncol(pattern) > 1 && !is.null(pcaResults[["Phi"]])
  structure  <- if (correlated) pattern %*% pcaResults[["Phi"]] else pattern

  for (i in seq_len(ncol(structure)))
    structureTable$addColumnInfo(name = paste0("c", i), title = paste0(.pcaComponentPrefix(options, ncol(structure)), i), type = "number", format = "dp:3")

  # psych does not rotate a single component
  if (correlated)
    structureTable$addFootnote(message = gettextf("Applied rotation method is %s.", options[["rotationMethodOblique"]]))
  else
    structureTable$addFootnote(message = gettext("No rotation applied, because there is only one component; the structure matrix equals the component loadings."))
  # loadings, and thus the structure matrix, are on the covariance scale then
  if (options[["baseDecompositionOn"]] == "covarianceMatrix")
    structureTable$addFootnote(message = gettext("Based on the covariance matrix: the values are covariances between the variables and the components, not correlations."))

  limit <- options[["loadingsDisplayLimit"]]
  structureShown <- structure
  structureShown[abs(structure) < limit] <- NA_real_

  df <- cbind.data.frame(var = rownames(structure), as.data.frame(structureShown))
  rownames(df) <- NULL
  colnames(df)[-1] <- paste0("c", seq_len(ncol(structure)))

  # same row order as the loadings table, which orders by the displayed pattern loadings
  if (options[["loadingOrder"]] == "size") {
    patternShown <- pattern
    patternShown[abs(pattern) < limit] <- NA_real_
    df <- df[do.call(order, c(abs(as.data.frame(patternShown)), na.last = TRUE, decreasing = TRUE)), ]
  }

  structureTable$setData(df)
}


.pcaEigenTable <- function(modelContainer, dataset, options, ready) {

  if (!is.null(modelContainer[["eigenTable"]])) return()

  eigenTable <- createJaspTable(gettext("Component Characteristics"))
  eigenTable$addColumnInfo(name = "comp", title = "",                type = "string")

  # check if a rotation is used
  rotate <- options[[if (options[["rotationMethod"]] == "orthogonal") "rotationMethodOrthogonal" else "rotationMethodOblique"]]
  if (rotate != "none") {
    overTitleA <- gettext("Unrotated solution")
    overTitleB <- gettext("Rotated solution")

    eigenTable$addColumnInfo(name = "eigvU", title = gettext("Eigenvalue"),      type = "number", overtitle = overTitleA)
    eigenTable$addColumnInfo(name = "propU", title = gettext("Proportion var."), type = "number", overtitle = overTitleA)
    eigenTable$addColumnInfo(name = "cumpU", title = gettext("Cumulative"),      type = "number", overtitle = overTitleA)
    eigenTable$addColumnInfo(name = "eigvR", title = gettext("SumSq. Loadings"), type = "number", overtitle = overTitleB)
    eigenTable$addColumnInfo(name = "propR", title = gettext("Proportion var."), type = "number", overtitle = overTitleB)
    eigenTable$addColumnInfo(name = "cumpR", title = gettext("Cumulative"),      type = "number", overtitle = overTitleB)
  } else {
    eigenTable$addColumnInfo(name = "eigvU", title = gettext("Eigenvalue"),      type = "number")
    eigenTable$addColumnInfo(name = "propU", title = gettext("Proportion var."), type = "number")
    eigenTable$addColumnInfo(name = "cumpU", title = gettext("Cumulative"),      type = "number")
  }


  eigenTable$position <- 3

  modelContainer[["eigenTable"]] <- eigenTable

  if (!ready || modelContainer$getError()) return()

  pcaResults <- modelContainer[["model"]][["object"]]

  eigv <- pcaResults$values
  Vaccounted <- pcaResults[["Vaccounted"]]
  idx <- seq_len(pcaResults[["factors"]])

  eigenTable[["comp"]] <- paste("Component", idx)
  eigenTable[["eigvU"]] <- eigv[idx]
  eigenTable[["propU"]] <- eigv[1:pcaResults$factors] / sum(eigv)
  eigenTable[["cumpU"]] <- cumsum(eigv)[1:pcaResults$factors] / sum(eigv)
  if (rotate != "none") {
    eigenTable[["eigvR"]] <- Vaccounted["SS loadings", idx]
    eigenTable[["propR"]] <- Vaccounted["Proportion Var", idx]
    eigenTable[["cumpR"]] <- if (pcaResults[["factors"]] == 1L) Vaccounted["Proportion Var", idx] else Vaccounted["Cumulative Var", idx]
  }
  # psych: with correlated components, SS loadings = diag(Phi %*% t(P) %*% P) = column sums of pattern * structure
  if (options[["rotationMethod"]] == "oblique" && pcaResults[["factors"]] > 1L)
    eigenTable$addFootnote(gettext("With an oblique rotation, the sums of squared loadings take the component correlations into account (sum of pattern \u00D7 structure loadings), so they add up to the total explained variance. Proportion var. is this sum divided by the total variance (the number of variables for a correlation matrix)."))
}


.pcaCorrTable <- function(modelContainer, dataset, options, ready) {

  # only for oblique rotations (the checkbox is disabled otherwise, but may still be TRUE)
  if (!options[["componentCorrelations"]] || options[["rotationMethod"]] != "oblique" || !is.null(modelContainer[["correlationTable"]])) return()
  correlationTable <- createJaspTable(gettext("Component Correlations"))
  correlationTable$dependOn("componentCorrelations")
  correlationTable$addColumnInfo(name = "col", title = "", type = "string")
  correlationTable$position <- 4
  modelContainer[["correlationTable"]] <- correlationTable

  if (!ready || modelContainer$getError()) return()

  pcaResult <- modelContainer[["model"]][["object"]]

  if (pcaResult$factors == 1 || options$rotationMethod == "orthogonal") {
    # no factor correlation matrix when rotation specified uncorrelated factors!
    cors <- diag(pcaResult$factors)
  } else {
    cors <- zapsmall(pcaResult$Phi)
  }

  dims <- ncol(cors)

  correlationTable[["col"]] <- paste("Component", 1:dims)

  for (i in 1:dims) {
    thisname <- paste("Component", i)
    correlationTable$addColumnInfo(name = thisname, title = thisname, type = "number", format = "dp:3")
    correlationTable[[thisname]] <- cors[, i]
  }

}

.pcaResidualTable <- function(modelContainer, dataset, options, ready) {

  if (!options[["residualMatrix"]] || !is.null(modelContainer[["residualTable"]])) return()
  residualTable <- createJaspTable(gettext("Residual Matrix"))
  residualTable$dependOn("residualMatrix")
  residualTable$addColumnInfo(name = "col1", title = "", type = "string")
  residualTable$position <- 5
  modelContainer[["residualTable"]] <- residualTable

  if (!ready || modelContainer$getError()) return()

  pcaResult <- modelContainer[["model"]][["object"]]

  residuals <- pcaResult$residual
  cols <- ncol(residuals)
  residualTable[["col1"]] <- options[["variables"]] # fill the rows

  for (i in 1:cols) {
    value <- paste0("value", i)
    residualTable$addColumnInfo(name = value, title = options[["variables"]][i], type = "number", format = "dp:3")
    residualTable[[value]] <- residuals[, i]
  }

}


.pcaPathDiagram <- function(modelContainer, dataset, options, ready){
  if (!options[["pathDiagram"]] || !is.null(modelContainer[["path"]])) return()

  # Create plot object
  n_var <- length(options$variables)
  path <- createJaspPlot(title = gettext("Path Diagram"), width = 480, height = ifelse(n_var < 2, 300, 1 + 299 * (n_var / 5)))
  path$dependOn(c("pathDiagram", "loadingsDisplayLimit"))
  modelContainer[["path"]] <- path
  if (!ready || modelContainer$getError()) return()

  # Get result info
  pcaResult <- modelContainer[["model"]][["object"]]
  LY <- as.matrix(loadings(pcaResult))
  TE <- diag(pcaResult$uniqueness)
  PS <- pcaResult$r.scores

  # Variable names
  factors <- paste0(.pcaComponentPrefix(options, ncol(LY)), seq_len(ncol(LY)))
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
    from   = rep(labels, nFactor),
    to     = rep(factors, each = nIndicator),
    weight = c(LY),
    stringsAsFactors = FALSE
  )

  # Residuals:
  E_resid <- data.frame(
    from   = labels,
    to     = labels,
    weight = diag(TE)[ord]
  )

  # Component correlations (none for a single component):
  if (nFactor == 1) {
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
  ECP[seq_len(nrow(E_loadings)), 1] <- 1.5 * pi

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


# Returns the component/factor scores (cases in rows). With pairwise deletion, the cases with missing values do not get a score,
# unless the missing values are imputed.
.pcaAndEfaComputeScores <- function(model, dataset, options) {

  imputation <- options[["scoreSavedToDataImputation"]]
  # with listwise deletion the cases with missing values are not part of the model, so there is nothing to impute
  impute     <- isTRUE(imputation %in% c("mean", "median")) && options[["naAction"]] == "pairwise" && anyNA(dataset)

  scores <- model[["scores"]]
  if (!is.null(scores) && !impute)
    return(scores)

  # A polychoric EFA has weights from the fitted correlation matrix but no case scores.
  # Use those weights on the standardized data, or centred data for a covariance-based PCA.
  weights    <- model[["weights"]]
  centerOnly <- inherits(model, "principal") && options[["baseDecompositionOn"]] == "covarianceMatrix"
  z          <- scale(as.matrix(dataset), scale = !centerOnly)

  if (!impute)
    return(z %*% weights)

  # Fill the missing cells after centring and scaling so the scores of the complete cases stay fixed.
  center <- attr(z, "scaled:center")
  spread <- if (centerOnly) rep(1, ncol(z)) else attr(z, "scaled:scale")
  fill   <- if (imputation == "mean") rep(0, ncol(z)) else (apply(dataset, 2, median, na.rm = TRUE) - center) / spread
  z[is.na(z)] <- rep(fill, each = nrow(z))[is.na(z)]

  imputedScores <- z %*% weights
  imputedScores[rowSums(!is.na(dataset)) == 0, ] <- NA

  return(imputedScores)
}

.pcaAndEfaAddScoresToData <- function(jaspResults, modelContainer, dataset, options, ready) {

  if (!ready ||
      !is.null(jaspResults[["addedScoresContainer"]]) ||
      modelContainer$getError() ||
      !options[["scoreSavedToData"]] ||
      options[["dataType"]] == "varianceCovariance")
  {
    return()
  }

  colNamesR <- paste0(options[["scoreSavedToDataPrefix"]], "_", seq_len(length(options$variables)))

  container    <- createJaspContainer()
  container$dependOn(optionsFromObject = modelContainer, options = c("scoreSavedToData", "scoreSavedToDataPrefix", "scoreSavedToDataImputation", "naAction"))

  scores <- try(.pcaAndEfaComputeScores(modelContainer[["model"]][["object"]], dataset, options))
  if (isTryError(scores)) {
    .quitAnalysis(gettextf("The scores could not be computed. Internal error message: %s", .extractErrorMessage(scores)))
  }

  for (ii in seq_len(ncol(scores))) {

    colNameR <- colNamesR[ii]

    if (jaspBase:::columnExists(colNameR) && !jaspBase:::columnIsMine(colNameR)) {
      .quitAnalysis(gettextf("Column name %s already exists in the dataset", colNameR))
    }

    container[[colNameR]] <- jaspBase::createJaspColumn(colNameR)
    if (options[["naAction"]] == "pairwise") {
      container[[colNameR]]$setScale(scores[, ii])
    } else { # for listwise we need to identify the complete cases
      # so we need to temporarily load the raw data with the NAs
      dataTmp <- .readDataSetToEnd(columns.as.numeric = unlist(options$variables))
      scoresTmp <- rep(NA, nrow(dataTmp))
      scoresTmp[complete.cases(dataTmp)] <- scores[, ii]
      container[[colNameR]]$setScale(scoresTmp)

    }

  }

  jaspResults[["addedScoresContainer"]] <- container

  # check if there are previous colNames that are not needed anymore and delete the cols
  oldNames <- jaspResults[["createdColumnNames"]][["object"]]
  newNames <- colNamesR[1:ii]
  if (!is.null(oldNames)) {
    noMatch <- which(!(oldNames %in% newNames))
    if (length(noMatch) > 0) {
      for (i in 1:length(noMatch)) {
        jaspBase:::columnDelete(oldNames[noMatch[i]])
      }
    }
  }

  # save the created col names
  jaspResults[["createdColumnNames"]] <- createJaspState(newNames)


  return()

}

