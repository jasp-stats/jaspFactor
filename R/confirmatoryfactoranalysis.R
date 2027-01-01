# Copyright (C) 2013-2019 University of Amsterdam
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


confirmatoryFactorAnalysisInternal <- function(jaspResults, dataset, options, ...) {

  jaspResults$addCitation("Rosseel, Y. (2012). lavaan: An R Package for Structural Equation Modeling. Journal of Statistical Software, 48(2), 1-36. URL http://www.jstatsoft.org/v48/i02/")

  # Preprocess options
  options <- .cfaPreprocessOptions(options)

  # Read dataset
  dataset <- .cfaHandleData(dataset, options)

  # temporary fix
  options <- .temporaryHandleResidualCorrelations(dataset, options)

  # Error checking
  errors <- .cfaCheckErrors(dataset, options)

  # possibly check cov matrix
  .pcaAndEfaDataCovarianceCheck(dataset, options,
                                ready = length(unlist(lapply(options[["factors"]], `[[`, "indicators"), use.names = FALSE) > 0),
                                cfa = TRUE)

  # Main table / model
  cfaResult <- .cfaComputeResults(jaspResults, dataset, options, errors)

  # Output tables
  .cfaContainerMain(   jaspResults, options, cfaResult          ) # Main table container
  .cfaTableMain(       jaspResults, options, cfaResult          ) # Main table with fit info
  .cfaWarningsHtml(    jaspResults, options, cfaResult          ) # lavaan warnings
  .cfaTableFitMeasures(jaspResults, options, cfaResult          ) # Additional fit indices
  .cfaTableKMO(        jaspResults, options, cfaResult          ) # Kaiser-Meyer-Olkin test.
  .cfaTableBartlett(   jaspResults, options, cfaResult          ) # Bartlett's test of sphericity
  .cfaTableRsquared(   jaspResults, options, cfaResult          ) # R-squared of indicators
  .cfaTableParEst(     jaspResults, options, cfaResult          ) # Parameter estimates tables
  .cfaTableModIndices( jaspResults, options, cfaResult          ) # Modification Indices
  .cfaTableImpliedCov( jaspResults, options, cfaResult          ) # Implied Covariance matrix
  .cfaTableResCov(     jaspResults, options, cfaResult          ) # Residual Covariance Matrix
  .cfaTableAve(        jaspResults, options, cfaResult          ) # Average variance explained table
  .cfaTableHtmt(       jaspResults, options, cfaResult, dataset ) # Heterotrait monotrait
  # weirdly enough I cannot find the exact sample cov matrix in the lavaan output
  .cfaTableReliability(jaspResults, options, cfaResult          ) # Reliability


  # Output plots
  .cfaInitPlots( jaspResults, options, cfaResult)      # Create plots container
  .cfaPlotPath(  jaspResults, options, cfaResult)      # Path plot(s) showing model
  .cfaPlotMisfit(jaspResults, options, cfaResult)      # Plot residual correlations

  # Output model syntax
  .cfaSyntax(jaspResults, options, dataset, cfaResult) # Output model syntax to user

  # add factor scores to data
  .cfaAddScoresToData(jaspResults, options, cfaResult, dataset)

  return()
}

# Preprocessing functions ----

.cfaPreprocessOptions <- function(options) {
  # Remove empty factors
  facwoindicators <- sapply(options$factors, function(f) length(f$indicators)) == 0
  options$factors <- options$factors[!facwoindicators]

  # sofacwoindicators   <- sapply(options$secondOrder, function(f) length(f$indicators)) == 0
  # options$secondOrder <- options$secondOrder[!sofacwoindicators]
  if (length(options$secondOrder) > 0) {
    options$secondOrder <- list(list(indicators = options$secondOrder, name = "SecondOrder", title = gettext("Second-Order")))
  }
  return(options)
}

.cfaHandleData <- function(dataset, options) {

  # NOTE: The GUI does not yet allow for putting the same variable in different factors.
  # if the same variable is used twice but with a different type then this would
  # crash the R code. However, since this is not possible yet, this should be okay for now
  vars  <- unlist(lapply(options[["factors"]], `[[`, "indicators"), use.names = FALSE)
  if (options[["group"]] != "")
    vars <- c(vars, options[["group"]])

  if (length(vars) == 0)
    return(data.frame())

  duplicateVars <- duplicated(vars)
  vars  <- vars[!duplicateVars]

  if (options[["dataType"]] == "raw") {
    dataset <- dataset[, vars]

  } else {
    columnIndices <- sapply(vars, jaspBase:::columnIndexInData) + 1 # cpp starts at 0
    # reorder the dataset columns because the columnIndices are determined based on the "unloaded" data,
    # meaning the loaded data columns are ordered somewhat alphabetically
    dataset <- dataset[, names(columnIndices)]
    dataset <- dataset[columnIndices, ]
    dataset[] <- lapply(dataset, function(x) as.numeric(as.character(x)))
    rownames(dataset) <- colnames(dataset)
  }

  return(dataset)

}

.temporaryHandleResidualCorrelations <- function(dataset, options) {
  # right now the residual correlations variables are read always as scale-level variables, so when
  # the actual data variables are ordinal, the preloadData assumes they are new variables and does not
  # recognize them as the same variables as are already in the factorsForm
  # so we match them as decoded names with the data variables

  if (length(options[["residualsCovarying"]]) > 0) {

    dataColNamesEncoded <- colnames(dataset)
    dataColNamesDecoded <- decodeColNames(dataColNamesEncoded)

    for (i in 1:length(options[["residualsCovarying"]])) {
      oNames <- decodeColNames(options[["residualsCovarying"]][[i]])
      pos <- which(dataColNamesDecoded %in% oNames)
      options[["residualsCovarying"]][[i]] <- dataColNamesEncoded[pos]
    }
  }

  return(options)
}


.cfaCheckErrors <- function(dataset, options) {

  # Number of variables in the factors
  nVarsPerFactor <- unlist(lapply(options$factors, function(x) setNames(length(x$indicators), x$title)))
  if (all(nVarsPerFactor == 0)) return("No variables")
  if (any(nVarsPerFactor == 1)) jaspBase:::.quitAnalysis(gettext("The model could not be estimated. Ensure that factors have at least 2 observed variables."))

  # TODO (tj), call error handling before all the options get screwed around so we can simply do `for (factor in options[["secondOrder"]])`
  if (length(options[["secondOrder"]]) > 0)
    for (factor in options[["secondOrder"]][[1]][["indicators"]])
      if (!factor %in% names(nVarsPerFactor) || nVarsPerFactor[factor] <= 0)
        jaspBase:::.quitAnalysis(gettext("The model could not be estimated. A factor with less than 2 variables was added in Second-Order."))

  vars  <- unlist(lapply(options[["factors"]], `[[`, "indicators"), use.names = FALSE)

  if (options[["group"]] != "")
    vars <- c(vars, options[["group"]])

  duplicateVars <- duplicated(vars)
  vars  <- vars[!duplicateVars]

  if (options[["dataType"]] == "raw") {

    # possible cov matrix:
    if (ncol(dataset) > 0 && !nrow(dataset) > ncol(dataset)) {
      .quitAnalysis(gettext("Not more cases than number of variables. Is your data a variance-covariance matrix?"))
    }

    if (options$group == "") {


      .hasErrors(dataset[, vars], type = 'varCovData', exitAnalysisIfErrors = TRUE,
                 varCovData.corFun = stats::cov)

    } else {

      .hasErrors(dataset, type = "factorLevels", factorLevels.target = options$group,
                 factorLevels.amount = '< 2', exitAnalysisIfErrors = TRUE)

      for (group in levels(dataset[[options$group]])) {

        idx <- dataset[[options$group]] == group

        if (any(sapply(dataset[, vars], is.ordered))) {
          .hasErrors(dataset[idx, vars], type = 'varCovData', exitAnalysisIfErrors = TRUE,
                     varCovData.corFun = lavaan::lavCor)
        } else {
          .hasErrors(dataset[idx, vars], type = 'varCovData', exitAnalysisIfErrors = TRUE,
                     varCovData.corFun = stats::cov)
        }
      }
    }
  }

  return()
}


.translateFactorNames <- function(factor_name, options, back = FALSE) {
  # make dictionary
  fac_names    <- vapply(options$factors, function(x) x$name, "name")
  fac_titles   <- vapply(options$factors, function(x) x$title, "title")
  sofac_names  <- vapply(options$secondOrder, function(x) x$name, "name")
  sofac_titles <- vapply(options$secondOrder, function(x) x$title, "title")
  fnames  <- c(fac_names, sofac_names)
  ftitles <- c(fac_titles, sofac_titles)
  # translate
  if (back) {
    idx <- vapply(factor_name, function(n) which(ftitles == n), 0L, USE.NAMES = FALSE)
    return(fnames[idx])
  } else {
    idx <- vapply(factor_name, function(n) which(fnames == n), 0L, USE.NAMES = FALSE)
    return(ftitles[idx])
  }
}

.cfaIsReady <- function(options) {
  # are all residual covariances pairs fully specified?
  for (rescov in options[["residualsCovarying"]]) {
    if ("" %in% rescov) return(FALSE)
  }

  return(TRUE)
}


# Results functions ----
.cfaComputeResults <- function(jaspResults, dataset, options, errors) {
  if (!is.null(errors) && errors == "No variables" || !.cfaIsReady(options)) return()

  if (!is.null(jaspResults[["stateCFAResult"]])) return(jaspResults[["stateCFAResult"]]$object)

  cfaResult <- list()

  cfaResult[["spec"]] <- jaspSem:::.cfaCalcSpecs(dataset, options)
  # Recalculate the model

  modObj <- jaspSem:::.optionsToCFAMod(options, dataset, cfaResult)
  mod <- modObj$model
  cfaResult[["model"]] <- mod
  cfaResult[["model_simple"]] <- modObj$simple_model
  geq <- .CFAInvariance(options)
  if (options$group == "") grp <- NULL else grp <- options$group

  if (anyNA(dataset)) {
    naAction <- switch(
      options$naAction,
      "robustTwoStage" = "robust.two.stage",
      "twoStage"       = "two.stage",
      options$naAction)
  } else {
    naAction <- "listwise"
  }

  # lavaan 0.7 enables the mean structure when either set of intercepts is free.
  # Keep the intercept settings for models that require a mean structure.
  orderedVariables <- any(vapply(dataset, is.ordered, logical(1)))
  estimateMeans <- options$meanStructure || orderedVariables ||
    any(geq %in% c("intercepts", "means")) || naAction %in% c("fiml", "two.stage", "robust.two.stage")
  interceptIdentification <- if (estimateMeans) options$meanStructureInterceptFixedToZero else ""

  # define estimator from options
  # the old option values used camelCase, but now we use the lavaan estimator names directly
  # keeping the switch for backwards compatibility with old analysis files
  # estimator = switch(options[["estimator"]],
  #                    "default"                         = "default",
  #                    "maximumLikelihood"               = "ML",
  #                    "generalizedLeastSquares"         = "GLS",
  #                    "weightedLeastSquares"            = "WLS",
  #                    "unweightedLeastSquares"          = "ULS",
  #                    "diagonallyWeightedLeastSquares"  = "DWLS",
  #                    toupper(options[["estimator"]])  # new option values are lowercase lavaan names, convert to uppercase
  # )
  estimator = options[["estimator"]]

  if (options[["dataType"]] == "raw") {
    dt <- dataset
    sampCov <- NULL
    sampCovN <- NULL
  } else {
    dt <- NULL
    sampCov <- as.matrix(dataset)
    sampCovN <- options[["sampleSize"]]
  }

  fit <- try(.withWarnings(lavaan::lavaan(
    model           = mod,
    data            = dt,
    sample.cov      = sampCov,
    sample.nobs     = sampCovN,
    group           = grp,
    group.equal     = geq,
    meanstructure   = options$meanStructure,
    se              = cfaResult[["spec"]]$se,
    std.lv          = options$modelIdentification == "factorVariance",
    auto.fix.first  = options$modelIdentification == "markerVariable",
    orthogonal      = options$factorsUncorrelated,
    int.ov.free     = interceptIdentification %in% c("latent", "meanManifest"),
    int.lv.free     = interceptIdentification %in% c("manifest", "meanManifest"),
    effect.coding   = ifelse(options$modelIdentification == "effectsCoding", TRUE,
                             ifelse(interceptIdentification == "meanManifest", "intercepts", FALSE)),
    auto.fix.single = TRUE,
    auto.var        = TRUE,
    auto.cov.lv.x   = TRUE,
    auto.th         = TRUE,
    auto.delta      = TRUE,
    auto.cov.y      = TRUE,
    mimic           = options$packageMimiced,
    estimator       = estimator,
    missing         = naAction
  )))

  if (inherits(fit, "try-error")) {
    cfaResult[["lav"]] <- fit
  } else {
    cfaResult[["lav"]]      <- fit$value
    cfaResult[["warnings"]] <- .cfaCleanWarnings(fit$warnings)
  }

  # are there ordered variables in the data?
  cfaResult[["orderedVariables"]] <- orderedVariables

  # Quit analysis on error
  if (inherits(cfaResult[["lav"]], "try-error")) {
    if (!tolower(options[["estimator"]]) %in% c("default", "ml", "mlr", "mlf") && options[["naAction"]] == "fiml") {
      jaspBase:::.quitAnalysis(gettext("FIML missing data handling only available with ML-type estimators"))
    }

    if (options[["estimator"]] == "generalizedLeastSquares" && options[["seType"]] == "robust") {
      jaspBase::.quitAnalysis(gettext("Robust standard errors are not available with the GLS estimator. Try changing the standard error method in the 'Advanced' settings to fit the model."))
    }

    err <- attr(cfaResult[["lav"]], "condition")$message
    if(grepl("not available in the categorical", err)){
      if(grepl("ml", err))
        errMissingMethod <- "FIML"
      if(grepl("two.stage", err))
        errMissingMethod <- "Two-stage"
      if(grepl("robust.two.stage", err))
        errMissingMethod <- "Robust two-stage"
      err <- gettextf("Missing data handling '%s' is not supported for categorical data. \n Please select another method under 'Missing data handling' within the 'Advanced' options tab",
                      errMissingMethod)
    }
    jaspBase:::.quitAnalysis(gettextf("The model could not be estimated. Error message: \n\n %s", err))
  }

  admissible <- .withWarnings(lavaan:::lav_object_post_check(cfaResult[["lav"]]))

  if (!admissible$value) {
    jaspBase:::.quitAnalysis(gettextf("The model is not admissible: %s", admissible$warnings[[1]]$message))
  }

  if (!cfaResult[["lav"]]@optim$converged) {
    jaspBase:::.quitAnalysis(gettext("The model could not be estimated due to nonconvergence."))
  }

  if (cfaResult[["lav"]]@test[[1]]$df < 0) {
    jaspBase:::.quitAnalysis(gettext("The model could not be estimated: No degrees of freedom left."))
  }

  cfaResult[["possiblyNotIdentified"]] <- .cfaPossiblyNotIdentified(cfaResult[["lav"]])

  # Bootstrapping with interruptible progress bar
  if (cfaResult[["spec"]]$bootstrap) {
    type <- switch(options[["standardized"]],
                   "all" = "std.all",
                   "latentVariables" = "std.lv",
                   "noExogenousCovariates" = "std.nox")

    if (options[["dataType"]] == "varianceCovariance") {
      .quitAnalysis(gettext("Bootstrapping is not available for variance-covariance matrix input."))
    }

    boot <- .withWarnings(jaspSem::lavBootstrap(cfaResult[["lav"]], options$bootstrapSamples,
                                                standard = options[["standardized"]] != "none", typeStd = type))
    cfaResult[["lav"]]      <- boot$value
    cfaResult[["warnings"]] <- unique(c(cfaResult[["warnings"]], .cfaCleanWarnings(boot$warnings)))

  }

  # Save cfaResult as state so it's available even when opts don't change
  jaspResults[["stateCFAResult"]] <- createJaspState(cfaResult)
  jaspResults[["stateCFAResult"]]$dependOn(c(
    "factors", "secondOrder", "residualsCovarying", "meanStructure", "modelIdentification",
    "factorsUncorrelated", "packageMimiced", "estimator", "naAction", "seType", "bootstrapSamples",
    "group", "invarianceTesting", "meanStructureInterceptFixedToZero", "standardized", "dataType", "sampleSize"
  ))

  return(cfaResult)
}

.withWarnings <- function(expr) {
  myWarnings <- NULL
  wHandler <- function(w) {
    myWarnings <<- c(myWarnings, list(w))
    invokeRestart("muffleWarning")
  }
  val <- withCallingHandlers(expr, warning = wHandler)
  list(value = val, warnings = myWarnings)
}

.cfaCleanWarnings <- function(warnings) {
  if (length(warnings) == 0) return(character(0))
  msgs <- vapply(warnings, conditionMessage, character(1))
  msgs <- sub("^lavaan->[^:]*: ?", "", msgs) # drop the "lavaan->function():" prefix
  msgs <- trimws(gsub("\\s+", " ", msgs))
  unique(msgs)
}

# A rank deficiency at the estimates can persist even when the optimizer converges.
# Test only free directions, since effects coding and invariance can impose equalities.
.cfaPossiblyNotIdentified <- function(fit) {
  info <- try(lavaan::lavInspect(fit, "information.expected"), silent = TRUE)
  if (!is.matrix(info) || !all(is.finite(info))) {
    # PML, for example, has no expected information matrix.
    info <- .cfaMomentJacobianCrossprod(fit)
  }
  if (!is.matrix(info) || !nrow(info) || !all(is.finite(info))) return(FALSE)

  model <- fit@Model
  if (isTRUE(model@ceq.simple.only)) {
    K <- model@ceq.simple.K
    if (!is.matrix(K) || nrow(K) != ncol(info)) return(FALSE)
    info <- crossprod(K, info %*% K)
  }

  # Rescale in parameter units before projecting onto the null space of the
  # constraint Jacobian. A zero diagonal may be resolved by a constraint.
  scale <- sqrt(abs(diag(info)))
  scale[scale == 0] <- 1
  info <- info / outer(scale, scale)

  ceqJac <- model@ceq.JAC
  if (is.matrix(ceqJac) && nrow(ceqJac) > 0) {
    if (ncol(ceqJac) != ncol(info)) return(FALSE)
    qrJac <- qr(t(ceqJac) / scale)
    if (qrJac$rank == ncol(info)) return(FALSE)
    free <- qr.Q(qrJac, complete = TRUE)[, seq.int(qrJac$rank + 1L, ncol(info)), drop = FALSE]
    info <- crossprod(free, info %*% free)
  }

  # Use a relative numerical rank tolerance to avoid flagging merely weak loadings.
  values <- eigen(info, symmetric = TRUE, only.values = TRUE)$values
  return(min(values) <= length(values) * .Machine$double.eps * max(abs(values)))
}

# Crossproduct of the jacobian of the model-implied moments (same rank as the information matrix). Each row
# (moment) is divided by its units, based on the model-implied variances, so the result does not depend on
# the scale of the variables.
.cfaMomentJacobianCrossprod <- function(fit) {
  delta   <- try(lavaan::lavInspect(fit, "delta",   drop.list.single.group = FALSE), silent = TRUE)
  implied <- try(lavaan::lavInspect(fit, "implied", drop.list.single.group = FALSE), silent = TRUE)
  if (inherits(delta, "try-error") || inherits(implied, "try-error") || length(delta) == 0 ||
      length(delta) != length(implied) || !all(vapply(delta, is.matrix, logical(1))))
    return(NULL)

  out <- 0
  for (g in seq_along(delta)) {
    variances <- diag(implied[[g]][["cov"]])
    if (is.null(rownames(delta[[g]]))) return(NULL)
    rowScale  <- vapply(rownames(delta[[g]]), .cfaMomentScale, numeric(1), variances = variances)
    out       <- out + crossprod(delta[[g]] / rowScale)
  }

  return(out)
}

# units of a moment, from its lavaan name ("x1~~x2", "x1~1", "x1|t1", ...)
.cfaMomentScale <- function(momentName, variances) {
  vars <- if (grepl("~~", momentName, fixed = TRUE)) {
    strsplit(momentName, "~~", fixed = TRUE)[[1]]
  } else if (endsWith(momentName, "~1")) {
    sub("~1$", "", momentName)
  } else {
    return(1) # thresholds and other moments are already standardized
  }
  if (!all(vars %in% names(variances))) return(1)
  momentScale <- sqrt(prod(variances[vars])) # sqrt(v1 * v2) for a covariance, sqrt(v) for a mean
  if (!is.finite(momentScale) || momentScale <= 0) return(1)
  return(momentScale)
}

.cfaCalcSpecs <- function(dataset, options) {
  spec <- list()
  spec$variables <- unlist(lapply(options$factors, function(x) x$indicators))
  spec$latents   <- vapply(options$factors,        function(x) x$name, "names")
  if (length(options$secondOrder) > 0) {
    spec$soIndics  <- .translateFactorNames(options$secondOrder[[1]]$indicators, options, back = TRUE)
  }
  if (options$seType == "bootstrap") {
    spec$se <- "standard"
    spec$bootstrap <- TRUE
  } else {
    if (options$seType == "robust") {
      if (options[["dataType"]] == "varianceCovariance") {
        .quitAnalysis(gettext("Robust standard errors are not available for variance-covariance matrix input."))
      }
      spec$se <- "robust.sem"
    } else {
      spec$se <- options$seType
    }
    spec$bootstrap <- FALSE
  }
  return(spec)
}

.optionsToCFAMod <- function(options, dataset, cfaResult, base64 = TRUE) {
  gv <- options$group
  if (!base64) .v <- identity

  vars    <- options$factors
  latents <- cfaResult[["spec"]]$latents
  labels  <- list()
  # add extra output here because the Htmt needs a model syntax without grouping labels
  labels_simp <- list()

  fo <- gettext("# Factors")
  fo_simp <- gettext("# Factors")
  for (i in 1:length(vars)) {
    pre <- paste0("\n", latents[i], " =~ ")
    len <- length(vars[[i]]$indicators)
    labelledvars <- character(len)
    labels[[i]] <- list()
    labelledvars_simp <- character(len)
    labels_simp[[i]] <- list()
    for (j in 1:len) {
      if (nchar(options$group) == 0 || options$invarianceTesting !="configural") {
        labels[[i]][[j]]  <- paste0("lambda_", i, "_", j)
        labelledvars[j] <- paste0("lambda_", i, "_", j, "*", vars[[i]]$indicators[j])
      } else { # grouping variable present and configural invarianceTesting
        # we need a vector with different labels per group for lavaan
        n_levels <- length(unique(na.omit(dataset[[options$group]])))
        tmp_labels <- paste0("lambda_", i, "_", j, "_", seq(n_levels))
        labels[[i]][[j]] <- tmp_labels
        labelledvars[j] <- paste0("c(", paste0(tmp_labels, collapse = ","), ")", "*", vars[[i]]$indicators[j])
      }
      # give the simple model always since that is needed for the HTMT
      labels_simp[[i]][[j]]  <- paste0("lambda_", i, "_", j)
      labelledvars_simp[j] <- paste0("lambda_", i, "_", j, "*", vars[[i]]$indicators[j])
    }
    fo <- paste0(fo, pre, paste0(labelledvars, collapse = " + "))
    fo_simp <- paste0(fo_simp, pre, paste0(labelledvars_simp, collapse = " + "))
  }


  if (!is.null(cfaResult[["spec"]]$soIndics)) {
    facs    <- cfaResult[["spec"]]$soIndics
    lenvars <- length(vars)

    so  <- "# Second-order factor"
    pre <- "\nSecondOrder =~ "
    len <- length(facs)
    labelledfacs <- character(len)
    labels[[lenvars + 1]] <- list()
    for (j in 1:len) {
      # the normal case, either no grouping or no configural invarianceTesting
      if (nchar(options$group) == 0 || options$invarianceTesting !="configural") {
        labels[[lenvars + 1]][[j]] <- paste0("gamma_1_", j)
        labelledfacs[j] <- paste0("gamma_1_", j, "*", facs[j])
      } else { # grouping variable present and configural invarianceTesting
        # we need a vector with different labels per group for lavaan
        tmp_labels <- paste0("gamma_1_", j, "_", seq(n_levels))
        labels[[lenvars + 1]][[j]] <- tmp_labels
        labelledfacs[j] <- paste0("c(", paste0(tmp_labels, collapse = ","), ")", "*", facs[j])
      }

    }

    so <- paste0(so, pre, paste0(labelledfacs, collapse = " + "))
  } else {
    so <- NULL
  }

  if (length(options$residualsCovarying) > 0) {
    rc <- "# Residual Correlations"
    for (rcv in options$residualsCovarying) {
      if (length(rcv) > 1) {
        rc <- paste0(rc, "\n", rcv[1], " ~~ ", rcv[2])
      } else {
        rc <- paste(rc, "")
      }
    }
  } else {
    rc <- NULL
  }


  return(list(model = paste0(c(fo, so, rc), collapse = "\n\n"), simple_model = fo_simp))
}

.CFAInvariance <- function(options) {
  if (options$invarianceTesting == "") return("")
  switch(options$invarianceTesting,
         "configural" = return(""),
         "metric"     = return("loadings"),
         "scalar"     = return(c("loadings", "intercepts", "thresholds")),
         "strict"     = return(c("loadings", "intercepts", "thresholds", "residuals", "residual.covariances")),
         "structural" = return(c("loadings", "intercepts", "thresholds", "residuals", "residual.covariances",
                                 "means", "lv.variances", "lv.covariances"))
  )
}

# Output functions ----
.cfaContainerMain <- function(jaspResults, options, cfaResult) {
  if (!is.null(jaspResults[["maincontainer"]])) return()
  jaspResults[["maincontainer"]] <- createJaspContainer(gettext("Model fit"), position = 1)
  jaspResults[["maincontainer"]]$info <- gettext("Tests and measures of how well the factor model reproduces the observed data.")
  jaspResults[["maincontainer"]]$dependOn(c(
    "factors", "secondOrder", "residualsCovarying", "meanStructure", "modelIdentification",
    "factorsUncorrelated", "packageMimiced", "estimator", "naAction", "seType", "bootstrapSamples",
    "group", "invarianceTesting", "meanStructureInterceptFixedToZero", "standardized", "dataType", "sampleSize"
  ))
}

.cfaTableMain <- function(jaspResults, options, cfaResult) {
  if (!is.null(jaspResults[["maincontainer"]][["cfatab"]])) return()

  jaspResults[["maincontainer"]][["cfatab"]] <- maintab <- createJaspTable(gettext("Chi-square test"))
  maintab$dependOn(optionsFromObject = jaspResults[["maincontainer"]])
  maintab$info <- gettext("Chi-square test of the baseline model (the independence model) and of the factor model. A non-significant p-value for the factor model indicates that the model fits the data exactly, though this test is sensitive to sample size. The footnote reports the estimator, the test statistic and the standard error method that were used.")

  maintab$addColumnInfo(name = "mod",    title = gettext("Model"), type = "string")
  maintab$addColumnInfo(name = "chisq",  title = "\u03a7\u00b2",   type = "number", format = "dp:3")
  maintab$addColumnInfo(name = "df",     title = gettext("df"),    type = "integer")
  maintab$addColumnInfo(name = "pvalue", title = gettext("p"),     type = "number", format = "dp:3;p:.001")

  # add data
  if (is.null(cfaResult)) {
    maintab[["mod"]]    <- c(gettext("Baseline model"), gettext("Factor model"))
    maintab[["chisq"]]  <- c(           "."           ,           "."          )
    maintab[["df"]]     <- c(           "."           ,           "."          )
    maintab[["pvalue"]] <- c(           "."           ,           "."          )
  } else {
    # check the fit options
    fitOptions <- lavaan::inspect(cfaResult[["lav"]], what = "options")

    # get the model fit
    fitMeasures <- lavaan::fitmeasures(cfaResult[["lav"]])

    footnote <- ""
    # use scaled fit measures when available (robust estimators or ordered variables)
    # fitOptions$test can be a vector (e.g., c("standard", "satorra.bentler"))
    hasRobustTest <- !all(fitOptions$test == "standard")
    useScaled <- !is.na(fitMeasures["chisq.scaled"]) &&
                 (cfaResult[["orderedVariables"]] || hasRobustTest)

    if (useScaled) {
      maintab[["mod"]]    <- c(gettext("Baseline model"), gettext("Factor model"))
      maintab[["chisq"]]  <- fitMeasures[c("baseline.chisq.scaled", "chisq.scaled")]
      maintab[["df"]]     <- fitMeasures[c("baseline.df.scaled", "df.scaled")]
      maintab[["pvalue"]] <- c(NA, fitMeasures["pvalue.scaled"])

      if (options[["seType"]] == "standard" && cfaResult[["orderedVariables"]]) {
        footnote <- gettextf("%s You may consider changing the standard error method to 'robust'.", footnote)
      }

    } else {
      maintab[["mod"]]    <- c(gettext("Baseline model"), gettext("Factor model"))
      maintab[["chisq"]]  <- fitMeasures[c("baseline.chisq", "chisq")]
      maintab[["df"]]     <- fitMeasures[c("baseline.df", "df")]
      maintab[["pvalue"]] <- c(NA, fitMeasures["pvalue"])
    }

    # always print these things, lavaan has too many hidden rules.
    if (length(fitOptions$test) > 1) {
      fitOptions$test <- fitOptions$test[fitOptions$test != "standard"]
    }
    # quick note: there is a case when useScaled can be false but the test is still not standard.
    # that happens when lavaan uses browne.residual.nt as the test, which it does not mark as "scaled" internally.
    # in that case there is no scaled test statistic but the regular test statistic is replaced with the browne residual
    # yes... kill me now.
    fitOptions$test <- paste(fitOptions$test, collapse = ", ")

    footnote <- gettextf("%1$s The estimator is %2$s. The test statistic is %3$s. The standard error method is %4$s.",
                         footnote, fitOptions$estimator, fitOptions$test, fitOptions$se)

    maintab$addFootnote(footnote)

    if (isTRUE(cfaResult[["possiblyNotIdentified"]])) {
      maintab$addFootnote(gettext("The model may not be identified. Some estimates and standard errors may be unreliable, and the degrees of freedom, p-value and fit measures may be incorrect. Check the indicators and constraints for each factor."),
                          symbol = gettext("<em>Warning:</em>"))
    }
  }
  return()
}

.cfaWarningsHtml <- function(jaspResults, options, cfaResult) {
  messages <- cfaResult[["warnings"]]
  if (!length(messages) || !is.null(jaspResults[["maincontainer"]][["warnings"]])) return()

  if (options[["warnings"]]) {
    items <- paste0("<li>", .cfaEscapeHtml(messages), "</li>", collapse = "")
    text <- paste0("<ul>", items, "</ul>")
  } else {
    text <- gettext("Select 'Show warnings' under 'Additional Output' to see the warnings from model estimation.")
  }

  warningsHtml <- createJaspHtml(text = text, title = gettext("Warnings from lavaan"))
  warningsHtml$dependOn("warnings")
  jaspResults[["maincontainer"]][["warnings"]] <- warningsHtml
}

.cfaEscapeHtml <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;",  x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

.cfaTableKMO <- function(jaspResults, options, cfaResult) {
  if (!options$kaiserMeyerOlkinTest || !is.null(jaspResults[["maincontainer"]][["kmo"]])) return()

  jaspResults[["maincontainer"]][["kmo"]] <- tabkmo <- createJaspTable(gettext("Kaiser-Meyer-Olkin (KMO) test"))
  tabkmo$addColumnInfo(name = "indicator", title = "Indicator", type = "string")
  tabkmo$dependOn("kaiserMeyerOlkinTest")
  tabkmo$info <- gettext("Kaiser-Meyer-Olkin test of sampling adequacy. The measure of sampling adequacy (MSA) is given for each indicator and overall, and for each group in a multigroup analysis. Values closer to 1 indicate that the indicators are well suited for factor analysis.")
  if (is.null(cfaResult)) return()

  cov_implied <- lavaan::fitted(cfaResult[["lav"]])
  cov_resids <- lavaan::resid(cfaResult[["lav"]])

  if (options$group != "") {
    group_names <- names(cov_implied)
    indicator_names <- colnames(cov_implied[[1]]$cov)
    indicator_names <- c(indicator_names, "Overall")
    tabkmo[["indicator"]] <- indicator_names
    for (group in group_names) {
      tabkmo$addColumnInfo(name = group, title = group, overtitle = "MSA", type = "number" )
      kmo_result <- psych::KMO(stats::cov2cor(cov_implied[[group]]$cov + cov_resids[[group]]$cov))
      tabkmo[[group]] <- c(kmo_result$MSAi, kmo_result$MSA)
    }
  } else {
    indicator_names <- colnames(cov_implied$cov)
    indicator_names <- c(indicator_names, "Overall")
    tabkmo[["indicator"]] <- indicator_names
    tabkmo$addColumnInfo(name = "value", title = "MSA", type = "number" )
    kmo_result <- psych::KMO(stats::cov2cor(cov_implied$cov + cov_resids$cov))
    tabkmo[["value"]] <- c(kmo_result$MSAi, kmo_result$MSA)
  }
}

.cfaTableBartlett <- function(jaspResults, options, cfaResult) {
  if (!options$bartlettTest || !is.null(jaspResults[["maincontainer"]][["bartlett"]])) return()

  jaspResults[["maincontainer"]][["bartlett"]] <- tabbartlett <- createJaspTable(gettext("Bartlett's test of sphericity"))
  tabbartlett$dependOn("bartlettTest")
  tabbartlett$info <- gettext("Bartlett's test of sphericity tests whether the correlation matrix of the indicators is an identity matrix. A significant result means that the correlation matrix is unlike the identity matrix, so that the indicators are related.")
  if (is.null(cfaResult)) return()

  cov_implied <- lavaan::fitted(cfaResult[["lav"]])
  cov_resids  <- lavaan::resid(cfaResult[["lav"]])

  if (options$group != "") {
    group_names <- names(cov_implied)
    for (group in seq_along(group_names)) {
      tabbartlett$addColumnInfo(name = paste0("chisq", group),  title = "\u03a7\u00b2", overtitle = group_names[group], type = "number" )
      tabbartlett$addColumnInfo(name = paste0("df", group),     title = "df",           overtitle = group_names[group], type = "integer")
      tabbartlett$addColumnInfo(name = paste0("pvalue", group), title = "p",            overtitle = group_names[group], type = "pvalue" )

      ns <- lavaan::lavInspect(cfaResult[["lav"]], what = "nobs")
      bartlett_result <- psych::cortest.bartlett(stats::cov2cor(cov_implied[[group_names[group]]]$cov + cov_resids[[group_names[group]]]$cov), ns[group])
      tabbartlett[[paste0("chisq", group)]]  <- bartlett_result$chisq
      tabbartlett[[paste0("df", group)]]     <- bartlett_result$df
      tabbartlett[[paste0("pvalue", group)]] <- bartlett_result$p.value
    }
  } else {
    tabbartlett$addColumnInfo(name = "chisq",  title = "\u03a7\u00b2", type = "number" )
    tabbartlett$addColumnInfo(name = "df",     title = "df",           type = "integer")
    tabbartlett$addColumnInfo(name = "pvalue", title = "p",            type = "pvalue" )

    n <- lavaan::lavInspect(cfaResult[["lav"]], what = "nobs")
    bartlett_result <- psych::cortest.bartlett(stats::cov2cor(cov_implied$cov + cov_resids$cov), n)
    tabbartlett[["chisq"]]  <- bartlett_result$chisq
    tabbartlett[["df"]]    <- bartlett_result$df
    tabbartlett[["pvalue"]] <- bartlett_result$p.value

  }
}

.cfaTableRsquared <- function(jaspResults, options, cfaResult) {

  if (!options$rSquared || !is.null(jaspResults[["maincontainer"]][["rSquared"]])) return()

  jaspResults[["maincontainer"]][["rSquared"]] <- tabr2 <- createJaspTable(gettext("R-Squared"))
  tabr2$addColumnInfo(name = "__var__", title = "", type = "string")
  tabr2$setExpectedSize(rows = 1, cols = 1)
  tabr2$dependOn("rSquared")
  tabr2$info <- gettext("Proportion of variance in each indicator, and in each first-order factor if a second-order factor is specified, that is explained by its predictors. Values range from 0 to 1, with higher values indicating more variance explained.")

  if (is.null(cfaResult)) return()

  r2res <- lavaan::inspect(cfaResult[["lav"]], "r2")
  facNames <- cfaResult[["spec"]]$latents

  if (options$group != "") {
    # add columns with Rsq overtitle
    varnames <- names(r2res[[1]])
    fac_idx  <- varnames %in% facNames
    varnames[!fac_idx] <- varnames[!fac_idx]
    varnames[fac_idx]  <- .translateFactorNames(varnames[fac_idx], options)
    tabr2[["__var__"]] <- varnames
    lvls <- names(r2res)
    for (lvl in lvls) {
      tabr2$addColumnInfo(name = lvl, title = lvl, overtitle = "R\u00B2", type = "number", format = "sf:4;dp:3")
      tabr2[[lvl]] <- r2res[[lvl]]
    }
  } else {
    tabr2$addColumnInfo(name = "rsq", title = "R\u00B2", type = "number", format = "sf:4;dp:3")
    varnames <- names(r2res)
    fac_idx  <- varnames %in% facNames
    varnames[!fac_idx] <- varnames[!fac_idx]
    varnames[fac_idx]  <- .translateFactorNames(varnames[fac_idx], options)
    tabr2[["__var__"]] <- varnames
    tabr2[["rsq"]]     <- r2res
  }
}

.cfaTableFitMeasures <- function(jaspResults, options, cfaResult) {
  if (!options$fitMeasures || !is.null(jaspResults[["maincontainer"]][["fits"]])) return()
  jaspResults[["maincontainer"]][["fits"]] <- fitms <- createJaspContainer(gettext("Additional fit measures"))
  fitms$dependOn("fitMeasures")
  fitms$info <- gettext("Additional fit indices and information criteria for evaluating the overall quality of the model.")

  # Fit indices
  fitms[["indices"]] <- fitin <- createJaspTable(gettext("Fit indices"))
  fitin$info <- gettext("Incremental fit indices, which compare the factor model to the baseline model. Common guidelines are CFI and TLI values above .95, but these should be interpreted cautiously.")
  fitin$addColumnInfo(name = "index", title = gettext("Index"), type = "string")
  fitin$addColumnInfo(name = "value", title = gettext("Value"), type = "number", format = "sf:4;dp:3")
  fitin$setExpectedSize(rows = 1, cols = 2)

  # information criteria
  fitms[["incrits"]] <- fitic <- createJaspTable(gettext("Information criteria"))
  fitic$info <- gettext("Log-likelihood, number of free parameters and information criteria (AIC, BIC and the sample-size adjusted BIC). Lower values of the information criteria indicate a better trade-off between fit and complexity when comparing models fitted to the same data. They are only available with ML-type estimators.")
  fitic$addColumnInfo(name = "index", title = "",               type = "string")
  fitic$addColumnInfo(name = "value", title = gettext("Value"), type = "number", format = "sf:4;dp:3")
  fitic$setExpectedSize(rows = 1, cols = 2)

  # other fit measures
  fitms[["others"]] <- fitot <- createJaspTable(gettext("Other fit measures"))
  fitot$info <- gettextf("Other fit measures: RMSEA with its 90%% confidence interval and the p-value of the test of close fit, SRMR, Hoelter's critical N, GFI, MFI and ECVI. Common guidelines are RMSEA below .06 and SRMR below .08, but these should be interpreted cautiously.")
  fitot$addColumnInfo(name = "index", title = gettext("Metric"), type = "string")
  fitot$addColumnInfo(name = "value", title = gettext("Value"),  type = "number", format = "sf:4;dp:3")
  fitot$setExpectedSize(rows = 1, cols = 2)

  if (is.null(cfaResult)) return()

  # actually compute the fit measures
  fitMeasures <- lavaan::fitmeasures(cfaResult[["lav"]])
  fitOptions <- lavaan::inspect(cfaResult[["lav"]], what = "options")

  # information criteria
  fitic[["index"]] <- c(
    gettext("Log-likelihood"),
    gettext("Number of free parameters"),
    gettext("Akaike (AIC)"),
    gettext("Bayesian (BIC)"),
    gettext("Sample-size adjusted Bayesian (SSABIC)")
  )
  fitic[["value"]] <- fitMeasures[c("logl", "npar", "aic", "bic", "bic2")]
  if(is.na(fitMeasures["logl"]) && is.na(fitMeasures["aic"]) && is.na(fitMeasures["bic"]))
    fitic$setError("Information criteria are only available with ML-type estimators")

  # Fit indices
  fitin[["index"]] <- c(
    gettext("Comparative Fit Index (CFI)"),
    gettext("Tucker-Lewis Index (TLI)"),
    gettext("Bentler-Bonett Non-normed Fit Index (NNFI)"),
    gettext("Bentler-Bonett Normed Fit Index (NFI)"),
    gettext("Parsimony Normed Fit Index (PNFI)"),
    gettext("Bollen's Relative Fit Index (RFI)"),
    gettext("Bollen's Incremental Fit Index (IFI)"),
    gettext("Relative Noncentrality Index (RNI)")
  )

  # other fitmeasures
  fitot[["index"]] <- c(
    gettext("Root mean square error of approximation (RMSEA)"),
    gettextf("RMSEA 90%% CI lower bound"),
    gettextf("RMSEA 90%% CI upper bound"),
    gettext("RMSEA p-value"),
    gettext("Standardized root mean square residual (SRMR)"),
    gettextf("Hoelter's critical N (%s = .05)","\u03B1"),
    gettextf("Hoelter's critical N (%s = .01)","\u03B1"),
    gettext("Goodness of fit index (GFI)"),
    gettext("McDonald fit index (MFI)"),
    gettext("Expected cross validation index (ECVI)")
  )

  # use scaled fit measures when available (robust estimators or ordered variables)
  # fitOptions$test can be a vector (e.g., c("standard", "satorra.bentler"))
  hasRobustTest <- !all(fitOptions$test == "standard")
  useScaled <- !is.na(fitMeasures["chisq.scaled"]) &&
               (cfaResult[["orderedVariables"]] || hasRobustTest)

  if (useScaled) {
    fitin[["value"]] <- fitMeasures[c("cfi.scaled", "tli.scaled", "nnfi.scaled", "nfi.scaled", "pnfi",
                                      "rfi.scaled", "ifi.scaled", "rni.scaled")]
    if (cfaResult[["orderedVariables"]]) {
      fitin$addFootnote(gettext("Except for the PNFI, the fit indices are scaled because of categorical variables in the data."))
    } else {
      fitin$addFootnote(gettext("Except for the PNFI, the fit indices are scaled because a robust estimator was used."))
    }

    fitot[["value"]] <- fitMeasures[c("rmsea.scaled", "rmsea.ci.lower.scaled", "rmsea.ci.upper.scaled",
                                      "rmsea.pvalue.scaled", "srmr", "cn_05", "cn_01", "gfi", "mfi", "ecvi")]
    if (cfaResult[["orderedVariables"]]) {
      fitot$addFootnote(gettext("The RMSEA results are scaled because of categorical variables in the data."))
    } else {
      fitot$addFootnote(gettext("The RMSEA results are scaled because a robust estimator was used."))
    }
  } else {
    fitin[["value"]] <- fitMeasures[c("cfi", "tli", "nnfi", "nfi", "pnfi", "rfi", "ifi", "rni")]
    fitot[["value"]] <- fitMeasures[c("rmsea", "rmsea.ci.lower", "rmsea.ci.upper", "rmsea.pvalue",
                                      "srmr", "cn_05", "cn_01", "gfi", "mfi", "ecvi")]
  }


  return()
}


.cfaTableParEst <- function(jaspResults, options, cfaResult) {
  if (is.null(cfaResult) || !is.null(jaspResults[["estimates"]])) return()

  jaspResults[["estimates"]] <- ests <- createJaspContainer(gettext("Parameter estimates"), position = 2)
  ests$info <- gettext("Parameter estimates of the CFA model, organized by type: factor loadings, factor variances and covariances, residual variances and covariances and, if applicable, intercepts and thresholds.")
  ests$dependOn(c("factors", "secondOrder", "residualsCovarying", "meanStructure", "modelIdentification",
                  "factorsUncorrelated", "packageMimiced", "estimator", "naAction", "seType", "bootstrapSamples",
                  "group", "invarianceTesting", "standardized", "ciLevel", "meanStructureInterceptFixedToZero"))

  footnote <- NULL
  if (options[["seType"]] == "bootstrap" && nrow(cfaResult[["lav"]]@boot[["coef"]]) < options[["bootstrapSamples"]]) {
    footnote <- gettextf("Not all bootstrap samples were successful: CI based on %.0f samples.",
                         nrow(cfaResult[["lav"]]@boot[["coef"]]))
  }

  #### TODO
  # - Also check testing

  if (options[["standardized"]] == "none" ||
      (options[["standardized"]] != "none" && options[["seType"]] == "bootstrap")) {
    pe <- lavaan::parameterEstimates(cfaResult[["lav"]], remove.eq = FALSE, remove.system.eq = TRUE,
                                     remove.ineq = FALSE, remove.def = FALSE, add.attributes = TRUE, boot.ci.type = "perc",
                                     level = options$ciLevel)
  } else {
    type <- switch(options[["standardized"]],
                   "latentVariables" = "std.lv",
                   "all" = "std.all",
                   "noExogenousCovariates" = "std.nox")

    pe <- lavaan::standardizedSolution(cfaResult[["lav"]], level = options[["ciLevel"]], type = type,
                                       remove.eq = FALSE, remove.ineq = FALSE, remove.def = FALSE)
    colnames(pe)[colnames(pe) == "est.std"] <- "est"
  }

  .cfaParEstToTablesHelper(pe, options, cfaResult, ests, footnote)

}

.cfaParEstToTablesHelper <- function(pei, options, cfaResult, jrobject, footnote) {

  pei <- as.data.frame(pei)
  facNames <- c(cfaResult[["spec"]]$latents)

  colSel <- c("lhs", "rhs", "est", "se", "z", "pvalue", "ci.lower", "ci.upper")

  estTitle <- ifelse(options$standardized != "none", gettext("Std. estimate"), gettext("Estimate"))

  # First-order factor loadings ----
  # Set up table
  jrobject[["fl1"]] <- fl1 <- createJaspTable(title = gettext("Factor loadings"))
  fl1$info <- gettext("Factor loadings of the indicators on their factors. Each loading reflects how strongly an indicator is related to its factor. With marker variable identification, the loading of the first indicator of each factor is fixed to 1.")
  if (!is.null(footnote)) fl1$addFootnote(footnote)

  if (options$group != "") {
    fl1$addColumnInfo(name = "group", title = gettext("Group"), type = "string", combine = TRUE)
  }
  fl1$addColumnInfo(name = "lhs",   title = gettext("Factor"),    type = "string", combine = TRUE)
  fl1$addColumnInfo(name = "rhs",   title = gettext("Indicator"), type = "string")

  fl1$addColumnInfo(name = "est",    title  = estTitle,   type = "number", format = "sf:4;dp:3")
  fl1$addColumnInfo(name = "se",     title  = gettext("Std. Error"), type = "number", format = "sf:4;dp:3")
  fl1$addColumnInfo(name = "z",      title  = gettext("z-value"),    type = "number", format = "sf:4;dp:3")
  fl1$addColumnInfo(name = "pvalue", title  = gettext("p"),          type = "number", format = "dp:3;p:.001")

  fl1$addColumnInfo(name = "ci.lower", title = gettext("Lower"), type = "number", format = "sf:4;dp:3",
                    overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))
  fl1$addColumnInfo(name = "ci.upper", title = gettext("Upper"), type = "number", format = "sf:4;dp:3",
                    overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))

  # add data
  fl1dat <- pei[pei$op == "=~" & !pei$rhs %in% facNames, colSel]
  fl1dat$lhs <- .translateFactorNames(fl1dat$lhs, options)
  if (options$group != "") {
    groupLabs <- cfaResult[["lav"]]@Data@group.label
    fl1dat$group <- rep(groupLabs, each = nrow(fl1dat) / length(groupLabs))
  }

  fl1$setData(fl1dat)
  fl1$dependOn(optionsFromObject = jrobject)

  # Second-order factor loadings ----
  if (length(options$secondOrder) > 0) {
    # Set up table
    jrobject[["fl2"]] <- fl2 <- createJaspTable(title = gettext("Second-order factor loadings"))
    fl2$info <- gettext("Loadings of the first-order factors on the second-order factor.")
    if (!is.null(footnote)) fl2$addFootnote(footnote)

    if (options$group != "") {
      fl2$addColumnInfo(name = "group", title = gettext("Group"), type = "string", combine = TRUE)
    }
    fl2$addColumnInfo(name = "lhs",   title = gettext("Factor"),    type = "string", combine = TRUE)
    fl2$addColumnInfo(name = "rhs",   title = gettext("Indicator"), type = "string")

    fl2$addColumnInfo(name = "est",    title  = estTitle,   type = "number", format = "sf:4;dp:3")
    fl2$addColumnInfo(name = "se",     title  = gettext("Std. Error"), type = "number", format = "sf:4;dp:3")
    fl2$addColumnInfo(name = "z",      title  = gettext("z-value"),    type = "number", format = "sf:4;dp:3")
    fl2$addColumnInfo(name = "pvalue", title  = gettext("p"),          type = "number", format = "dp:3;p:.001")

    fl2$addColumnInfo(name = "ci.lower", title = gettext("Lower"), type = "number", format = "sf:4;dp:3",
                      overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))
    fl2$addColumnInfo(name = "ci.upper", title = gettext("Upper"), type = "number", format = "sf:4;dp:3",
                      overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))

    # add data
    fl2dat <- pei[pei$op == "=~" & pei$rhs %in% facNames, colSel]

    fl2dat$rhs   <- .translateFactorNames(fl2dat$rhs, options)

    if (options$group != "") {
      fl2dat$group <- rep(groupLabs, each = nrow(fl2dat) / length(groupLabs))
    }
    fl2$setData(fl2dat)
    fl2$dependOn(optionsFromObject = jrobject)
  }


  # Factor variances ----
  # Set up table
  jrobject[["fv"]] <- fv <- createJaspTable(gettext("Factor variances"))
  fv$info <- gettext("Estimated variances of the factors. They are fixed to 1 when the model is identified by factor variances.")
  if (!is.null(footnote)) fv$addFootnote(footnote)

  if (options$group != "") {
    fv$addColumnInfo(name = "group", title = gettext("Group"), type = "string", combine = TRUE)
  }
  fv$addColumnInfo(name = "lhs",    title = gettext("Factor"),     type = "string", combine = TRUE)
  fv$addColumnInfo(name = "est",    title = estTitle,   type = "number", format  = "sf:4;dp:3")
  fv$addColumnInfo(name = "se",     title = gettext("Std. Error"), type = "number", format  = "sf:4;dp:3")
  fv$addColumnInfo(name = "z",      title = gettext("z-value"),    type = "number", format  = "sf:4;dp:3")
  fv$addColumnInfo(name = "pvalue", title = gettext("p"),          type = "number", format  = "dp:3;p:.001")

  fv$addColumnInfo(name = "ci.lower", title = gettext("Lower"), type = "number", format = "sf:4;dp:3",
                   overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))
  fv$addColumnInfo(name = "ci.upper", title = gettext("Upper"), type = "number", format = "sf:4;dp:3",
                   overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))

  # Add data
  fvdat     <- pei[pei$op == "~~" & pei$lhs %in% c(facNames, "SecondOrder") & pei$lhs == pei$rhs,
                   colSel[!colSel %in% c('rhs')]]
  fvdat$lhs <- .translateFactorNames(fvdat$lhs, options)
  if (options$group != "") {
    fvdat$group <- rep(groupLabs, each = nrow(fvdat) / length(groupLabs))
  }
  fv$setData(fvdat)
  fv$dependOn(optionsFromObject = jrobject)

  # Factor covariances ----
  hasMultipleFactorsAtTopLevel <-
    length(options$secondOrder) > 1 || (length(options$secondOrder) == 0 & length(options$factors) > 1)

  if (!options$factorsUncorrelated & hasMultipleFactorsAtTopLevel) {
    jrobject[["fc"]] <- fc <- createJaspTable(gettext("Factor Covariances"))
    fc$info <- gettext("Estimated covariances between the factors.")
    if (!is.null(footnote)) fc$addFootnote(footnote)

    if (options$group != "") {
      fc$addColumnInfo(name = "group", title = gettext("Group"), type = "string", combine = TRUE)
    }
    fc$addColumnInfo(name = "lhs",    title = "",                    type = "string")
    fc$addColumnInfo(name = "op",     title = "",                    type = "string")
    fc$addColumnInfo(name = "rhs",    title = "",                    type = "string")
    fc$addColumnInfo(name = "est",    title = estTitle,   type = "number", format = "sf:4;dp:3")
    fc$addColumnInfo(name = "se",     title = gettext("Std. Error"), type = "number", format = "sf:4;dp:3")
    fc$addColumnInfo(name = "z",      title = gettext("z-value"),    type = "number", format = "sf:4;dp:3")
    fc$addColumnInfo(name = "pvalue", title = gettext("p"),          type = "number", format = "dp:3;p:.001")

    fc$addColumnInfo(name = "ci.lower", title = "Lower", type = "number", format = "sf:4;dp:3",
                     overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))
    fc$addColumnInfo(name = "ci.upper", title = "Upper", type = "number", format = "sf:4;dp:3",
                     overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))

    fcdat <- pei[pei$op == "~~" & pei$lhs %in% facNames & pei$lhs != pei$rhs, colSel]
    fcdat$lhs <- .translateFactorNames(fcdat$lhs, options)
    fcdat$rhs <- .translateFactorNames(fcdat$rhs, options)
    fcdat$op  <- rep("\u2194", nrow(fcdat))
    if (options$group != "") {
      fcdat$group <- rep(groupLabs, each = nrow(fcdat) / length(groupLabs))
    }
    fc$setData(fcdat)
    fc$dependOn(optionsFromObject = jrobject)
  }

  # Residual variances ----
  # Set up table
  jrobject[["rv"]] <- rv <- createJaspTable(gettext("Residual variances"))
  rv$info <- gettext("Residual variances of the indicators: the variance that is not explained by the factors. Negative residual variances (Heywood cases) may indicate model misspecification.")
  if (!is.null(footnote)) rv$addFootnote(footnote)

  if (options$group != "") {
    rv$addColumnInfo(name = "group", title = gettext("Group"), type = "string", combine = TRUE)
  }
  rv$addColumnInfo(name = "lhs",    title = gettext("Indicator"),  type = "string", combine = TRUE)
  rv$addColumnInfo(name = "est",    title = estTitle,   type = "number", format  = "sf:4;dp:3")
  rv$addColumnInfo(name = "se",     title = gettext("Std. Error"), type = "number", format  = "sf:4;dp:3")
  rv$addColumnInfo(name = "z",      title = gettext("z-value"),    type = "number", format  = "sf:4;dp:3")
  rv$addColumnInfo(name = "pvalue", title = gettext("p"),          type = "number", format  = "dp:3;p:.001")

  rv$addColumnInfo(name = "ci.lower", title = gettext("Lower"), type = "number", format = "sf:4;dp:3",
                   overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))
  rv$addColumnInfo(name = "ci.upper", title = gettext("Upper"), type = "number", format = "sf:4;dp:3",
                   overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))

  # add data
  rvdat <- pei[pei$op == "~~" & !pei$lhs %in% facNames & !pei$lhs == "SecondOrder" &
                 pei$lhs == pei$rhs, colSel[!colSel %in% c('rhs')]]
  rvdat$lhs <- rvdat$lhs
  if (options$group != "") {
    rvdat$group <- rep(groupLabs, each = nrow(rvdat) / length(groupLabs))
  }
  rv$setData(rvdat)
  rv$dependOn(optionsFromObject = jrobject)

  # Residual covariances ----
  if (length(options$residualsCovarying) > 0) {

    jrobject[["rc"]] <- rc <- createJaspTable(gettext("Residual covariances"))
    rc$info <- gettext("Residual covariances between the pairs of indicators that were specified to covary, i.e., shared variance that is not accounted for by the factors.")
    if (!is.null(footnote)) rc$addFootnote(footnote)

    if (options$group != "") {
      rc$addColumnInfo(name = "group", title = gettext("Group"), type = "string", combine = TRUE)
    }
    rc$addColumnInfo(name = "lhs",    title = "",                    type = "string")
    rc$addColumnInfo(name = "op",     title = "",                    type = "string")
    rc$addColumnInfo(name = "rhs",    title = "",                    type = "string")
    rc$addColumnInfo(name = "est",    title = estTitle,   type = "number", format = "sf:4;dp:3")
    rc$addColumnInfo(name = "se",     title = gettext("Std. Error"), type = "number", format = "sf:4;dp:3")
    rc$addColumnInfo(name = "z",      title = gettext("z-value"),    type = "number", format = "sf:4;dp:3")
    rc$addColumnInfo(name = "pvalue", title = gettext("p"),          type = "number", format = "dp:3;p:.001")

    rc$addColumnInfo(name = "ci.lower", title = gettext("Lower"), type = "number", format = "sf:4;dp:3",
                     overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))
    rc$addColumnInfo(name = "ci.upper", title = gettext("Upper"), type = "number", format = "sf:4;dp:3",
                     overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))

    # add data
    rcdat <- pei[pei$op == "~~" & !pei$lhs %in% facNames & pei$lhs != pei$rhs, colSel]
    rcdat$op  <- rep("\u2194", nrow(rcdat))
    if (options$group != "") {
      rcdat$group <- rep(groupLabs, each = nrow(rcdat) / length(groupLabs))
    }
    rc$setData(rcdat)
    rc$dependOn(optionsFromObject = jrobject)
  }

  # Intercepts ----
  if (options$meanStructure || options$group != "") {

    if (options$group != "") {

      jrobject[["Factor Intercepts"]] <- fi <- createJaspTable(title = gettext("Factor Intercepts"))
      fi$info <- gettext("Estimated intercepts (means) of the factors in each group.")
      if (!is.null(footnote)) fi$addFootnote(footnote)

      fi$addColumnInfo(name = "group",  title = gettext("Group"), type = "string", combine = TRUE)
      fi$addColumnInfo(name = "lhs",    title = gettext("Factor"),     type = "string", combine = TRUE)
      fi$addColumnInfo(name = "est",    title = estTitle,   type = "number", format = "sf:4;dp:3")
      fi$addColumnInfo(name = "se",     title = gettext("Std. Error"), type = "number", format = "sf:4;dp:3")
      fi$addColumnInfo(name = "z",      title = gettext("z-value"),    type = "number", format = "sf:4;dp:3")
      fi$addColumnInfo(name = "pvalue", title = gettext("p"),          type = "number", format = "dp:3;p:.001")

      fi$addColumnInfo(name = "ci.lower", title = gettext("Lower"), type = "number", format = "sf:4;dp:3",
                       overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))
      fi$addColumnInfo(name = "ci.upper", title = gettext("Upper"), type = "number", format = "sf:4;dp:3",
                       overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))


      # add data
      fidat <- pei[pei$op == "~1" & pei$lhs %in% facNames, colSel[!colSel %in% 'rhs']]
      fidat$lhs <- .translateFactorNames(fidat$lhs, options)
      fidat$group <- rep(groupLabs, each = nrow(fidat) / length(groupLabs))
      fi$setData(fidat)
      fi$dependOn(optionsFromObject = jrobject)
    }

    # Manifest variable intercepts
    jrobject[["Intercepts"]] <- vi <- createJaspTable(title = gettext("Intercepts"))
    vi$info <- gettext("Estimated intercepts (means) of the indicators.")
    if (!is.null(footnote)) vi$addFootnote(footnote)

    if (options$group != "") {
      vi$addColumnInfo(name = "group", title = gettext("Group"), type = "string", combine = TRUE)
    }
    vi$addColumnInfo(name = "lhs",    title  = gettext("Indicator"),  type = "string", combine = TRUE)
    vi$addColumnInfo(name = "est",    title  = estTitle,   type = "number", format = "sf:4;dp:3")
    vi$addColumnInfo(name = "se",     title  = gettext("Std. Error"), type = "number", format = "sf:4;dp:3")
    vi$addColumnInfo(name = "z",      title  = gettext("z-value"),    type = "number", format = "sf:4;dp:3")
    vi$addColumnInfo(name = "pvalue", title  = gettext("p"),          type = "number", format = "dp:3;p:.001")

    vi$addColumnInfo(name = "ci.lower", title = gettext("Lower"), type = "number", format = "sf:4;dp:3",
                     overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))
    vi$addColumnInfo(name = "ci.upper", title = gettext("Upper"), type = "number", format = "sf:4;dp:3",
                     overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))

    # add data
    vidat <- pei[pei$op == "~1" & !pei$lhs == "SecondOrder" & !pei$lhs %in% facNames,
                 colSel[!colSel %in% c('rhs')]]
    vidat$lhs <- vidat$lhs
    if (options$group != "") {
      vidat$group <- rep(groupLabs, each = nrow(vidat) / length(groupLabs))
    }
    vi$setData(vidat)
    vi$dependOn(optionsFromObject = jrobject)
  }


  # Thresholds
  if ("|" %in% pei$op) {
    .cfaThresholdsTable(jrobject, footnote, options, pei, colSel, cfaResult)
  }

}

.cfaThresholdsTable <- function(jrobject, footnote, options, pei, colSel, cfaResult) {
  # Manifest variable intercepts
  jrobject[["Thresholds"]] <- th <- createJaspTable(title = gettext("Thresholds"))
  th$info <- gettext("Threshold parameters of the ordinal indicators. They define the cut-points on the underlying continuous distribution that separate the observed categories.")
  if (!is.null(footnote)) th$addFootnote(footnote)

  if (options$group != "") {
    th$addColumnInfo(name = "group", title = gettext("Group"), type = "string", combine = TRUE)
  }
  th$addColumnInfo(name = "lhs",    title  = gettext("Indicator"),  type = "string", combine = TRUE)
  th$addColumnInfo(name = "rhs",    title  = gettext("Threshold"),  type = "string")
  th$addColumnInfo(name = "est",    title  = gettext("Estimate"),   type = "number")
  th$addColumnInfo(name = "se",     title  = gettext("Std. Error"), type = "number")
  th$addColumnInfo(name = "z",      title  = gettext("z-value"),    type = "number")
  th$addColumnInfo(name = "pvalue", title  = gettext("p"),          type = "number")

  th$addColumnInfo(name = "ci.lower", title = gettext("Lower"), type = "number",
                   overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))
  th$addColumnInfo(name = "ci.upper", title = gettext("Upper"), type = "number",
                   overtitle = gettextf("%s%% Confidence Interval", options$ciLevel * 100))

  # add data
  thdat <- pei[pei$op == "|", colSel[!colSel %in% 'rhs']]
  thdat$lhs <- thdat$lhs
  thdat$rhs <- pei$rhs[pei$op == "|"]
  if (options$group != "") {
    groupLabs <- cfaResult[["lav"]]@Data@group.label
    thdat$group <- rep(groupLabs, each = nrow(thdat) / length(groupLabs))
  }
  th$setData(thdat)
  th$dependOn(optionsFromObject = jrobject)
}

.cfaTableModIndices <- function(jaspResults, options, cfaResult) {
  if (is.null(cfaResult) || !options$modificationIndices || !is.null(jaspResults[["modind"]])) return()

  mi <- try(lavaan::modindices(cfaResult[["lav"]]))
  jaspResults[["modind"]] <- mic <- createJaspContainer(gettext("Modification Indices"), position = 5)
  mic$info <- gettext("Modification indices (MI) estimate the expected decrease of the model chi-square if a currently fixed parameter were freed. The expected parameter change (EPC) indicates the approximate value of the freed parameter. Only modification indices above the cutoff are shown.")
  mic$dependOn(c("factors", "secondOrder", "residualsCovarying", "meanStructure", "modelIdentification", "factorsUncorrelated",
                 "packageMimiced", "estimator", "naAction", "seType", "bootstrapSamples", "group", "invarianceTesting", "modificationIndices",
                 "modificationIndicesCutoff", "meanStructureInterceptFixedToZero"))

  if (isTryError(mi)) {
    mic$setError(.extractErrorMessage(mi))
  } else if (options$group != "") {
    groupLabs <- cfaResult[["lav"]]@Data@group.label
    for (i in 1:length(groupLabs)) {
      mic[[groupLabs[i]]] <- createJaspContainer(groupLabs[i])
      mic[[groupLabs[i]]]$dependOn(optionsFromObject = mic)
      .cfaMItoTablesHelper(mi[mi$group == i, ], options, mic[[groupLabs[i]]], cfaResult)
    }
  } else {
    .cfaMItoTablesHelper(mi, options, mic, cfaResult)
  }
}

.cfaMItoTablesHelper <- function(mii, options, jrobject, cfaResult) {

  # cross loadings (first order)
  foc <- mii[mii$op == "=~" & mii$lhs %in% cfaResult[["spec"]]$latents, c("lhs", "rhs", "mi", "epc")]
  foc <- foc[foc$mi > options$modificationIndicesCutoff, ]

  if (nrow(foc) > 0) {
    foc <- as.data.frame(foc)
    foc <- foc[order(foc$mi, decreasing = TRUE), ]
    jrobject[["Cross-Loadings"]] <- focro <- createJaspTable(gettext("Cross-loadings"))
    focro$info <- gettext("Modification indices for cross-loadings, i.e., loadings of indicators on factors they are not assigned to.")
    focro$dependOn(optionsFromObject = jrobject)

    focro$addColumnInfo(name = "lhs", title = "",                   type = "string")
    focro$addColumnInfo(name = "op",  title = "",                   type = "string")
    focro$addColumnInfo(name = "rhs", title = "",                   type = "string")
    focro$addColumnInfo(name = "mi",  title = gettext("Mod. Ind."), type = "number", format = "sf:4;dp:3")
    focro$addColumnInfo(name = "epc", title = gettext("EPC"),       type = "number", format = "sf:4;dp:3")

    focro[["lhs"]] <- .translateFactorNames(foc$lhs, options)
    focro[["op"]]  <- rep("\u2192", nrow(foc))
    focro[["rhs"]] <- foc$rhs
    focro[["mi"]]  <- foc$mi
    focro[["epc"]] <- foc$epc
  }

  # cross loadings (second order)
  soc <- matrix(NA, 0, 0)
  if (length(options$secondOrder) > 1) {
    soc <- mii[mii$op == "=~" & mii$lhs %in% options$soLatents & mii$rhs %in% cfaResult[["spec"]]$latents,
               c("lhs", "rhs", "mi", "epc")]
    soc <- soc[soc$mi > options$modificationIndicesCutoff, ]

    if (nrow(soc) > 0) {
      soc <- as.data.frame(soc)
      soc <- soc[order(soc$mi, decreasing = TRUE), ]
      jrobject[["Second-Order Cross-Loadings"]] <- socro <- createJaspTable(gettext("Second-order cross-loadings"))
      socro$info <- gettext("Modification indices for second-order cross-loadings, i.e., loadings of first-order factors on second-order factors they are not assigned to.")
      socro$dependOn(optionsFromObject = jrobject)

      socro$addColumnInfo(name = "lhs", title  = "",                   type = "string")
      socro$addColumnInfo(name = "op",  title  = "",                   type = "string")
      socro$addColumnInfo(name = "rhs", title  = "",                   type = "string")
      socro$addColumnInfo(name = "mi",  title  = gettext("Mod. Ind."), type = "number", format = "sf:4;dp:3")
      socro$addColumnInfo(name = "epc", title  = gettext("EPC"),       type = "number", format = "sf:4;dp:3")


      socro[["lhs"]] <- soc$lhs
      socro[["op"]]  <- rep("\u2192", nrow(soc))
      socro[["rhs"]] <- soc$rhs
      socro[["mi"]]  <- soc$mi
      socro[["epc"]] <- soc$epc
    }
  }


  # residual covariances
  rec <- mii[mii$op == "~~" & !mii$lhs %in% c(cfaResult[["spec"]]$latents, cfaResult[["spec"]]$soLatents),
             c("lhs", "rhs", "mi", "epc")]
  rec <- rec[rec$mi > options$modificationIndicesCutoff, ]

  if (nrow(rec) > 0) {
    jrobject[["Residual Covariances"]] <- residualCovTable <- createJaspTable(gettext("Residual covariances"))
    residualCovTable$info <- gettext("Modification indices for residual covariances between pairs of indicators.")
    residualCovTable$dependOn(optionsFromObject = jrobject)

    residualCovTable$addColumnInfo(name = "lhs", title  = "",                   type = "string")
    residualCovTable$addColumnInfo(name = "op",  title  = "",                   type = "string")
    residualCovTable$addColumnInfo(name = "rhs", title  = "",                   type = "string")
    residualCovTable$addColumnInfo(name = "mi",  title  = gettext("Mod. Ind."), type = "number", format = "sf:4;dp:3")
    residualCovTable$addColumnInfo(name = "epc", title  = gettext("EPC"),       type = "number", format = "sf:4;dp:3")

    rec <- as.data.frame(rec)
    rec <- rec[order(rec$mi, decreasing = TRUE), ]
    residualCovTable[["lhs"]] <- rec$lhs
    residualCovTable[["op"]]  <- rep("\u2194", nrow(rec))
    residualCovTable[["rhs"]] <- rec$rhs
    residualCovTable[["mi"]]  <- rec$mi
    residualCovTable[["epc"]] <- rec$epc
  }

  # display empty table when no modindex is above the cutoff
  if (nrow(foc) == 0 && nrow(soc) == 0 && nrow(rec) == 0) {
    jrobject[["empties"]] <- emptyModIndicesTable <- createJaspTable(gettext("Modification indices"))
    emptyModIndicesTable$dependOn(optionsFromObject = jrobject)
    emptyModIndicesTable$addFootnote(gettext("No modification index was above the cutoff"))
  }
}

.cfaTableImpliedCov <- function(jaspResults, options, cfaResult) {
  if (is.null(cfaResult) || !options$impliedCovarianceMatrix || !is.null(jaspResults[["impcov"]])) return()

  fv <- lavaan::fitted.values(cfaResult[["lav"]])

  if (options$group != "") {
    jaspResults[["impcov"]] <- icc <- createJaspContainer(gettext("Implied covariance matrices"), position = 3)
    groupLabs <- cfaResult[["lav"]]@Data@group.label
    for (l in groupLabs) {
      ic <- fv[[l]]$cov
      ic[upper.tri(ic)] <- NA
      tab <- createJaspTable(l)
      for (i in 1:ncol(ic)) {
        nm <- colnames(ic)[i]
        tab$addColumnInfo(nm, title = nm, type = "number", format = "sf:4;dp:3")
      }
      tab$addRows(ic, rowNames = colnames(ic))
      icc[[l]] <- tab
    }
  } else {
    ic <- fv$cov
    ic[upper.tri(ic)] <- NA
    icc <- createJaspTable(gettext("Implied covariance matrix"), position = 3)
    for (i in 1:ncol(ic)) {
      nm <- colnames(ic)[i]
      icc$addColumnInfo(nm, title = nm, type = "number", format = "sf:4;dp:3")
    }
    icc$addRows(ic, rowNames = colnames(ic))
    jaspResults[["impcov"]] <- icc
  }

  icc$info <- gettext("Covariance matrix implied by the model, shown for each group in a multigroup analysis. Close correspondence with the observed covariance matrix indicates good model fit.")
  icc$dependOn(c("factors", "secondOrder", "residualsCovarying", "meanStructure", "modelIdentification",
                 "factorsUncorrelated", "packageMimiced", "estimator", "naAction", "seType", "bootstrapSamples",
                 "group", "invarianceTesting", "impliedCovarianceMatrix", "meanStructureInterceptFixedToZero"))
}

.cfaTableResCov <- function(jaspResults, options, cfaResult) {
  if (is.null(cfaResult) || !options$residualCovarianceMatrix || !is.null(jaspResults[["resCovTable"]])) return()
  rv <- lavaan::residuals(cfaResult[["lav"]])

  if (options$group != "") {
    jaspResults[["resCovTable"]] <- rcc <- createJaspContainer(gettext("Residual covariance matrices"), position = 4)
    groupLabs <- cfaResult[["lav"]]@Data@group.label
    for (l in groupLabs) {
      rc <- rv[[l]]$cov
      rc[upper.tri(rc)] <- NA
      tab <- createJaspTable(l)
      for (i in 1:ncol(rc)) {
        nm <- colnames(rc)[i]
        tab$addColumnInfo(nm, title = nm, type = "number", format = "sf:4;dp:3;p:.001")
      }
      tab$addRows(rc, rowNames = colnames(rc))
      rcc[[l]] <- tab
    }
  } else {
    rc <- rv$cov
    rc[upper.tri(rc)] <- NA
    rcc <- createJaspTable(gettext("Residual covariance matrix"), position = 4)
    for (i in 1:ncol(rc)) {
      nm <- colnames(rc)[i]
      rcc$addColumnInfo(nm, title = nm, type = "number", format = "sf:4;dp:3;p:.001")
    }
    rcc$addRows(rc, rowNames = colnames(rc))
    jaspResults[["resCovTable"]] <- rcc
  }

  rcc$info <- gettext("Difference between the observed and the model-implied covariance matrix, shown for each group in a multigroup analysis. A perfect model shows all 0s; small residuals indicate that the model reproduces the observed covariances well.")
  rcc$dependOn(c("factors", "secondOrder", "residualsCovarying", "meanStructure", "modelIdentification", "factorsUncorrelated",
                 "packageMimiced", "estimator", "naAction", "seType", "bootstrapSamples", "group", "invarianceTesting",
                 "residualCovarianceMatrix", "meanStructureInterceptFixedToZero"))
}

.cfaInitPlots <- function(jaspResults, options, cfaResult) {
  if (is.null(cfaResult) || !(options$pathPlot || options$misfitPlot) || !is.null(jaspResults[["plots"]])) return()

  jaspResults[["plots"]] <- createJaspContainer(gettext("Plots"), position = 6)
  jaspResults[["plots"]]$dependOn(c(
    "factors", "secondOrder", "residualsCovarying", "meanStructure", "modelIdentification", "factorsUncorrelated", "packageMimiced",
    "estimator", "naAction", "seType", "bootstrapSamples", "group", "invarianceTesting", "meanStructureInterceptFixedToZero"
  ))
}

.cfaPlotPath <- function(jaspResults, options, cfaResult) {
  if (is.null(cfaResult) || !options$pathPlot || !is.null(jaspResults[["plots"]][["pathplot"]])) return()

  jaspBase:::.suppressGrDevice(
    pathplot <- semPlot::semPaths(
      object         = .cfaLavToPlotObj(cfaResult[["lav"]], options),
      DoNotPlot      = TRUE,
      ask            = FALSE,
      layout         = "tree",
      rotation       = ifelse(options$pathPlotRotated, 2, 1),
      intercepts     = options$pathPlotMean,
      whatLabels     = if (!options$pathPlotParameter) "name" else if (options$pathPlotStandardized) "std" else "par",
      mar            = if (!options$pathPlotRotated) ifelse(rep(is.null(options$secondOrder), 4), c(12, 3, 12, 3), c(6, 3, 6, 3)) else ifelse(rep(is.null(options$secondOrder), 4), c(3, 6, 3, 6), c(3, 3, 3, 3)),
      edge.color     = "black",
      color          = list(lat = "#EAEAEA", man = "#EAEAEA", int = "#FFFFFF"),
      border.width   = 1.5,
      edge.label.cex = options$pathPlotFontSize,
      title          = FALSE,
      thresholds     = FALSE,
      residuals      = options$pathPlotVariance
    ))

  # set height depending on whether there is a second-order factor
  plotwidth  <- 640
  plotheight <- 320
  if (length(cfaResult[["spec"]][["soLatents"]]) > 0 && !options$pathPlotRotated) plotheight <- 500


  if (options$group != "") {
    jaspResults[["plots"]][["pathplot"]] <- createJaspContainer(gettext("Model plots"), position = 1)
    groupLabs <- cfaResult[["lav"]]@Data@group.label
    for (i in 1:length(groupLabs)) {
      jaspResults[["plots"]][["pathplot"]][[groupLabs[i]]] <-
        createJaspPlot(pathplot[[i]], title = groupLabs[i], height = plotheight, width = plotwidth)
      jaspResults[["plots"]][["pathplot"]][[groupLabs[i]]]$dependOn(c("pathPlot", "pathPlotMean", "pathPlotParameter"))
    }
  } else {
    jaspResults[["plots"]][["pathplot"]] <- createJaspPlot(pathplot, title = gettext("Model plot"), height = plotheight,
                                                           width = plotwidth)
  }

  jaspResults[["plots"]][["pathplot"]]$dependOn(c("pathPlot", "pathPlotMean", "pathPlotParameter", "pathPlotStandardized", "pathPlotRotated", "pathPlotFontSize", "pathPlotVariance"))
  jaspResults[["plots"]][["pathplot"]]$info <- gettext("Graphical representation of the estimated model, showing the factors (circles), the indicators (squares) and the paths between them. Shown for each group in a multigroup analysis.")
}

.cfaLavToPlotObj <- function(lavResult, options) {
  # Create semplot model and unv the names of the manifest variables and backtranslate latent variables
  # Sorry, this code is really ugly but all it does is replace names for plot.
  semPlotMod <- semPlot::semPlotModel(list(lavResult), list(mplusStd = "std"))[[1]]

  manifests <- semPlotMod@Vars$name[semPlotMod@Vars$manifest]
  semPlotMod@Vars$name[semPlotMod@Vars$manifest] <- decodeColNames(manifests)
  latents   <- semPlotMod@Vars$name[!semPlotMod@Vars$manifest]
  semPlotMod@Vars$name[!semPlotMod@Vars$manifest] <- .translateFactorNames(latents, options)

  lhsAreManifest <- semPlotMod@Pars$lhs %in% manifests
  if (any(lhsAreManifest)) semPlotMod@Pars$lhs[lhsAreManifest] <- decodeColNames(semPlotMod@Pars$lhs[lhsAreManifest])
  lhsAreLatent   <- semPlotMod@Pars$lhs %in% latents
  if (any(lhsAreLatent))
    semPlotMod@Pars$lhs[lhsAreLatent] <- .translateFactorNames(semPlotMod@Pars$lhs[lhsAreLatent], options)


  rhsAreManifest <- semPlotMod@Pars$rhs %in% manifests
  if (any(rhsAreManifest)) semPlotMod@Pars$rhs[rhsAreManifest] <- decodeColNames(semPlotMod@Pars$rhs[rhsAreManifest])
  rhsAreLatent   <- semPlotMod@Pars$rhs %in% latents
  if (any(rhsAreLatent))
    semPlotMod@Pars$rhs[rhsAreLatent] <- .translateFactorNames(semPlotMod@Pars$rhs[rhsAreLatent], options)

  if (.hasSlot(semPlotMod, "Thresholds"))
    semPlotMod@Thresholds$lhs <- ifelse(nchar(semPlotMod@Thresholds$lhs) > 0, decodeColNames(semPlotMod@Thresholds$lhs), "")

  semPlotMod@Pars$label <- gsub("_", "", gsub("gamma", "\u03b3", gsub("lambda", "\u03bb", semPlotMod@Pars$label)))


  return(semPlotMod)
}

.cfaPlotMisfit <- function(jaspResults, options, cfaResult) {
  if (is.null(cfaResult) || !options$misfitPlot || !is.null(jaspResults[["plots"]][["misfitplot"]])) return()
  rescor <- lavaan::residuals(cfaResult[["lav"]], type = "cor")
  wh <- 50 + 50 * length(cfaResult[["spec"]][["variables"]])

  if (options$group != "") {
    groupLabs <- cfaResult[["lav"]]@Data@group.label
    jaspResults[["plots"]][["misfitplot"]] <- createJaspContainer(gettext("Misfit plots"), position = 2)
    for (i in 1:length(groupLabs)) {
      cc <- rescor[[i]]$cov
      cc[upper.tri(cc)] <- NA
      gg <- .resCorToMisFitPlot(cc)
      jaspResults[["plots"]][["misfitplot"]][[groupLabs[i]]] <-
        createJaspPlot(gg, title = groupLabs[i], width = wh, height = wh)
      jaspResults[["plots"]][["misfitplot"]][[groupLabs[i]]]$dependOn("misfitPlot")
    }
  } else {
    cc <- rescor$cov
    cc[upper.tri(cc)] <- NA
    gg <- .resCorToMisFitPlot(cc)
    jaspResults[["plots"]][["misfitplot"]] <- createJaspPlot(gg, title = gettext("Misfit plot"), width = wh, height = wh)
  }

  jaspResults[["plots"]][["misfitplot"]]$dependOn("misfitPlot")
  jaspResults[["plots"]][["misfitplot"]]$info <- gettext("Residual correlations between the indicators, i.e., the correlations that remain unexplained by the model. Larger values indicate pairs of indicators that the model reproduces poorly. Shown for each group in a multigroup analysis.")
}

.resCorToMisFitPlot <- function(rescor) {
  ggmisfit <- reshape2::melt(abs(t(rescor)))
  ggmisfit$labels <- substr(round(ggmisfit$value, 2), 2, 4)
  ggmisfit$labels[ggmisfit$labels == ""] <- "0"

  levels(ggmisfit$Var1) <- decodeColNames(levels(ggmisfit$Var1), strict = TRUE)
  levels(ggmisfit$Var2) <- decodeColNames(levels(ggmisfit$Var2), strict = TRUE)

  jaspGraphs::createJaspPlotRecipe(
    fun = "jaspFactor:::.factorMisfitPlot",
    args = list(ggmisfit = ggmisfit)
  )
}


.cfaSyntax <- function(jaspResults, options, dataset, cfaResult) {
  if (is.null(cfaResult) || !options$lavaanSyntax || !is.null(jaspResults[["syntax"]])) return()

  mod <- jaspSem:::.optionsToCFAMod(options, dataset, cfaResult, FALSE)$model

  jaspResults[["syntax"]] <- createJaspHtml(mod, class = "jasp-code", position = 7, title = gettext("Model syntax"))
  jaspResults[["syntax"]]$dependOn(optionsFromObject = jaspResults[["maincontainer"]][["cfatab"]])
  jaspResults[["syntax"]]$dependOn("lavaanSyntax")
  jaspResults[["syntax"]]$info <- gettext("The lavaan model syntax that corresponds to the specified model.")
}

.cfaTableAve <- function(jaspResults, options, cfaResult) {
  if (is.null(cfaResult) || !options[["averageVarianceExtracted"]] || !is.null(jaspResults[["resAveTable"]])) return()

  aveTable <- createJaspTable(gettext("Average variance extracted"), position = 4.1)
  aveTable$info <- gettext("Average variance extracted (AVE): the amount of variance that is captured by a factor relative to the amount of variance due to measurement error. Values above .5 are commonly taken to indicate adequate convergent validity.")
  if (options[["group"]] != "") {
    aveTable$addColumnInfo(name = "group", title = gettext("Group"), type = "string", combine = TRUE)
  }
  aveTable$addColumnInfo(name = "factor", title = gettext("Factor"), type = "string")
  aveTable$addColumnInfo(name = "ave", title = gettext("AVE"), type = "number")
  aveTable$dependOn(c("factors", "secondOrder", "residualsCovarying", "meanStructure", "modelIdentification", "factorsUncorrelated",
                      "packageMimiced", "estimator", "naAction", "group", "invarianceTesting", "averageVarianceExtracted", "meanStructureInterceptFixedToZero"))

  if (options$group != "") {
    ave_result <- semTools::AVE(cfaResult[["lav"]])
    groups <- cfaResult[["lav"]]@Data@group.label
    ave_result <- ave_result[, -1, drop = FALSE]
    aveTable[["group"]]   <- rep(groups, each = length(cfaResult[["spec"]][["latents"]]))
    aveTable[["factor"]]  <- rep(sapply(options[["factors"]], function(x) x[["title"]]), length(groups))
    aveTable[["ave"]]     <- c(t(ave_result))
  } else {
    ave_result <- semTools::AVE(cfaResult[["lav"]])
    aveTable[["factor"]] <- sapply(options[["factors"]], function(x) x[["title"]])
    aveTable[["ave"]] <- ave_result
  }
  jaspResults[["resAveTable"]] <- aveTable

}

.cfaTableHtmt <- function(jaspResults, options, cfaResult, dataset) {

  if (is.null(cfaResult) || !options[["heterotraitMonotraitRatio"]] || !is.null(jaspResults[["resHtmtTable"]])) return()

  # the data extracted from the fitted object is numeric, so the ordered variables have to be named
  # explicitly, otherwise htmt() falls back to Pearson instead of polychoric correlations
  orderedVars <- lavaan::lavNames(cfaResult[["lav"]], "ov.ord")

  htmtTable <- createJaspTable(gettext("Heterotrait-monotrait ratio"), position = 4.2)
  htmtTable$info <- gettext("Heterotrait-monotrait (HTMT) ratio of correlations for assessing discriminant validity between the factors. Values clearly below 1 (more conservatively, below .85 or .90) suggest that the factors are empirically distinct.")
  htmtTable$dependOn(c("factors", "secondOrder", "residualsCovarying", "meanStructure", "modelIdentification", "factorsUncorrelated",
                       "packageMimiced", "estimator", "naAction", "group", "invarianceTesting", "heterotraitMonotraitRatio", "meanStructureInterceptFixedToZero"))

  if (options[["group"]] != "") {
    htmtTable$addColumnInfo(name = "group", title = gettext("Group"), type = "string", combine = TRUE)
    htmtTable$addColumnInfo(name = "faNames", title = "", type = "string")
  }

  facNames <- sapply(options[["factors"]], function(x) x[["title"]])
  for (fname in facNames) {
    htmtTable$addColumnInfo(name = fname, title = gettext(fname), type = "number")
  }

  if (options$group != "") {
    groups <- cfaResult[["lav"]]@Data@group.label
    # get the list of datasets per group
    dataList <- lavaan::inspect(cfaResult[["lav"]], what = "data")
    tmp_dat <- data.frame(group = rep(groups, each = length(facNames)),
                          faNames = rep(facNames, times = length(groups)))
    for (gg in groups) {
      ind <- which(gg == groups)
      dataGroup <- as.data.frame(dataList[[gg]])
      colnames(dataGroup) <- cfaResult[["lav"]]@Data@ov.names[[ind]]
      htmt_result <- semTools::htmt(model = cfaResult[["model_simple"]], data = dataGroup,
                                    missing = cfaResult[["lav"]]@Options[["missing"]],
                                    ordered = orderedVars)
      htmt_result[upper.tri(htmt_result)] <- NA
      tmp_dat[tmp_dat$group == gg, facNames] <- htmt_result
    }
    htmtTable$setData(tmp_dat)

  } else {
    if (options[["dataType"]] == "raw") {
      # get the dataset
      dataset <- as.data.frame(lavaan::inspect(cfaResult[["lav"]], what = "data"))
      colnames(dataset) <- cfaResult[["lav"]]@Data@ov.names[[1]]
      sampCov <- NULL
    } else {
      sampCov <- dataset
      colnames(sampCov) <- rownames(sampCov) <- cfaResult[["lav"]]@Data@ov.names[[1]]
      dataset <- NULL
    }

    if (is.null(cfaResult[["spec"]][["soIndics"]])) {
      htmt_result <- semTools::htmt(model = cfaResult[["model"]], data = dataset, sample.cov = sampCov,
                                    missing = cfaResult[["lav"]]@Options[["missing"]],
                                    ordered = orderedVars)
    } else { # the htmt does not allow a second order factor, so we take the model syntax without the seco
      htmt_result <- semTools::htmt(model = cfaResult[["model_simple"]], data = dataset, sample.cov = sampCov,
                                    missing = cfaResult[["lav"]]@Options[["missing"]],
                                    ordered = orderedVars)
    }

    htmt_result[upper.tri(htmt_result)] <- NA
    for (fname in facNames) {
      ii <- which(fname == facNames)
      htmtTable[[fname]] <- htmt_result[, ii]
    }
  }
  jaspResults[["resHtmtTable"]] <- htmtTable

  return()
}


.cfaTableReliability <- function(jaspResults, options, cfaResult) {
  if (is.null(cfaResult) || !options[["reliability"]] || !is.null(jaspResults[["resRelTable"]])) return()

  relTable <- createJaspTable(gettext("Reliability"), position = 4.3)
  secondOrder <- length(cfaResult[["spec"]][["soIndics"]]) > 0L
  relTable$info <- gettext("Reliability of observed item sums. Omega allows unequal loadings. Alpha assumes equal loadings. The denominator is the observed variance of the item sum.")
  if (options[["group"]] != "") {
    relTable$addColumnInfo(name = "group", title = gettext("Group"), type = "string", combine = TRUE)
  }
  relTable$addColumnInfo(name = "factor", title = "", type = "string")
  # With cross-loadings, each subscale's omega counts only its own factor's contribution.
  total <- secondOrder && !anyDuplicated(cfaResult[["spec"]][["variables"]])
  omegaTitle <- if (total) gettextf("%s total", "\u03C9") else gettextf("Coefficient %s", "\u03C9")
  relTable$addColumnInfo(name = "rel", title = omegaTitle, type = "number")
  if (secondOrder)
    relTable$addColumnInfo(name = "omegaH", title = gettextf("%s hierarchical", "\u03C9"), type = "number")
  relTable$addColumnInfo(name = "alpha", title = gettextf("Coefficient %s", "\u03B1"), type = "number")
  relTable$dependOn(c("factors", "secondOrder", "residualsCovarying", "meanStructure", "modelIdentification", "factorsUncorrelated",
                      "packageMimiced", "estimator", "naAction", "group", "invarianceTesting", "reliability", "meanStructureInterceptFixedToZero"))

  jaspResults[["resRelTable"]] <- relTable

  rel <- try(.cfaReliabilityCoefficients(cfaResult[["lav"]], cfaResult[["spec"]][["latents"]]))
  if (isTryError(rel)) {
    relTable$setError(gettextf("The reliability coefficients could not be computed: %s", .extractErrorMessage(rel)))
    return()
  }

  nfac <- length(cfaResult[["spec"]][["latents"]])
  ncomp <- ncol(rel[["omega"]])
  extra <- colnames(rel[["omega"]])[-seq_len(nfac)]
  if (secondOrder) {
    extra <- c(if (length(extra) == 2L) gettext("All items"), gettext("Second-order"))
    relTable$addFootnote(gettext("For the second-order score, the first omega column includes all common variance in the sum of the selected items. Omega hierarchical includes only the variance explained by the second-order factor."))
  }
  labels <- c(vapply(options[["factors"]], function(x) x[["title"]], ""), extra)

  if (options$group != "") {
    groups <- cfaResult[["lav"]]@Data@group.label
    relTable[["group"]] <- rep(groups, each = ncomp)
  }
  relTable[["factor"]] <- rep(labels, nrow(rel[["omega"]]))
  relTable[["rel"]]    <- c(t(rel[["omega"]]))
  if (secondOrder)
    relTable[["omegaH"]] <- c(t(rel[["omegaH"]]))
  relTable[["alpha"]]  <- c(t(rel[["alpha"]]))

}

# One row per group and one column per item sum. When the second-order score
# includes all items, the two omega coefficients share the same total score row.
# A factor with a single indicator gets NA, like semTools' default dropSingle.
.cfaReliabilityCoefficients <- function(fit, latents) {

  PT       <- lavaan::parTable(fit)
  loadings <- PT[PT$op == "=~" & PT$block == 1L, ]
  indics   <- lapply(setNames(latents, latents), function(f) loadings$rhs[loadings$lhs == f])
  soFacs   <- loadings$rhs[loadings$lhs == "SecondOrder"]

  allItems <- unique(unlist(indics, use.names = FALSE))
  soItems  <- unique(unlist(indics[soFacs], use.names = FALSE))
  separate <- length(soFacs) > 0L && !setequal(allItems, soItems)
  hasTotal <- length(latents) > 1L || length(soFacs) > 0L
  comps    <- c(latents, if (hasTotal) "total", if (separate) "SecondOrder")
  soScore  <- if (separate) "SecondOrder" else "total"
  ngroups  <- lavaan::lavInspect(fit, "ngroups")
  emptyRel <- matrix(NA_real_, nrow = ngroups, ncol = length(comps), dimnames = list(NULL, comps))
  fill     <- function(values) { # values: a named list (or vector) of per-group coefficients
    out    <- emptyRel
    common <- intersect(comps, names(values))
    for (cc in common) out[, cc] <- as.numeric(values[[cc]])
    out
  }

  multi <- latents[lengths(indics) > 1L]
  # semTools cannot compute observed-scale omega for a mix of continuous and ordinal items.
  ordinal <- soItems %in% lavaan::lavNames(fit, "ov.ord")
  canComputeHigher <- length(soFacs) > 0L && (all(ordinal) || !any(ordinal))

  if (utils::packageVersion("semTools") < "0.5.8") {
    # dropSingle = FALSE keeps the items of single-indicator factors in "total", as semTools >= 0.5-8 does
    coefficients <- function(tau.eq) {
      res <- semTools::compRelSEM(fit, return.total = TRUE, tau.eq = tau.eq, dropSingle = FALSE)
      res <- as.list(res[setdiff(names(res), c("group", setdiff(latents, multi)))])
      if (separate && canComputeHigher) {
        selected <- semTools::compRelSEM(fit, return.total = -1, tau.eq = tau.eq, dropSingle = FALSE,
                                         omit.indicators = setdiff(allItems, soItems))
        res[["SecondOrder"]] <- selected[["total"]]
      }
      fill(res)
    }
    omegaH <- emptyRel
    if (canComputeHigher) {
      # For ordinal items, 0.5-7 skips higher-order omega when also computing the total.
      higher <- semTools::compRelSEM(fit, higher = "SecondOrder", dropSingle = FALSE,
                                     omit.indicators = setdiff(allItems, soItems))
      omegaH[, soScore] <- higher[["SecondOrder"]]
    }
    return(list(omega = coefficients(FALSE), omegaH = omegaH, alpha = coefficients(TRUE)))
  }

  # semTools >= 0.5-8 rewrote compRelSEM: by default a higher-order factor is the only source of true-score
  # variance (also for the first-order factors), and return.total = TRUE fails for multigroup second-order models.
  # Explicit composites (W) and true-score factors (true) give the coefficients described above.
  compIndics <- indics[multi]
  true       <- setNames(as.list(multi), multi)
  if (hasTotal) {
    compIndics[["total"]] <- allItems
    true[["total"]]       <- latents
  }
  if (separate) {
    compIndics[["SecondOrder"]] <- soItems
    # Include any other factors that cross-load on the selected items.
    true[["SecondOrder"]] <- names(Filter(function(items) any(items %in% soItems), indics))
  }
  W <- function(cs) paste0(cs, " <~ ", vapply(compIndics[cs], paste, "", collapse = " + "), collapse = "\n")
  scores <- names(compIndics)
  omega <- semTools::compRelSEM(fit, W = W(scores), true = true)
  omegaH <- emptyRel
  if (canComputeHigher) {
    higher <- semTools::compRelSEM(fit, W = W(soScore), true = setNames(list("SecondOrder"), soScore))
    omegaH[, soScore] <- as.numeric(higher[[soScore]])
  }
  if (length(scores) == 0L) {
    alpha <- NULL
  } else if (lavaan::lavInspect(fit, "categorical")) {
    # semTools >= 0.5-8 refuses alpha of ordinal items on their observed scale; 0.5-7 took it from the raw data
    rawData <- lavaan::lavInspect(fit, "data", drop.list.single.group = FALSE)
    alpha   <- lapply(compIndics, function(items) vapply(rawData, function(x) {
      # the data keep their missing values under pairwise deletion
      S <- stats::cov(x[, items, drop = FALSE], use = "pairwise.complete.obs")
      length(items) / (length(items) - 1) * (1 - sum(diag(S)) / sum(S))
    }, numeric(1)))
  } else {
    alpha <- semTools::compRelSEM(fit, W = W(scores), tau.eq = TRUE)
  }
  return(list(omega = fill(omega), omegaH = omegaH, alpha = fill(alpha)))
}

.cfaScoreColumns <- function(fit, n) {
  # lavPredict returns rows in model order within each group, including after case deletion.
  scores <- lavaan::lavPredict(fit)
  cases  <- lavaan::lavInspect(fit, "case.idx")
  if (is.matrix(scores)) {
    scores <- list(scores)
    cases  <- list(cases)
  }

  Map(function(groupScores, rows) {
    aligned <- matrix(NA_real_, nrow = n, ncol = ncol(groupScores))
    aligned[rows, ] <- groupScores
    aligned
  }, scores, cases)
}

.cfaAddScoresToData <- function(jaspResults, options, cfaResult, dataset) {

  if (!is.null(jaspResults[["addedScoresContainer"]]) ||
      is.null(cfaResult) ||
      !options[["factorScoreSavedToData"]] ||
      options[["dataType"]] == "varianceCovariance")
  {
    return()
  }


  container    <- createJaspContainer()
  container$dependOn(optionsFromObject = jaspResults[["maincontainer"]], options = c("factorScoreSavedToData", "factorScoreSavedToDataPrefix",
                                                                                     "naAction", "factors",
                                                                                     "secondOrder"))

  scores <- .cfaScoreColumns(cfaResult[["lav"]], nrow(dataset))
  facNames <- cfaResult[["spec"]]$latents
  facNames <- .translateFactorNames(facNames, options)
  if (length(options$secondOrder) > 0)
    facNames <- c(facNames, gettext("Second-Order"))

  if (options$group != "") {
    groupLabs <- cfaResult[["lav"]]@Data@group.label
    colNamesR <- paste0(rep(groupLabs, each = ncol(scores[[1]])), "_", options[["factorScoreSavedToDataPrefix"]], "_", facNames)
  } else {
    colNamesR <- paste0(options[["factorScoreSavedToDataPrefix"]], "_", facNames)
  }

  z <- 1
  for (ll in seq_len(length(scores))) {
    for (ii in seq_len(ncol(scores[[ll]]))) {

      colNameR <- colNamesR[z]
      if (jaspBase:::columnExists(colNameR) && !jaspBase:::columnIsMine(colNameR)) {
        .quitAnalysis(gettextf("Column name %s already exists in the dataset", colNameR))
      }

      container[[colNameR]] <- jaspBase::createJaspColumn(colNameR)
      container[[colNameR]]$setScale(scores[[ll]][, ii])
      z <- z + 1

    }
  }

  jaspResults[["addedScoresContainer"]] <- container

  # check if there are previous colNames that are not needed anymore and delete the cols
  oldNames <- jaspResults[["createdColumnNames"]][["object"]]
  newNames <- colNamesR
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
