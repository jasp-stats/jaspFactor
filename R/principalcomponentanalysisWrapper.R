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

# This is a generated file. Don't change it!

#' Principal Component Analysis
#'
#' @param antiImageCorrelationMatrix, Contains the negative partial correlations between pairs of variables after accounting for the effects of all other variables in the dataset. High values in the anti-image correlation matrix indicate that a variable might be redundant or have too much shared variance with other variables.
#'    Defaults to \code{FALSE}.
#' @param bartlettTest, Determines if the data correlation matrix is the identity matrix, meaning, if the variables are related or not. A significant result means the correlation matrix is unlike the identity matrix.
#'    Defaults to \code{FALSE}.
#' @param baseDecompositionOn, What to base the decomposition of the data into components/factors on.
#' \itemize{
#'   \item \code{"correlationMatrix"}: The correlation matrix is used to decompose the data into components/factors.
#'   \item \code{"covarianceMatrix"}: The covariance matrix is used to decompose the data into components/factors.
#'   \item \code{"polychoricTetrachoricCorrelationMatrix"}: The polychoric/tetrachoric correlation matrix is used to decompose the data into components/factors. This is sometimes unstable when sample size is small and when some variables do not contain all response categories
#' }
#' @param componentCorrelations, When selecting this option, a table with the correlations between the components/factors will be displayed. Only available with an oblique rotation, because otherwise the components/factors are uncorrelated.
#'    Defaults to \code{FALSE}.
#' @param componentStructure, An item by component structure matrix: the correlations between the variables and the components (covariances when the decomposition is based on the covariance matrix). This is the loadings (pattern) matrix times the component correlation matrix. Only available with an oblique rotation, because otherwise it equals the loadings.
#'    Defaults to \code{FALSE}.
#' @param dataType, Specifies whether the data is raw, meaning observations in rows and variables in columns, or whether the data is a variance-covariance matrix. For the latter, the sample size is required.
#' \itemize{
#'   \item \code{"raw"}
#'   \item \code{"varianceCovariance"}
#' }
#' @param factoringMethod, Which factoring method to use for the decomposition. The initial communalities (or start values of the optimization) are the squared multiple correlations, except for minimum rank.
#' \itemize{
#'   \item \code{"minimumResidual"} (default) : Perform a minimum residual factor analysis (minres) using the first derivative.
#'   \item \code{"maximumLikelihood"}: Perform a maximum likelihood factor analysis (ml).
#'   \item \code{"principalAxis"}: Perform a principal factor solution (pa). The solution is iterated until the change in communalities is below 0.001 or 50 iterations are reached.
#'   \item \code{"ordinaryLeastSquares"}: Minimize the residual matrix using an OLS procedure, slower but uses the empirical first derivative.
#'   \item \code{"weightedLeastSquares"}: Perform a weighted least squares (WLS) solution.
#'   \item \code{"generalizedLeastSquares"}: Perform a generalized least squares (GLS) solution.
#'   \item \code{"minimumChiSquare"}: Minimize the sample size-weighted chi-square using pairwise correlations.
#'   \item \code{"minimumRank"}: Perform a minimum rank factor analysis (minrank).
#' }
#' @param fitIndices, This option displays the Root Mean Squared Error of Approximation (RMSEA) with 90% confidence interval, the Tucker Lewis Index (TLI), and the Bayesian Information Criterion (BIC) to test the fit of the model.
#'    Defaults to \code{FALSE}.
#' @param kaiserMeyerOlkinTest, Determines how well variables are suited for factor analysis by computing the proportion of common variance between variables. Produces a measure of sampling adequacy (MSA) as the proportion of common variance among variables is computed for all variables; values closer to 1 are desired.
#'    Defaults to \code{FALSE}.
#' @param loadingOrder, Either order the loadings by their size from large to small, or by variables, meaning according to their occurence in the variables list.
#' \itemize{
#'   \item \code{"size"}
#'   \item \code{"variables"}
#' }
#' @param loadingsDisplayLimit, Loadings below this value will not be displayed in the output table.
#' @param mahalanobisOutlier, Displays the cases that are multivariate outliers, based on the Mahalanobis distance (D²) to the centre of the variables, as computed by the function outlier of the R package psych. Only the cases without missing values are used. The distances are compared to a chi-square distribution with as many degrees of freedom as there are variables, and cases with a p-value below the specified value are displayed.
#'    Defaults to \code{FALSE}.
#' @param mahalanobisOutlierPValue, Cases with a p-value of the Mahalanobis distance below this value are displayed as outliers.
#' @param mahalanobisOutlierPlot, Displays a Q-Q plot of the Mahalanobis distances (D²) against the quantiles of the chi-square distribution, as the function outlier of the R package psych does. Cases above the diagonal are further from the centre than expected; at most the five worst cases with a p-value below the value specified for the multivariate outliers (0.001 by default) are labelled with their case number.
#'    Defaults to \code{FALSE}.
#' @param manualNumberOfComponents, The number of components to extract. To determine this number, use the Number of Factors/Components analysis.
#' @param mardiaTest, Assesses the degree of the departure from multivariate normality of the included variables in terms of multivariate skewness and kurtosis. The Mardia's test will always include the listwise complete cases.
#'    Defaults to \code{FALSE}.
#' @param naAction, Select how to handle missing values.
#' \itemize{
#'   \item \code{"pairwise"}: If one observation from a variable is missing, all the other variable observations from the same case will still be used for the analysis. In this scenario, it is not necessary to have an observation for all the variables to include the case in the analysis. This option is selected by default. The sample size used for the fit statistics is the total number of cases, and component/factor scores are not available for cases with missing values, unless these are imputed for the scores (see the output options).
#'   \item \code{"listwise"}: If one observation from a variable is missing, the whole case, so all the other connected variable observations, will be dismissed from the analysis. In this scenario, observations for every variable are needed to include the case in the analysis. 
#' }
#' @param pathDiagram, By selecting this option, a visual representation of the direction and strength of the relation between the variables and components will be displayed.
#'    Defaults to \code{FALSE}.
#' @param residualMatrix, Displays a table containing the residual variances and correlations.
#'    Defaults to \code{FALSE}.
#' @param rotationMethod, Here, the rotation method to apply to the components can be specified. Rotation ensures a simpler understanding of the data structure. Rotation parameters use the defaults from psych and GPArotation. Rotation is applied only when more than one dimension is extracted.
#' \itemize{
#'   \item \code{"orthogonal"}: This method produces components that are uncorrelated. For this method, there are several possibilities that can be selected.
#'   \item \code{"oblique"}: This method produces components that allow for correlation between the components. This method is selected by default. Several possibilities are available. The default is promax.
#' }
#' @param schmidLeimanTransformation, Transforms the oblique factor solution into a hierarchical solution with a general factor (g), which all variables load on, and group factors that are orthogonal to the general factor. The loadings of the variables on the general factor and on the residualized group factors are displayed, together with the communalities (h²), the uniquenesses (u²), and the proportion of the common variance that is due to the general factor (p²). The general factor is the first factor of a factor analysis of the factor correlations of the oblique solution. This needs an oblique rotation and at least three factors (Schmid & Leiman, 1957).
#'    Defaults to \code{FALSE}.
#' @param scoreSavedToData, Adds the estimated component/factor scores as new columns to the data set. The scores are regression scores.
#'    Defaults to \code{FALSE}.
#' @param scoreSavedToDataImputation, Select whether missing values are replaced by the mean or the median of the variable when computing the saved scores, like the impute option of the R package psych, so that cases with missing values also get a score. This only affects the saved scores, not the analysis. In contrast to psych, the scores of the cases without missing values do not change. Cases without any observed value do not get a score. It is only used if missing values are excluded pairwise, because with listwise deletion the cases with missing values are not part of the analysis.
#' \itemize{
#'   \item \code{"none"} (default) : Cases with a missing value do not get a score.
#'   \item \code{"mean"}: Missing values are replaced by the mean of the variable.
#'   \item \code{"median"}: Missing values are replaced by the median of the variable.
#' }
#' @param variables, In this box, the variables to perform the analysis on are selected
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
principalComponentAnalysis <- function(
          data = NULL,
          version = "1",
          antiImageCorrelationMatrix = FALSE,
          bartlettTest = FALSE,
          baseDecompositionOn = "correlationMatrix",
          componentCorrelations = FALSE,
          componentStructure = FALSE,
          dataType = "raw",
          factoringMethod = "minimumResidual",
          fitIndices = FALSE,
          kaiserMeyerOlkinTest = FALSE,
          loadingOrder = "size",
          loadingsDisplayLimit = 0.4,
          mahalanobisOutlier = FALSE,
          mahalanobisOutlierPValue = 0.001,
          mahalanobisOutlierPlot = FALSE,
          manualNumberOfComponents = 1,
          mardiaTest = FALSE,
          naAction = "pairwise",
          pathDiagram = FALSE,
          plotHeight = 320,
          plotWidth = 480,
          residualMatrix = FALSE,
          rotationMethod = "oblique",
          rotationMethodOblique = "promax",
          rotationMethodOrthogonal = "none",
          sampleSize = 200,
          schmidLeimanTransformation = FALSE,
          scoreSavedToData = FALSE,
          scoreSavedToDataImputation = "none",
          scoreSavedToDataPrefix = "PC",
          variables = list(types = list(), value = list()),
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to principalComponentAnalysis must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("principalComponentAnalysis has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   optionsWithFormula <- c("factoringMethod", "rotationMethodOblique", "rotationMethodOrthogonal", "scoreSavedToDataImputation", "variables")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis("jaspFactor", "principalComponentAnalysis", "PrincipalComponentAnalysis.qml", options, version, TRUE))
}