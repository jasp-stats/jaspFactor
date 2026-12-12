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

#' Number of Factors/Components
#'
#' @param correlationMatrix, Which type of correlation matrix the analysis is based on.
#' \itemize{
#'   \item \code{"pearson"}: The Pearson correlation matrix is used.
#'   \item \code{"polychoricTetrachoric"}: The polychoric/tetrachoric correlation matrix is used. This is sometimes unstable when sample size is small and when some variables do not contain all response categories
#' }
#' @param dataType, Specifies whether the data is raw, meaning observations in rows and variables in columns, or whether the data is a variance-covariance matrix. For the latter, the sample size is required.
#' \itemize{
#'   \item \code{"raw"}
#'   \item \code{"varianceCovariance"}
#' }
#' @param eigenvalueMethod, Whether principal component eigenvalues (PC) or factor eigenvalues (FA) are used for the parallel analysis, the eigenvalue criterion and the scree plot. PC-based eigenvalues are a common choice also when the goal is to determine the number of factors for a factor analysis.
#' \itemize{
#'   \item \code{"principalComponents"}
#'   \item \code{"factors"}
#' }
#' @param eigenvalueThreshold, Threshold for the eigenvalue criterion: factors/components with an eigenvalue above this value are suggested for retention. The default of 1 corresponds to the Kaiser criterion. The eigenvalue type (principal component or factor eigenvalues) follows the method selected above.
#' @param mapTable, Displays a table with the average squared partial correlation after partialling out 0, 1, 2, ... principal components (Velicer's minimum average partial test). The number of components with the lowest value is suggested for retention and marked with an asterisk. This suggestion is always shown in the summary table. It is based on principal components, independent of the method selected under Eigenvalues.
#'    Defaults to \code{FALSE}.
#' @param naAction, Select how to handle missing values.
#' \itemize{
#'   \item \code{"pairwise"}: If one observation from a variable is missing, all the other variable observations from the same case will still be used for the analysis. In this scenario, it is not necessary to have an observation for all the variables to include the case in the analysis. This option is selected by default.
#'   \item \code{"listwise"}: If one observation from a variable is missing, the whole case, so all the other connected variable observations, will be dismissed from the analysis. In this scenario, observations for every variable are needed to include the case in the analysis. 
#' }
#' @param parallelAnalysisIterations, The number of random datasets generated for the parallel analysis. The threshold, particularly the 95th percentile, becomes more stable with more iterations.
#' @param parallelAnalysisTable, Displays a table with the real data eigenvalues and the threshold computed from the simulated eigenvalues (95th percentile or mean). Factors/components suggested for retention are marked with an asterisk.
#'    Defaults to \code{TRUE}.
#' @param parallelAnalysisThreshold, Which summary of the simulated eigenvalues the real data eigenvalues are compared against. It is used for the suggested number, the parallel analysis table and the scree plot.
#' \itemize{
#'   \item \code{"percentile95"}: The 95th percentile of the simulated eigenvalues (Glorfeld, 1995). This is the common recommendation, as the mean tends to suggest too many factors/components.
#'   \item \code{"mean"}: The mean of the simulated eigenvalues, as in Horn's (1965) original parallel analysis. With factor eigenvalues, it can perform better when factors are correlated or a strong general factor is present (Crawford et al., 2010).
#' }
#' @param screePlot, Displays a scree plot. The scree plot provides information on how much variance in the data, indicated by the eigenvalue, is explained by each factor/component. The horizontal line marks the eigenvalue threshold.
#'    Defaults to \code{TRUE}.
#' @param screePlotParallelAnalysis, Display the threshold computed from the simulated eigenvalues of the parallel analysis (95th percentile or mean) in the scree plot.
#'    Defaults to \code{TRUE}.
#' @param variables, In this box, the variables to perform the analysis on are selected
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
numberOfFactors <- function(
          data = NULL,
          version = "1",
          correlationMatrix = "pearson",
          dataType = "raw",
          eigenvalueMethod = "principalComponents",
          eigenvalueThreshold = 1,
          mapTable = FALSE,
          naAction = "pairwise",
          parallelAnalysisIterations = 100,
          parallelAnalysisTable = TRUE,
          parallelAnalysisThreshold = "percentile95",
          plotHeight = 320,
          plotWidth = 480,
          sampleSize = 200,
          screePlot = TRUE,
          screePlotParallelAnalysis = TRUE,
          seed = 1,
          setSeed = FALSE,
          variables = list(types = list(), value = list()),
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to numberOfFactors must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("numberOfFactors has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   optionsWithFormula <- c("variables")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis("jaspFactor", "numberOfFactors", "NumberOfFactors.qml", options, version, TRUE))
}