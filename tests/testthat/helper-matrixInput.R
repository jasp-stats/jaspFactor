# Runs an analysis on a variance-covariance matrix under jaspTools.
# jaspBase:::columnIndexInData() needs the data set loaded in JASP (it returns -1 under jaspTools);
# this stand-in returns the column's position in the matrix, which is what JASP returns for a matrix entered in that order
runAnalysisOnMatrix <- function(analysis, covMatrix, options) {
  testthat::with_mocked_bindings(
    jaspTools::runAnalysis(analysis, covMatrix, options, view = FALSE, makeTests = FALSE),
    columnIndexInData = function(columnName) match(jaspBase::decodeColNames(columnName), colnames(covMatrix)) - 1L,
    .package = "jaspBase"
  )
}
