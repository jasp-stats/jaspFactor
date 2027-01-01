# jaspFactor Changelog

> **HOW TO READ AND UPDATE THIS CHANGELOG:**
> 
> This document follows a modified [Keep a Changelog](https://keepachangelog.com/) format adapted for the R/JASP ecosystem. Releases are listed in reverse chronological order (newest first).
> As an example see [jaspModuleTemplate](https://github.com/jasp-stats/jaspModuleTemplate/blob/master/NEWS.md)
> * **Adding New Changes (For Contributors):** All new commits should be logged at the very top of the file under the `# jaspModuleTemplate (development version)` header. Place your bullet point under the appropriate category (`## Added`, `## Fixed`, etc.). 
> * **Issue References:** Please reference the relevant GitHub Issue (if any) at the end of your line (e.g., `([Issue #19](https://github.com/jasp-stats/jaspModuleTemplate/issues/19)`). 
> * **Format Categories:** >   * **Added:** New template features, QML examples, or build tools.
>   * **Changed:** Updates to default configurations, boilerplate code, or dependencies. 
>   * **Fixed:** Bug fixes in the build pipeline, R wrappers, or QML layouts.
>   * **Deprecated / Removed:** Outdated template components or legacy code.

---

# jaspFactor (development version)

## Added
* Confirmatory Factor Analysis now shows omega total and omega hierarchical side by side for the same second-order score. When that score covers only some of the items, the Reliability table also shows the score for all items ([jasp-issues#4777](https://github.com/jasp-stats/jasp-issues/issues/4777)).
* Latent Class Analysis ([PR #346](https://github.com/jasp-stats/jaspFactor/pull/346)).
* EFA, PCA: the saved component/factor scores can be computed with the missing values replaced by the mean or median of the variable (like the impute option of psych), so that cases with missing values also get a score. This is only used with pairwise deletion and, in contrast to psych, does not change the scores of the other cases ([jasp-issues#4621](https://github.com/jasp-stats/jasp-issues/issues/4621)).
* EFA: Schmid-Leiman transformation of an oblique solution with at least three factors, with the loadings on the general factor and on the residualized group factors ([jasp-issues#4621](https://github.com/jasp-stats/jasp-issues/issues/4621)).
* EFA, PCA: option to display the multivariate outliers, based on the Mahalanobis distance (as the function outlier of psych) with a p-value cutoff, and a Q-Q plot of the distances ([jasp-issues#4621](https://github.com/jasp-stats/jasp-issues/issues/4621)).
* EFA, PCA: the loadings table shows the communality of each variable next to the uniqueness ([jasp-issues#4621](https://github.com/jasp-stats/jasp-issues/issues/4621)).
* PCA: structure matrix table (correlations between variables and components; covariances when based on the covariance matrix), as already available in EFA.
* New **Number of Factors/Components** analysis that consolidates all factor/component retention methods (parallel analysis, eigenvalue criterion, scree plot) into a dedicated analysis, usable for both EFA and PCA decisions. The number of parallel analysis iterations can be set (default 100) ([jasp-issues#3010](https://github.com/jasp-stats/jasp-issues/issues/3010)). The parallel analysis threshold can be the 95th percentile (default) or the mean of the simulated eigenvalues; the parallel analysis table and the scree plot show the chosen threshold, so the suggested number can be read off the displayed values. Velicer's minimum average partial (MAP) test is included as an additional method ([jasp-issues#1951](https://github.com/jasp-stats/jasp-issues/issues/1951), [jasp-issues#4621](https://github.com/jasp-stats/jasp-issues/issues/4621)).
## Changed
* PCA, EFA: the structure matrix and component/factor correlation options are only available with an oblique rotation; with an orthogonal rotation (or none) the structure matrix equals the loadings and the components/factors are uncorrelated, so these tables are no longer shown.
* EFA, PCA: eigenvalue- and parallel-analysis-based factor count options removed from both analyses; the number of factors/components is now set manually, with guidance to use the new Number of Factors/Components analysis.
* EFA, PCA: retention options from older JASP files (parallel analysis, eigenvalue criterion, parallel analysis table, scree plot, seed) are removed on load, and the factor/component count falls back to the stored manual value. Upgrade messages explaining this are in place but are not currently displayed by JASP.
* EFA, PCA: the Missing Values option moved from Output Options to Analysis Options, as it affects the analysis itself ([PR #382](https://github.com/jasp-stats/jaspFactor/pull/382)).
* EFA: with an oblique rotation and more than one factor, the loadings table is titled "Factor Loadings (Pattern Matrix)", in line with "Factor Loadings (Structure Matrix)" ([jasp-issues#4621](https://github.com/jasp-stats/jasp-issues/issues/4621)).
* CFA: the help file was replaced by info texts on the options and on the output tables and plots ([PR #382](https://github.com/jasp-stats/jaspFactor/pull/382)).
* EFA, PCA, CFA, LCA: several option names were changed to follow the JASP option naming guide (e.g. `addScoresToData` is now `scoreSavedToData`, `ave` is now `averageVarianceExtracted`). Old JASP files are upgraded automatically; R and syntax-mode scripts need the new names ([PR #382](https://github.com/jasp-stats/jaspFactor/pull/382)).

## Fixed
* Confirmatory Factor Analysis now warns when a model appears underidentified even though estimation converged. Earlier versions could display unreliable estimates and fit statistics without a warning. Select **Show warnings** under **Additional Output** to see messages from lavaan ([jasp-issues#4735](https://github.com/jasp-stats/jasp-issues/issues/4735)).
* Multi-group CFA now saves each factor score on the participant's original row. Earlier versions could assign scores to other participants or repeat them across groups. Recompute saved scores before using them in further analyses.
* Latent Class Analysis now excludes participants who skipped every selected indicator from estimation and leaves their saved probabilities and classifications missing. Previously these rows could distort class proportions and model fit.
* The Model Fit table in Latent Class Analysis now reports the number of participants used for estimation, including partial responses when missing values are set to Include.
* LCA: with missing values set to Include, modal proportions in the Class Prevalences table were divided by the complete-case count (`fit$Nobs`) instead of the number of classified observations, so proportions could exceed 1 and sum above 1.
* CFA: when estimation failed with FIML missing data handling and an explicit lowercase estimator (`ml`, `mlr`, `mlf`), the error handler falsely reported that FIML is only available with ML-type estimators instead of showing the underlying lavaan error.
* PCA: components are labelled RC with any rotation (also varimax) and PC without rotation or with a single component, consistently in the loadings and structure tables and the path diagram ([PR #388](https://github.com/jasp-stats/jaspFactor/pull/388)).
* EFA: the path diagram labels factors F1, F2, … instead of PC/RC, and draws the factor correlations (Phi) shown in the Factor Correlations table, so no correlations with an orthogonal rotation. Previously it drew the correlations of the estimated factor scores, which differ from Phi and are nonzero even for orthogonal rotations ([PR #388](https://github.com/jasp-stats/jaspFactor/pull/388)).
* EFA, PCA: the residual loops in the path diagram showed the uniqueness of another variable ([PR #388](https://github.com/jasp-stats/jaspFactor/pull/388)).
* Number of Factors: with variance-covariance input, the input matrix is now always converted to correlations; previously, with polychoric/tetrachoric still selected and an ordinal or nominal variable, polychoric correlations were computed on the matrix itself. With raw data, polychoric/tetrachoric selected but no ordinal or nominal variable, a footnote now says that Pearson correlations are used ([PR #388](https://github.com/jasp-stats/jaspFactor/pull/388)).
* Number of Factors: eigenvalue criterion now uses principal component eigenvalues when PC-based parallel analysis is selected, and factor eigenvalues when FA-based parallel analysis is selected. Previously PC eigenvalues were always used, causing factors with factor eigenvalues below the threshold to be incorrectly retained in EFA ([jasp-issues#3970](https://github.com/jasp-stats/jasp-issues/issues/3970)).
* Number of Factors: the scree plot now shows factor eigenvalues in FA-based mode also when the simulated parallel analysis data is hidden; previously that toggle silently switched the real data series to component eigenvalues while the axis still read "Factor".
* CFA: the Reliability table works with semTools 0.5-8 and later, which no longer computed it for multigroup second-order models ("NAs are not allowed in subscripted assignments") and changed the coefficients of second-order models. The reported coefficients are the same as before. If semTools cannot compute them, the error is shown in the Reliability table instead of stopping the analysis ([PR #381](https://github.com/jasp-stats/jaspFactor/pull/381)).
* CFA: "Add factor scores to data" referred to options that only exist in EFA, which gave a QML error each time it was evaluated ([PR #381](https://github.com/jasp-stats/jaspFactor/pull/381)).
* EFA, PCA: Bartlett's test with a variance-covariance matrix as input used a sample size of 100 instead of the entered sample size. With a sample size below 3, or more variables than the sample size, the Bartlett table shows an error ([PR #392](https://github.com/jasp-stats/jaspFactor/pull/392)).

## Fixed
* EFA: polychoric/tetrachoric correlation matrix errors are now caught and shown as a user-friendly message, including which variables have missing response categories.
* EFA, PCA: ordinal variables with value labels (e.g., from SPSS) were incorrectly treated as having missing values when computing polychoric correlations; fixed by improving factor/ordered-to-numeric coercion ([jasp-issues#4129](https://github.com/jasp-stats/jasp-issues/issues/4129), [jasp-issues#4224](https://github.com/jasp-stats/jasp-issues/issues/4224)) ([PR #336](https://github.com/jasp-stats/jaspFactor/pull/336)).
* CFA: Chi-square table footnote now always reports the estimator, test statistic, and standard error method, making it clear which defaults lavaan applied (e.g., Browne.residual.nt when DWLS is used on continuous data) ([jasp-issues#4157](https://github.com/jasp-stats/jasp-issues/issues/4157), [jasp-issues#4171](https://github.com/jasp-stats/jasp-issues/issues/4171)) ([PR #336](https://github.com/jasp-stats/jaspFactor/pull/336)).
* CFA: the heterotrait-monotrait ratio treated ordinal indicators as continuous, so it was based on Pearson instead of polychoric correlations ([jasp-issues#4434](https://github.com/jasp-stats/jasp-issues/issues/4434)).
* EFA, PCA: help now states the default rotation parameters, the principal axis iteration settings, the initial communalities, and how missing values affect fit statistics and scores ([jasp-issues#4621](https://github.com/jasp-stats/jasp-issues/issues/4621)).
* EFA: the Factor Characteristics table now has a column with the eigenvalues of the data (correlation) matrix, and the unrotated solution reports its sums of squared loadings, labelled as such, instead of the eigenvalues of the reduced matrix, which differed slightly from them ([jasp-issues#3844](https://github.com/jasp-stats/jasp-issues/issues/3844)).
* EFA: adding factor scores to the data failed when the analysis was based on the polychoric/tetrachoric correlation matrix ("argument must be coercible to non-negative integer"). The scores are now computed from the data, as psych does for raw data ([jasp-issues#3859](https://github.com/jasp-stats/jasp-issues/issues/3859)).
* EFA, PCA: nominal variables with more than two categories cannot be used with the polychoric/tetrachoric correlation matrix. This now gives a clear message asking to change them to ordinal; PCA used to stop with "$ operator is invalid for atomic vectors" in this case ([jasp-issues#4335](https://github.com/jasp-stats/jasp-issues/issues/4335)).
* EFA, PCA: with the polychoric/tetrachoric correlation matrix, psych allows at most 8 categories if there are several ordinal variables (or ordinal and nominal variables together). This now gives a clear message suggesting the correlation matrix instead ([jasp-issues#4005](https://github.com/jasp-stats/jasp-issues/issues/4005)).

---

# jaspFactor 0.19.2

## Added
* CFA: added more estimators to allow robust estimation; ordinal data fully supported ([PR #235](https://github.com/jasp-stats/jaspFactor/pull/235)).
* CFA, EFA, PCA: added covariance matrix input option ([PR #239](https://github.com/jasp-stats/jaspFactor/pull/239)).

## Changed
* CFA: standardized output restructured; standardization now also applied to bootstrapped estimates ([PR #235](https://github.com/jasp-stats/jaspFactor/pull/235)).

---

# jaspModuleTemplate 0.2.0
## Added
* Added NEWS.md
* Added workflow to remind users to update their `NEWS.md`.
* Added workflow to auto-bump version when user does not do so.

---

# jaspModuleTemplate 0.1.0

## Added
* Initial examples to showcase JASP module development

## Changed
* Use best practices for checking input ([Issue #19](https://github.com/jasp-stats/jaspModuleTemplate/issues/19)).
* The main results table now defaults to displaying 95% Confidence Intervals for effect sizes.

## Fixed
* Remove deprecated dependencies from qml files ([Issue #14](https://github.com/jasp-stats/jaspModuleTemplate/issues/14)).
