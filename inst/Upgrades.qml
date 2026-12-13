import QtQuick
import JASP.Module

Upgrades
{

	// These changes were introduced in https://github.com/jasp-stats/jaspFactor/pull/93
	Upgrade
	{
		functionName:       "PrincipalComponentAnalysis"
		newFunctionName:	"principalComponentAnalysis"
		fromVersion:		"0.16.3"
		toVersion:			"0.16.4"

		ChangeSetValue
		{
			condition:	function(options) { return options["parallelMethod"] === undefined }
			name:		"parallelMethod"
			jsonValue:	"pc"
		}
	}

	// These changes were introduced in https://github.com/jasp-stats/jaspFactor/pull/93
	Upgrade
	{
		functionName:       "ExploratoryFactorAnalysis"
		newFunctionName:	"exploratoryFactorAnalysis"
		fromVersion:		"0.16.3"
		toVersion:			"0.16.4"

		ChangeSetValue
		{
			condition:	function(options) { return options["parallelMethod"] === undefined }
			name:		"parallelMethod"
			jsonValue:	"fa"
		}
	}

	// These changes were introduced in https://github.com/jasp-stats/jaspFactor/pull/104
	Upgrade
	{
		functionName:		"ConfirmatoryFactorAnalysis"
		fromVersion:		"0.16.3"
		toVersion:			"0.16.4"

		ChangeRename	{ from: "misfitplot";			to: "misfitPlot"			}
		ChangeRename	{ from: "pathplot";				to: "pathPlot"				}
		ChangeRename	{ from: "plotpars";				to: "pathPlotParameter"		}
		ChangeRename	{ from: "plotstd";				to: "pathPlotStandardized"	}
		ChangeRename	{ from: "plotmeans";			to: "pathPlotMean"			}
	}

	// Renaming for Syntax: https://github.com/jasp-stats/jaspFactor/pull/109
	Upgrade
	{
		functionName: 		"principalComponentAnalysis"
		fromVersion:		"0.16.4"
		toVersion:			"0.17.0"


		ChangeRename
		{
			from:	"factorMethod"
			to:		"componentCountMethod"
		}
		ChangeRename
		{
			from:	"parallelMethod"
			to:		"parallelAnalysisMethod"
		}
		ChangeJS
		{
			name:		"parallelAnalysisMethod"
			jsFunction:	function(options)
			{
				switch(options["parallelAnalysisMethod"])
				{
				case "pc":		return "principalComponentBased";
				case "fa":		return "factorBased";
				}
			}
		}
		ChangeRename
		{
			from:	"eigenValuesBox"
			to:		"eigenValuesAbove"
		}
		ChangeRename
		{
			from:	"numberOfFactors"
			to:		"manualNumberOfComponents"
		}
		ChangeRename
		{
			from:	"basedOn"
			to:		"analysisBasedOn"
		}
		ChangeJS
		{
			name:		"analysisBasedOn"
			jsFunction:	function(options)
			{
				switch(options["analysisBasedOn"])
				{
				case "correlation":				return "correlationMatrix";
				case "covariance":				return "covarianceMatrix";
				case "mixedCorrelationMatrix":	return "polyTetrachoricCorrelationMatrix"
				}
			}
		}
		ChangeRename
		{
			from:	"highlightText"
			to:		"loadingsDisplayLimit"
		}
		ChangeRename
		{
			from:	"componentLoadingsSort"
			to:		"loadingsOrder"
		}
		ChangeRename
		{
			from:	"incl_correlations"
			to:		"componentCorrelations"
		}
		ChangeRename
		{
			from:	"incl_pathDiagram"
			to:		"pathDiagram"
		}
		ChangeRename
		{
			from:	"incl_screePlot"
			to:		"screePlot"
		}
		ChangeRename
		{
			from:	"screeDispParallel"
			to:		"screePlotParallelAnalysisResults"
		}
		ChangeRename
		{
			from:	"missingValues"
			to:		"naAction"
		}
		ChangeRename
		{
			from:	"addPC"
			to:		"addComponentScores"
		}
		ChangeRename
		{
			from:	"PCPrefix"
			to:		"componentsPrefix"
		}
	}


	Upgrade
	{
		functionName: 		"exploratoryFactorAnalysis"
		fromVersion:		"0.16.4"
		toVersion:			"0.17.0"

		ChangeRename
		{
			from:	"factorMethod"
			to:		"factorCountMethod"
		}
		ChangeRename
		{
			from:	"parallelMethod"
			to:		"parallelAnalysisMethod"
		}
		ChangeJS
		{
			name:		"parallelAnalysisMethod"
			jsFunction:	function(options)
			{
				switch(options["parallelAnalysisMethod"])
				{
				case "pc":		return "principalComponentBased";
				case "fa":		return "factorBased";
				}
			}
		}
		ChangeRename
		{
			from:	"parallelSeed"
			to:		"parallelAnalysisSeed"
		}
		ChangeRename
		{
			from:	"eigenValuesBox"
			to:		"eigenValuesAbove"
		}
		ChangeRename
		{
			from:	"numberOfFactors"
			to:		"manualNumberOfFactors"
		}
		ChangeRename
		{
			from:	"fitmethod"
			to:		"factoringMethod"
		}
		ChangeRename
		{
			from:	"basedOn"
			to:		"analysisBasedOn"
		}
		ChangeJS
		{
			name:		"analysisBasedOn"
			jsFunction:	function(options)
			{
				switch(options["analysisBasedOn"])
				{
				case "correlation":		return "correlationMatrix";
				case "covariance":		return "covarianceMatrix";
				case "mixed":			return "polyTetrachoricCorrelationMatrix";
				}
			}
		}
		ChangeRename
		{
			from:	"highlightText"
			to:		"loadingsDisplayLimit"
		}
		ChangeRename
		{
			from:	"factorLoadingsSort"
			to:		"loadingsOrder"
		}
		ChangeRename
		{
			from:	"incl_structure"
			to:		"factorStructure"
		}
		ChangeRename
		{
			from:	"incl_correlations"
			to:		"factorCorrelations"
		}
		ChangeRename
		{
			from:	"incl_fitIndices"
			to:		"fitIndices"
		}
		ChangeRename
		{
			from:	"incl_pathDiagram"
			to:		"pathDiagram"
		}
		ChangeRename
		{
			from:	"incl_screePlot"
			to:		"screePlot"
		}
		ChangeRename
		{
			from:	"screeDispParallel"
			to:		"screePlotParallelAnalysisResults"
		}
		ChangeRename
		{
			from:	"kmotest"
			to:		"kaiserMeyerOlkinTest"
		}
		ChangeRename
		{
			from:	"bartest"
			to:		"bartlettTest"
		}
		ChangeRename
		{
			from:	"martest"
			to:		"mardiaTest"
		}
		ChangeRename
		{
			from:	"missingValues"
			to:		"naAction"
		}
		ChangeJS
		{
			name:		"factoringMethod"
			jsFunction:	function(options)
			{
				switch(options["factoringMethod"])
				{
				case "minres":	return "minimumResidual";
				case "ml":		return "maximumLikelihood";
				case "pa":		return "principalAxis";
				case "ols":		return "ordinaryLeastSquares";
				case "wls":		return "weightedLeastSquares";
				case "gls":		return "generalizedLeastSquares";
				case "minchi":	return "minimumChiSquare";
				case "minrank":	return "minimumRank";
				}
			}
		}
	}

	Upgrade
	{
		functionName:		"ConfirmatoryFactorAnalysis"
		newFunctionName:	"confirmatoryFactorAnalysis"
		fromVersion:		"0.16.4"
		toVersion:			"0.17.0"

		ChangeRename	{
			from:	"includemeanstructure"
			to:		"meanStructure"
		}
		ChangeRename	{
			from:	"uncorrelatedFactors"
			to:		"factorsUncorrelated"
		}
		ChangeRename	{
			from:	"fixExogenousCovariates"
			to:		"exogenousCovariatesFixed"
		}
		ChangeRename	{
			from:	"identify"
			to:		"modelIdentification"
		}
		ChangeJS
		{
			name:		"modelIdentification"
			jsFunction:	function(options)
			{
				switch(options["modelIdentification"])
				{
				case "factor":		return "factorVariance";
				case "marker":		return "markerVariable";
				case "effects":		return "effectsCoding";
				}
			}
		}
		ChangeRename	{
			from:	"rescov"
			to:		"residualsCovarying"
		}
		ChangeRename	{
			from:	"additionalfits"
			to:		"fitMeasures"
		}
		ChangeRename	{
			from:	"rsquared"
			to:		"rSquared"
		}
		ChangeRename	{
			from:	"impliedCov"
			to:		"impliedCovarianceMatrix"
		}
		ChangeRename	{
			from:	"residCov"
			to:		"residualCovarianceMatrix"
		}
		ChangeRename	{
			from:	"modIndices"
			to:		"modificationIndices"
		}
		ChangeRename	{
			from:	"miCutoff"
			to:		"modificationIndicesCutoff"
		}
		ChangeRename	{
			from:	"showSyntax"
			to:		"lavaanSyntax"
		}
		ChangeRename	{
			from:	"groupvar"
			to:		"group"
		}
		ChangeRename	{
			from:	"invariance"
			to:		"invarianceTesting"
		}
		ChangeRename	{
			from:	"mimic"
			to:		"packageMimiced"
		}
		ChangeRename	{
			from:	"ciWidth"
			to:		"ciLevel"
		}
		ChangeRename	{
			from:	"se"
			to:		"seType"
		}
		ChangeRename	{
			from:	"bootstrapNumber"
			to:		"bootstrapSamples"
		}
		ChangeRename	{
			from:	"std"
			to:		"standardized"
		}
		ChangeRename	{
			from:	"fixManifestInterceptsToZero"
			to:		"manifestInterceptsFixedToZero"
		}
		ChangeRename	{
			from:	"fixLatentInterceptsToZero"
			to:		"latentInterceptsFixedToZero"
		}
		ChangeRename	{
			from:	"omitResidualSingleIndicator"
			to:		"residualSingleIndicatorOmitted"
		}
		ChangeRename	{
			from:	"correlateExogenousLatents"
			to:		"exogenousLatentsCorrelated"
		}
		ChangeRename	{
			from:	"addThresholds"
			to:		"thresholds"
		}
		ChangeRename	{
			from:	"addScalingParameters"
			to:		"scalingParamaters"
		}
		ChangeRename	{
			from:	"correlateDependentVariables"
			to:		"dependentVariablesCorrelated"
		}
		ChangeJS
		{
			name:		"estimator"
			jsFunction:	function(options)
			{
				switch(options["estimator"])
				{
				case "ML":		return "maximumLikelihood";
				case "GLS":		return "generalizedLeastSquares";
				case "WLS":		return "weightedLeastSquares";
				case "ULS":		return "unweightedLeastSquares";
				case "DWLS":	return "diagonallyWeightedLeastSquares";
				default:		return options["estimator"]
				}
			}
		}
		ChangeJS
		{
			name:		"standardized"
			jsFunction:	function(options)
			{
				switch(options["standardized"])
				{
				case "lv":		return "latentVariables";
				case "nox":		return "noExogenousCovariates";
				default:		return options["standardized"]
				}
			}
		}
	}

	Upgrade
	{
		functionName: "confirmatoryFactorAnalysis"
		fromVersion: "0.19.3"
		toVersion:   "0.20.0"

		ChangeRename {
			from: "addScores"
			to:   "addFactorScoresToData"
		}
		ChangeRename {
			from: "addedScoresPrefix"
			to:   "addFactorScoresToDataPrefix"
		}
		ChangeJS {
			name: "naAction"
			jsFunction: function(options) {
				switch(options["naAction"]) {
					case "twoStageRobust": return "robustTwoStage";
					default: return options["naAction"];
				}
			}
		}
	}

	Upgrade
	{
		functionName: "principalComponentAnalysis"
		fromVersion: "0.19.3"
		toVersion:   "0.20.0"

		ChangeRename {
			from: "analysisBasedOn"
			to:   "baseDecompositionOn"
		}
		ChangeRename {
			from: "eigenValuesAbove"
			to:   "eigenvaluesAbove"
		}
		ChangeRename {
			from: "loadingsOrder"
			to:   "orderLoadingsBy"
		}
		ChangeRename {
			from: "addScores"
			to:   "addScoresToData"
		}
		ChangeRename {
			from: "addedScoresPrefix"
			to:   "addScoresToDataPrefix"
		}
		ChangeJS {
			name: "componentCountMethod"
			jsFunction: function(options) {
				switch(options["componentCountMethod"]) {
					case "eigenValues": return "eigenvalues";
					default: return options["componentCountMethod"];
				}
			}
		}
		ChangeJS {
			name: "orderLoadingsBy"
			jsFunction: function(options) {
				switch(options["orderLoadingsBy"]) {
					case "sortBySize":      return "size";
					case "sortByVariables": return "variables";
					default:                return options["orderLoadingsBy"];
				}
			}
		}
	}


	Upgrade
	{
		functionName: "exploratoryFactorAnalysis"
		fromVersion: "0.19.3"
		toVersion:   "0.20.0"

		ChangeRename {
			from: "analysisBasedOn"
			to:   "baseDecompositionOn"
		}
		ChangeRename {
			from: "eigenValuesAbove"
			to:   "eigenvaluesAbove"
		}
		ChangeRename {
			from: "loadingsOrder"
			to:   "orderLoadingsBy"
		}
		ChangeRename {
			from: "addScores"
			to:   "addScoresToData"
		}
		ChangeRename {
			from: "addedScoresPrefix"
			to:   "addScoresToDataPrefix"
		}
		ChangeJS {
			name: "factorCountMethod"
			jsFunction: function(options) {
				switch(options["factorCountMethod"]) {
					case "eigenValues": return "eigenvalues";
					default: return options["factorCountMethod"];
				}
			}
		}
		ChangeJS {
			name: "orderLoadingsBy"
			jsFunction: function(options) {
				switch(options["orderLoadingsBy"]) {
					case "sortBySize":      return "size";
					case "sortByVariables": return "variables";
					default:                return options["orderLoadingsBy"];
				}
			}
		}
	}

	// Number-of-factors determination split into separate "Number of Factors/Components" analysis
	Upgrade
	{
		functionName: "principalComponentAnalysis"
		fromVersion:  "0.97.1"
		toVersion:    "0.98.0"

		//: Shown at the top of the analysis options when a JASP file made with an older version is opened.
		//: "Number of Factors/Components" is an analysis name in the Factor menu, translate it the same way there.
		msg: qsTr("Parallel analysis, the eigenvalue criterion, the parallel analysis table and the scree plot have moved to the new <b>Number of Factors/Components</b> analysis in the Factor menu. The number of components is now always entered manually here. If it used to be determined automatically, it is now the manual value (1 unless you changed it), so results can differ from before: run <b>Number of Factors/Components</b> and enter the number suggested there by the method you used before.")

		ChangeJS {
			name:      "manualNumberOfComponents"
			condition: function(options) { return options["manualNumberOfComponents"] !== undefined && options["componentCountMethod"] !== undefined && options["componentCountMethod"] !== "manual" }
			//: Shown next to the number of factors/components when a JASP file made with an older version is opened.
			//: "Number of Factors/Components" is an analysis name in the Factor menu, translate it the same way there.
			msg:       qsTr("This number used to be determined automatically and is now the manual value (1 unless you changed it). Results can differ from before: enter the number suggested by the method you used before in the Number of Factors/Components analysis.")
			jsFunction: function(options) { return options["manualNumberOfComponents"]; }
		}

		ChangeRename { from: "addScoresToData";       to: "scoreSavedToData" }
		ChangeRename { from: "addScoresToDataPrefix"; to: "scoreSavedToDataPrefix" }
		ChangeRename { from: "orderLoadingsBy";       to: "loadingOrder" }
		ChangeRename { from: "orthogonalSelector";    to: "rotationMethodOrthogonal" }
		ChangeRename { from: "obliqueSelector";       to: "rotationMethodOblique" }

		ChangeJS
		{
			name: "baseDecompositionOn"
			jsFunction: function(options) {
				switch(options["baseDecompositionOn"]) {
					case "polyTetrachoricCorrelationMatrix":	return "polychoricTetrachoricCorrelationMatrix";
					default:									return options["baseDecompositionOn"];
				}
			}
		}

		ChangeRemove { name: "componentCountMethod";				condition: function(options) { return options["componentCountMethod"] !== undefined } }
		ChangeRemove { name: "parallelAnalysisMethod";				condition: function(options) { return options["parallelAnalysisMethod"] !== undefined } }
		ChangeRemove { name: "eigenvaluesAbove";					condition: function(options) { return options["eigenvaluesAbove"] !== undefined } }
		ChangeRemove { name: "parallelAnalysisTable";				condition: function(options) { return options["parallelAnalysisTable"] !== undefined } }
		ChangeRemove { name: "parallelAnalysisTableMethod";			condition: function(options) { return options["parallelAnalysisTableMethod"] !== undefined } }
		ChangeRemove { name: "screePlot";							condition: function(options) { return options["screePlot"] !== undefined } }
		ChangeRemove { name: "screePlotParallelAnalysisResults";	condition: function(options) { return options["screePlotParallelAnalysisResults"] !== undefined } }
		ChangeRemove { name: "setSeed";								condition: function(options) { return options["setSeed"] !== undefined } }
		ChangeRemove { name: "seed";								condition: function(options) { return options["seed"] !== undefined } }
		// the structure matrix checkbox was hidden (always FALSE) in PCA; it is now "componentStructure"
		ChangeRemove { name: "factorStructure";						condition: function(options) { return options["factorStructure"] !== undefined } }
	}

	// Number-of-factors determination split into separate "Number of Factors/Components" analysis
	Upgrade
	{
		functionName: "exploratoryFactorAnalysis"
		fromVersion:  "0.97.1"
		toVersion:    "0.98.0"

		//: Shown at the top of the analysis options when a JASP file made with an older version is opened.
		//: "Number of Factors/Components" is an analysis name in the Factor menu, translate it the same way there.
		msg: qsTr("Parallel analysis, the eigenvalue criterion, the parallel analysis table and the scree plot have moved to the new <b>Number of Factors/Components</b> analysis in the Factor menu. The number of factors is now always entered manually here. If it used to be determined automatically, it is now the manual value (1 unless you changed it), so results can differ from before: run <b>Number of Factors/Components</b> and enter the number suggested there by the method you used before.")

		ChangeJS {
			name:      "manualNumberOfFactors"
			condition: function(options) { return options["manualNumberOfFactors"] !== undefined && options["factorCountMethod"] !== undefined && options["factorCountMethod"] !== "manual" }
			//: Shown next to the number of factors/components when a JASP file made with an older version is opened.
			//: "Number of Factors/Components" is an analysis name in the Factor menu, translate it the same way there.
			msg:       qsTr("This number used to be determined automatically and is now the manual value (1 unless you changed it). Results can differ from before: enter the number suggested by the method you used before in the Number of Factors/Components analysis.")
			jsFunction: function(options) { return options["manualNumberOfFactors"]; }
		}

		ChangeRename { from: "addScoresToData";       to: "scoreSavedToData" }
		ChangeRename { from: "addScoresToDataPrefix"; to: "scoreSavedToDataPrefix" }
		ChangeRename { from: "orderLoadingsBy";       to: "loadingOrder" }
		ChangeRename { from: "orthogonalSelector";    to: "rotationMethodOrthogonal" }
		ChangeRename { from: "obliqueSelector";       to: "rotationMethodOblique" }

		ChangeJS
		{
			name: "baseDecompositionOn"
			jsFunction: function(options) {
				switch(options["baseDecompositionOn"]) {
					case "polyTetrachoricCorrelationMatrix":	return "polychoricTetrachoricCorrelationMatrix";
					default:									return options["baseDecompositionOn"];
				}
			}
		}

		ChangeRemove { name: "factorCountMethod";					condition: function(options) { return options["factorCountMethod"] !== undefined } }
		ChangeRemove { name: "parallelAnalysisMethod";				condition: function(options) { return options["parallelAnalysisMethod"] !== undefined } }
		ChangeRemove { name: "parallelAnalysisSeed";				condition: function(options) { return options["parallelAnalysisSeed"] !== undefined } }
		ChangeRemove { name: "eigenvaluesAbove";					condition: function(options) { return options["eigenvaluesAbove"] !== undefined } }
		ChangeRemove { name: "parallelAnalysisTable";				condition: function(options) { return options["parallelAnalysisTable"] !== undefined } }
		ChangeRemove { name: "parallelAnalysisTableMethod";			condition: function(options) { return options["parallelAnalysisTableMethod"] !== undefined } }
		ChangeRemove { name: "screePlot";							condition: function(options) { return options["screePlot"] !== undefined } }
		ChangeRemove { name: "screePlotParallelAnalysisResults";	condition: function(options) { return options["screePlotParallelAnalysisResults"] !== undefined } }
		ChangeRemove { name: "setSeed";								condition: function(options) { return options["setSeed"] !== undefined } }
		ChangeRemove { name: "seed";								condition: function(options) { return options["seed"] !== undefined } }
	}

	// Option renames to follow the option naming guide
	Upgrade
	{
		functionName: "confirmatoryFactorAnalysis"
		fromVersion:  "0.97.1"
		toVersion:    "0.98.0"

		ChangeRename { from: "addFactorScoresToData";       to: "factorScoreSavedToData" }
		ChangeRename { from: "addFactorScoresToDataPrefix"; to: "factorScoreSavedToDataPrefix" }
		ChangeRename { from: "ave";                         to: "averageVarianceExtracted" }
		ChangeRename { from: "htmt";                        to: "heterotraitMonotraitRatio" }
		ChangeRename { from: "interceptsFixedToZero";       to: "meanStructureInterceptFixedToZero" }
		ChangeRename { from: "scalingParamaters";           to: "scalingParameter" }
	}

	// Option renames to follow the option naming guide
	Upgrade
	{
		functionName: "latentClassAnalysis"
		fromVersion:  "0.97.1"
		toVersion:    "0.98.0"

		ChangeRename { from: "nrep";                         to: "numberOfRandomStarts" }
		ChangeRename { from: "missingValues";                to: "naAction" }
		ChangeRename { from: "rotatePlotLabels";             to: "itemResponseProbabilitiesPlotLabelRotation" }
		ChangeRename { from: "showLevelsLegend";             to: "itemResponseProbabilitiesPlotLegend" }
		ChangeRename { from: "saveForClasses";               to: "numberOfClassesSavedToData" }
		ChangeRename { from: "saveClassProbabilities";       to: "classProbabilitySavedToData" }
		ChangeRename { from: "saveClassProbabilitiesPrefix"; to: "classProbabilitySavedToDataPrefix" }
		ChangeRename { from: "saveClassification";           to: "classificationSavedToData" }
		ChangeRename { from: "saveClassificationColumn";     to: "classificationSavedToDataColumn" }
	}
}

	
