//
// Copyright (C) 2013-2018 University of Amsterdam
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License as
// published by the Free Software Foundation, either version 3 of the
// License, or (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Affero General Public License for more details.
//
// You should have received a copy of the GNU Affero General Public
// License along with this program.  If not, see
// <http://www.gnu.org/licenses/>.
//

import QtQuick
import QtQuick.Layouts
import JASP
import JASP.Controls

Section
{
	property bool pca: true
	property bool dataRaw: true
	property int variablesCount: 1
	property bool oblique: false

	title: qsTr("Output Options")
	info: qsTr("Additional output options for the PCA/EFA analysis.")

	Slider
	{
		name: "loadingsDisplayLimit"
		label: qsTr("Display loadings above")
		info: qsTr("Loadings below this value will not be displayed in the output table.")
		value: 0.4
	}

	RadioButtonGroup
	{
		name: "loadingOrder"
		title: qsTr("Order Loadings By")
		info: qsTr("Either order the loadings by their size from large to small, or by variables, meaning according to their occurence in the variables list.")
		RadioButton	{ name: "size";				label: qsTr("Size");	checked: true		}
		RadioButton	{ name: "variables";	label: qsTr("Variables")							}
	}

	Group
	{
		title: qsTr("Tables")
		info: qsTr("Display addition tables in the output.")
		CheckBox {
			name:		pca ? "componentStructure" : "factorStructure"
			label:		qsTr("Structure matrix")
			enabled:	oblique
			info:		pca ? qsTr("An item by component structure matrix: the correlations between the variables and the components (covariances when the decomposition is based on the covariance matrix). This is the loadings (pattern) matrix times the component correlation matrix. Only available with an oblique rotation, because otherwise it equals the loadings.")
							: qsTr("An item by factor structure matrix. This is just the loadings (pattern) matrix times the factor intercorrelation matrix. Only available with an oblique rotation, because otherwise it equals the loadings.")
		}
		CheckBox {
			name:		pca ? "componentCorrelations" : "factorCorrelations"
			label:		pca ? qsTr("Component correlations") : qsTr("Factor correlations")
			enabled:	oblique
			info:		qsTr("When selecting this option, a table with the correlations between the components/factors will be displayed. Only available with an oblique rotation, because otherwise the components/factors are uncorrelated.")
		}
		CheckBox { 
			visible: !pca; 
			name: "fitIndices";			
			label: qsTr("Additional fit indices")
			info: qsTr("This option displays the Root Mean Squared Error of Approximation (RMSEA) with 90% confidence interval, the Tucker Lewis Index (TLI), and the Bayesian Information Criterion (BIC) to test the fit of the model.")
		}
		CheckBox { name: "residualMatrix";	label: qsTr("Residual matrix"); info: qsTr("Displays a table containing the residual variances and correlations.")}
	}
	Group
	{
		title: qsTr("Plots")
		info: qsTr("Display plots.")
		CheckBox {
			name: "pathDiagram"
			label: qsTr("Path diagram")
			info: pca ? qsTr("By selecting this option, a visual representation of the direction and strength of the relation between the variables and components will be displayed.")
					: qsTr("By selecting this option, a visual representation of the direction and strength of the relation between the variables and factors will be displayed.")
		}
	}

	Group
	{
		title: qsTr("Assumption checks")
		info: qsTr("Assumptions: The variables included in the analysis are correlated; the variables included in the analysis are linearly related (Shlens, 2014)")
		CheckBox { 
			name: "kaiserMeyerOlkinTest";	
			label: qsTr("KMO test"); 
			info: qsTr("Determines how well variables are suited for factor analysis by computing the proportion of common variance between variables. Produces a measure of sampling adequacy (MSA) as the proportion of common variance among variables is computed for all variables; values closer to 1 are desired.")
			}
		CheckBox { 
			name: "bartlettTest";			
			label: qsTr("Bartlett's test")	
			info: qsTr("Determines if the data correlation matrix is the identity matrix, meaning, if the variables are related or not. A significant result means the correlation matrix is unlike the identity matrix.")
		}
		CheckBox {
			visible: !pca
			name: "correlationMatrixDeterminant"
			label: qsTr("Correlation matrix determinant")
			info: qsTr("Displays the determinant of the correlation matrix used for assessing multicollinearity before extraction.")
		}
		CheckBox { 
			name: "mardiaTest";				
			label: qsTr("Mardia's test")
			enabled: dataType.value == "raw" 
			info: qsTr("Assesses the degree of the departure from multivariate normality of the included variables in terms of multivariate skewness and kurtosis. The Mardia's test will always include the listwise complete cases.")
		}
		CheckBox { 
			name: "antiImageCorrelationMatrix"
			label: qsTr("Anti-image correlation matrix") 
			info: qsTr("Contains the negative partial correlations between pairs of variables after accounting for the effects of all other variables in the dataset. High values in the anti-image correlation matrix indicate that a variable might be redundant or have too much shared variance with other variables.")
		}
	}

	CheckBox
	{
		id: addScores
		name: "scoreSavedToData"
		label: pca ? qsTr("Add PC scores to data") : qsTr("Add FA scores to data")
		info: qsTr("Adds the estimated component/factor scores as new columns to the data set. The scores are regression scores.")
		enabled: variablesCount > 1 & dataRaw

		TextField {
			name: "scoreSavedToDataPrefix"
			label: qsTr("Prefix")
			defaultValue: pca ? qsTr("PC") : qsTr("FA")
			fieldWidth: 80
			enabled: addScores.checked
		}
	}

}
