import QtQuick
import JASP.Module

DataLibrary
{
	DataFile
	{
		name:			qsTr("G Factor")
		description:	qsTr("Charles Spearman's data of pupils' school grades and sensory discrimination scores. <br><br> The example JASP file demonstrates the use of an exploratory factor analysis.<br><br> <i>Data reported in Spearman (1904).</i>")
		path:			"examples/G Factor.jasp"
		dataFile:		"examples/G Factor.csv"
	}

	DataFile
	{
		name:			qsTr("Mental Ability")
		description:	qsTr("Classic Holzinger and Swineford (1939) data set provides mental ability test scores of seventh- and eighth-grade children from two different schools. <br><br> The example JASP file demonstrates the use of confirmatory factor analysis.<br><br> <i>Data reported in Holzinger and Swineford (1939) are available in the R package lavaan (Rosseel, 2012).</i>")
		path:			"examples/Mental Ability.jasp"
		dataFile:		"examples/Mental Ability.csv"
	}
}
