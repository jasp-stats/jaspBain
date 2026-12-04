import QtQuick
import JASP.Module

DataLibrary
{
	DataFile
	{
		name:			qsTr("One Sample T-Test")
		description:	qsTr("This JASP file demonstrates a Bain one sample t-test using the Sesame Street data. <br><br> <i>Data set included in the bain R package.</i>")
		path:			"examples/bainOneSample.jasp"
		dataFile:		"examples/sesame.csv"
	}

	DataFile
	{
		name:			qsTr("Welch's T-Test")
		description:	qsTr("This JASP file demonstrates a Bain Welch's t-test using the Sesame Street data. <br><br> <i>Data set included in the bain R package.</i>")
		path:			"examples/bainIndependentSamples.jasp"
		dataFile:		"examples/sesame.csv"
	}

	DataFile
	{
		name:			qsTr("Paired Samples T-Test")
		description:	qsTr("This JASP file demonstrates a Bain paired samples t-test using the Sesame Street data. <br><br> <i>Data set included in the bain R package.</i>")
		path:			"examples/bainPairedSamples.jasp"
		dataFile:		"examples/sesame.csv"
	}

	DataFile
	{
		name:			qsTr("ANOVA")
		description:	qsTr("This JASP file demonstrates a Bain ANOVA using the Sesame Street data. <br><br> <i>Data set included in the bain R package.</i>")
		path:			"examples/bainAnova.jasp"
		dataFile:		"examples/sesame.csv"
	}

	DataFile
	{
		name:			qsTr("ANCOVA")
		description:	qsTr("This JASP file demonstrates a Bain ANCOVA using the Sesame Street data. <br><br> <i>Data set included in the bain R package.</i>")
		path:			"examples/bainAncova.jasp"
		dataFile:		"examples/sesame.csv"
	}

	DataFile
	{
		name:			qsTr("Regression")
		description:	qsTr("This JASP file demonstrates a Bain regression using the Sesame Street data. <br><br> <i>Data set included in the bain R package.</i>")
		path:			"examples/bainRegression.jasp"
		dataFile:		"examples/sesame.csv"
	}

	DataFile
	{
		name:			qsTr("Structural Equation Modeling")
		description:	qsTr("This JASP file demonstrates a Bain Structural Equation Model using the Sesame Street data. <br><br> <i>Data set included in the bain R package.</i>")
		path:			"examples/bainSem.jasp"
		dataFile:		"examples/sesame.csv"
	}
}
