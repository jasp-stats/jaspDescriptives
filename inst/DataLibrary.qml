import QtQuick
import JASP.Module

DataLibrary
{
	DataFile
	{
		name:			qsTr("Sleep")
		description:	qsTr("The number of additional hours that each of ten patients slept after having been administered two 'soporific drugs' (i.e., sleeping pills). <br><br> The example JASP file demonstrates the use of descriptive statistics.<br><br> <i>Data set included in R.</i>")
		path:			"examples/Sleep.jasp"
		dataFile:		"examples/Sleep.csv"
	}

	DataFile
	{
		name:			qsTr("Boxplot")
		description:	qsTr("The data set contains 150 observations of three iris flower types: Setosa, Versicolor, and Virginica. Four features were measured from each flower in the data: the length and the width of the sepals and petals, in centimeters.<br><br>The example shows how to use the Plot builder module to create boxplots with p values.")
		path:			"examples/Boxplot.jasp"
		dataFile:		"examples/Boxplot.csv"
	}

	DataFile
	{
		name:			qsTr("Plot layout")
		description:	qsTr("This example demonstrates how to create a clear and well-structured plot layout using the Plot Builder, based on penguin data collected by scientists between 2007 and 2009 from three islands in the Palmer Archipelago in Antarctica.")
		path:			"examples/Plot layout.jasp"
		dataFile:		"examples/Plot layout.csv"
	}

	DataFile
	{
		name:			qsTr("Repeated measures plot")
		description:	qsTr("This data set, \"Weight Gain\", provides weights of 16 participants before and after an eight-week period of excessive calorie intake.<br><br>The example shows how to use the Plot builder module to create repeated measurements plots.")
		path:			"examples/Repeated measures.jasp"
		dataFile:		"examples/Repeated measures.csv"
	}

	DataFile
	{
		name:			qsTr("Scatter plot")
		description:	qsTr("This data set, \"Big Five Personality Traits\", provides scores of 500 participants on a Big Five personality questionnaire.<br><br>The example shows how to use the Plot builder module to create a scatter plot with p value.")
		path:			"examples/Scatter plot.jasp"
		dataFile:		"examples/Scatter plot.csv"
	}

	DataFile
	{
		name:			qsTr("The Datasaurus Dozen (Long)")
		description:	qsTr("Twelve variable pairs with the same summary statistics (i.e., means, standard deviations, and Pearson correlation coefficients) but dramatically different distributions. <br><br>  The example JASP file demonstrates the use of data visualization. <br><br> <i>Synthetic data from Matejka & Fitzmaurice (2018). Data set included in R (Locke & McGowan, 2018).</i>")
		path:			"examples/The Datasaurus Dozen (Long).jasp"
		dataFile:		"examples/The Datasaurus Dozen (Long).csv"
	}

	DataFile
	{
		name:			qsTr("The Datasaurus Dozen (Wide)")
		description:	qsTr("Twelve variable pairs with the same summary statistics (i.e., means, standard deviations, and Pearson correlation coefficients) but dramatically different distributions. <br><br>  The example JASP file demonstrates the use of data visualization. <br><br> <i>Synthetic data from Matejka & Fitzmaurice (2018). Data set included in R (Locke & McGowan, 2018).</i>")
		path:			"examples/The Datasaurus Dozen (Wide).jasp"
		dataFile:		"examples/The Datasaurus Dozen (Wide).csv"
	}
}
