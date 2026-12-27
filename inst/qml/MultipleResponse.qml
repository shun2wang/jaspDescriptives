//
// Copyright (C) 2013-2026 University of Amsterdam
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
// Maintainer: Shun Wang <shuonwang@gmail.com>

import QtQuick
import QtQuick.Layouts
import JASP
import JASP.Controls

Form
{
	id: form

	info: qsTr("Multiple Response analyses survey questions for which respondents can select more than one answer (\"check all that apply\"). Variables are assigned to one or more named variable sets. Variable sets are coded either as Dichotomous (a counted value indicates a selected response, for example 1 = selected and 0 = not selected) or as Categories (several variables record the response codes of a respondent). Frequencies and crosstabulations follow the SPSS multiple response procedures.")

	columns: 1

	VariablesForm
	{
		preferredHeight: jaspTheme.smallDefaultVariablesFormHeight

		AvailableVariablesList
		{
			name: "allVariablesList"
		}

		AssignedVariablesList
		{
			name:           "multipleResponseVariables"
			title:          qsTr("Multiple response variables")
			allowedColumns: ["nominal", "ordinal"]
			info:           qsTr("Variables that contain the responses. Assign them to a variable set below.")
		}
	}

	Section
	{
		title:   qsTr("Response Coding")
		columns: 1

		RadioButtonGroup
		{
			id:      setCoding
			name:    "setCoding"
			title:   qsTr("Variables are coded as")
			columns: 1
			info:    qsTr("How the selected responses are recorded in the data.")

			RadioButton
			{
				value:             "dichotomous"
				label:             qsTr("Dichotomous")
				checked:           true
				childrenOnSameRow: true
				info:              qsTr("Each variable is an answer option with a value that indicates whether it was selected (for example 0 = not selected, 1 = selected).")

				TextField
				{
					name:         "responseValue"
					label:        qsTr("Counted value")
					defaultValue: "1"
					fieldWidth:   60
					info:         qsTr("The value that indicates a selected response for dichotomous variables, for example 1, Y, or Yes. If a variable has value labels, enter the label shown for the selected response.")
				}
			}

			RadioButton
			{
				value: "category"
				label: qsTr("Categories")
				info:  qsTr("Several variables record the response codes of each respondent, for example the first, second, and third mentioned answer.")

				Group
				{
					title:   qsTr("Category range")
					columns: 2
					info:    qsTr("Inclusive range of valid response codes for multiple category sets. Leave both fields empty to use all observed response codes.")

					TextField
					{
						name:            "categoryMin"
						label:           qsTr("Minimum")
						defaultValue:    ""
						placeholderText: qsTr("Auto")
						fieldWidth:      60
						info:            qsTr("Smallest valid response code. Leave empty together with Maximum to use all observed codes.")
					}

					TextField
					{
						name:            "categoryMax"
						label:           qsTr("Maximum")
						defaultValue:    ""
						placeholderText: qsTr("Auto")
						fieldWidth:      60
						info:            qsTr("Largest valid response code. Leave empty together with Minimum to use all observed codes.")
					}
				}
			}
		}
	}

	Section
	{
		title:   qsTr("Variable Sets")
		columns: 1

		InputListView
		{
			id:                nameResponseGroups
			name:              "nameResponseGroups"
			title:             qsTr("Variable Set Names")
			optionKey:         "name"
			defaultValues:     [qsTr("Variable Set 1"), qsTr("Variable Set 2")]
			placeHolder:       qsTr("New variable set")
			rowComponentTitle: qsTr("Label")
			minRows:           1
			preferredWidth:    (2 * form.width) / 5
			preferredHeight:   jaspTheme.smallDefaultVariablesFormHeight
			cellHeight:        28 * preferencesModel.uiScale
			info:              qsTr("Create one row for every variable set. The variable set name is used internally; the optional label is shown in the output.")

			rowComponent: TextField
			{
				name:            "label"
				value:           ""
				placeholderText: qsTr("Label")
				fieldWidth:      120
			}
		}

		AssignedVariablesList
		{
			name:                            "assignGroupVariables"
			title:                           qsTr("Variables in Variable Sets")
			source:                          ["multipleResponseVariables"]
			addAvailableVariablesToAssigned: true
			draggable:                       false
			allowedColumns:                  ["nominal", "ordinal"]
			preferredHeight:                 jaspTheme.smallDefaultVariablesFormHeight
			rowComponentTitle:               qsTr("Variable Set")
			info:                            qsTr("Every variable assigned under 'Multiple response variables' appears here. Choose the variable set it belongs to.")

			rowComponent: DropDown
			{
				name:   "group"
				source: ["nameResponseGroups"]
			}
		}

		CheckBox
		{
			name:  "excludeListwiseDichotomies"
			label: qsTr("Exclude cases listwise within dichotomies")
			info:  qsTr("Exclude a case from a multiple dichotomy set if any of its component variables is missing.")
		}

		CheckBox
		{
			name:  "excludeListwiseCategories"
			label: qsTr("Exclude cases listwise within categories")
			info:  qsTr("Exclude a case from a multiple category set if any of its component variables is missing or outside the category range.")
		}
	}

	Section
	{
		title: qsTr("Frequencies")
		info:  qsTr("Frequency tables for the variable sets, including a case summary.")

		CheckBox
		{
			name:    "frequencies"
			label:   qsTr("Frequency tables")
			checked: true
			columns: 2
			info:    qsTr("Show a case summary and a frequency table for every variable set.")

			CheckBox
			{
				name:    "freqResponsePct"
				label:   qsTr("Percent of responses")
				checked: true
				info:    qsTr("Percentage of all responses accounted for by each category.")
			}

			CheckBox
			{
				name:    "freqCasePct"
				label:   qsTr("Percent of cases")
				checked: true
				info:    qsTr("Percentage of valid respondents (cases) that gave each response. These percentages can sum to more than 100%.")
			}

			CheckBox
			{
				name:    "freqTotal"
				label:   qsTr("Total")
				checked: true
				info:    qsTr("Show the Total row in frequency tables and the Total row and column in crosstabulations.")
			}
		}
	}

	Section
	{
		title: qsTr("Crosstabs")
		info:  qsTr("Crosstabulate row and column variables, where each can be a variable set or a categorical variable. Optionally show a separate table for each level of a layer variable.")

		CheckBox
		{
			id:      crosstabs
			name:    "crosstabs"
			label:   qsTr("Crosstabulation")
			columns: 1
			info:    qsTr("Drag categorical variables or variable sets from the left list into Row(s), Column(s), and optionally Layer(s).")

			AvailableVariablesList
			{
				name:    "crosstabAvailableAll"
				visible: false
				width:   0
				height:  0
				source: [
					{ isDataSetVariables: true, use: "type=nominal|ordinal" },
					{ name: "nameResponseGroups" }
				]
			}

			RowLayout
			{
				id:                    crosstabLayout
				Layout.fillWidth:      true
				Layout.preferredWidth: rowWidth
				Layout.preferredHeight: 230 * preferencesModel.uiScale
				spacing:               4 * preferencesModel.uiScale

				readonly property real rowWidth:  form.width - 2 * jaspTheme.contentMargin
				readonly property real leftWidth: (rowWidth - spacing) * 2 / 5

				ColumnLayout
				{
					Layout.fillHeight:    true
					Layout.preferredWidth: crosstabLayout.leftWidth
					spacing:              4 * preferencesModel.uiScale

					AvailableVariablesList
					{
						name:   "crosstabAvailableVariables"
						title:  qsTr("Variables")
						Layout.fillWidth:  true
						Layout.fillHeight: true
						source: [
							{
								isDataSetVariables: true,
								use:                "type=nominal|ordinal",
								discard:            ["crosstabRows", "crosstabColumns", "crosstabLayers"]
							}
						]
						dropKeys: ["crosstabRows", "crosstabColumns", "crosstabLayers"]
						info: qsTr("Categorical variables from the data file. Drag them to Row(s), Column(s), or Layer(s).")
					}

					AvailableVariablesList
					{
						name:   "crosstabAvailableSets"
						title:  qsTr("Variable Sets")
						Layout.fillWidth:  true
						Layout.fillHeight: true
						source: [
							{
								name:    "nameResponseGroups",
								discard: ["crosstabRows", "crosstabColumns", "crosstabLayers"]
							}
						]
						dropKeys: ["crosstabRows", "crosstabColumns", "crosstabLayers"]
						info: qsTr("Defined variable sets. Drag them to Row(s), Column(s), or Layer(s).")
					}
				}

				ColumnLayout
				{
					Layout.fillWidth:      true
					Layout.fillHeight:     true
					Layout.minimumWidth:   120 * preferencesModel.uiScale
					Layout.preferredWidth: crosstabLayout.rowWidth - crosstabLayout.leftWidth - crosstabLayout.spacing
					spacing:               4 * preferencesModel.uiScale

					AssignedVariablesList
					{
						name:           "crosstabRows"
						title:          qsTr("Row(s)")
						allowedColumns: ["nominal", "ordinal"]
						Layout.fillWidth:  true
						Layout.fillHeight: true
						dropKeys: [
							"crosstabAvailableAll", "crosstabAvailableVariables", "crosstabAvailableSets",
							"crosstabRows", "crosstabColumns", "crosstabLayers"
						]
						info: qsTr("Variables or variable sets used as the rows of the crosstabulation.")
					}

					AssignedVariablesList
					{
						name:           "crosstabColumns"
						title:          qsTr("Column(s)")
						allowedColumns: ["nominal", "ordinal"]
						Layout.fillWidth:  true
						Layout.fillHeight: true
						dropKeys: [
							"crosstabAvailableAll", "crosstabAvailableVariables", "crosstabAvailableSets",
							"crosstabRows", "crosstabColumns", "crosstabLayers"
						]
						info: qsTr("Variables or variable sets used as the columns of the crosstabulation.")
					}

					AssignedVariablesList
					{
						name:           "crosstabLayers"
						title:          qsTr("Layer(s)")
						allowedColumns: ["nominal", "ordinal"]
						Layout.fillWidth:  true
						Layout.fillHeight: true
						dropKeys: [
							"crosstabAvailableAll", "crosstabAvailableVariables", "crosstabAvailableSets",
							"crosstabRows", "crosstabColumns", "crosstabLayers"
						]
						info: qsTr("Optional variables or variable sets used as control layers. A separate crosstabulation is shown for each layer category.")
					}
				}
			}

			Group
			{
				title:   qsTr("Table Statistics")
				columns: 2

				CheckBox
				{
					name:    "crosstabRowPct"
					label:   qsTr("Row percentages")
					checked: true
					info:    qsTr("Cell count as a percentage of its row total.")
				}

				CheckBox
				{
					name:  "crosstabColPct"
					label: qsTr("Column percentages")
					info:  qsTr("Cell count as a percentage of its column total.")
				}

				CheckBox
				{
					name:  "crosstabTotalPct"
					label: qsTr("Total percentages")
					info:  qsTr("Cell count as a percentage of the table total.")
				}
			}

			RadioButtonGroup
			{
				name:    "crosstabBase"
				title:   qsTr("Percentages based on")
				columns: 2
				enabled: !crosstabMatchVariables.checked
				info:    qsTr("Base cell percentages and marginal totals on respondents (cases) or on responses.")

				RadioButton
				{
					value:   "cases"
					label:   qsTr("Cases")
					checked: true
					info:    qsTr("Marginal totals are the number of valid cases (respondents).")
				}

				RadioButton
				{
					value: "responses"
					label: qsTr("Responses")
					info:  qsTr("Marginal totals are the sum of responses, so they can exceed the number of cases.")
				}
			}

			CheckBox
			{
				id:      crosstabMatchVariables
				name:    "crosstabMatchVariables"
				label:   qsTr("Match variables across variable sets")
				visible: setCoding.value === "category"
				info:    qsTr("Pair the first variable of the row variable set with the first variable of the column variable set, the second with the second, and so on. This is only available when both dimensions are variable sets coded as categories; percentages and totals are then based on responses.")
			}
		}
	}
}
