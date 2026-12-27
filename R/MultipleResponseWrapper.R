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

#' Multiple Response
#'
#' Multiple Response analyses survey questions for which respondents can select more than one answer ("check all that apply"). Variables are assigned to one or more named variable sets. Variable sets are coded as Dichotomous (a counted value indicates a selected response, for example 1 = selected and 0 = not selected), Categories (several variables record the response codes of a respondent), or Multi-valued variable (one variable contains all selected options separated by a delimiter). Frequencies and crosstabulations follow the SPSS multiple response procedures.
#'
#' @param assignGroupVariables, Every variable assigned under 'Multiple response variables' appears here. Choose the variable set it belongs to.
#' @param categoryMax, Largest valid response code. Leave empty together with Minimum to use all observed codes.
#' @param categoryMin, Smallest valid response code. Leave empty together with Maximum to use all observed codes.
#' @param crosstabBase, Base cell percentages and marginal totals on respondents (cases) or on responses.
#' \itemize{
#'   \item \code{"cases"}: Marginal totals are the number of valid cases (respondents).
#'   \item \code{"responses"}: Marginal totals are the sum of responses, so they can exceed the number of cases.
#' }
#' @param crosstabColPct, Cell count as a percentage of its column total.
#'    Defaults to \code{FALSE}.
#' @param crosstabColumns, Variables or variable sets used as the columns of the crosstabulation.
#' @param crosstabLayers, Optional variables or variable sets used as control layers. A separate crosstabulation is shown for each layer category.
#' @param crosstabMatchVariables, Pair the first variable of the row variable set with the first variable of the column variable set, the second with the second, and so on. This is only available when both dimensions are variable sets coded as categories; percentages and totals are then based on responses.
#'    Defaults to \code{FALSE}.
#' @param crosstabOrder, Sort the row options in the crosstabulation and plot by their total counts.
#' @param crosstabPlot, Show a bar plot for every crosstabulation.
#'    Defaults to \code{FALSE}.
#' @param crosstabPlotBars, Group the bars side by side or stack them.
#' @param crosstabPlotHorizontal, Draw the bars horizontally.
#'    Defaults to \code{FALSE}.
#' @param crosstabPlotLabels, Show the count or percentage on each bar.
#'    Defaults to \code{FALSE}.
#' @param crosstabPlotReverseStack, Reverse the order of the stacked bars.
#'    Defaults to \code{FALSE}.
#' @param crosstabPlotValues, What the bars show.
#' @param crosstabPlotXAxis, Whether the columns or the rows of the crosstabulation are placed on the x-axis.
#' @param crosstabRowPct, Cell count as a percentage of its row total.
#'    Defaults to \code{TRUE}.
#' @param crosstabRows, Variables or variable sets used as the rows of the crosstabulation.
#' @param crosstabTotalPct, Cell count as a percentage of the table total.
#'    Defaults to \code{FALSE}.
#' @param crosstabs, Drag categorical variables or variable sets from the left list into Row(s), Column(s), and optionally Layer(s).
#'    Defaults to \code{FALSE}.
#' @param emptyAsMissing, Treat a missing value or a value containing only separators as a missing case. Clear this if an empty response means that no option was selected.
#'    Defaults to \code{TRUE}.
#' @param excludeListwiseCategories, Exclude a case from a multiple category set if any of its component variables is missing or outside the category range.
#'    Defaults to \code{FALSE}.
#' @param excludeListwiseDichotomies, Exclude a case from a multiple dichotomy set if any of its component variables is missing.
#'    Defaults to \code{FALSE}.
#' @param freqCasePct, Percentage of valid respondents (cases) that gave each response. These percentages can sum to more than 100%.
#'    Defaults to \code{TRUE}.
#' @param freqOrder, Sort the options in the frequency table and plot by their counts.
#' @param freqPlot, Show a bar plot for every variable set.
#'    Defaults to \code{FALSE}.
#' @param freqPlotHorizontal, Draw the bars horizontally.
#'    Defaults to \code{FALSE}.
#' @param freqPlotLabels, Show the count or percentage at the end of each bar.
#'    Defaults to \code{FALSE}.
#' @param freqPlotYAxis, What the bars show.
#' @param freqResponsePct, Percentage of all responses accounted for by each category.
#'    Defaults to \code{TRUE}.
#' @param freqTotal, Show the Total row in frequency tables and the Total row and column in crosstabulations.
#'    Defaults to \code{TRUE}.
#' @param frequencies, Show a case summary and a frequency table for every variable set.
#'    Defaults to \code{TRUE}.
#' @param multipleResponseVariables, Variables that contain the responses. Assign them to a variable set below.
#' @param nameResponseGroups, Create one row for every variable set. The variable set name is used internally; the optional label is shown in the output.
#' @param responseValue, The value that indicates a selected response for dichotomous variables, for example 1, Y, or Yes. If a variable has value labels, enter the label shown for the selected response.
#' @param separator, Character string separating the options within a variable, for example ';' or ','.
#' @param setCoding, How the selected responses are recorded in the data.
#' \itemize{
#'   \item \code{"dichotomous"}: Each variable is an answer option with a value that indicates whether it was selected (for example 0 = not selected, 1 = selected).
#'   \item \code{"category"}: Several variables record the response codes of each respondent, for example the first, second, and third mentioned answer.
#'   \item \code{"multivalued"}: Each variable stores all selected options in one value, with options separated by a delimiter.
#' }
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
MultipleResponse <- function(
          data = NULL,
          version = "1",
          assignGroupVariables = list(optionKey = "variable", types = list(), value = list()),
          categoryMax = "",
          categoryMin = "",
          crosstabBase = "cases",
          crosstabColPct = FALSE,
          crosstabColumns = list(types = list(), value = list()),
          crosstabLayers = list(types = list(), value = list()),
          crosstabMatchVariables = FALSE,
          crosstabOrder = "none",
          crosstabPlot = FALSE,
          crosstabPlotBars = "grouped",
          crosstabPlotHorizontal = FALSE,
          crosstabPlotLabels = FALSE,
          crosstabPlotReverseStack = FALSE,
          crosstabPlotValues = "counts",
          crosstabPlotXAxis = "columns",
          crosstabRowPct = TRUE,
          crosstabRows = list(types = list(), value = list()),
          crosstabTotalPct = FALSE,
          crosstabs = FALSE,
          emptyAsMissing = TRUE,
          excludeListwiseCategories = FALSE,
          excludeListwiseDichotomies = FALSE,
          freqCasePct = TRUE,
          freqOrder = "none",
          freqPlot = FALSE,
          freqPlotHorizontal = FALSE,
          freqPlotLabels = FALSE,
          freqPlotYAxis = "cases",
          freqResponsePct = TRUE,
          freqTotal = TRUE,
          frequencies = TRUE,
          multipleResponseVariables = list(types = list(), value = list()),
          nameResponseGroups = list(list(name = "Variable Set 1"), list(name = "Variable Set 2")),
          plotHeight = 320,
          plotWidth = 480,
          responseValue = 1,
          separator = ";",
          setCoding = "dichotomous",
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to MultipleResponse must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("MultipleResponse has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   optionsWithFormula <- c("assignGroupVariables", "crosstabColumns", "crosstabLayers", "crosstabOrder", "crosstabPlotBars", "crosstabPlotValues", "crosstabPlotXAxis", "crosstabRows", "freqOrder", "freqPlotYAxis", "multipleResponseVariables", "nameResponseGroups")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis(".", "MultipleResponse", "MultipleResponse.qml", options, version, TRUE))
}