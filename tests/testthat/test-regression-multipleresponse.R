mrMakeOptions <- function(vars, setVariables, coding = "dichotomous") {

  options <- jaspTools::analysisOptions("MultipleResponse")
  options$multipleResponseVariables <- vars
  options$setCoding <- coding
  options$nameResponseGroups <- lapply(seq_along(setVariables), function(i) {
    list(name = list(names(setVariables)[i]), label = "")
  })
  options$assignGroupVariables <- unlist(lapply(seq_along(setVariables), function(i) {
    lapply(setVariables[[i]], function(variable) {
      list(variable = variable, group = names(setVariables)[i])
    })
  }), recursive = FALSE)
  options
}

mrFreqSummary <- function(results) {
  results[["results"]][["freqContainer"]][["collection"]][["freqContainer_caseSummary"]][["data"]]
}

mrFreqTable <- function(results, index = 1L) {
  key <- paste0("freqContainer_freqTable_", index)
  results[["results"]][["freqContainer"]][["collection"]][[key]][["data"]]
}

mrCrosstabSummary <- function(results) {
  results[["results"]][["crosstabContainer"]][["collection"]][["crosstabContainer_crosstabCaseSummary"]][["data"]]
}

mrCrosstabTable <- function(results, index = 1L) {
  key <- paste0("crosstabContainer_crosstabTable_", index)
  results[["results"]][["crosstabContainer"]][["collection"]][[key]][["data"]]
}

mrCell <- function(value) {
  if (is.list(value) && !is.null(value[["value"]]))
    value[["value"]]
  else
    value
}

mrCrosstabValue <- function(rows, rowLabel, statLabel, column) {
  row <- Filter(function(row) identical(row[["rowLabel"]], rowLabel) &&
                  identical(row[["statLabel"]], statLabel), rows)
  testthat::expect_length(row, 1L)
  mrCell(row[[1L]][[column]])
}

test_that("multiple dichotomy frequencies follow the SPSS multiple response rules", {
  data <- data.frame(
    A = c(1, 0, 1, 0, 0, NA, 1, 0),
    B = c(0, 1, 1, 0, 0, 1, NA, 0),
    C = c(1, 0, 0, 0, 0, 0, 1, 0)
  )
  options <- mrMakeOptions(c("A", "B", "C"), list("Set 1" = c("A", "B", "C")))

  results <- jaspTools::runAnalysis("MultipleResponse", data, options, view = FALSE, quiet = TRUE)
  expect_identical(results$status, "complete")

  summary <- mrFreqSummary(results)[[1L]]
  expect_equal(summary[["validN"]], 5)
  expect_equal(summary[["missingN"]], 3)
  expect_equal(summary[["totalN"]], 8)
  expect_equal(summary[["validPct"]], 5 / 8 * 100)
  expect_equal(summary[["missingPct"]], 3 / 8 * 100)

  table <- mrFreqTable(results)
  expect_equal(unname(vapply(table[1:3], function(row) row[["n"]], integer(1L))), c(3L, 3L, 2L))
  expect_equal(
    unname(vapply(table[1:3], function(row) row[["pctResponse"]], numeric(1L))),
    c(3 / 8 * 100, 3 / 8 * 100, 2 / 8 * 100)
  )
  expect_equal(unname(vapply(table[1:3], function(row) row[["pctCase"]], numeric(1L))), c(60, 60, 40))
  expect_equal(table[[4L]][["n"]], 8)
  expect_equal(table[[4L]][["pctCase"]], 8 / 5 * 100)
  expect_equal(table[[4L]][["pctResponse"]], 100)

  options$excludeListwiseDichotomies <- TRUE
  resultsListwise <- jaspTools::runAnalysis("MultipleResponse", data, options, view = FALSE, quiet = TRUE)
  summaryListwise <- mrFreqSummary(resultsListwise)[[1L]]
  expect_equal(summaryListwise[["validN"]], 6)
  expect_equal(summaryListwise[["missingN"]], 2)
  tableListwise <- mrFreqTable(resultsListwise)
  expect_equal(unname(vapply(tableListwise[1:3], function(row) row[["n"]], integer(1L))), c(2L, 2L, 1L))
})

test_that("dichotomous counted values can be value labels such as Y", {
  data <- data.frame(
    First = factor(c("N", "Y", "N", "Y"), levels = c("N", "Y")),
    Second = factor(c("N", "N", "Y", "Y"), levels = c("N", "Y"))
  )
  options <- mrMakeOptions(c("First", "Second"), list("Set 1" = c("First", "Second")))
  options$responseValue <- "Y"

  results <- jaspTools::runAnalysis("MultipleResponse", data, options, view = FALSE, quiet = TRUE)
  expect_identical(results$status, "complete")
  table <- mrFreqTable(results)
  expect_equal(unname(vapply(table[1:2], function(row) row[["n"]], integer(1L))), c(2L, 2L))
  expect_equal(mrFreqSummary(results)[[1L]][["validN"]], 3)
  expect_equal(mrFreqSummary(results)[[1L]][["missingN"]], 1)
})

test_that("multiple category frequencies count response occurrences and honour the range", {
  data <- data.frame(
    A = c(1, 2, 1, 3, NA, 2, 1, 4),
    B = c(2, 3, 1, NA, 2, 2, 3, 1),
    C = c(1, 2, 3, 1, 3, NA, 1, 2)
  )
  options <- mrMakeOptions(c("A", "B", "C"), list("Set 1" = c("A", "B", "C")), coding = "category")

  results <- jaspTools::runAnalysis("MultipleResponse", data, options, view = FALSE, quiet = TRUE)
  expect_identical(results$status, "complete")

  summary <- mrFreqSummary(results)[[1L]]
  expect_equal(summary[["validN"]], 8)
  expect_equal(summary[["missingN"]], 0)

  table <- mrFreqTable(results)
  expect_equal(unname(vapply(table[1:4], function(row) row[["response"]], character(1L))), c("1", "2", "3", "4"))
  expect_equal(unname(vapply(table[1:4], function(row) row[["n"]], integer(1L))), c(8L, 7L, 5L, 1L))
  expect_equal(table[[5L]][["n"]], 21)
  expect_equal(table[[5L]][["pctCase"]], 21 / 8 * 100)
  expect_equal(table[[5L]][["pctResponse"]], 100)

  options$categoryMin <- "1"
  options$categoryMax <- "3"
  resultsRange <- jaspTools::runAnalysis("MultipleResponse", data, options, view = FALSE, quiet = TRUE)
  expect_identical(resultsRange$status, "complete")
  tableRange <- mrFreqTable(resultsRange)
  expect_equal(unname(vapply(tableRange[1:3], function(row) row[["n"]], integer(1L))), c(8L, 7L, 5L))
  expect_equal(tableRange[[4L]][["n"]], 20)

  options$excludeListwiseCategories <- TRUE
  resultsListwise <- jaspTools::runAnalysis("MultipleResponse", data, options, view = FALSE, quiet = TRUE)
  summaryListwise <- mrFreqSummary(resultsListwise)[[1L]]
  expect_equal(summaryListwise[["validN"]], 4)
  expect_equal(summaryListwise[["missingN"]], 4)
})

test_that("multiple response crosstabs report cases and responses as bases", {
  data <- data.frame(
    X = c(1, 0, 1, 0, 0, 1),
    Y = c(0, 1, 0, 1, 0, 1),
    Group = factor(c("A", "A", "B", "B", "A", "B"), levels = c("A", "B"))
  )
  options <- mrMakeOptions(c("X", "Y"), list("Set 1" = c("X", "Y")))
  options$crosstabs <- TRUE
  options$crosstabRows <- "Set 1"
  options$crosstabColumns <- "Group"
  options$crosstabRowPct <- TRUE
  options$crosstabColPct <- TRUE
  options$crosstabTotalPct <- TRUE
  options$crosstabBase <- "cases"

  results <- jaspTools::runAnalysis("MultipleResponse", data, options, view = FALSE, quiet = TRUE)
  expect_identical(results$status, "complete")

  summary <- mrCrosstabSummary(results)[[1L]]
  expect_equal(summary[["validN"]], 5)
  expect_equal(summary[["missingN"]], 1)
  expect_equal(summary[["totalN"]], 6)

  table <- mrCrosstabTable(results)
  expect_equal(mrCrosstabValue(table, "X", "Count", "col1"), 1L)
  expect_equal(mrCrosstabValue(table, "X", "Count", "col2"), 2L)
  expect_equal(mrCrosstabValue(table, "X", "Count", "rowTotal"), 3L)
  expect_equal(mrCrosstabValue(table, "Y", "Count", "col1"), 1L)
  expect_equal(mrCrosstabValue(table, "Y", "Count", "col2"), 2L)
  expect_equal(mrCrosstabValue(table, "Total", "Count", "col1"), 2L)
  expect_equal(mrCrosstabValue(table, "Total", "Count", "col2"), 3L)
  expect_equal(mrCrosstabValue(table, "Total", "Count", "rowTotal"), 5L)

  expect_equal(mrCrosstabValue(table, "X", "Row %", "col1"), 1 / 3 * 100)
  expect_equal(mrCrosstabValue(table, "X", "Column %", "col1"), 1 / 2 * 100)
  expect_equal(mrCrosstabValue(table, "X", "Column %", "col2"), 2 / 3 * 100)
  expect_equal(mrCrosstabValue(table, "X", "Total %", "col1"), 1 / 5 * 100)
  expect_equal(mrCrosstabValue(table, "Y", "Column %", "col2"), 2 / 3 * 100)

  options$crosstabBase <- "responses"
  resultsResponses <- jaspTools::runAnalysis("MultipleResponse", data, options, view = FALSE, quiet = TRUE)
  tableResponses <- mrCrosstabTable(resultsResponses)
  expect_equal(mrCrosstabValue(tableResponses, "Total", "Count", "col1"), 2L)
  expect_equal(mrCrosstabValue(tableResponses, "Total", "Count", "col2"), 4L)
  expect_equal(mrCrosstabValue(tableResponses, "Total", "Count", "rowTotal"), 6L)
  expect_equal(mrCrosstabValue(tableResponses, "X", "Column %", "col2"), 2 / 4 * 100)

  options$crosstabRows <- "Group"
  options$crosstabColumns <- "Set 1"
  options$crosstabBase <- "cases"
  resultsSwapped <- jaspTools::runAnalysis("MultipleResponse", data, options, view = FALSE, quiet = TRUE)
  tableSwapped <- mrCrosstabTable(resultsSwapped)
  expect_equal(mrCrosstabValue(tableSwapped, "A", "Count", "col1"), 1L)
  expect_equal(mrCrosstabValue(tableSwapped, "A", "Count", "col2"), 1L)
  expect_equal(mrCrosstabValue(tableSwapped, "B", "Count", "col1"), 2L)
  expect_equal(mrCrosstabValue(tableSwapped, "B", "Count", "col2"), 2L)
  expect_equal(mrCrosstabValue(tableSwapped, "Total", "Count", "rowTotal"), 5L)
})

test_that("crosstabs of two category sets can match variables across sets", {
  data <- data.frame(
    A1 = c(1, 1, 2, 1),
    A2 = c(1, 1, 2, 2),
    B1 = c(1, 2, 1, 1),
    B2 = c(2, 2, 2, 1)
  )
  options <- mrMakeOptions(
    c("A1", "A2", "B1", "B2"),
    list("Set 1" = c("A1", "A2"), "Set 2" = c("B1", "B2")),
    coding = "category"
  )
  options$crosstabs <- TRUE
  options$crosstabRows <- "Set 1"
  options$crosstabColumns <- "Set 2"
  options$crosstabRowPct <- FALSE
  options$crosstabColPct <- FALSE
  options$crosstabTotalPct <- FALSE
  options$crosstabBase <- "responses"

  results <- jaspTools::runAnalysis("MultipleResponse", data, options, view = FALSE, quiet = TRUE)
  expect_identical(results$status, "complete")
  table <- mrCrosstabTable(results)
  expect_equal(mrCrosstabValue(table, "Total", "Count", "rowTotal"), 16L)
  expect_equal(mrCrosstabValue(table, "1", "Count", "col1"), 4L)
  expect_equal(mrCrosstabValue(table, "1", "Count", "col2"), 6L)

  options$crosstabMatchVariables <- TRUE
  options$crosstabBase <- "cases"
  resultsMatched <- jaspTools::runAnalysis("MultipleResponse", data, options, view = FALSE, quiet = TRUE)
  expect_identical(resultsMatched$status, "complete")
  tableMatched <- mrCrosstabTable(resultsMatched)
  expect_equal(mrCrosstabValue(tableMatched, "Total", "Count", "rowTotal"), 8L)
  expect_equal(mrCrosstabValue(tableMatched, "1", "Count", "col1"), 2L)
  expect_equal(mrCrosstabValue(tableMatched, "1", "Count", "col2"), 3L)
  expect_equal(mrCrosstabValue(tableMatched, "2", "Count", "col1"), 2L)
  expect_equal(mrCrosstabValue(tableMatched, "2", "Count", "col2"), 1L)
})

test_that("layered crosstabs produce one table per layer level", {
  data <- data.frame(
    X = c(1, 0, 1, 0),
    Y = c(0, 1, 0, 1),
    Group = factor(c("A", "B", "A", "B"), levels = c("A", "B")),
    Layer = factor(c("Low", "Low", "High", "High"), levels = c("Low", "High"))
  )
  options <- mrMakeOptions(c("X", "Y"), list("Set 1" = c("X", "Y")))
  options$crosstabs <- TRUE
  options$crosstabRows <- "Set 1"
  options$crosstabColumns <- "Group"
  options$crosstabLayers <- "Layer"

  results <- jaspTools::runAnalysis("MultipleResponse", data, options, view = FALSE, quiet = TRUE)
  expect_identical(results$status, "complete")
  collection <- results[["results"]][["crosstabContainer"]][["collection"]]
  expect_true(all(c("crosstabContainer_crosstabTable_1", "crosstabContainer_crosstabTable_2") %in% names(collection)))
  summary <- mrCrosstabSummary(results)
  expect_length(summary, 2L)
  expect_equal(vapply(summary, function(row) row[["totalN"]], integer(1L)), c(2L, 2L))
  tableLow <- mrCrosstabTable(results, 1L)
  expect_equal(mrCrosstabValue(tableLow, "X", "Count", "col1"), 1L)
})

test_that("crosstabs can use categorical variables as rows and columns", {
  data <- data.frame(
    Education = factor(c("Low", "Mid", "High", "Low", "Mid", "High"), levels = c("Low", "Mid", "High")),
    Gender = factor(c("Male", "Male", "Male", "Female", "Female", "Female"), levels = c("Male", "Female"))
  )
  options <- jaspTools::analysisOptions("MultipleResponse")
  options$frequencies <- FALSE
  options$crosstabs <- TRUE
  options$crosstabRows <- "Education"
  options$crosstabColumns <- "Gender"
  options$crosstabBase <- "cases"

  results <- jaspTools::runAnalysis("MultipleResponse", data, options, view = FALSE, quiet = TRUE)
  expect_identical(results$status, "complete")
  summary <- mrCrosstabSummary(results)[[1L]]
  expect_equal(summary[["validN"]], 6)
  expect_equal(summary[["missingN"]], 0)
  expect_identical(summary[["set"]], "Education * Gender")

  table <- mrCrosstabTable(results)
  expect_equal(mrCrosstabValue(table, "Low", "Count", "col1"), 1L)
  expect_equal(mrCrosstabValue(table, "Mid", "Count", "col2"), 1L)
  expect_equal(mrCrosstabValue(table, "High", "Count", "col1"), 1L)
  expect_equal(mrCrosstabValue(table, "Total", "Count", "col1"), 3L)
  expect_equal(mrCrosstabValue(table, "Total", "Count", "col2"), 3L)
  expect_equal(mrCrosstabValue(table, "Total", "Count", "rowTotal"), 6L)
})

test_that("crosstabs create a table for each row variable", {
  data <- data.frame(
    Outcome = factor(c("Low", "Mid", "High", "Low", "Mid", "High"), levels = c("Low", "Mid", "High")),
    Gender = factor(c("Male", "Male", "Male", "Female", "Female", "Female"), levels = c("Male", "Female")),
    AgeGroup = factor(c("Young", "Young", "Old", "Old", "Young", "Old"), levels = c("Young", "Old"))
  )
  options <- jaspTools::analysisOptions("MultipleResponse")
  options$frequencies <- FALSE
  options$crosstabs <- TRUE
  options$crosstabRows <- c("Outcome", "AgeGroup")
  options$crosstabColumns <- "Gender"
  options$crosstabBase <- "cases"

  results <- jaspTools::runAnalysis("MultipleResponse", data, options, view = FALSE, quiet = TRUE)
  expect_identical(results$status, "complete")
  expect_length(mrCrosstabSummary(results), 2L)

  table1 <- mrCrosstabTable(results, 1L)
  expect_equal(mrCrosstabValue(table1, "Low", "Count", "col1"), 1L)
  expect_equal(mrCrosstabValue(table1, "Total", "Count", "rowTotal"), 6L)

  table2 <- mrCrosstabTable(results, 2L)
  expect_equal(mrCrosstabValue(table2, "Young", "Count", "col1"), 2L)
  expect_equal(mrCrosstabValue(table2, "Young", "Count", "col2"), 1L)
})

test_that("dichotomous counted values match original numbers behind value labels", {
  labels <- factor(c("Not selected", "Selected", "Not selected", "Selected"))
  raw    <- c(0, 1, 0, 1)
  expect_equal(jaspDescriptives:::.mrIsCounted(labels, "1", raw), c(FALSE, TRUE, FALSE, TRUE))
  expect_equal(jaspDescriptives:::.mrIsCounted(labels, "Selected"), c(FALSE, TRUE, FALSE, TRUE))
  expect_equal(jaspDescriptives:::.mrIsCounted(labels, "0", raw), c(TRUE, FALSE, TRUE, FALSE))
})

test_that("empty crosstab percentage cells are empty strings", {
  cell <- jaspDescriptives:::.mrMixedRow(NA_real_, "number", "dp:1")
  cell <- cell[[1L]]
  expect_identical(cell[["type"]], "string")
  expect_identical(cell[["value"]], "")
  expect_null(cell[["format"]])

  numberCell <- jaspDescriptives:::.mrMixedRow(12.5, "number", "dp:1")[[1L]]
  expect_identical(numberCell[["type"]], "number")
  expect_equal(numberCell[["value"]], 12.5)
})

test_that("invalid category ranges stop the analysis with a clear message", {
  data <- data.frame(A = c(1, 2), B = c(2, 1))
  options <- mrMakeOptions(c("A", "B"), list("Set 1" = c("A", "B")), coding = "category")
  options$categoryMin <- "1"

  results <- jaspTools::runAnalysis("MultipleResponse", data, options, view = FALSE, quiet = TRUE)
  expect_identical(results$status, "validationError")
  expect_match(results[["results"]][["errorMessage"]], "minimum and a maximum")
})
