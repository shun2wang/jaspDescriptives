#
# Copyright (C) 2013-2026 University of Amsterdam
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU Affero General Public License as
# published by the Free Software Foundation, either version 3 of the
# License, or (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU Affero General Public License for more details.
#
# You should have received a copy of the GNU Affero General Public
# License along with this program.  If not, see
# <http://www.gnu.org/licenses/>.
#

# Maintainer: Shun Wang <shuonwang@gmail.com>

MultipleResponseInternal <- function(jaspResults, dataset, options) {

  dataset <- .mrReadData(dataset, options)
  sets    <- .mrBuildSets(dataset, options)
  ready   <- length(sets) > 0L

  if (options[["frequencies"]])
    .mrFrequencyTables(jaspResults, dataset, options, sets, ready)

  if (options[["crosstabs"]])
    .mrCrosstabTables(jaspResults, dataset, options, sets)

  invisible(NULL)
}

# Options that define the variable sets themselves
.MR_SET_DEPS <- c(
  "multipleResponseVariables", "setCoding", "responseValue",
  "categoryMin", "categoryMax", "separator", "emptyAsMissing",
  "nameResponseGroups", "assignGroupVariables"
)

.MR_MISSING_DEPS <- c("excludeListwiseDichotomies", "excludeListwiseCategories")

# ---------------
# Option helpers
# ---------------

.mrOptionValue <- function(x) {

  if (is.null(x) || length(x) == 0L)
    return("")

  if (is.list(x)) {
    if (!is.null(x[["value"]]))
      return(as.character(x[["value"]])[1L])
    return(as.character(unlist(x, use.names = FALSE))[1L])
  }

  as.character(x)[1L]
}

.mrOrderIndices <- function(counts, order) {

  counts <- as.numeric(counts)
  n      <- length(counts)
  order  <- .mrOptionValue(order)

  if (n <= 1L || order == "none")
    return(seq_len(n))
  if (order == "decreasing")
    return(order(-counts, seq_len(n)))
  if (order == "increasing")
    return(order(counts, seq_len(n)))

  seq_len(n)
}

.mrOrderItem <- function(item, order, counts = item$counts) {

  idx <- .mrOrderIndices(counts, order)
  if (length(idx) == 0L || identical(idx, seq_len(length(idx))))
    return(item)

  map <- integer(length(idx))
  map[idx] <- seq_along(idx)

  newItem <- item
  newItem$labels <- item$labels[idx]
  if (!is.null(item$counts) && length(item$counts) == length(idx))
    newItem$counts <- item$counts[idx]
  if (!is.null(item$countMat) && ncol(item$countMat) == length(idx))
    newItem$countMat <- item$countMat[, idx, drop = FALSE]
  if (!is.null(item$presenceMat) && ncol(item$presenceMat) == length(idx))
    newItem$presenceMat <- item$presenceMat[, idx, drop = FALSE]

  if (!is.null(item$slotIndices)) {
    slots <- item$slotIndices
    oldSlots <- slots[!is.na(slots)]
    if (length(oldSlots) > 0L && max(oldSlots) <= length(idx))
      slots[!is.na(slots)] <- map[oldSlots]
    newItem$slotIndices <- slots
  }

  if (!is.null(item$codes)) {
    codes <- item$codes
    codes[!is.na(codes)] <- map[codes[!is.na(codes)]]
    newItem$codes <- codes
  }

  newItem
}

.mrListValues <- function(x) {

  if (is.null(x) || length(x) == 0L)
    return(character(0L))

  if (is.list(x) && !is.null(x[["value"]]) && !is.list(x[["value"]]))
    x <- x[["value"]]

  if (is.list(x)) {
    if (length(x) == 0L)
      return(character(0L))
    values <- vapply(x, function(element) {
      if (is.list(element)) {
        if (!is.null(element[["value"]]))
          return(.mrFirstString(element[["value"]]))
        if (!is.null(element[["variable"]]))
          return(.mrFirstString(element[["variable"]]))
        return(.mrFirstString(unlist(element, use.names = FALSE)))
      }
      .mrFirstString(element)
    }, character(1L))
  } else {
    values <- as.character(x)
  }

  values <- trimws(values)
  values[nzchar(values)]
}

.mrReadData <- function(dataset, options) {

  setNames <- vapply(.mrGroupDefinitions(options), function(group) group$name, character(1L))

  needed <- unique(c(
    .mrListValues(options[["multipleResponseVariables"]]),
    .mrListValues(options[["crosstabRows"]]),
    .mrListValues(options[["crosstabColumns"]]),
    .mrListValues(options[["crosstabLayers"]])
  ))
  needed <- setdiff(needed, setNames)
  needed <- needed[nzchar(needed)]

  if (is.null(dataset) && length(needed) > 0L)
    dataset <- .readDataSetToEnd(columns = needed)

  if (is.null(dataset))
    return(data.frame())

  dataset
}

.mrReadRawNumerics <- function(dataset, options) {

  vars <- .mrListValues(options[["multipleResponseVariables"]])
  if (length(vars) == 0L)
    return(NULL)

  raw <- tryCatch(.readDataSetToEnd(columns.as.numeric = vars), error = function(e) NULL)
  if (!is.data.frame(raw) || nrow(raw) == 0L)
    return(NULL)
  if (!is.null(dataset) && nrow(raw) != nrow(dataset))
    return(NULL)

  raw
}

.mrGroupDefinitions <- function(options) {

  raw <- options[["nameResponseGroups"]]
  if (is.null(raw) || length(raw) == 0L)
    return(list())

  if (is.data.frame(raw)) {
    rows <- lapply(seq_len(nrow(raw)), function(i) as.list(raw[i, , drop = FALSE]))
  } else if (is.list(raw) && !is.null(names(raw))) {
    rows <- list(raw)
  } else {
    rows <- raw
  }

  out <- list()
  for (g in rows) {
    if (is.list(g)) {
      nm <- .mrFirstString(g[["name"]])
      lb <- .mrFirstString(g[["label"]])
    } else {
      nm <- .mrFirstString(g)
      lb <- ""
    }
    nm <- trimws(nm)
    lb <- trimws(lb)
    if (!nzchar(nm))
      next
    out[[length(out) + 1L]] <- list(name = nm, label = if (nzchar(lb)) lb else nm)
  }

  out
}

.mrAssignments <- function(options) {

  raw <- options[["assignGroupVariables"]]
  if (is.null(raw) || length(raw) == 0L)
    return(list())

  if (is.data.frame(raw)) {
    rows <- lapply(seq_len(nrow(raw)), function(i) as.list(raw[i, , drop = FALSE]))
  } else if (is.list(raw) && !is.null(names(raw))) {
    rows <- list(raw)
  } else {
    rows <- raw
  }

  out <- list()
  for (a in rows) {
    if (!is.list(a))
      next
    v <- .mrFirstString(a[["variable"]])
    g <- .mrFirstString(a[["group"]])
    if (!nzchar(v) || !nzchar(g))
      next
    out[[length(out) + 1L]] <- list(variable = v, group = g)
  }

  out
}

.mrFirstString <- function(x) {

  if (is.null(x) || length(x) == 0L)
    return("")

  as.character(x)[1L]
}

.mrParseCategoryRange <- function(options) {

  minText <- trimws(as.character(options[["categoryMin"]]))
  maxText <- trimws(as.character(options[["categoryMax"]]))

  if (!nzchar(minText) && !nzchar(maxText))
    return(NULL)

  if (!nzchar(minText) || !nzchar(maxText))
    .quitAnalysis(gettext(
      "Enter both a minimum and a maximum for the category range, or leave both fields empty."
    ))

  minValue <- suppressWarnings(as.numeric(minText))
  maxValue <- suppressWarnings(as.numeric(maxText))

  if (is.na(minValue) || is.na(maxValue) || !is.finite(minValue) || !is.finite(maxValue))
    .quitAnalysis(gettext("The category range must contain numeric values."))

  if (minValue != floor(minValue) || maxValue != floor(maxValue))
    .quitAnalysis(gettext("The category range must contain integer values."))

  if (minValue > maxValue)
    .quitAnalysis(gettext("The minimum category code cannot be greater than the maximum category code."))

  list(min = minValue, max = maxValue)
}

# ---------------
# Building variable sets
# ---------------

.mrBuildSets <- function(dataset, options) {

  groups      <- .mrGroupDefinitions(options)
  assignments <- .mrAssignments(options)

  if (length(groups) == 0L || length(assignments) == 0L)
    return(list())
  if (is.null(dataset) || ncol(dataset) == 0L)
    return(list())

  setCoding <- options[["setCoding"]]

  countedValue <- NULL
  range        <- NULL
  separator    <- NULL
  emptyAsMissing <- TRUE

  if (setCoding == "dichotomous") {
    countedValue <- trimws(as.character(options[["responseValue"]]))
    if (!nzchar(countedValue))
      .quitAnalysis(gettext("Enter the value that indicates a selected response."))
  } else if (setCoding == "category") {
    range <- .mrParseCategoryRange(options)
  } else {
    separator <- .mrOptionValue(options[["separator"]])
    if (!nzchar(separator))
      .quitAnalysis(gettext("Enter a separator for multi-valued responses."))
    if (!is.null(options[["emptyAsMissing"]]))
      emptyAsMissing <- isTRUE(as.logical(options[["emptyAsMissing"]]))
  }

  rawNumerics <- if (setCoding == "dichotomous") .mrReadRawNumerics(dataset, options) else NULL

  sets <- list()
  for (g in groups) {
    vars <- vapply(assignments, function(a) {
      if (identical(a$group, g$name)) a$variable else NA_character_
    }, character(1L))
    vars <- unique(vars[!is.na(vars)])
    vars <- intersect(vars, colnames(dataset))
    vars <- intersect(vars, as.character(options[["multipleResponseVariables"]]))
    if (length(vars) == 0L)
      next

    set <- .mrBuildSet(
      dataset, options, vars, g$name, g$label, setCoding, countedValue, range, rawNumerics,
      separator = separator, emptyAsMissing = emptyAsMissing
    )
    if (!is.null(set))
      sets[[length(sets) + 1L]] <- set
  }

  sets
}

.mrBuildSet <- function(dataset, options, vars, setName, setLabel, setCoding, countedValue, range,
                        rawNumerics = NULL, separator = NULL, emptyAsMissing = TRUE) {

  subData <- dataset[, vars, drop = FALSE]
  n       <- nrow(subData)

  if (n == 0L)
    return(NULL)

  if (setCoding == "dichotomous")
    .mrBuildDichotomousSet(subData, options, vars, setName, setLabel, countedValue, rawNumerics)
  else if (setCoding == "category")
    .mrBuildCategorySet(subData, options, vars, setName, setLabel, range)
  else
    .mrBuildDelimitedSet(subData, options, vars, setName, setLabel, separator, emptyAsMissing)
}

.mrIsCounted <- function(column, countedValue, rawColumn = NULL) {

  n <- length(column)
  if (n == 0L)
    return(logical(0L))

  target <- trimws(as.character(countedValue))
  if (!nzchar(target))
    return(rep(FALSE, n))

  cells <- trimws(as.character(column))

  hit <- !is.na(cells) & tolower(cells) == tolower(target)

  targetNum <- suppressWarnings(as.numeric(target))
  if (!is.na(targetNum)) {
    cellsNum <- suppressWarnings(as.numeric(cells))
    hit <- hit | (!is.na(cellsNum) & cellsNum == targetNum)

    # A data.frame column may still carry the value labels as an attribute
    valueLabels <- attr(column, "value.labels")
    if (!is.null(valueLabels) && length(valueLabels) > 0L) {
      matchingLabels <- names(valueLabels)[!is.na(valueLabels) & as.numeric(valueLabels) == targetNum]
      if (length(matchingLabels) > 0L)
        hit <- hit | (!is.na(cells) & cells %in% matchingLabels)
    }

    # JASP stores nominal columns with value labels as factors. Reading the same
    # column as numeric returns the original values behind those labels, so a
    # counted value of 1 still matches a label such as "Selected".
    if (is.numeric(rawColumn) && length(rawColumn) == n) {
      rawNumbers <- suppressWarnings(as.numeric(rawColumn))
      if (!all(is.na(rawNumbers)))
        hit <- hit | (!is.na(rawNumbers) & rawNumbers == targetNum)
    }
  }

  hit[is.na(hit)] <- FALSE
  hit
}

.mrBuildDichotomousSet <- function(subData, options, vars, setName, setLabel, countedValue,
                                    rawNumerics = NULL) {

  n <- nrow(subData)

  hitList <- lapply(vars, function(variable) {
    rawColumn <- NULL
    if (!is.null(rawNumerics) && variable %in% colnames(rawNumerics))
      rawColumn <- rawNumerics[[variable]]
    .mrIsCounted(subData[[variable]], countedValue, rawColumn)
  })
  presenceMat <- matrix(unlist(hitList, use.names = FALSE), nrow = n, ncol = length(vars))
  storage.mode(presenceMat) <- "logical"
  colnames(presenceMat) <- vars

  warnings <- character(0L)
  neverHit <- vars[colSums(presenceMat) == 0L]
  if (length(neverHit) == length(vars)) {
    observed <- unique(unlist(lapply(vars, function(variable) {
      values <- trimws(as.character(stats::na.omit(subData[[variable]])))
      values[nzchar(values)]
    }), use.names = FALSE))
    observed <- sort(unique(observed))
    observed <- observed[seq_len(min(10L, length(observed)))]
    warnings <- c(warnings, gettextf(
      "The counted value '%1$s' does not occur in any variable of variable set '%2$s'. Observed values are: %3$s.",
      countedValue, setLabel, paste(observed, collapse = ", ")
    ))
  } else if (length(neverHit) > 0L) {
    warnings <- c(warnings, gettextf(
      "The counted value '%1$s' never occurs in: %2$s.",
      countedValue, paste(decodeColNames(neverHit), collapse = ", ")
    ))
  }

  if (options[["excludeListwiseDichotomies"]]) {
    caseValid <- rowSums(!is.na(subData)) == length(vars)
  } else {
    caseValid <- rowSums(presenceMat) > 0L
  }

  nCases   <- sum(caseValid)
  counts   <- if (nCases > 0L) colSums(presenceMat[caseValid, , drop = FALSE]) else rep(0L, length(vars))
  countMat <- presenceMat * 1L
  storage.mode(countMat) <- "integer"

  list(
    name        = setName,
    label       = setLabel,
    type        = "dichotomous",
    vars        = vars,
    labels      = decodeColNames(vars),
    counts      = as.integer(counts),
    countMat    = countMat,
    presenceMat = presenceMat,
    caseValid   = caseValid,
    slotIndices = NULL,
    nCases      = as.integer(nCases),
    nMissing    = as.integer(n - nCases),
    nResponses  = as.integer(sum(counts)),
    warnings    = warnings
  )
}

.mrBuildCategorySet <- function(subData, options, vars, setName, setLabel, range) {

  n <- nrow(subData)

  charsList <- lapply(vars, function(variable) trimws(as.character(subData[[variable]])))
  numsList  <- lapply(charsList, function(values) suppressWarnings(as.numeric(values)))

  numericMode <- all(vapply(seq_along(vars), function(i) {
    all(is.na(numsList[[i]]) == is.na(charsList[[i]]))
  }, logical(1L)))

  if (!is.null(range) && !numericMode)
    .quitAnalysis(gettext(
      "The response variables must contain numeric response codes when a category range is specified."
    ))

  warnings <- character(0L)

  if (numericMode) {
    observed <- sort(unique(unlist(lapply(seq_along(vars), function(i) {
      numsList[[i]][!is.na(charsList[[i]])]
    }), use.names = FALSE)))

    outsideRange <- FALSE
    if (!is.null(range)) {
      outsideRange <- any(observed < range$min | observed > range$max)
      observed <- observed[observed >= range$min & observed <= range$max]
    }

    categories <- observed
    labels     <- as.character(categories)
    countMat   <- matrix(0L, nrow = n, ncol = length(categories))
    cellValid  <- matrix(FALSE, nrow = n, ncol = length(vars))
    slotValues <- matrix(NA_real_, nrow = n, ncol = length(vars))

    for (i in seq_along(vars)) {
      values <- numsList[[i]]
      valid  <- !is.na(charsList[[i]]) & !is.na(values)
      if (!is.null(range))
        valid <- valid & values >= range$min & values <= range$max
      cellValid[, i] <- valid
      slotValues[, i] <- ifelse(valid, values, NA_real_)
      if (length(categories) > 0L) {
        for (k in seq_along(categories))
          countMat[, k] <- countMat[, k] + as.integer(valid & values == categories[k])
      }
    }

    if (outsideRange)
      warnings <- c(warnings, gettextf(
        "Some response codes fall outside the category range (%1$s to %2$s) and are treated as missing.",
        format(range$min, scientific = FALSE, trim = TRUE),
        format(range$max, scientific = FALSE, trim = TRUE)
      ))

    slots <- matrix(match(slotValues, categories), nrow = n, ncol = length(vars))

  } else {
    categories <- .mrCategoryLabels(subData)
    labels     <- categories
    countMat   <- matrix(0L, nrow = n, ncol = length(categories))
    cellValid  <- matrix(FALSE, nrow = n, ncol = length(vars))
    slots      <- matrix(NA_integer_, nrow = n, ncol = length(vars))

    for (i in seq_along(vars)) {
      values <- charsList[[i]]
      valid  <- !is.na(values)
      cellValid[, i] <- valid
      if (length(categories) > 0L) {
        matched <- match(values, categories)
        slots[, i] <- matched
        for (k in seq_along(categories))
          countMat[, k] <- countMat[, k] + as.integer(valid & values == categories[k])
      }
    }
  }

  if (options[["excludeListwiseCategories"]]) {
    caseValid <- rowSums(cellValid) == length(vars)
  } else {
    caseValid <- rowSums(cellValid) > 0L
  }

  nCases      <- sum(caseValid)
  counts      <- if (nCases > 0L) colSums(countMat[caseValid, , drop = FALSE]) else rep(0L, length(categories))
  presenceMat <- countMat > 0L

  if (length(categories) == 0L)
    warnings <- c(warnings, gettextf(
      "No valid response codes were found for variable set '%s'.", setLabel
    ))

  list(
    name        = setName,
    label       = setLabel,
    type        = "category",
    vars        = vars,
    labels      = labels,
    counts      = as.integer(counts),
    countMat    = countMat,
    presenceMat = presenceMat,
    caseValid   = caseValid,
    slotIndices = slots,
    nCases      = as.integer(nCases),
    nMissing    = as.integer(n - nCases),
    nResponses  = as.integer(sum(counts)),
    warnings    = warnings
  )
}

.mrBuildDelimitedSet <- function(subData, options, vars, setName, setLabel, separator,
                                 emptyAsMissing = TRUE) {

  n <- nrow(subData)

  cellTokens <- vector("list", length(vars))
  cellValid  <- matrix(FALSE, nrow = n, ncol = length(vars))

  for (i in seq_along(vars)) {
    values <- as.character(subData[[vars[i]]])
    tokens <- lapply(values, function(value) {
      if (is.na(value))
        return(character(0L))
      parts <- trimws(strsplit(value, split = separator, fixed = TRUE)[[1L]])
      parts[!is.na(parts) & nzchar(parts)]
    })
    cellTokens[[i]] <- tokens

    valid <- !is.na(values)
    if (emptyAsMissing)
      valid <- valid & lengths(tokens) > 0L
    cellValid[, i] <- valid
  }

  rowTokens <- lapply(seq_len(n), function(row) {
    unique(unlist(lapply(cellTokens, function(tokens) tokens[[row]]), use.names = FALSE))
  })

  labels <- unique(unlist(lapply(seq_along(vars), function(i) {
    unlist(cellTokens[[i]][cellValid[, i]], use.names = FALSE)
  }), use.names = FALSE))

  countMat <- matrix(0L, nrow = n, ncol = length(labels))
  if (length(labels) > 0L) {
    for (k in seq_along(labels))
      countMat[, k] <- as.integer(vapply(
        rowTokens, function(tokens) labels[k] %in% tokens, logical(1L)
      ))
  }
  presenceMat <- countMat > 0L

  caseValid <- rowSums(cellValid) > 0L
  nCases    <- sum(caseValid)
  counts    <- if (nCases > 0L) {
    colSums(countMat[caseValid, , drop = FALSE])
  } else {
    rep(0L, length(labels))
  }

  warnings <- character(0L)
  if (length(labels) == 0L)
    warnings <- c(warnings, gettextf(
      "No valid response values were found for variable set '%s'.", setLabel
    ))

  list(
    name        = setName,
    label       = setLabel,
    type        = "multivalued",
    vars        = vars,
    labels      = labels,
    counts      = as.integer(counts),
    countMat    = countMat,
    presenceMat = presenceMat,
    caseValid   = caseValid,
    slotIndices = NULL,
    nCases      = as.integer(nCases),
    nMissing    = as.integer(n - nCases),
    nResponses  = as.integer(sum(counts)),
    warnings    = warnings
  )
}

.mrCategoryLabels <- function(subData) {

  observed <- unique(unlist(lapply(subData, function(column) {
    values <- trimws(as.character(column))
    values[!is.na(values)]
  }), use.names = FALSE))

  factorLevels <- unique(unlist(lapply(subData, function(column) {
    if (is.factor(column)) trimws(levels(column)) else NULL
  }), use.names = FALSE))

  if (length(factorLevels) > 0L) {
    factorLevels <- factorLevels[factorLevels %in% observed]
    extras       <- sort(setdiff(observed, factorLevels))
    c(factorLevels, extras)
  } else {
    sort(observed)
  }
}

.mrFindSet <- function(sets, name) {

  name <- .mrOptionValue(name)
  if (!nzchar(name))
    return(NULL)

  for (set in sets)
    if (identical(set$name, name))
      return(set)

  NULL
}

.mrSingleVariableItem <- function(dataset, variableName) {

  variableName <- .mrOptionValue(variableName)
  if (!nzchar(variableName) || is.null(dataset) || !variableName %in% colnames(dataset))
    return(NULL)

  column <- dataset[[variableName]]
  n      <- length(column)

  if (is.factor(column)) {
    observed <- unique(as.character(column[!is.na(column)]))
    labels   <- levels(column)
    labels   <- labels[labels %in% observed]
    if (length(labels) == 0L)
      labels <- sort(observed)
    codes <- match(as.character(column), labels)
  } else if (is.numeric(column)) {
    values <- sort(unique(column[!is.na(column)]))
    labels <- as.character(values)
    codes  <- match(column, values)
  } else {
    values <- sort(unique(as.character(column[!is.na(column)])))
    labels <- values
    codes  <- match(as.character(column), labels)
  }

  countMat <- matrix(0L, nrow = n, ncol = length(labels))
  for (j in seq_along(labels))
    countMat[, j] <- as.integer(!is.na(codes) & codes == j)

  list(
    name        = variableName,
    label       = decodeColNames(variableName),
    type        = "variable",
    vars        = variableName,
    labels      = labels,
    counts      = as.integer(colSums(countMat)),
    countMat    = countMat,
    presenceMat = countMat > 0L,
    caseValid   = !is.na(codes),
    slotIndices = NULL,
    codes       = codes,
    nCases      = as.integer(sum(!is.na(codes))),
    nMissing    = as.integer(sum(is.na(codes))),
    warnings    = character(0L)
  )
}

# ---------------
# Frequencies
# ---------------

.mrFrequencyTables <- function(jaspResults, dataset, options, sets, ready) {

  if (is.null(jaspResults[["freqContainer"]])) {
    container <- createJaspContainer(gettext("Multiple Response Frequencies"))
    container$dependOn(c(
      "frequencies", "freqResponsePct", "freqCasePct", "freqTotal", "freqOrder",
      "freqPlot", "freqPlotYAxis", "freqPlotHorizontal", "freqPlotLabels",
      .MR_SET_DEPS, .MR_MISSING_DEPS
    ))
    container$position <- 1L
    jaspResults[["freqContainer"]] <- container
  }
  container <- jaspResults[["freqContainer"]]

  if (is.null(container[["caseSummary"]]))
    container[["caseSummary"]] <- .mrCreateFrequencyCaseSummary(sets, ready, options)

  if (!ready) {
    if (is.null(container[["frequencyPlaceholder"]]))
      container[["frequencyPlaceholder"]] <- .mrCreateFrequencyTable(NULL, options)
    return(invisible(NULL))
  }

  for (i in seq_along(sets)) {
    set <- .mrOrderItem(sets[[i]], options[["freqOrder"]])

    key <- paste0("freqTable_", i)
    if (is.null(container[[key]])) {
      table <- .mrCreateFrequencyTable(set, options)
      table$position <- 2L * i
      container[[key]] <- table
    }

    if (isTRUE(as.logical(options[["freqPlot"]]))) {
      plotKey <- paste0("freqPlot_", i)
      if (is.null(container[[plotKey]])) {
        plot <- .mrCreateFrequencyPlot(set, options)
        plot$position <- 2L * i + 1L
        container[[plotKey]] <- plot
      }
    }
  }

  invisible(NULL)
}

.mrCreateFrequencyPlot <- function(set, options) {

  width  <- if (is.null(options[["plotWidth"]])) 480 else as.numeric(options[["plotWidth"]])
  height <- if (is.null(options[["plotHeight"]])) 320 else as.numeric(options[["plotHeight"]])
  plot <- createJaspPlot(title = gettextf("Frequency Plot: %s", set$label), width = width, height = height)

  plotOut <- try(.mrFrequencyPlotObject(set, options))
  if (jaspBase::isTryError(plotOut)) {
    plot$setError(jaspBase::.extractErrorMessage(plotOut))
    return(plot)
  }

  plot$plotObject <- plotOut
  plot
}

.mrFrequencyPlotObject <- function(set, options) {

  yAxis <- .mrOptionValue(options[["freqPlotYAxis"]])
  if (!yAxis %in% c("counts", "responses", "cases"))
    yAxis <- "cases"

  counts <- as.numeric(set$counts)
  if (yAxis == "responses") {
    values <- if (set$nResponses > 0L) counts / set$nResponses * 100 else rep(NA_real_, length(counts))
    yLabel <- gettext("Percent of Responses")
    isPct  <- TRUE
  } else if (yAxis == "cases") {
    values <- if (set$nCases > 0L) counts / set$nCases * 100 else rep(NA_real_, length(counts))
    yLabel <- gettext("Percent of Cases")
    isPct  <- TRUE
  } else {
    values <- counts
    yLabel <- gettext("Counts")
    isPct  <- FALSE
  }

  if (length(values) == 0L || all(is.na(values)))
    return(.mrEmptyPlot())

  showLabels <- isTRUE(as.logical(options[["freqPlotLabels"]]))
  horizontal <- isTRUE(as.logical(options[["freqPlotHorizontal"]]))

  labels <- if (isPct) {
    ifelse(values == 0 | is.na(values), "", paste0(formatC(values, format = "f", digits = 1), "%"))
  } else {
    ifelse(values == 0 | is.na(values), "", format(round(values), nmax = 10))
  }

  plotData <- data.frame(
    Option = factor(as.character(set$labels), levels = as.character(set$labels)),
    Value  = values,
    Label  = labels
  )

  plotObj <- ggplot2::ggplot(plotData, ggplot2::aes(x = Option, y = Value, fill = Option)) +
    ggplot2::geom_col(width = 0.72) +
    ggplot2::guides(fill = "none") +
    jaspGraphs::scale_JASPfill_discrete() +
    ggplot2::labs(x = "", y = yLabel)

  if (showLabels) {
    plotObj <- plotObj + ggplot2::geom_text(
      ggplot2::aes(label = Label),
      vjust = if (horizontal) 0.5 else -0.5,
      hjust = if (horizontal) -0.1 else 0.5,
      size  = 3.2
    )
  }

  plotObj <- plotObj + .mrContinuousAxis(yLabel = yLabel, isPct = isPct, addSpace = showLabels)

  if (horizontal)
    plotObj <- plotObj + ggplot2::coord_flip()

  plotObj +
    jaspGraphs::geom_rangeframe() +
    jaspGraphs::themeJaspRaw()
}

.mrContinuousAxis <- function(yLabel, isPct, addSpace = FALSE) {

  expand <- if (addSpace) ggplot2::expansion(mult = c(0, 0.12)) else ggplot2::expansion(mult = c(0, 0.05))
  if (isPct) {
    ggplot2::scale_y_continuous(
      name     = yLabel,
      labels   = function(x) paste0(format(x, trim = TRUE), "%"),
      expand   = expand
    )
  } else {
    ggplot2::scale_y_continuous(name = yLabel, expand = expand)
  }
}

.mrEmptyPlot <- function() {

  ggplot2::ggplot() +
    ggplot2::annotate("text", x = 0, y = 0, label = gettext("No valid responses"), size = 4) +
    ggplot2::theme_void()
}

.mrAddCaseSummaryColumns <- function(table) {

  table$addColumnInfo(name = "set", title = gettext("Variable Set"), type = "string")
  table$addColumnInfo(name = "validN", title = gettext("N"), overtitle = gettext("Valid"), type = "integer")
  table$addColumnInfo(
    name = "validPct", title = gettext("Percent"), overtitle = gettext("Valid"),
    type = "number", format = "dp:1"
  )
  table$addColumnInfo(name = "missingN", title = gettext("N"), overtitle = gettext("Missing"), type = "integer")
  table$addColumnInfo(
    name = "missingPct", title = gettext("Percent"), overtitle = gettext("Missing"),
    type = "number", format = "dp:1"
  )
  table$addColumnInfo(name = "totalN", title = gettext("N"), overtitle = gettext("Total"), type = "integer")
  table$addColumnInfo(
    name = "totalPct", title = gettext("Percent"), overtitle = gettext("Total"),
    type = "number", format = "dp:1"
  )
}

.mrCreateFrequencyCaseSummary <- function(sets, ready, options) {

  table <- createJaspTable(gettext("Case Summary"))
  table$position <- 1L
  .mrAddCaseSummaryColumns(table)

  if (!ready) {
    table$addFootnote(gettext(
      "Assign variables to the variable sets to run the analysis."
    ))
    return(table)
  }

  rows <- lapply(sets, function(set) {
    total <- set$nCases + set$nMissing
    list(
      set        = set$label,
      validN     = set$nCases,
      validPct   = if (total > 0L) set$nCases / total * 100 else NA_real_,
      missingN   = set$nMissing,
      missingPct = if (total > 0L) set$nMissing / total * 100 else NA_real_,
      totalN     = total,
      totalPct   = if (total > 0L) 100 else NA_real_
    )
  })
  table$addRows(rows)

  if (options[["setCoding"]] == "multivalued") {
    table$addFootnote(gettext(
      "A case is missing for a multi-valued variable set if none of its variables contains a valid response."
    ))
  } else if (options[["setCoding"]] == "dichotomous") {
    if (options[["excludeListwiseDichotomies"]]) {
      table$addFootnote(gettext(
        "Cases with a missing value on any variable of a multiple dichotomy set are excluded from that multiple dichotomy set."
      ))
    } else {
      table$addFootnote(gettext(
        "By default, a case is missing for a multiple dichotomy set if no variable contains the counted value."
      ))
    }
  } else {
    if (options[["excludeListwiseCategories"]]) {
      table$addFootnote(gettext(
        "Cases with a missing or out-of-range value on any variable of a multiple category set are excluded."
      ))
    } else {
      table$addFootnote(gettext(
        "By default, a case is missing for a multiple category set if none of its variables has a valid value."
      ))
    }
  }

  for (set in sets)
    for (warning in set$warnings)
      table$addFootnote(warning)

  table
}

.mrCreateFrequencyTable <- function(set, options) {

  title <- if (is.null(set)) gettext("Frequencies")
           else gettextf("Frequencies: %s", set$label)

  table <- createJaspTable(title)
  table$position <- 2L
  table$addColumnInfo(name = "response", title = gettext("Response"), type = "string")
  table$addColumnInfo(name = "n", title = gettext("N"), type = "integer")
  if (options[["freqResponsePct"]])
    table$addColumnInfo(name = "pctResponse", title = gettext("Percent of Responses"), type = "number", format = "dp:1")
  if (options[["freqCasePct"]])
    table$addColumnInfo(name = "pctCase", title = gettext("Percent of Cases"), type = "number", format = "dp:1")

  if (is.null(set)) {
    table$addFootnote(gettext(
      "Assign variables to the variable sets to run the analysis."
    ))
    return(table)
  }

  rows <- vector("list", length(set$labels))
  for (i in seq_along(set$labels)) {
    row <- list(response = set$labels[i], n = set$counts[i])
    if (options[["freqResponsePct"]])
      row$pctResponse <- if (set$nResponses > 0L) set$counts[i] / set$nResponses * 100 else NA_real_
    if (options[["freqCasePct"]])
      row$pctCase <- if (set$nCases > 0L) set$counts[i] / set$nCases * 100 else NA_real_
    rows[[i]] <- row
  }

  if (options[["freqTotal"]]) {
    totalRow <- list(response = gettext("Total"), n = set$nResponses)
    if (options[["freqResponsePct"]])
      totalRow$pctResponse <- if (set$nResponses > 0L) 100 else NA_real_
    if (options[["freqCasePct"]])
      totalRow$pctCase <- if (set$nCases > 0L) set$nResponses / set$nCases * 100 else NA_real_
    rows[[length(rows) + 1L]] <- totalRow
  }

  table$addRows(rows)

  if (set$type == "dichotomous") {
    countedValue <- trimws(as.character(options[["responseValue"]]))
    table$addFootnote(gettextf("Dichotomy group tabulated at value %s.", countedValue))
  } else if (set$type == "multivalued") {
    separator <- .mrOptionValue(options[["separator"]])
    table$addFootnote(gettextf("Multi-valued responses were separated by '%s'.", separator))
    if (isFALSE(as.logical(options[["emptyAsMissing"]])))
      table$addFootnote(gettext("Empty responses were counted as cases with no selected values."))
    else
      table$addFootnote(gettext("Empty responses were treated as missing."))
  }

  table
}

# ---------------
# Crosstabs
# ---------------

.mrCrosstabTables <- function(jaspResults, dataset, options, sets) {

  if (is.null(jaspResults[["crosstabContainer"]])) {
    container <- createJaspContainer(gettext("Multiple Response Crosstabs"))
    container$dependOn(c(
      "crosstabs", "crosstabRows", "crosstabColumns", "crosstabLayers",
      "crosstabRowPct", "crosstabColPct", "crosstabTotalPct", "crosstabBase",
      "crosstabMatchVariables", "crosstabOrder", "freqTotal",
      "crosstabPlot", "crosstabPlotValues", "crosstabPlotXAxis", "crosstabPlotBars",
      "crosstabPlotReverseStack", "crosstabPlotHorizontal", "crosstabPlotLabels",
      .MR_SET_DEPS, .MR_MISSING_DEPS
    ))
    container$position <- 2L
    jaspResults[["crosstabContainer"]] <- container
  }
  container <- jaspResults[["crosstabContainer"]]

  rowItems   <- .mrResolveCrosstabItems(.mrListValues(options[["crosstabRows"]]), dataset, sets)
  colItems   <- .mrResolveCrosstabItems(.mrListValues(options[["crosstabColumns"]]), dataset, sets)
  layerItems <- .mrResolveCrosstabItems(.mrListValues(options[["crosstabLayers"]]), dataset, sets)

  if (length(rowItems) == 0L || length(colItems) == 0L) {
    if (is.null(container[["crosstabPlaceholder"]]))
      container[["crosstabPlaceholder"]] <- .mrCreateCrosstabPlaceholder(gettext(
        "Drag variables or variable sets into Row(s) and Column(s) to build the crosstabulation."
      ))
    return(invisible(NULL))
  }

  n <- nrow(dataset)
  layerCombinations <- .mrLayerCombinations(layerItems, n)
  if (length(layerCombinations) == 0L) {
    if (is.null(container[["crosstabPlaceholder"]]))
      container[["crosstabPlaceholder"]] <- .mrCreateCrosstabPlaceholder(gettext(
        "The layer selection has no valid categories."
      ))
    return(invisible(NULL))
  }

  combinations <- list()
  for (row in rowItems) {
    for (col in colItems) {
      for (layer in layerCombinations) {
        combinations[[length(combinations) + 1L]] <- list(
          rowItem     = row$item,
          colItem     = col$item,
          rowIsSet    = row$isSet,
          colIsSet    = col$isSet,
          layerMask   = layer$mask,
          layerLabels = layer$labels
        )
      }
    }
  }

  if (is.null(container[["crosstabCaseSummary"]])) {
    summaryTable <- createJaspTable(gettext("Case Summary"))
    summaryTable$position <- 1L
    .mrAddCaseSummaryColumns(summaryTable)
    container[["crosstabCaseSummary"]] <- summaryTable
  }
  summaryTable <- container[["crosstabCaseSummary"]]

  summaryRows <- list()
  for (combination in combinations) {
    tableValid <- combination$layerMask & combination$rowItem$caseValid & combination$colItem$caseValid
    totalN     <- sum(combination$layerMask)
    validN     <- sum(tableValid)
    missingN   <- totalN - validN

    pairLabel <- gettextf("%1$s * %2$s", combination$rowItem$label, combination$colItem$label)
    if (length(combination$layerLabels) > 0L)
      pairLabel <- gettextf("%1$s (Layer: %2$s)", pairLabel, paste(combination$layerLabels, collapse = ", "))

    summaryRows[[length(summaryRows) + 1L]] <- list(
      set        = pairLabel,
      validN     = validN,
      validPct   = if (totalN > 0L) validN / totalN * 100 else NA_real_,
      missingN   = missingN,
      missingPct = if (totalN > 0L) missingN / totalN * 100 else NA_real_,
      totalN     = totalN,
      totalPct   = if (totalN > 0L) 100 else NA_real_
    )
  }
  summaryTable$addRows(summaryRows)

  if (.mrOptionValue(options[["crosstabBase"]]) == "cases") {
    summaryTable$addFootnote(gettext("Percentages and totals are based on respondents (cases)."))
  } else {
    summaryTable$addFootnote(gettext("Percentages and totals are based on responses."))
  }

  if (length(layerItems) > 0L) {
    layerValid <- lapply(layerItems, function(layer) {
      item <- layer$item
      if (identical(item$type, "variable"))
        !is.na(item$codes)
      else
        rowSums(item$presenceMat) > 0L
    })
    missingLayer <- sum(!Reduce(`&`, layerValid))
    if (missingLayer > 0L)
      summaryTable$addFootnote(gettextf(
        "Cases with a missing value on a layer variable (%s cases) are not shown.", missingLayer
      ))
  }

  anySet <- any(vapply(combinations, function(combination) {
    combination$rowIsSet || combination$colIsSet
  }, logical(1L)))

  if (anySet) {
    if (options[["setCoding"]] == "multivalued") {
      summaryTable$addFootnote(gettext(
        "A case is missing for a multi-valued variable set if none of its variables contains a valid response."
      ))
    } else if (options[["setCoding"]] == "dichotomous") {
      if (options[["excludeListwiseDichotomies"]]) {
        summaryTable$addFootnote(gettext(
          "Cases with a missing value on any variable of a multiple dichotomy set are excluded from that multiple dichotomy set."
        ))
      } else {
        summaryTable$addFootnote(gettext(
          "By default, a case is missing for a multiple dichotomy set if no variable contains the counted value."
        ))
      }
    } else {
      if (options[["excludeListwiseCategories"]]) {
        summaryTable$addFootnote(gettext(
          "Cases with a missing or out-of-range value on any variable of a multiple category set are excluded."
        ))
      } else {
        summaryTable$addFootnote(gettext(
          "By default, a case is missing for a multiple category set if none of its variables has a valid value."
        ))
      }
    }
  } else {
    summaryTable$addFootnote(gettext("Cases with a missing value on either variable are excluded."))
  }

  tablePosition <- 2L
  for (i in seq_along(combinations)) {
    combination <- combinations[[i]]
    tableValid <- combination$layerMask & combination$rowItem$caseValid & combination$colItem$caseValid
    settings   <- .mrCrosstabSettings(options, combination)

    countMat <- .mrCrosstabCounts(
      combination$rowItem, combination$colItem, tableValid, settings$matching
    )
    combination$rowItem <- .mrOrderItem(
      combination$rowItem, options[["crosstabOrder"]], counts = rowSums(countMat)
    )

    title <- gettextf(
      "Crosstabulation: %1$s * %2$s",
      combination$rowItem$label, combination$colItem$label
    )
    if (length(combination$layerLabels) > 0L)
      title <- gettextf("%1$s (Layer: %2$s)", title, paste(combination$layerLabels, collapse = ", "))

    key <- paste0("crosstabTable_", i)
    if (is.null(container[[key]])) {
      table <- .mrCreateCrosstabTable(title, combination, settings, options, tableValid)
      table$position <- tablePosition
      container[[key]] <- table
    } else {
      container[[key]]$position <- tablePosition
    }
    tablePosition <- tablePosition + 1L

    if (isTRUE(as.logical(options[["crosstabPlot"]]))) {
      plotKey <- paste0("crosstabPlot_", i)
      if (is.null(container[[plotKey]])) {
        plotTitle <- gettextf(
          "Crosstabulation Plot: %1$s * %2$s",
          combination$rowItem$label, combination$colItem$label
        )
        if (length(combination$layerLabels) > 0L)
          plotTitle <- gettextf(
            "%1$s (Layer: %2$s)", plotTitle, paste(combination$layerLabels, collapse = ", ")
          )
        plot <- .mrCreateCrosstabPlot(plotTitle, combination, settings, options, tableValid)
        plot$position <- tablePosition
        container[[plotKey]] <- plot
      }
      tablePosition <- tablePosition + 1L
    }
  }

  invisible(NULL)
}

.mrCreateCrosstabPlot <- function(title, config, settings, options, tableValid) {

  width  <- if (is.null(options[["plotWidth"]])) 480 else as.numeric(options[["plotWidth"]])
  height <- if (is.null(options[["plotHeight"]])) 320 else as.numeric(options[["plotHeight"]])
  plot <- createJaspPlot(title = title, width = width, height = height)

  plotOut <- try(.mrCrosstabPlotObject(config, settings, options, tableValid))
  if (jaspBase::isTryError(plotOut)) {
    plot$setError(jaspBase::.extractErrorMessage(plotOut))
    return(plot)
  }

  plot$plotObject <- plotOut
  plot
}

.mrCrosstabPlotObject <- function(config, settings, options, tableValid) {

  rowItem <- config$rowItem
  colItem <- config$colItem
  nRow    <- length(rowItem$labels)
  nCol    <- length(colItem$labels)

  countMat <- .mrCrosstabCounts(rowItem, colItem, tableValid, settings$matching)
  plotValues <- .mrOptionValue(options[["crosstabPlotValues"]])
  if (!plotValues %in% c("counts", "cases", "responses", "rows"))
    plotValues <- "counts"

  isPct <- plotValues != "counts"
  if (plotValues == "counts") {
    values <- countMat
    yLabel <- gettext("Count")
  } else if (plotValues == "cases") {
    bases <- .mrMaskedColSums(colItem$presenceMat, tableValid)
    values <- .mrPercentMatrix(countMat, bases, byRow = FALSE)
    yLabel <- gettext("Percent of Cases")
  } else if (plotValues == "responses") {
    bases <- colSums(countMat)
    values <- .mrPercentMatrix(countMat, bases, byRow = FALSE)
    yLabel <- gettext("Percent of Responses")
  } else {
    bases <- rowSums(countMat)
    values <- .mrPercentMatrix(countMat, bases, byRow = TRUE)
    yLabel <- gettext("Percent by Row")
  }

  rowLabels <- as.character(rowItem$labels)
  colLabels <- as.character(colItem$labels)
  plotData <- data.frame(
    Row    = factor(rep(rowLabels, times = nCol), levels = rowLabels),
    Column = factor(rep(colLabels, each = nRow), levels = colLabels),
    Value  = as.vector(values)
  )
  plotData <- plotData[!is.na(plotData$Value), , drop = FALSE]
  if (nrow(plotData) == 0L)
    return(.mrEmptyPlot())

  xAxis <- .mrOptionValue(options[["crosstabPlotXAxis"]])
  if (!xAxis %in% c("columns", "rows"))
    xAxis <- "columns"
  if (xAxis == "columns") {
    plotData$X      <- plotData$Column
    plotData$Group  <- plotData$Row
    xLabel          <- colItem$label
    fillLabel       <- rowItem$label
  } else {
    plotData$X      <- plotData$Row
    plotData$Group  <- plotData$Column
    xLabel          <- rowItem$label
    fillLabel       <- colItem$label
  }

  if (isPct) {
    plotData$Label <- ifelse(
      plotData$Value == 0,
      "",
      paste0(formatC(plotData$Value, format = "f", digits = 1), "%")
    )
  } else {
    plotData$Label <- ifelse(
      plotData$Value == 0,
      "",
      format(round(plotData$Value), trim = TRUE, nmax = 10)
    )
  }

  barType <- .mrOptionValue(options[["crosstabPlotBars"]])
  stacked <- identical(barType, "stacked")
  reverse <- stacked && isTRUE(as.logical(options[["crosstabPlotReverseStack"]]))
  showLabels <- isTRUE(as.logical(options[["crosstabPlotLabels"]]))
  horizontal <- isTRUE(as.logical(options[["crosstabPlotHorizontal"]]))

  position <- if (stacked) {
    ggplot2::position_stack(reverse = reverse)
  } else {
    ggplot2::position_dodge(width = 0.85)
  }

  plotObj <- ggplot2::ggplot(
    plotData,
    ggplot2::aes(x = X, y = Value, fill = Group)
  ) +
    ggplot2::geom_col(position = position, width = 0.75) +
    jaspGraphs::scale_JASPfill_discrete() +
    ggplot2::labs(x = xLabel, y = yLabel, fill = fillLabel)

  if (showLabels) {
    labelPosition <- if (stacked) {
      ggplot2::position_stack(vjust = 0.5, reverse = reverse)
    } else {
      ggplot2::position_dodge(width = 0.85)
    }
    plotObj <- plotObj + ggplot2::geom_text(
      ggplot2::aes(label = Label),
      position = labelPosition,
      vjust    = if (stacked || horizontal) 0.5 else -0.4,
      hjust    = if (horizontal && !stacked) -0.1 else 0.5,
      size     = 3.1
    )
  }

  if (isPct) {
    plotObj <- plotObj + ggplot2::scale_y_continuous(
      name   = yLabel,
      labels = function(x) paste0(format(x, trim = TRUE), "%"),
      expand = ggplot2::expansion(mult = c(0, if (showLabels) 0.12 else 0.05))
    )
  } else {
    plotObj <- plotObj + ggplot2::scale_y_continuous(
      name   = yLabel,
      expand = ggplot2::expansion(mult = c(0, if (showLabels) 0.12 else 0.05))
    )
  }

  if (horizontal)
    plotObj <- plotObj + ggplot2::coord_flip()

  plotObj +
    jaspGraphs::geom_rangeframe() +
    jaspGraphs::themeJaspRaw(legend.position = "right")
}

.mrPercentMatrix <- function(countMat, bases, byRow = FALSE) {

  out <- matrix(NA_real_, nrow = nrow(countMat), ncol = ncol(countMat))
  if (byRow) {
    for (i in seq_len(nrow(countMat)))
      if (bases[i] > 0)
        out[i, ] <- countMat[i, ] / bases[i] * 100
  } else {
    for (j in seq_len(ncol(countMat)))
      if (bases[j] > 0)
        out[, j] <- countMat[, j] / bases[j] * 100
  }
  out
}

.mrCreateCrosstabPlaceholder <- function(message) {

  table <- createJaspTable(gettext("Crosstabulation"))
  table$position <- 2L
  table$addColumnInfo(name = "rowLabel", title = "", type = "string")
  table$addColumnInfo(name = "statLabel", title = "", type = "string")
  table$addFootnote(message)
  table
}

.mrResolveCrosstabItem <- function(value, dataset, sets) {

  set <- .mrFindSet(sets, value)
  if (!is.null(set))
    return(list(item = set, isSet = TRUE))

  variable <- .mrSingleVariableItem(dataset, value)
  if (!is.null(variable))
    return(list(item = variable, isSet = FALSE))

  NULL
}

.mrResolveCrosstabItems <- function(values, dataset, sets) {

  out <- list()
  for (value in values) {
    resolved <- .mrResolveCrosstabItem(value, dataset, sets)
    if (!is.null(resolved))
      out[[length(out) + 1L]] <- resolved
  }
  out
}

.mrLayerCombinations <- function(layerItems, n) {

  combinations <- list(list(mask = rep(TRUE, n), labels = character(0L)))

  for (layer in layerItems) {
    item <- layer$item
    if (length(item$labels) == 0L)
      next

    levelMasks <- lapply(seq_along(item$labels), function(j) {
      if (identical(item$type, "variable"))
        !is.na(item$codes) & item$codes == j
      else
        item$presenceMat[, j]
    })

    newCombinations <- list()
    for (combination in combinations) {
      for (j in seq_along(item$labels)) {
        mask <- combination$mask & levelMasks[[j]]
        if (!any(mask))
          next
        label <- gettextf("%1$s = %2$s", item$label, item$labels[j])
        newCombinations[[length(newCombinations) + 1L]] <- list(
          mask   = mask,
          labels = c(combination$labels, label)
        )
      }
    }
    combinations <- newCombinations
    if (length(combinations) == 0L)
      break
  }

  combinations
}

.mrCrosstabSettings <- function(options, config) {

  matching <- options[["crosstabMatchVariables"]] &&
    config$rowIsSet && config$colIsSet &&
    config$rowItem$type == "category" && config$colItem$type == "category"

  base <- .mrOptionValue(options[["crosstabBase"]])
  if (matching)
    base <- "responses"

  list(
    rowPct      = options[["crosstabRowPct"]],
    colPct      = options[["crosstabColPct"]],
    totalPct    = options[["crosstabTotalPct"]],
    showTotals  = options[["freqTotal"]],
    base        = base,
    matching    = matching
  )
}

.mrCrosstabCounts <- function(rowItem, colItem, tableValid, matching) {

  nRow <- length(rowItem$labels)
  nCol <- length(colItem$labels)

  if (matching) {
    nPairs   <- min(length(rowItem$vars), length(colItem$vars))
    countMat <- matrix(0L, nrow = nRow, ncol = nCol)
    if (nPairs > 0L) {
      for (i in seq_len(nPairs)) {
        rowIndex <- rowItem$slotIndices[, i]
        colIndex <- colItem$slotIndices[, i]
        keep     <- tableValid & !is.na(rowIndex) & !is.na(colIndex)
        if (any(keep)) {
          cellIndex <- (colIndex[keep] - 1L) * nRow + rowIndex[keep]
          counts    <- tabulate(cellIndex, nbins = nRow * nCol)
          countMat  <- countMat + matrix(counts, nrow = nRow, ncol = nCol)
        }
      }
    }
    storage.mode(countMat) <- "integer"
    return(countMat)
  }

  validRows <- which(tableValid)
  if (length(validRows) == 0L || nRow == 0L || nCol == 0L)
    return(matrix(0L, nrow = nRow, ncol = nCol))

  rowMat <- rowItem$countMat[validRows, , drop = FALSE]
  colMat <- colItem$countMat[validRows, , drop = FALSE]
  countMat <- crossprod(rowMat, colMat)
  matrix(as.integer(countMat), nrow = nRow, ncol = nCol)
}

.mrMaskedColSums <- function(mat, mask) {

  if (is.null(mat) || ncol(mat) == 0L)
    return(rep(0, 0L))
  if (!any(mask))
    return(rep(0, ncol(mat)))
  colSums(mat[mask, , drop = FALSE])
}

.mrMixedRow <- function(value, type, format = NULL) {

  if (type == "integer")
    return(jaspBase::createMixedRow(value = as.integer(value), type = "integer"))

  if (type == "number") {
    if (length(value) == 0L || is.na(value) || !is.finite(value))
      return(jaspBase::createMixedRow(value = "", type = "string"))
    return(jaspBase::createMixedRow(value = as.numeric(value), type = "number", format = format))
  }

  jaspBase::createMixedRow(value = as.character(value), type = "string")
}

.mrCreateCrosstabTable <- function(title, config, settings, options, tableValid) {

  rowItem <- config$rowItem
  colItem <- config$colItem

  countMat <- .mrCrosstabCounts(rowItem, colItem, tableValid, settings$matching)
  nRow     <- length(rowItem$labels)
  nCol     <- length(colItem$labels)

  if (settings$base == "cases") {
    rowBase   <- .mrMaskedColSums(rowItem$presenceMat, tableValid)
    colBase   <- .mrMaskedColSums(colItem$presenceMat, tableValid)
    grandBase <- sum(tableValid)
  } else {
    rowBase   <- rowSums(countMat)
    colBase   <- colSums(countMat)
    grandBase <- sum(countMat)
  }

  table <- createJaspTable(title)
  table$addColumnInfo(name = "rowLabel", title = rowItem$label, type = "string", combine = TRUE)
  table$addColumnInfo(name = "statLabel", title = "", type = "string")

  for (j in seq_len(nCol))
    table$addColumnInfo(
      name      = paste0("col", j),
      title     = as.character(colItem$labels[j]),
      type      = "mixed",
      overtitle = colItem$label
    )
  if (settings$showTotals)
    table$addColumnInfo(name = "rowTotal", title = gettext("Total"), type = "mixed")

  rows <- list()
  for (i in seq_len(nRow)) {
    countRow <- list(rowLabel = as.character(rowItem$labels[i]), statLabel = gettext("Count"))
    for (j in seq_len(nCol))
      countRow[[paste0("col", j)]] <- .mrMixedRow(countMat[i, j], "integer")
    if (settings$showTotals)
      countRow$rowTotal <- .mrMixedRow(rowBase[i], "integer")
    rows[[length(rows) + 1L]] <- countRow

    if (settings$rowPct) {
      pctRow <- list(rowLabel = as.character(rowItem$labels[i]), statLabel = gettext("Row %"))
      for (j in seq_len(nCol))
        pctRow[[paste0("col", j)]] <- .mrMixedRow(
          if (rowBase[i] > 0) countMat[i, j] / rowBase[i] * 100 else NA_real_, "number", "dp:1"
        )
      if (settings$showTotals)
        pctRow$rowTotal <- .mrMixedRow(
          if (rowBase[i] > 0) 100 else NA_real_, "number", "dp:1"
        )
      rows[[length(rows) + 1L]] <- pctRow
    }

    if (settings$colPct) {
      pctRow <- list(rowLabel = as.character(rowItem$labels[i]), statLabel = gettext("Column %"))
      for (j in seq_len(nCol))
        pctRow[[paste0("col", j)]] <- .mrMixedRow(
          if (colBase[j] > 0) countMat[i, j] / colBase[j] * 100 else NA_real_, "number", "dp:1"
        )
      if (settings$showTotals)
        pctRow$rowTotal <- .mrMixedRow(
          if (grandBase > 0) rowBase[i] / grandBase * 100 else NA_real_, "number", "dp:1"
        )
      rows[[length(rows) + 1L]] <- pctRow
    }

    if (settings$totalPct) {
      pctRow <- list(rowLabel = as.character(rowItem$labels[i]), statLabel = gettext("Total %"))
      for (j in seq_len(nCol))
        pctRow[[paste0("col", j)]] <- .mrMixedRow(
          if (grandBase > 0) countMat[i, j] / grandBase * 100 else NA_real_, "number", "dp:1"
        )
      if (settings$showTotals)
        pctRow$rowTotal <- .mrMixedRow(
          if (grandBase > 0) rowBase[i] / grandBase * 100 else NA_real_, "number", "dp:1"
        )
      rows[[length(rows) + 1L]] <- pctRow
    }
  }

  if (settings$showTotals) {
    totalRow <- list(rowLabel = gettext("Total"), statLabel = gettext("Count"))
    for (j in seq_len(nCol))
      totalRow[[paste0("col", j)]] <- .mrMixedRow(colBase[j], "integer")
    totalRow$rowTotal <- .mrMixedRow(grandBase, "integer")
    rows[[length(rows) + 1L]] <- totalRow
  }

  table$addRows(rows)

  if ((config$rowIsSet || config$colIsSet) && options[["setCoding"]] == "dichotomous") {
    countedValue <- trimws(as.character(options[["responseValue"]]))
    table$addFootnote(gettextf("Dichotomy group tabulated at value %s.", countedValue))
  } else if ((config$rowIsSet || config$colIsSet) && options[["setCoding"]] == "multivalued") {
    separator <- .mrOptionValue(options[["separator"]])
    table$addFootnote(gettextf("Multi-valued responses were separated by '%s'.", separator))
    if (isFALSE(as.logical(options[["emptyAsMissing"]])))
      table$addFootnote(gettext("Empty responses were counted as cases with no selected values."))
    else
      table$addFootnote(gettext("Empty responses were treated as missing."))
  }

  if (settings$matching) {
    table$addFootnote(gettext(
      "Variables were matched across the two variable sets; percentages and totals are based on responses."
    ))
    if (length(rowItem$vars) != length(colItem$vars))
      table$addFootnote(gettextf(
        "The two variable sets have different numbers of variables; only the first %d pairs were matched.",
        min(length(rowItem$vars), length(colItem$vars))
      ))
  }

  if (settings$base == "cases")
    table$addFootnote(gettext("Percentages and totals are based on respondents."))
  else
    table$addFootnote(gettext("Percentages and totals are based on responses."))

  for (set in list(if (config$rowIsSet) rowItem else NULL, if (config$colIsSet) colItem else NULL)) {
    if (is.null(set))
      next
    for (warning in set$warnings)
      table$addFootnote(warning)
  }

  table
}
