#
# Copyright (C) 2013-2026 University of Amsterdam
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

.rmRobustDependentName <- "JaspColumn_.dependent._Encoded"
.rmRobustSubjectName   <- "JaspColumn_.subject._Encoded"

.rmRobustDeps <- c("repeatedMeasuresCells", "repeatedMeasuresFactors",
                    "betweenSubjectFactors", "robustMethod",
                    "trimProportion", "bootstrapSamples")

AnovaRepeatedMeasuresInternal <- function(jaspResults, dataset, options) {
  ready <- all(options$repeatedMeasuresCells != "")

  # Convert wide to long format
  longData <- .rmRobustReadData(dataset, options, ready)
  if (isTryError(longData))
    .quitAnalysis(gettextf("Error while loading data: %s", .extractErrorMessage(longData)))

  .rmRobustCheckErrors(longData, dataset, options, ready)

  rmResults <- .rmRobustComputeResults(jaspResults, longData, dataset, options, ready)

  .rmRobustTableMain(jaspResults, options, rmResults, ready)

  .rmRobustDescriptivesTable(jaspResults, longData, options, ready)

  .rmRobustPostHocTable(jaspResults, longData, options, rmResults, ready)

  .rmRobustDescriptivesPlots(jaspResults, longData, options, ready)

  .rmRobustRainCloudPlots(jaspResults, longData, options, ready)
}

# Entry point for JASP (func: "AnovaRepeatedMeasuresRobust" in Description.qml)
AnovaRepeatedMeasuresRobustInternal <- AnovaRepeatedMeasuresInternal


# ---- Wide to Long conversion ----

.rmRobustReadData <- function(dataset, options, ready) {
  if (!ready)
    return(dataset)

  rm.vars    <- unlist(options$repeatedMeasuresCells)
  bs.factors <- unlist(options$betweenSubjectFactors)
  bs.factors <- bs.factors[nzchar(bs.factors)]
  rm.factors <- options$repeatedMeasuresFactors

  dataset <- .rmRobustCellsAsNumeric(dataset, rm.vars)
  dataset <- jaspBase::excludeNaListwise(dataset, columns = c(rm.vars, bs.factors))
  dataset <- droplevels(dataset)

  longData <- try(
    .shortToLong(dataset, rm.factors, rm.vars, bs.factors,
                 dependentName = .rmRobustDependentName, subjectName = .rmRobustSubjectName),
    silent = TRUE
  )

  return(longData)
}


# The RM cells field sends no types, so with preloadData a cell column that is ordinal or nominal in the data
# reaches R as a factor whose levels are its labels. Labels that are numbers (by default the label of 3 is "3") are
# used as the values. Text labels (3 = "often") hide the values, so ask for the column to be set to Scale instead of
# reading the labels as missing. As jaspAnova's .rmCellsAsNumeric(); can go once the RM cells option carries types.
.rmRobustCellsAsNumeric <- function(dataset, cells) {
  for (cell in intersect(cells, names(dataset))) {
    if (!is.factor(dataset[[cell]]))
      next

    values <- suppressWarnings(as.numeric(as.character(dataset[[cell]])))
    if (anyNA(values[!is.na(dataset[[cell]])]))
      .quitAnalysis(gettextf("The repeated measures cell %s has labels that are not numbers. Set its type to Scale in the data, so that its values are used.",
                             decodeColNames(cell)))

    dataset[[cell]] <- values
  }
  return(dataset)
}


# ---- Error checking ----

.rmRobustCheckErrors <- function(longData, dataset, options, ready) {
  if (!ready) return()

  nRMFactors <- length(options$repeatedMeasuresFactors)

  if (nRMFactors > 1)
    .quitAnalysis(gettext("Robust repeated measures ANOVA currently supports only one within-subjects factor."))
}


# ---- Compute results ----

.rmRobustComputeResults <- function(jaspResults, longData, dataset, options, ready) {
  if (!ready) return()
  if (!is.null(jaspResults[["stateRMRobustResults"]])) return(jaspResults[["stateRMRobustResults"]]$object)

  method    <- options$robustMethod
  tr        <- options$trimProportion
  nboot     <- options$bootstrapSamples
  # betweenSubjectFactors holds a single variable; it is "" when none is assigned
  hasBetween <- options[["betweenSubjectFactors"]] != ""

  # Median-based robust RM ANOVA has no clean WRS2 analogue. The QML hides the
  # option, but the value can persist from a prior non-RM analysis, so guard
  # explicitly to avoid silently falling through to trimmed-mean behaviour.
  if (identical(method, "medians"))
    .quitAnalysis(gettext("Median-based robust analysis is not currently supported for repeated measures designs. Please select Trimmed Means or Trimmed Means + Bootstrap."))

  depVar      <- .rmRobustDependentName
  subjectVar  <- .rmRobustSubjectName

  # Get the single RM factor name from the long data
  rmFactorName <- options$repeatedMeasuresFactors[[1]]$name

  if (hasBetween) {
    # Mixed design: between + within — use bwtrim / sppba+sppbb+sppbi.
    # WRS2 uses non-standard evaluation for `id`, so alias the subject column to
    # a stable name and reference it unquoted.
    bsFactor <- options[["betweenSubjectFactors"]]
    formula  <- as.formula(paste0("`", depVar, "` ~ `", bsFactor, "` * `", rmFactorName, "`"))
    longData$id <- longData[[subjectVar]]

    if (method == "trimmedMeansBootstrap") {
      resultA  <- try(WRS2::sppba(formula, id = id, data = longData, tr = tr, nboot = nboot), silent = TRUE)
      resultB  <- try(WRS2::sppbb(formula, id = id, data = longData, tr = tr, nboot = nboot), silent = TRUE)
      resultAB <- try(WRS2::sppbi(formula, id = id, data = longData, tr = tr, nboot = nboot), silent = TRUE)

      errors <- c()
      if (isTryError(resultA))  errors <- c(errors, paste("Between-subjects:", .rmRobustExtractError(resultA)))
      if (isTryError(resultB))  errors <- c(errors, paste("Within-subjects:",  .rmRobustExtractError(resultB)))
      if (isTryError(resultAB)) errors <- c(errors, paste("Interaction:",      .rmRobustExtractError(resultAB)))

      if (length(errors) > 0)
        .quitAnalysis(gettextf("Bootstrap mixed RM ANOVA failed:\n%s", paste(errors, collapse = "\n")))

      result <- list(between = resultA, within = resultB, interaction = resultAB)
    } else {
      result <- try(WRS2::bwtrim(formula, id = id, data = longData, tr = tr), silent = TRUE)
      if (isTryError(result))
        .quitAnalysis(gettextf("Mixed RM ANOVA failed: %s", .rmRobustExtractError(result)))
    }

    designType <- "mixed"
  } else {
    # Pure within-subjects design — use rmanova / rmanovab
    y      <- longData[[depVar]]
    groups <- longData[[rmFactorName]]
    blocks <- longData[[subjectVar]]

    if (method == "trimmedMeansBootstrap") {
      result <- try(WRS2::rmanovab(y = y, groups = groups, blocks = blocks, tr = tr, nboot = nboot), silent = TRUE)
    } else {
      result <- try(WRS2::rmanova(y = y, groups = groups, blocks = blocks, tr = tr), silent = TRUE)
    }

    if (isTryError(result))
      .quitAnalysis(gettextf("Robust RM ANOVA failed: %s", .rmRobustExtractError(result)))

    designType <- "within"
  }

  results <- list(result = result, method = method, designType = designType)

  state <- createJaspState(results)
  state$dependOn(.rmRobustDeps)
  jaspResults[["stateRMRobustResults"]] <- state

  return(results)
}


.rmRobustExtractError <- function(tryResult) {
  trimws(gsub("^Error.*?:\\s*", "", as.character(tryResult)))
}

# Defensive scalar extractor: handles NULL, 1xN matrices, named numerics, etc.
# Returns NA_real_ when nothing usable is available. This prevents the
# "[object] [object]" rendering when WRS2 hands us a structured return value
# in a column declared as type "number".
.rmRobustScalar <- function(x) {
  if (is.null(x)) return(NA_real_)
  vals <- suppressWarnings(as.numeric(unlist(x, use.names = FALSE)))
  vals <- vals[!is.na(vals)]
  if (length(vals) == 0L) return(NA_real_)
  vals[1]
}

# WRS2::bwtrim returns each effect's degrees of freedom as a length-2 numeric
# vector (e.g. `A.df = c(df1, df2)`), not two separate fields. Pull both
# elements; pad with NA if WRS2 ever returns a shorter vector.
.rmRobustDfPair <- function(x) {
  v <- suppressWarnings(as.numeric(unlist(x, use.names = FALSE)))
  v <- v[!is.na(v)]
  c(if (length(v) >= 1L) v[1] else NA_real_,
    if (length(v) >= 2L) v[2] else NA_real_)
}


# ---- Main table ----

.rmRobustTableMain <- function(jaspResults, options, rmResults, ready) {
  if (!is.null(jaspResults[["rmRobustTable"]])) return()

  rmTable <- createJaspTable(title = gettext("Robust Repeated Measures ANOVA"))
  rmTable$dependOn(.rmRobustDeps)
  rmTable$showSpecifiedColumnsOnly <- TRUE

  # df columns only meaningful for the (non-bootstrap) trimmed-means analyses.
  # `method` is the option value here (rmResults may be NULL pre-run), so the
  # column schema is decided up front.
  method     <- options$robustMethod
  showDf     <- identical(method, "trimmedMeans")

  rmTable$addColumnInfo(name = "effect", title = gettext("Effect"),         type = "string")
  rmTable$addColumnInfo(name = "test",   title = gettext("Test Statistic"), type = "number")
  if (showDf) {
    rmTable$addColumnInfo(name = "df1",  title = gettext("df1"),            type = "number")
    rmTable$addColumnInfo(name = "df2",  title = gettext("df2"),            type = "number")
  }
  rmTable$addColumnInfo(name = "p",      title = gettext("p"),              type = "pvalue")

  jaspResults[["rmRobustTable"]] <- rmTable

  if (!ready || is.null(rmResults)) return()

  designType <- rmResults$designType
  res        <- rmResults$result

  if (designType == "within") {
    # rmanova / rmanovab: single row
    rmFactorName <- options$repeatedMeasuresFactors[[1]]$name
    rmTable$addRows(.rmRobustWithinRow(rmFactorName, res, showDf))

  } else if (designType == "mixed") {
    bsFactor     <- options[["betweenSubjectFactors"]]
    rmFactorName <- options$repeatedMeasuresFactors[[1]]$name
    intName      <- paste(bsFactor, "\u273B", rmFactorName)

    if (method == "trimmedMeansBootstrap") {
      # sppba/sppbb/sppbi: bootstrap-derived; no df.
      rmTable$addRows(.rmRobustMixedBootstrapRow(bsFactor,     res$between,     showDf))
      rmTable$addRows(.rmRobustMixedBootstrapRow(rmFactorName, res$within,      showDf))
      rmTable$addRows(.rmRobustMixedBootstrapRow(intName,      res$interaction, showDf))
    } else {
      # bwtrim result: Qa/Qb/Qab + corresponding 2-vector df.
      adf  <- .rmRobustDfPair(res$A.df)
      bdf  <- .rmRobustDfPair(res$B.df)
      abdf <- .rmRobustDfPair(res$AB.df)
      rmTable$addRows(.rmRobustMixedRow(bsFactor,     res$Qa,  adf[1],  adf[2],  res$A.p.value,  showDf))
      rmTable$addRows(.rmRobustMixedRow(rmFactorName, res$Qb,  bdf[1],  bdf[2],  res$B.p.value,  showDf))
      rmTable$addRows(.rmRobustMixedRow(intName,      res$Qab, abdf[1], abdf[2], res$AB.p.value, showDf))
    }
  }

  if (method == "trimmedMeansBootstrap") {
    rmTable$addFootnote(gettextf(
      "Bootstrap with trimmed means (%.0f%% trimming, %d bootstrap samples).",
      options$trimProportion * 100, options$bootstrapSamples
    ))
    # WRS2::rmanovab returns a critical value instead of a p-value (reject H0
    # if test > crit at alpha = .05). Surface it so the empty p column is
    # not the only signal of significance.
    if (designType == "within") {
      critVal <- .rmRobustScalar(res$crit)
      if (!is.na(critVal))
        rmTable$addFootnote(gettextf(
          "Reject H₀ if the test statistic exceeds the critical value %.3f (α = .05); no p-value is reported by this bootstrap procedure.",
          critVal
        ))
    }
  } else {
    rmTable$addFootnote(gettextf("Trimmed means (%.0f%% trimming).",
                                  options$trimProportion * 100))
  }

  rmTable$addCitation(gettext("Wilcox, R. (2012). Introduction to Robust Estimation and Hypothesis Testing (3rd ed.). Elsevier."))
}


# Row builders. Each defensively extracts a scalar from whatever WRS2 returns,
# and includes df columns only when the calling table actually shows them.

.rmRobustWithinRow <- function(effectName, res, showDf) {
  row <- list(
    effect = effectName,
    test   = .rmRobustScalar(res$test),
    p      = .rmRobustScalar(res$p.value)
  )
  if (showDf) {
    row$df1 <- .rmRobustScalar(res$df1)
    row$df2 <- .rmRobustScalar(res$df2)
  }
  row
}

.rmRobustMixedRow <- function(effectName, test, df1, df2, p, showDf) {
  row <- list(
    effect = effectName,
    test   = .rmRobustScalar(test),
    p      = .rmRobustScalar(p)
  )
  if (showDf) {
    row$df1 <- .rmRobustScalar(df1)
    row$df2 <- .rmRobustScalar(df2)
  }
  row
}

.rmRobustMixedBootstrapRow <- function(effectName, res, showDf) {
  # sppba/sppbb/sppbi return objects with `p.value` and a test-statistic field
  # whose exact name varies across releases. Pull whichever is present.
  testStat <- if (!is.null(res$test)) res$test
              else if (!is.null(res$psihat)) res$psihat
              else if (!is.null(res$Q)) res$Q
              else NA_real_
  row <- list(
    effect = effectName,
    test   = .rmRobustScalar(testStat),
    p      = .rmRobustScalar(res$p.value)
  )
  if (showDf) {
    row$df1 <- NA_real_
    row$df2 <- NA_real_
  }
  row
}


# ---- Descriptives table ----

.rmRobustDescriptivesTable <- function(jaspResults, longData, options, ready) {
  if (!isTRUE(options$descriptivesTable)) return()
  if (!is.null(jaspResults[["descriptivesTable"]])) return()

  rmFactorName <- if (length(options$repeatedMeasuresFactors) > 0)
                    options$repeatedMeasuresFactors[[1]]$name else NULL
  bsFactors    <- unlist(options$betweenSubjectFactors)
  bsFactors    <- bsFactors[nzchar(bsFactors)]

  table <- createJaspTable(title = gettext("Descriptives"))
  table$dependOn(c("repeatedMeasuresCells", "repeatedMeasuresFactors",
                    "betweenSubjectFactors", "trimProportion", "descriptivesTable"))
  table$showSpecifiedColumnsOnly <- TRUE
  table$position <- 1.5

  if (!is.null(rmFactorName))
    table$addColumnInfo(name = rmFactorName, title = rmFactorName, type = "string", combine = TRUE)

  for (f in bsFactors)
    table$addColumnInfo(name = f, title = f, type = "string", combine = TRUE)

  .addRobustDescColumns(table)

  jaspResults[["descriptivesTable"]] <- table

  if (!ready || is.null(rmFactorName)) return()

  depVar <- .rmRobustDependentName
  tr     <- options$trimProportion

  groupVars <- c(rmFactorName, bsFactors)
  groupKeys <- do.call(interaction, c(lapply(groupVars, function(g) longData[[g]]), drop = TRUE))
  splits    <- split(longData[[depVar]], groupKeys)

  for (lvl in levels(groupKeys)) {
    parts <- strsplit(lvl, ".", fixed = TRUE)[[1]]
    row   <- as.list(setNames(parts, groupVars))
    stats <- .robustSummary(splits[[lvl]], tr)
    row$n        <- stats$n
    row$mean     <- stats$mean
    row$median   <- stats$median
    row$winsorSd <- stats$winsorSd
    row$mad      <- stats$mad
    table$addRows(row)
  }

  .robustDescFootnote(table, tr)
}


# ---- Post Hoc table ----

.rmRobustPostHocTable <- function(jaspResults, longData, options, rmResults, ready) {
  if (is.null(options$postHocTerms) || length(options$postHocTerms) == 0 || !ready || is.null(rmResults)) return()
  if (!is.null(jaspResults[["rmRobustPostHocContainer"]])) return()

  postHocContainer <- createJaspContainer(title = gettext("Post Hoc Tests"))
  postHocContainer$dependOn(c(.rmRobustDeps, "postHocTerms",
                               "postHocCorrectionHochberg", "postHocCorrectionBonferroni",
                               "postHocCorrectionHolm"))
  jaspResults[["rmRobustPostHocContainer"]] <- postHocContainer

  method     <- rmResults$method
  designType <- rmResults$designType
  tr         <- options$trimProportion
  nboot      <- options$bootstrapSamples

  depVar      <- .rmRobustDependentName
  subjectVar  <- .rmRobustSubjectName
  rmFactorName <- options$repeatedMeasuresFactors[[1]]$name

  for (postHocTerm in options$postHocTerms) {
    # postHocTerm may arrive as a list with `$components` or as a bare character vector;
    # normalise so the rest of the block can treat it uniformly.
    variables <- if (is.character(postHocTerm)) postHocTerm else unlist(postHocTerm$components, use.names = FALSE)
    termName  <- paste(variables, collapse = " \u273B ")

    myTitle <- gettextf("Post Hoc Comparisons - %s", termName)
    postHocTable <- createJaspTable(title = myTitle)
    postHocTable$showSpecifiedColumnsOnly <- TRUE

    postHocTable$addColumnInfo(name = "contrast_A", title = " ",                      type = "string", combine = TRUE)
    postHocTable$addColumnInfo(name = "contrast_B", title = " ",                      type = "string")
    postHocTable$addColumnInfo(name = "psihat",     title = gettext("\u0394 Trimmed Mean"), type = "number")
    postHocTable$addColumnInfo(name = "ciLower",    title = gettext("Lower"),          type = "number",
                               overtitle = gettextf("95%% CI"))
    postHocTable$addColumnInfo(name = "ciUpper",    title = gettext("Upper"),          type = "number",
                               overtitle = gettextf("95%% CI"))
    postHocTable$addColumnInfo(name = "p",          title = gettext("p"),              type = "pvalue")

    corrSpec <- list()
    if (isTRUE(options$postHocCorrectionHochberg))
      corrSpec[["p_hochberg"]]   <- list(method = "hochberg",   label = gettext("p<sub>Hochberg</sub>"))
    if (isTRUE(options$postHocCorrectionBonferroni))
      corrSpec[["p_bonferroni"]] <- list(method = "bonferroni", label = gettext("p<sub>Bonf</sub>"))
    if (isTRUE(options$postHocCorrectionHolm))
      corrSpec[["p_holm"]]       <- list(method = "holm",       label = gettext("p<sub>Holm</sub>"))

    for (corrName in names(corrSpec))
      postHocTable$addColumnInfo(name = corrName, title = corrSpec[[corrName]]$label, type = "pvalue")

    postHocContainer[[termName]] <- postHocTable

    # The post hoc terms come from repeatedMeasuresFactors only, and the analysis allows one RM factor,
    # so every term is that factor. Its name is not compared: the form encodes the factor name but not the term.

    y      <- longData[[depVar]]
    groups <- longData[[rmFactorName]]
    blocks <- longData[[subjectVar]]

    if (method == "trimmedMeansBootstrap") {
      phResult <- try(WRS2::pairdepb(y = y, groups = groups, blocks = blocks, tr = tr, nboot = nboot), silent = TRUE)
    } else {
      phResult <- try(WRS2::rmmcp(y = y, groups = groups, blocks = blocks, tr = tr), silent = TRUE)
    }

    if (isTryError(phResult)) {
      postHocTable$setError(gettextf("Post hoc tests failed: %s", .rmRobustExtractError(phResult)))
      next
    }

    # rmmcp/pairdepb return a list with comp matrix: columns [Group1, Group2, psihat, ci.lower, ci.upper, p.value]
    compMatrix <- phResult$comp
    lvls <- levels(groups)
    rawP <- compMatrix[, 6]

    adjusted <- lapply(corrSpec, function(s) p.adjust(rawP, method = s$method))

    for (i in seq_len(nrow(compMatrix))) {
      g1 <- as.integer(compMatrix[i, 1])
      g2 <- as.integer(compMatrix[i, 2])
      row <- list(
        contrast_A = lvls[g1],
        contrast_B = lvls[g2],
        psihat     = compMatrix[i, 3],
        ciLower    = compMatrix[i, 4],
        ciUpper    = compMatrix[i, 5],
        p          = compMatrix[i, 6]
      )
      for (corrName in names(adjusted))
        row[[corrName]] <- adjusted[[corrName]][i]
      postHocTable$addRows(row)
    }
  }
}


# ---- Descriptives Plots ----

.rmRobustDescriptivesPlots <- function(jaspResults, longData, options, ready) {
  if (options$descriptivePlotHorizontalAxis == "" || !ready) return()
  if (!is.null(jaspResults[["rmRobustDescriptivesPlotContainer"]])) return()

  plotContainer <- createJaspContainer(title = gettext("Descriptives Plots"))
  plotContainer$dependOn(c("repeatedMeasuresCells", "repeatedMeasuresFactors",
                            "betweenSubjectFactors", "descriptivePlotHorizontalAxis",
                            "descriptivePlotSeparateLines", "descriptivePlotSeparatePlot",
                            "descriptivePlotErrorBar", "descriptivePlotErrorBarType",
                            "descriptivePlotCiLevel"))
  jaspResults[["rmRobustDescriptivesPlotContainer"]] <- plotContainer

  horizontalAxis <- options$descriptivePlotHorizontalAxis
  separateLines  <- if (options$descriptivePlotSeparateLines != "") options$descriptivePlotSeparateLines else NULL
  separatePlot   <- if (options$descriptivePlotSeparatePlot != "")  options$descriptivePlotSeparatePlot  else NULL

  depVar <- .rmRobustDependentName
  groupVars <- c(horizontalAxis, separateLines, separatePlot)
  groupVars <- groupVars[!is.null(groupVars)]

  plotErrorBars <- isTRUE(options$descriptivePlotErrorBar)
  errorBarType  <- options$descriptivePlotErrorBarType
  ciLevel       <- options$descriptivePlotCiLevel

  summaryStat <- jaspTTests::.summarySE(as.data.frame(longData), measurevar = depVar,
                                        groupvars = groupVars, conf.interval = ciLevel,
                                        na.rm = TRUE, .drop = FALSE, errorBarType = errorBarType)

  plotLevels <- if (!is.null(separatePlot)) unique(longData[[separatePlot]]) else list(NULL)

  for (level in plotLevels) {
    plotTitle <- if (!is.null(level)) paste0(separatePlot, ": ", level) else ""
    subData  <- if (!is.null(level)) summaryStat[summaryStat[[separatePlot]] == level, ] else summaryStat

    plotObj <- createJaspPlot(title = plotTitle, width = 480, height = 320)

    p <- jaspGraphs::descriptivesPlot(
      x       = subData[[horizontalAxis]],
      y       = subData[[depVar]],
      ciLower = if (plotErrorBars) subData[[depVar]] - subData[["ci"]] else NULL,
      ciUpper = if (plotErrorBars) subData[[depVar]] + subData[["ci"]] else NULL,
      group   = if (!is.null(separateLines)) subData[[separateLines]] else NULL,
      xName   = horizontalAxis,
      yName   = "Dependent",
      groupName = separateLines
    )

    plotObj$plotObject <- p
    plotContainer[[paste0("plot_", level)]] <- plotObj
  }
}


# ---- Rain Cloud Plots ----

.rmRobustRainCloudPlots <- function(jaspResults, longData, options, ready) {
  if (options$rainCloudHorizontalAxis == "" || !ready) return()
  if (!is.null(jaspResults[["rmRobustRainCloudContainer"]])) return()

  rainCloudContainer <- createJaspContainer(title = gettext("Raincloud Plots"))
  rainCloudContainer$dependOn(c("repeatedMeasuresCells", "repeatedMeasuresFactors",
                                 "betweenSubjectFactors", "rainCloudHorizontalAxis",
                                 "rainCloudSeparatePlots"))
  jaspResults[["rmRobustRainCloudContainer"]] <- rainCloudContainer

  horizontalAxis <- options$rainCloudHorizontalAxis
  separatePlot   <- if (!is.null(options$rainCloudSeparatePlots) && options$rainCloudSeparatePlots != "")
                      options$rainCloudSeparatePlots else NULL

  depVar <- .rmRobustDependentName

  plotLevels <- if (!is.null(separatePlot)) unique(longData[[separatePlot]]) else list(NULL)

  for (level in plotLevels) {
    plotTitle <- if (!is.null(level)) paste0(separatePlot, ": ", level) else ""
    plotData  <- if (!is.null(level)) longData[longData[[separatePlot]] == level, ] else longData

    plotObj <- createJaspPlot(title = plotTitle, width = 480, height = 320)

    addLines <- !(horizontalAxis %in% unlist(options[["betweenSubjectFactors"]]))
    horiz <- if (!is.null(options$rainCloudHorizontalDisplay) && options$rainCloudHorizontalDisplay) TRUE else FALSE
    p <- try(jaspTTests::.descriptivesPlotsRainCloudFill(plotData, depVar, horizontalAxis, options[["rainCloudYAxisLabel"]], horizontalAxis, addLines, horiz, NULL))
    if (isTryError(p))
      plotObj$setError(.extractErrorMessage(p))
    else
      plotObj$plotObject <- p
    rainCloudContainer[[paste0("rainCloud_", level)]] <- plotObj
  }
}
