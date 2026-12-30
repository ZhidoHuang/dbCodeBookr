#' Write three-line tables to a Word document
#'
#' Write a data frame or analysis result as an editable Word table.
#' To add tables as you analyse your data,
#' start the document once, then use \code{append = TRUE} for each later call.
#'
#' @param x A data frame, a result of \code{\link{yyds_uni_analysis}},
#'   \code{\link{yyds_sub_analysis}} or \code{\link{yyds_prediction}}, or a
#'   list of tables. For univariable analysis the first (univariable) table
#'   is used. For a subgroup result the table component is used. A prediction
#'   result includes both performance and incremental measures when available.
#'   Pass \code{res$table} or \code{res$increment} to write just one of them.
#' @param file Path to a .docx file. Close the file in Word before appending.
#' @param title Optional title without the table number. By default, titles use
#'   the original variable names saved with the analysis. For multiple tables
#'   supply one title per input. A supplied title overrides the default.
#'   For a continuous subgroup analysis the exposure is appended to a custom
#'   title if absent, because it has no separate column in the table.
#' @param notes Extra footnotes, one character string per paragraph.
#'   For multiple inputs, supply a list with one entry per input. Use
#'   \code{NULL} for an entry that needs no extra note.
#'   For a prediction result the title and extra notes apply to performance.
#'   Pass the two data frames separately to customise both captions and notes.
#' @param append If \code{FALSE} (default), create or replace the file. If
#'   \code{TRUE}, add a new page to an existing Word file or start it when
#'   absent. Numbering continues from the number of existing tables. Running
#'   the same append call again adds another copy.
#' @param type Use \code{"auto"} for ordinary use. \code{"cox"} pairs named
#'   quartile (.q4 or .wq4) and continuous (.sd) Cox tables by exposure and
#'   model. These tables must include Model, Covariates, Events, n/N, HR
#'   (95% CI) and P for trend columns.
#'   \code{"tables"} keeps the elements of a list separate.
#' @param labels Optional named character vector for exposure and covariate
#'   labels in a paired Cox table. Unlabelled covariates keep their names.
#' @return The output path, invisibly. The analysis object is unchanged.
#' @details Requires the optional packages officer and flextable.
#'   No models are refitted. Results from \code{\link{yyds_svytable1}},
#'   \code{\link{yyds_uni_analysis}}, \code{\link{yyds_table2}},
#'   \code{\link{yyds_sub_analysis}} and \code{\link{yyds_prediction}}
#'   identify the table type and supply details for titles and notes through
#'   a table attribute. Pass the original R results.
#'   Older tables and spreadsheets can lack this information,
#'   in which case the caption may be generic. Named lists use their names as
#'   captions, except when the name identifies the grouping variable, exposure
#'   or outcome. For a baseline table from tableone, use a list named by the
#'   grouping variable, e.g. \code{list(age_group = baseline)}.
#'
#'   Paired Cox tables display observed event counts, estimates by quartile,
#'   trend tests and estimates per standard deviation. Adjustment notes come
#'   from the recorded covariates.
#'
#' For continuous exposures, the exposure name appears in the subgroup table
#' title. For categorical exposures, category and reference rows retain their
#' own counts without an additional total row. P values replace redundant
#' significance stars. Prediction tables combine AUC and C-index estimates with
#' their respective 95% confidence intervals. Time uses the supplied units.
#' Sample size and validation method appear in a note when constant. Fold
#' counts, base model variables and subgroup adjustments are reported when
#' recorded. Notes use the original variable names by default.
#' Other data frames keep their rows.
#' @examples
#' if (requireNamespace("officer", quietly = TRUE) &&
#'     requireNamespace("flextable", quietly = TRUE)) {
#'   path <- tempfile(fileext = ".docx")
#'   counts <- data.frame(Group = c("A", "B"), N = c(40, 51))
#'   ages <- data.frame(Group = c("A", "B"), Age = c(52.1, 53.7))
#'   yyds_docx(counts, path, title = "Participants")
#'   yyds_docx(ages, path, title = "Age by group",
#'               notes = "Age is reported in years.", append = TRUE)
#' }
#' @export
yyds_docx <- function(x, file, title = NULL, notes = NULL, append = FALSE,
                      type = c("auto", "cox", "tables"), labels = NULL) {
  type <- match.arg(type)
  if (tolower(tools::file_ext(file)) != "docx") {
    stop("Please specify a .docx file.")
  }
  if (!requireNamespace("officer", quietly = TRUE) ||
      !requireNamespace("flextable", quietly = TRUE)) {
    stop("Please install the officer and flextable packages to write Word tables.")
  }

  pages <- docx_pages(x, title, notes, type, labels)
  docx_write(pages, file, append)
  invisible(file)
}

docx_is_cox <- function(x) {
  is.list(x) && !is.data.frame(x) &&
    all(grepl("\\.(w?q4|sd)$", names(x))) &&
    any(grepl("\\.w?q4$", names(x))) && any(endsWith(names(x), ".sd"))
}

docx_is_result <- function(x) {
  if (is.data.frame(x)) return(TRUE)
  if (!is.list(x)) return(FALSE)
  if (is.data.frame(x[["单因素"]])) {
    return(all(names(x) %in% c("单因素", "多因素逐步后退法", "PH检验", "VIF检验", "提示")))
  }
  is.data.frame(x[["table"]]) &&
    (length(x) == 1L || any(c("plot", "predictions", "increment") %in% names(x)))
}

docx_pages <- function(x, title, notes, type, labels) {
  single <- is.data.frame(x) || type == "cox" ||
    (type == "auto" && (docx_is_result(x) || docx_is_cox(x)))
  if (single) x <- list(x)
  if (!is.list(x) || !length(x)) stop("Supply a data frame or a list of tables.")
  n <- length(x)
  if (is.null(title)) title <- rep("", n)
  if (!is.character(title) || length(title) != n || anyNA(title)) {
    stop("Provide one title per table, or name the tables in the list.")
  }
  if (is.null(notes)) notes <- vector("list", n)
  if (is.character(notes) && n == 1L) notes <- list(notes)
  if (!is.list(notes) || length(notes) != n) stop("Provide one notes entry per table.")

  blocks <- lapply(seq_along(x), function(i) {
    obj <- x[[i]]
    key <- if (is.null(names(x))) "" else names(x)[i]
    page <- if (type == "cox" || (type == "auto" && docx_is_cox(obj))) {
      docx_cox(obj, labels)
    } else {
      docx_frame(obj, key)
    }
    if (nzchar(key) && !key %in% page$variables) page$title <- key
    if (nzchar(title[i])) page$title <- title[i]
    if (!is.null(page$exposure) && !grepl(page$exposure, page$title, fixed = TRUE)) {
      page$title <- paste0(page$title, " (", page$exposure, ")")
    }
    if (!is.null(notes[[i]]) && !is.character(notes[[i]])) {
      stop("Footnotes must be character strings.")
    }
    page$notes <- unique(c(page$notes, notes[[i]]))
    if (!is.data.frame(obj) && is.data.frame(obj[["increment"]]) &&
        nrow(obj[["increment"]]) > 0L && is.data.frame(obj[["table"]])) {
      return(list(page, docx_frame(obj[["increment"]])))
    }
    list(page)
  })
  do.call(c, blocks)
}

docx_names <- function(x) {
  if (length(x) < 3L) return(paste(x, collapse = " and "))
  paste0(paste(x[-length(x)], collapse = ", "), ", and ", x[length(x)])
}

docx_abbreviations <- function(text) {
  glossary <- c(AUC = "area under the receiver operating characteristic curve",
                CI = "confidence interval", HR = "hazard ratio",
                IDI = "integrated discrimination improvement", IQR = "interquartile range",
                NRI = "continuous net reclassification improvement",
                OR = "odds ratio", PY = "person-years", RR = "risk ratio",
                SD = "standard deviation", SE = "standard error")
  text <- sub("^\u0394", "", text)
  used <- vapply(names(glossary), function(key) {
    any(grepl(paste0("\\b", key, "\\b"), text))
  }, logical(1))
  if (any(used)) {
    paste0(paste(names(glossary)[used], glossary[used], sep = ", ", collapse = ". "), ".")
  }
}

docx_frame <- function(x, key = "") {
  if (!docx_is_result(x)) stop("Expected a data frame or a supported analysis result.")
  univariable <- !is.data.frame(x) && is.data.frame(x[["单因素"]])
  if (!is.data.frame(x)) x <- if (univariable) x[["单因素"]] else x[["table"]]
  if (!ncol(x) || !nrow(x)) stop("Cannot export an empty table.")
  cols <- names(x)
  info <- attr(x, "yyds", exact = TRUE)
  outcome <- info$outcome
  exposure <- info$exposure
  group <- info$group
  notes <- NULL
  terms <- cols
  # Older results and user-supplied tables may only have column names.
  type <- info$type
  subgroup_cols <- c("Stratum", "Subgroup", "Events, n/N", "p-value", "p_interaction")
  has_subgroups <- all(subgroup_cols %in% cols) && any(endsWith(cols, " (95% CI)"))
  if (is.null(type)) {
    type <- if (univariable || isTRUE(info$univariable)) {
      "univariable"
    } else if (has_subgroups) {
      "subgroup"
    } else if ("Characteristics" %in% cols || "Overall" %in% cols) {
      "baseline"
    } else if ("Model" %in% cols &&
               any(c("AUC", "C_index", "Brier", "Delta_AUC", "Delta_C", "NRI", "IDI") %in% cols)) {
      "prediction"
    }
  }
  if (identical(type, "subgroup") && has_subgroups) {
    return(docx_subgroup(as.data.frame(x), info))
  }
  if (identical(type, "prediction") && "Model" %in% cols) {
    return(docx_prediction(as.data.frame(x), info))
  }
  title <- if (identical(type, "univariable")) {
    if (length(outcome)) paste("Univariable associations with", outcome) else "Univariable regression"
  } else if (identical(type, "baseline")) {
    if (!length(group) && all(c("Variable", "p", "test") %in% cols) &&
        nzchar(key) && !grepl("[[:space:]]", key)) group <- key
    rows <- as.character(x[[1]])
    terms <- c(terms, rows)
    if (isTRUE(info$weighted)) {
      notes <- if (any(endsWith(rows, ", n (%)"))) {
        "Categorical data are presented as unweighted counts and weighted percentages."
      } else if (any(endsWith(rows, ", N (%)"))) {
        "Categorical counts and percentages are weighted."
      } else "Estimates use survey weights."
    }
    if (length(group)) paste("Baseline characteristics according to", group) else "Baseline characteristics"
  } else if (length(outcome)) {
    if (length(exposure)) paste("Association between", exposure, "and", outcome) else
      paste("Associations with", outcome)
  } else if ("p_interaction" %in% cols) {
    "Subgroup analysis"
  } else if (all(c("Model", "Validation") %in% cols)) {
    "Prediction performance"
  } else if ("HR (95% CI)" %in% cols) {
    "Cox regression"
  } else {
    "Results"
  }
  if (isTRUE(info$weighted) && !length(group)) {
    notes <- c("Estimates use survey weights.", if ("Events, n/N" %in% cols) "Counts are unweighted.")
  }
  list(data = x, title = title, variables = c(group, outcome, exposure),
       notes = c(notes, docx_abbreviations(terms)))
}

# The exposure column contains either the variable name or its categories.
docx_subgroup <- function(x, info = NULL) {
  effect <- names(x)[endsWith(names(x), " (95% CI)")]
  exposure <- setdiff(names(x), c("Stratum", "Subgroup", "total_event_N", "Events, n/N",
                                  effect, "p-value", "sign", "p_interaction"))
  if (length(effect) != 1L || length(exposure) != 1L) {
    return(list(data = x, title = "Subgroup analysis"))
  }
  x[] <- lapply(x, function(v) trimws(as.character(v)))
  counts <- x[["Events, n/N"]]
  has_events <- any(grepl("/", counts, fixed = TRUE))
  data <- x[c("Subgroup", exposure, "Events, n/N", effect, "p-value", "p_interaction")]
  names(data)[c(3, 5, 6)] <- c(if (has_events) "Events / N" else "N", "P", "P for interaction")
  data[[4]] <- gsub("(?<=\\d)-(?=\\d)", "\u2013", data[[4]], perl = TRUE)
  data[[5]][data[[5]] %in% "-"] <- ""
  header <- x$Subgroup == x$Stratum & is.na(x[[exposure]]) & is.na(counts)
  header[is.na(header)] <- FALSE
  repeated <- duplicated(x[c("Stratum", "Subgroup")])
  continuous <- !any(repeated) && identical(unique(x[[exposure]][!header]), exposure)
  data[[1]][repeated] <- ""
  data[[3]] <- gsub("(?<=\\d)(?=(\\d{3})+(?!\\d))", ",", data[[3]], perl = TRUE)
  if (continuous) data[[exposure]] <- NULL
  title <- if (length(info$outcome)) {
    paste("Association between", exposure, "and", info$outcome, "by subgroup")
  } else if (continuous) paste0("Subgroup analysis (", exposure, ")") else "Subgroup analysis"
  notes <- c(
    if (length(info$adjust)) {
      paste0("Models were adjusted for ", docx_names(info$adjust),
             if (any(info$adjust %in% x$Stratum)) ", excluding the stratification variable in each analysis", ".")
    },
    if (isTRUE(info$weighted)) "Estimates use survey weights. Counts are unweighted.",
    docx_abbreviations(effect)
  )
  list(
    data = data, title = title, groups = which(header), notes = notes,
    variables = c(exposure, info$outcome),
    exposure = if (continuous) exposure,
    widths = if (continuous) c(1.34, 1.12, 1.76, .75, 1.51) else c(1.02, 1.02, .93, 1.47, .64, 1.4)
  )
}

docx_prediction <- function(x, info = NULL) {
  fmt <- function(z, digits = 4L) {
    if (!is.numeric(z)) return(as.character(z))
    ans <- sprintf("%.*f", digits, z)
    tiny <- !is.na(z) & z != 0 & abs(z) < 0.5 * 10^(-digits)
    ans[tiny] <- sprintf("%.2g", z[tiny])
    ans[is.na(z)] <- NA_character_
    ans
  }
  constant <- function(z) length(unique(z)) == 1L && !anyNA(z)
  notes <- character()
  if (constant(x[["N"]])) {
    notes <- paste0("N = ", format(x$N[1], big.mark = ",", trim = TRUE), ".")
    x$N <- NULL
  }
  if (constant(x[["Validation"]])) {
    method <- switch(as.character(x$Validation[1]),
      cv = if (length(info$folds)) paste0("Estimates are based on ", info$folds, "-fold cross-validation") else "Cross-validation",
      apparent = "Apparent performance", as.character(x$Validation[1])
    )
    notes <- c(notes, paste0(method, "."))
    x$Validation <- NULL
  }
  # Combine only matching endpoints. Never assign an interval to another metric.
  for (metric in intersect(c("AUC", "C_index"), names(x))) {
    label <- if (metric == "AUC") "AUC" else "C-index"
    bounds <- paste0(if (metric == "AUC") "AUC" else "C", c("_lower", "_upper"))
    estimate <- fmt(x[[metric]])
    if (all(bounds %in% names(x))) {
      lo <- fmt(x[[bounds[1]]])
      hi <- fmt(x[[bounds[2]]])
      has_ci <- !is.na(lo) | !is.na(hi)
      lo[is.na(lo)] <- hi[is.na(hi)] <- "\u2014"
      estimate[is.na(estimate) & has_ci] <- "\u2014"
      estimate[has_ci] <- paste0(estimate[has_ci], " (", lo[has_ci], "\u2013", hi[has_ci], ")")
      label <- paste0(label, " (95% CI)")
      x[bounds] <- NULL
    }
    x[[metric]] <- estimate
    names(x)[names(x) == metric] <- label
  }
  delta <- intersect(c("Delta_AUC", "Delta_C", "NRI", "IDI"), names(x))
  for (key in intersect(c("Brier", delta), names(x))) x[[key]] <- fmt(x[[key]], 5L)
  names(x)[names(x) == "Brier"] <- "Brier score"
  names(x)[names(x) == "Delta_AUC"] <- "\u0394AUC"
  names(x)[names(x) == "Delta_C"] <- "\u0394C-index"
  x <- x[c("Model", setdiff(names(x), "Model"))]

  # Only the input can specify the time unit. A bare Time value stays unitless.
  time_col <- intersect(c("Time", "Months"), names(x))
  groups <- integer()
  if (length(time_col) == 1L && !anyNA(x[[time_col]])) {
    time <- x[[time_col]]
    times <- unique(time)
    bands <- if (time_col == "Months") paste(times, "months") else paste("Time =", times)
    x[[time_col]] <- NULL
    if ("Events" %in% names(x)) {
      events <- lapply(times, function(t) x$Events[time == t])
      if (all(vapply(events, constant, logical(1)))) {
        count <- format(x$Events[match(times, time)], big.mark = ",", trim = TRUE)
        bands <- paste0(bands, " (", count, " events)")
        x$Events <- NULL
      }
    }
    x$Model <- as.character(x$Model)
    index <- unlist(lapply(times, function(t) c(NA_integer_, which(time == t))))
    groups <- which(is.na(index))
    x <- x[index, , drop = FALSE]
    x$Model[groups] <- bands
    rownames(x) <- NULL
    if (any(grepl("C-index", names(x), fixed = TRUE))) {
      notes <- c(notes, "The C-index covers the full follow-up period.")
    }
  }
  if (length(info$base)) notes <- c(notes, paste0("The base model included ", docx_names(info$base), "."))
  if (length(delta)) {
    notes <- c(notes, "Changes compare each extended model with the base model.")
  }
  title <- if (length(delta)) "Incremental prediction performance" else "Prediction performance"
  if (length(info$outcome)) {
    title <- if (length(delta) && length(info$exposure)) {
      paste("Incremental predictive value of", docx_names(info$exposure), "for", info$outcome)
    } else paste("Predictive performance for", info$outcome)
  }
  list(
    data = x, groups = groups, bands = groups,
    title = title, variables = c(info$outcome, info$exposure),
    notes = c(if (length(notes)) paste(notes, collapse = " "), docx_abbreviations(names(x)))
  )
}

docx_caption <- function(title, number) {
  paste0("Table ", number, ". ", sub("^Table [0-9]+[.:] +", "", title))
}

# Quartile and SD estimates can be in any order. Each model's first block
# contains the exposure summary, followed later by its full coefficient table.
docx_cox <- function(x, labels) {
  keys <- grep("\\.w?q4$", names(x), value = TRUE)
  ids <- sub("\\.w?q4$", "", keys)
  if (!length(keys) || length(x) != 2L * length(keys) ||
      anyDuplicated(ids) || anyDuplicated(names(x)) ||
      !setequal(paste0(ids, ".sd"), grep("\\.sd$", names(x), value = TRUE))) {
    stop("Match one .q4 or .wq4 table and one .sd table per exposure.")
  }
  weighted <- endsWith(keys, ".wq4")
  if (any(weighted) && !all(weighted)) stop("Export weighted and unweighted models separately.")
  label <- function(v) {
    m <- match(v, names(labels))
    v[!is.na(m)] <- labels[m[!is.na(m)]]
    v
  }
  fmt_n <- function(n) format(n, big.mark = ",", scientific = FALSE, trim = TRUE)
  fmt_ci <- function(v) gsub("(?<=\\d)-(?=\\d)", "\u2013", trimws(v), perl = TRUE)
  first <- x[[keys[1]]]
  models <- unique(stats::na.omit(first$Model))
  models <- models[order(as.numeric(sub("^model", "", models)))]
  if (!length(models) || length(models) > 4L) stop("Supply 1 to 4 models per Cox table.")
  covars <- first$Covariates[match(models, first$Model)]
  parts <- lapply(seq_along(keys), function(i) {
    q <- x[[keys[i]]]
    sd <- x[[paste0(ids[i], ".sd")]]
    for (d in list(q, sd)) {
      if (!all(c("Variable", "Model", "Covariates", "Events, n/N", "HR (95% CI)") %in% names(d)) ||
          !setequal(stats::na.omit(d$Model), models) ||
          !identical(d$Covariates[match(models, d$Model)], covars)) {
        stop("Check model names, covariates and columns for ", ids[i], ".")
      }
    }
    if (!"P for trend" %in% names(q)) stop("Missing P for trend for ", ids[i], ".")
    rows <- data.frame(Exposure = c(label(ids[i]), "Events / N", "Q1", "Q2", "Q3", "Q4",
                                    "P for trend", "Per 1 SD"))
    for (m in models) {
      j <- match(m, q$Model)
      k <- match(m, sd$Model)
      z <- q[j + 1:4, , drop = FALSE]
      pos <- match(paste0("Q", 1:4), trimws(z$Variable))
      if (anyNA(pos)) stop("Expected Q1 to Q4 for ", ids[i], ".")
      z <- z[pos, , drop = FALSE]
      counts <- do.call(rbind, strsplit(z[["Events, n/N"]], "/", fixed = TRUE))
      totals <- colSums(matrix(as.numeric(counts), ncol = 2))
      if (!identical(paste(totals, collapse = "/"), sd[["Events, n/N"]][k])) {
        stop("Quartiles and SD results have different event totals for ", ids[i], ".")
      }
      hr <- fmt_ci(z[["HR (95% CI)"]])
      hr[tolower(hr) == "ref"] <- "1.00 (ref.)"
      rows[[sub("model", "Model ", m)]] <- c(
        "", paste(fmt_n(totals), collapse = " / "), hr,
        q[["P for trend"]][j], fmt_ci(sd[["HR (95% CI)"]][k])
      )
    }
    rows
  })
  adjustment <- vapply(seq_along(models), function(i) {
    prefix <- sub("^model", "Model ", models[i])
    if (is.na(covars[i]) || !nzchar(covars[i])) return("")
    if (covars[i] == "unadjusted") return(paste(prefix, "was unadjusted."))
    vars <- trimws(strsplit(covars[i], "+", fixed = TRUE)[[1]])
    text <- " was adjusted for "
    if (i > 1L && !is.na(covars[i - 1L]) && covars[i - 1L] != "unadjusted") {
      prev <- trimws(strsplit(covars[i - 1L], "+", fixed = TRUE)[[1]])
      if (all(prev %in% vars) && length(setdiff(vars, prev))) {
        vars <- setdiff(vars, prev)
        text <- " was additionally adjusted for "
      }
    }
    paste0(prefix, text, docx_names(label(vars)), ".")
  }, character(1))
  data <- do.call(rbind, parts)
  outcomes <- lapply(x, function(d) attr(d, "yyds", exact = TRUE)$outcome)
  outcome <- unique(unlist(outcomes, use.names = FALSE))
  if (length(outcome) > 1L) stop("Export different outcomes separately.")
  title <- if (length(outcome) && all(lengths(outcomes) == 1L)) {
    if (length(ids) == 1L) {
      paste(if (all(weighted)) "Survey-weighted association" else "Association",
            "between", ids, "and", outcome)
    } else {
      paste(if (all(weighted)) "Survey-weighted associations" else "Associations",
            "of", docx_names(ids), "with", outcome)
    }
  } else if (all(weighted)) "Survey-weighted Cox regression" else "Cox regression"
  list(
    data = data,
    title = title, variables = c(ids, outcome),
    widths = c(1.32, rep(5.16 / length(models), length(models))),
    groups = seq(1L, nrow(data), by = 8L),
    notes = c(
      "Hazard ratios (95% confidence intervals) were estimated separately by quartile and per 1-SD increase.",
      if (all(weighted)) "Counts are unweighted. Quartiles and hazard ratios use survey weights.",
      if (any(nzchar(adjustment))) paste(adjustment[nzchar(adjustment)], collapse = " "),
      docx_abbreviations("SD")
    )
  )
}

docx_three_lines <- function(page, width) {
  x <- page$data
  n <- ncol(x)
  compact <- nrow(x) > 22L
  pad <- if (compact) 1.3 else 4
  thick <- officer::fp_border(color = "black", width = 1.25)
  thin <- officer::fp_border(color = "black", width = 0.5)
  ft <- flextable::flextable(x)
  ft <- flextable::border_remove(ft)
  ft <- flextable::font(ft, fontname = "Times New Roman", part = "all")
  font_size <- if (n >= 9L) 9.5 else if (compact) 10 else 10.5
  ft <- flextable::fontsize(ft, size = font_size, part = "all")
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::align(ft, align = "center", part = "all")
  ft <- flextable::align(ft, j = 1, align = "left", part = "all")
  ft <- flextable::padding(ft, padding.top = pad, padding.bottom = pad,
                           padding.left = 1, padding.right = 1, part = "all")
  sizes <- page$widths
  if (is.null(sizes)) sizes <- pmax(0.7, pmin(3, flextable::dim_pretty(ft)$widths))
  sizes <- width * sizes / sum(sizes)
  # Leave room for short headers and common P values in wide baseline tables.
  minimum <- numeric(n)
  minimum[names(x) %in% c("P", "p", "p-value")] <- .5
  minimum[names(x) == "test"] <- .63
  minimum[names(x) == "Level"] <- .43
  minimum[names(x) == "Overall"] <- .75
  if ("Characteristics" %in% names(x)) {
    # In Times New Roman one digit occupies half an em.
    total <- match("N (weighted)", x$Characteristics)
    if (!is.na(total)) {
      digits <- nchar(as.character(unlist(x[total, ], use.names = FALSE)))
      counts <- !names(x) %in% c("Characteristics", "Level", "P", "Test")
      minimum[counts] <- pmax(minimum[counts], digits[counts] * font_size / 144 + .09, na.rm = TRUE)
    }
  }
  extra <- sum(pmax(minimum - sizes, 0))
  if (extra > 0 && sum(minimum) < width) {
    spare <- pmax(sizes - minimum, 0)
    sizes <- pmax(sizes, minimum) - extra * spare / sum(spare)
  }
  ft <- flextable::width(ft, j = seq_len(n), width = sizes)
  ft <- flextable::hline_top(ft, border = thick, part = "header")
  ft <- flextable::hline_bottom(ft, border = thin, part = "header")
  ft <- flextable::hline_bottom(ft, border = thick, part = "body")
  if (length(page$groups)) {
    ft <- flextable::bold(ft, i = page$groups, j = 1)
    ft <- flextable::padding(ft, i = page$groups, padding.top = 4)
    ft <- flextable::padding(ft, i = setdiff(seq_len(nrow(x)), page$groups),
                             j = 1, padding.left = 8)
  }
  for (row in page$bands) {
    ft <- flextable::merge_at(ft, i = row, j = seq_len(n))
  }
  ft
}

docx_write <- function(pages, file, append = FALSE) {
  paragraph <- function(text, size, bold = FALSE, before = 0, after = 0) {
    officer::fpar(
      officer::ftext(text, officer::fp_text(font.family = "Times New Roman",
                                            font.size = size, bold = bold)),
      fp_p = officer::fp_par(text.align = "left", padding.top = before,
                             padding.bottom = after, keep_with_next = bold)
    )
  }
  count <- 0L
  has_content <- FALSE
  if (append && file.exists(file)) {
    doc <- officer::read_docx(file)
    existing <- officer::docx_summary(doc)
    count <- length(unique(stats::na.omit(existing$table_index)))
    has_content <- length(doc) > 0L
    doc <- officer::cursor_end(doc)
  } else {
    layout <- officer::prop_section(
      page_size = officer::page_size(width = 8.5, height = 11),
      page_margins = officer::page_mar(top = .85, bottom = .85, left = 1, right = 1)
    )
    doc <- officer::body_set_default_section(officer::read_docx(), layout)
  }
  dim <- officer::docx_dim(doc)
  width <- dim$page[["width"]] - sum(dim$margins[c("left", "right")])
  for (i in seq_along(pages)) {
    p <- pages[[i]]
    if (has_content || i > 1L) doc <- officer::body_add_break(doc)
    caption <- docx_caption(p$title, count + i)
    doc <- officer::body_add_fpar(doc, paragraph(caption, 13, TRUE, after = 4))
    doc <- flextable::body_add_flextable(doc, docx_three_lines(p, width), align = "center")
    for (note in p$notes) {
      doc <- officer::body_add_fpar(doc, paragraph(note, 9.5, before = 4))
    }
  }
  print(doc, target = file)
}
