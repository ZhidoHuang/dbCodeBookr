test_that("Word append keeps each caption and footnote next to its own table", {
  skip_if_not_installed("officer", "0.7.4")
  skip_if_not_installed("flextable")
  path <- tempfile(fileext = ".docx")
  first <- data.frame(Group = c("A", "B"), N = c(5, 6))
  second <- data.frame(Group = "C", Rate = "4.25")
  paragraphs <- function() {
    contents <- officer::docx_summary(officer::read_docx(path))
    contents <- contents[order(contents$doc_index), ]
    trimws(contents$text[nzchar(trimws(contents$text))])
  }

  yyds_docx(first, path, title = "Counts", notes = "First note.")
  old <- paragraphs()
  yyds_docx(second, path, title = "Rates", notes = c("Units.", "Source."), append = TRUE)
  expect_equal(paragraphs(), c(old, "Table 2. Rates", "Group", "Rate", "C", "4.25", "Units.", "Source."))
  yyds_docx(first, path, title = "Counts", notes = "First note.")
  expect_equal(paragraphs(), old)

  yyds_docx(list(Second = second, Third = first), path, append = TRUE)
  txt <- paragraphs()
  expect_equal(txt[startsWith(txt, "Table ")], c("Table 1. Counts", "Table 2. Second", "Table 3. Third"))
})

test_that("append can create a new file and handles a preceding table without notes", {
  skip_if_not_installed("officer", "0.7.4")
  skip_if_not_installed("flextable")
  path <- tempfile(fileext = ".docx")
  yyds_docx(data.frame(A = 1), path, title = "第一张", append = TRUE)
  yyds_docx(data.frame(B = 2), path, title = "第二张", notes = "附注", append = TRUE)
  a <- officer::docx_summary(officer::read_docx(path))
  expect_true(all(c("Table 1. 第一张", "Table 2. 第二张", "附注") %in% a$text))
  expect_equal(sum(a$content_type == "table cell"), 4)
  before <- tools::md5sum(path)
  expect_error(yyds_docx(list(), path, append = TRUE))
  expect_equal(tools::md5sum(path), before)
})

test_that("table lists and single analysis outputs keep their metadata", {
  data <- data.frame(Index = "A", Estimate = 1)
  tables <- list(A = list(单因素 = data), B = list(table = data))
  p <- docx_pages(tables, NULL, list(NULL, "B note."), "auto", NULL)
  expect_equal(p[[1]]$data, data)
  expect_null(p[[1]]$notes)
  expect_equal(p[[2]]$notes, "B note.")
  named <- list(基线 = data, 单因素 = data)
  expect_length(docx_pages(named, NULL, NULL, "auto", NULL), 2)
  expect_error(docx_pages(tables, "Only one", NULL, "auto", NULL), "one title")
})

test_that("only Word documents are written", {
  for (ext in c(".xlsx", ".pdf")) {
    path <- tempfile(fileext = ext)
    expect_error(yyds_docx(data.frame(A = 1), path), "docx")
    expect_false(file.exists(path))
  }
})

test_that("paired Cox summaries are matched by model and exposure", {
  quarter <- data.frame(
    Variable = c("x.q4", paste0("Q", 1:4)),
    Model = c("model1", rep(NA_character_, 4)),
    Covariates = c("age + sex", rep(NA_character_, 4)),
    "Events, n/N" = c(NA_character_, rep("1/10", 4)),
    "HR (95% CI)" = c(NA_character_, "Ref", "2.0", "3.0", "4.0"),
    "P for trend" = c("0.021", rep(NA_character_, 4)),
    check.names = FALSE
  )
  continuous <- quarter[1, ]
  continuous[["Events, n/N"]] <- "4/40"
  continuous[["HR (95% CI)"]] <- "1.12"
  obj <- list(x.sd = continuous, x.q4 = quarter)
  page <- docx_pages(obj, NULL, "Example.", "auto", c(x = "Test"))[[1]]
  expect_equal(page$data$Exposure[1], "Test")
  expect_equal(page$data[[2]][c(2, 7, 8)], c("4 / 40", "0.021", "1.12"))
  expect_true("Model 1 was adjusted for age and sex." %in% page$notes)
  attr(obj$x.q4, "yyds") <- attr(obj$x.sd, "yyds") <- list(outcome = "death")
  expect_equal(docx_cox(obj, NULL)$title, "Association between x and death")
  other <- obj
  attr(other$x.sd, "yyds") <- list(outcome = "other_death")
  expect_error(docx_cox(other, NULL), "different outcomes")
  obj$x.sd$Covariates <- "age"
  expect_error(docx_cox(obj, NULL), "covariates")
})

test_that("subgroup categories keep their counts without additional totals", {
  d <- data.frame(
    Stratum = rep(c("first", "second"), each = 3),
    Subgroup = c("first", "  Yes", "  Yes", "second", "  Yes", "  Yes"),
    exposure = rep(c(NA, "Q1", "Q2"), 2),
    total_event_N = c(NA, "4/1200", "4/1200", NA, "7/84", "7/84"),
    "Events, n/N" = c(NA, "1/600", "3/600", NA, "3/42", "4/42"),
    "HR (95% CI)" = rep(c(NA, "Ref", "1.02 (0.98-1.06)"), 2),
    "p-value" = rep(c(NA, "-", "0.171"), 2),
    sign = "",
    p_interaction = c("<0.001", NA, NA, "0.052", NA, NA),
    check.names = FALSE
  )
  original <- d
  page <- docx_frame(list(table = d, plot = NULL))
  out <- page$data
  expect_identical(d, original)
  expect_equal(page$groups, c(1, 4))
  expect_equal(out$Subgroup[page$groups], c("first", "second"))
  expect_equal(out[["P for interaction"]][page$groups], c("<0.001", "0.052"))
  expect_equal(out$exposure[-page$groups], rep(c("Q1", "Q2"), 2))
  expect_equal(out$Subgroup, c("first", "Yes", "", "second", "Yes", ""))
  expect_equal(out[["Events / N"]][-page$groups],
               c("1/600", "3/600", "3/42", "4/42"))
  expect_equal(out[["HR (95% CI)"]][2], "Ref")
  expect_equal(out$P[3], "0.171")
  expect_false(any(c("Stratum", "sign", "total_event_N") %in% names(out)))
  attr(d, "yyds") <- list(outcome = "death", adjust = c("age", "first"))
  p <- docx_frame(d)
  expect_identical(p$title, "Association between exposure and death by subgroup")
  expect_match(p$notes[1], "age and first, excluding the stratification variable")

  single <- d[1:2, ]
  single$total_event_N <- single[["Events, n/N"]]
  expect_equal(nrow(docx_frame(single)$data), 2)
  expect_true("exposure" %in% names(docx_frame(single)$data))
})

test_that("continuous subgroup exposure appears exactly once in the caption", {
  d <- data.frame(
    Stratum = "sex", Subgroup = c("sex", " Female", " Male"),
    ZS_TyG = c(NA, " ZS_TyG", " ZS_TyG"),
    "Events, n/N" = c(NA, "1/600", "3/600"),
    "HR (95% CI)" = c(NA, "1.17 (1.05-1.29)", "1.07 (0.99-1.17)"),
    "p-value" = c(NA, "0.003", "0.085"),
    p_interaction = c("0.1558", NA, NA), check.names = FALSE
  )
  page <- function(title) docx_pages(d, title, NULL, "auto", NULL)[[1]]
  expect_equal(page(NULL)$title, "Subgroup analysis (ZS_TyG)")
  expect_equal(page("Mortality")$title, "Mortality (ZS_TyG)")
  expect_equal(page("Mortality by ZS_TyG")$title, "Mortality by ZS_TyG")
  out <- page(NULL)$data
  expect_equal(names(out), c("Subgroup", "Events / N", "HR (95% CI)", "P", "P for interaction"))
  expect_equal(out$Subgroup, c("sex", "Female", "Male"))
  expect_equal(out[["Events / N"]], d[["Events, n/N"]])
  attr(d, "yyds") <- list(outcome = "Die_cause_all")
  expect_equal(page(NULL)$title, "Association between ZS_TyG and Die_cause_all by subgroup")
  expect_identical(page(NULL)$data, out)
})

test_that("auto titles distinguish list keys from author captions and use raw names", {
  pages <- function(x, title = NULL) docx_pages(x, title, NULL, "auto", NULL)
  baseline <- data.frame(Variable = "Age (mean (SD))", Overall = "60 (2)", p = "", test = "")
  expect_equal(pages(list(ZS_TyG.q4 = baseline))[[1]]$title,
               "Baseline characteristics according to ZS_TyG.q4")
  expect_equal(pages(baseline)[[1]]$title, "Baseline characteristics")
  survey <- survey::svydesign(ids = ~1, weights = ~wt, data = mtcars)
  weighted <- yyds_svytable1(survey, "~cyl", vars_categ = "am")
  expect_equal(pages(weighted)[[1]]$title, "Baseline characteristics according to cyl")
  expect_match(pages(weighted)[[1]]$notes[1], "unweighted counts and weighted percentages")
  # Column labels can also be group names in a baseline table.
  names(weighted)[2:3] <- c("Model", "AUC")
  names(weighted)[1L] <- "Variable"
  names(weighted)[names(weighted) == "Overall"] <- "All"
  expect_equal(pages(weighted)[[1]]$title, "Baseline characteristics according to cyl")

  uni <- yyds_uni_analysis(mtcars, vars = "wt", outcome = "mpg", family = gaussian())
  expect_equal(pages(list(mpg = uni))[[1]]$title, "Univariable associations with mpg")
  expect_equal(pages(list(Study = uni))[[1]]$title, "Study")
  expect_equal(pages(list(mpg = uni), "My result")[[1]]$title, "My result")
  tab <- yyds_table2(survival::coxph(survival::Surv(time, status) ~ age, survival::lung))
  expect_equal(pages(tab)[[1]]$title, "Association between age and status")
})

test_that("prediction captions use original names and actual validation folds", {
  result <- yyds_prediction(mtcars, outcome = "am", exposure = c(Power = "hp"),
                            base_vars = "carb", validation = "cv", folds = 3)
  pages <- docx_pages(result, NULL, NULL, "auto", NULL)
  expect_equal(pages[[1]]$title, "Predictive performance for am")
  expect_equal(pages[[2]]$title, "Incremental predictive value of hp for am")
  expect_equal(docx_frame(result$increment)$title, pages[[2]]$title)
  expect_match(pages[[1]]$notes[1], "3-fold cross-validation")
  expect_match(pages[[2]]$notes[1], "base model included carb")
  expect_match(pages[[2]]$notes[2], "AUC, area under")
})

test_that("prediction intervals stay with their model and prediction time", {
  d <- data.frame(
    Model = rep(c("Base", "Base + X"), each = 2), N = 300,
    Time = c(12, 24, 12, 24), Events = c(20, 45, 20, 45),
    AUC = c(.71, .72, .73, .74), AUC_lower = .65, AUC_upper = .82,
    Brier = .12345, C_index = c(.8, .8, .85, .85), C_lower = .7, C_upper = .92,
    Validation = "cv"
  )
  change <- data.frame(Model = "Base + X", Time = c(12, 24),
                       Delta_AUC = c(.02, .02), Delta_C = .05, NRI = .2, IDI = .00001)
  result <- list(table = d, increment = change, predictions = list())
  pages <- docx_pages(result, "Study", "Extra note.", "auto", NULL)
  expect_length(pages, 2)
  expect_equal(pages[[1]]$title, "Study")
  expect_equal(pages[[2]]$title, "Incremental prediction performance")
  expect_false("Extra note." %in% pages[[2]]$notes)
  expect_match(pages[[1]]$notes[1], "N = 300")
  out <- pages[[1]]$data
  expect_equal(out$Model, c("Time = 12 (20 events)", "Base", "Base + X",
                            "Time = 24 (45 events)", "Base", "Base + X"))
  expect_equal(out[["AUC (95% CI)"]][3], "0.7300 (0.6500\u20130.8200)")
  expect_equal(out[["C-index (95% CI)"]][5], "0.8000 (0.7000\u20130.9200)")
  expect_false(any(c("N", "Validation", "AUC_lower", "C_upper") %in% names(out)))
  expect_equal(pages[[2]]$data$IDI[2], "0.00001")
  expect_identical(result$table, d)
  expect_length(docx_pages(d, NULL, NULL, "auto", NULL), 1)
  d$Events[4] <- 46
  d$N[4] <- 299
  d$Validation[4] <- "apparent"
  varied <- docx_frame(d)$data
  expect_equal(varied$Events[6], 46)
  expect_equal(varied$N[6], 299)
  expect_equal(varied$Validation[6], "apparent")
})

test_that("no prediction intervals or time units are invented", {
  logistic <- data.frame(Model = c("A", "B"), AUC = c(.83, .78), Validation = "apparent")
  expect_equal(docx_frame(logistic)$data$AUC, c("0.8300", "0.7800"))
  logistic$AUC_lower <- c(NA, .69)
  logistic$AUC_upper <- c(NA, .85)
  expect_equal(docx_frame(logistic)$data[[2]][1], "0.8300")
  logistic$Months <- 24
  expect_equal(docx_frame(logistic)$data$Model[1], "24 months")
  expect_equal(docx_frame(data.frame(Model = "A", C_index = .8))$data[["C-index"]], "0.8000")
})
