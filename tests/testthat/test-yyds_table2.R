# Removing columns by assignment keeps the analysis attributes for identical().
without_columns <- function(x, columns) {
  x[columns] <- NULL
  x
}

test_that("Cox counts, person-years and rates use the same fitted rows", {
  d <- data.frame(
    months = c(1, 7, 9, 12, 14, 18, 19, 24, 90),
    died = c(1, 0, 1, 1, 0, 1, 0, 1, 1),
    group = factor(rep(c("A", "B"), length.out = 9), levels = c("B", "A")),
    age = c(50, 64, 51, 66, 53, 48, 68, 64, NA)
  )
  fit <- survival::coxph(survival::Surv(months, died) ~ group + age, data = d)
  tab <- yyds_table2(fit, full = FALSE)

  expect_identical(names(tab), c(
    "Variable", "Events, n/N", "Person-years", "Events per 1,000 PY",
    "HR (95% CI)", "p-value", "sign"
  ))
  expect_equal(trimws(tab$Variable), c("group", "B", "A", "age"))
  expect_equal(tab[["Events, n/N"]], c(NA, "3/4", "2/4", "5/8"))
  expect_equal(tab[["Person-years"]], round(c(NA, 61, 43, 104) / 12, 2))
  expect_equal(
    tab[["Events per 1,000 PY"]],
    round(c(NA, 3 / 61, 2 / 43, 5 / 104) * 12000, 2)
  )
  expect_identical(yyds_table2(fit, full = FALSE, event = TRUE, time_unit = "months"), tab)
  expect_identical(attr(tab, "yyds")$outcome, "died")
  expect_identical(yyds_table2(fit, full = FALSE, event = FALSE), without_columns(tab, 2))
  expect_identical(yyds_table2(fit, event = FALSE), without_columns(yyds_table2(fit), 2))
  expect_identical(yyds_table2(fit, full = FALSE, time_unit = NULL), without_columns(tab, 3:4))
  expect_identical(yyds_table2(fit, full = FALSE, rate_per = NULL), without_columns(tab, 4))
  expect_identical(
    yyds_table2(fit, full = FALSE, event = FALSE, time_unit = NULL),
    without_columns(tab, 2:4)
  )
  expect_identical(
    yyds_table2(fit, full = FALSE, event = FALSE, rate_per = NULL),
    without_columns(tab, c(2, 4))
  )
})

test_that("unit conversion precedes rounding and the rate label follows its scale", {
  d <- survival::lung
  d$years <- d$time / 365.25
  days <- survival::coxph(survival::Surv(time, status) ~ age, data = d)
  years <- survival::coxph(survival::Surv(years, status) ~ age, data = d)
  tab <- yyds_table2(days, time_unit = "days", rate_per = 10000)
  expect_equal(tab, yyds_table2(years, time_unit = "years", rate_per = 10000))
  expect_equal(tab[["Person-years"]], round(sum(d$years), 2))
  expect_equal(tab[["Events per 10,000 PY"]], round(10000 * days$nevent / sum(d$years), 2))
  expect_error(yyds_table2(days, rate_per = 0), "rate_per")
  expect_error(yyds_table2(days, time_unit = "weeks"))
})

test_that("start-stop follow-up uses only time at risk", {
  d <- survival::lung
  d$entry <- d$time / 2
  fit <- survival::coxph(survival::Surv(entry, time, status) ~ age, data = d)
  tab <- yyds_table2(fit, time_unit = "days")
  expect_identical(attr(tab, "yyds")$outcome, "status")
  expect_equal(tab[["Person-years"]], round(sum(d$time - d$entry) / 365.25, 2))
})

test_that("zero follow-up retains counts without reporting an infinite rate", {
  d <- data.frame(months = 0, died = c(1, 0, 0, 1), age = 50:53)
  fit <- survival::coxph(survival::Surv(months, died) ~ age, data = d)
  tab <- yyds_table2(fit)
  expect_equal(tab[["Events, n/N"]], "2/4")
  expect_equal(tab[["Person-years"]], 0)
  expect_identical(tab[["Events per 1,000 PY"]], NA_real_)
})

test_that("survey Cox uses the design scale for person-years and rates only", {
  d <- survival::lung
  d$sex <- factor(d$sex, levels = c(2, 1))
  d$w <- rep(c(1, 3, 5), length.out = nrow(d))
  design <- survey::svydesign(ids = ~1, weights = ~w, data = d)
  f <- survival::Surv(time, status) ~ sex + age
  fit <- survey::svycoxph(f, design = design)
  tab <- yyds_table2(fit, time_unit = "days")
  ordinary <- yyds_table2(survival::coxph(f, data = d), time_unit = "days")
  expect_identical(tab[1:2], ordinary[1:2])
  expect_identical(names(tab)[3:4], c("Weighted person-years", "Weighted events per 1,000 PY"))
  totals <- function(x) c(NA, sum(x[d$sex == 2]), sum(x[d$sex == 1]), sum(x))
  py <- totals(d$time * d$w) / 365.25
  rates <- 1000 * totals((d$status == 2) * d$w) / py
  expect_equal(tab[[3]], round(py, 2))
  expect_equal(tab[[4]], round(rates, 2))
  expect_equal(tab$hr[3:4], unname(round(exp(coef(fit)), 2)))
  expect_identical(yyds_table2(fit, time_unit = "days", event = FALSE), without_columns(tab, 2))
  expect_identical(yyds_table2(fit, time_unit = "days", rate_per = NULL), without_columns(tab, 4))
  expect_identical(yyds_table2(fit, time_unit = NULL), without_columns(tab, 3:4))

  d$w <- d$w * 7
  scaled_design <- survey::svydesign(ids = ~1, weights = ~w, data = d)
  scaled_fit <- survey::svycoxph(f, design = scaled_design)
  scaled <- yyds_table2(scaled_fit, time_unit = "days")
  expect_equal(scaled[[3]], round(py * 7, 2))
  expect_equal(scaled[-3], tab[-3])
})

test_that("survey summaries use actual fitted rows after subsetting and NA omission", {
  d <- survival::lung
  rownames(d) <- paste0("id", rev(seq_len(nrow(d))))
  d$w <- rep(c(2, 4, 7), length.out = nrow(d))
  d$age[c(3, 8, 21)] <- NA
  d$entry <- d$time / 3
  design <- survey::svydesign(ids = ~1, weights = ~w, data = d)
  fit <- survey::svycoxph(
    survival::Surv(entry, time, status) ~ age,
    design = design, subset = time > 20
  )
  s <- subset(d, time > 20 & !is.na(age))
  py <- sum((s$time - s$entry) * s$w) / 12
  tab <- yyds_table2(fit, rate_per = 10000)
  expect_equal(tab[["Events, n/N"]], paste0(sum(s$status == 2), "/", nrow(s)))
  expect_equal(tab[["Weighted person-years"]], round(py, 2))
  expect_equal(
    tab[["Weighted events per 10,000 PY"]],
    round(sum(s$w[s$status == 2]) * 10000 / py, 2)
  )
})

test_that("replicate designs use the full-sample survey weights", {
  d <- survival::lung
  d$w <- rep(2:5, length.out = nrow(d))
  d$cluster <- rep(1:12, length.out = nrow(d))
  design <- survey::svydesign(ids = ~cluster, weights = ~w, data = d)
  rep_design <- survey::as.svrepdesign(design, type = "JK1")
  fit <- survey::svycoxph(survival::Surv(time, status) ~ factor(sex) + age, design = design)
  rep_fit <- survey::svycoxph(
    survival::Surv(time, status) ~ factor(sex) + age, design = rep_design
  )
  expect_equal(yyds_table2(rep_fit)[1:4], yyds_table2(fit)[1:4])
})

test_that("zero weighted follow-up retains counts and omits the rate", {
  d <- survival::lung
  d$time <- 0
  d$w <- rep(1:3, length.out = nrow(d))
  design <- survey::svydesign(ids = ~1, weights = ~w, data = d)
  fit <- survey::svycoxph(survival::Surv(time, status) ~ age, design = design)
  tab <- yyds_table2(fit)
  expect_equal(tab[["Events, n/N"]], "165/228")
  expect_equal(tab[["Weighted person-years"]], 0)
  expect_identical(tab[["Weighted events per 1,000 PY"]], NA_real_)
})

test_that("non-Cox models keep the existing columns", {
  for (fit in list(
    glm(am ~ factor(cyl) + wt, data = mtcars, family = binomial()),
    glm(carb ~ factor(cyl) + wt, data = mtcars, family = poisson()),
    lm(mpg ~ factor(cyl) + wt, data = mtcars)
  )) {
    tab <- yyds_table2(fit)
    expect_identical(names(tab)[2], "Events, n/N")
    expect_identical(ncol(tab), 8L)
    expect_identical(yyds_table2(fit, time_unit = NULL), tab)
    expect_identical(yyds_table2(fit, event = FALSE), without_columns(tab, 2))
  }
})
