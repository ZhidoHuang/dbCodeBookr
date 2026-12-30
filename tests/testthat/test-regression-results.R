test_that("clustered Cox uses robust intervals and lm keeps all fitted contrasts", {
  fit <- survival::coxph(survival::Surv(time, status) ~ age, data = survival::lung,
                         cluster = inst)
  tab <- yyds_table2(fit, effect_digits = 6)
  expect_equal(c(tab$lower, tab$upper), round(as.numeric(exp(confint(fit))), 6))

  for (fit in list(lm(mpg ~ wt * hp, mtcars), lm(mpg ~ factor(cyl) * wt, mtcars),
                   lm(mpg ~ I(cyl == 6) + hp, mtcars))) {
    tab <- yyds_table2(fit, effect_digits = 6)
    terms <- setdiff(names(coef(fit)), "(Intercept)")
    interactions <- grep(":|TRUE$", terms, value = TRUE)
    expect_true(all(interactions %in% tab$Variable))
    expect_equal(sum(!is.na(tab[["β"]]) & tab[["p-value"]] != "-"), length(terms))
    ci <- confint(fit, parm = interactions)
    got <- tab[match(interactions, tab$Variable), c("lower", "upper")]
    expect_equal(unname(as.matrix(got)), unname(round(ci, 6)))
  }
})

test_that("significance uses unrounded P values on both sides of 0.05", {
  x <- seq_len(40)
  error <- residuals(lm(sin(x) ~ x))
  se <- summary(lm(error ~ x))$coefficients["x", 2L]
  for (p in c(0.0499, 0.0501)) {
    y <- error + x * se * qt(1 - p / 2, 38)
    tab <- yyds_table2(lm(y ~ x))
    expect_equal(tab[["p-value"]], "0.050")
    expect_equal(tab$sign, if (p < 0.05) "*" else "")
  }
})

test_that("regression tables use the requested precision for small P values", {
  x <- seq_len(40)
  error <- residuals(lm(sin(x) ~ x))
  se <- summary(lm(error ~ x))$coefficients["x", 2L]
  d <- data.frame(x, y = error + x * se * qt(1 - 0.0008 / 2, 38))
  fit <- glm(y ~ x, data = d)
  for (digits in 2:4) {
    invisible(capture.output(
      uni <- yyds_uni_analysis(d, "x", "y", family = gaussian(), p_digits = digits)
    ))
    multi <- yyds_table2(fit, p_digits = digits)
    expect_identical(uni[["p-value"]], c("<0.01", "<0.001", "0.0008")[digits - 1L])
    expect_identical(multi[["p-value"]], uni[["p-value"]])
  }
})

test_that("univariable counts use each fit, retaining P values and full output", {
  d <- data.frame(
    group = factor(rep(c("A", "B"), each = 6)), time = c(NA, 3:7, 2:7),
    death = c(1, 0, 1, 1, 0, 0, 0, 1, 0, 1, 0, 1), age = 50:61
  )
  d$age[3] <- NA
  invisible(capture.output(
    tab <- yyds_uni_analysis(d, c("group", "age"), "death", "time", event = TRUE, full = TRUE)
  ))
  expect_identical(names(tab), c("Variable", "Events, n/N", "HR (95% CI)",
                                  "p-value", "hr", "lower", "upper"))
  expect_identical(tab[["Events, n/N"]], c(NA, "2/5", "3/6", "4/10"))
  d$death <- factor(d$death, labels = c("no", "yes"))
  invisible(capture.output(
    glm_tab <- yyds_uni_analysis(d, "group", "death", family = binomial(), event = TRUE)
  ))
  expect_identical(glm_tab[["Events, n/N"]], c(NA, "3/6", "3/6"))
  expect_true("p-value" %in% names(glm_tab))
})

test_that("CIE uses the fitted link and compares identical participants", {
  lung <- transform(survival::lung, death = status - 1L)
  for (fam in list(binomial, binomial(), quasibinomial(), binomial("probit"))) {
    invisible(capture.output(
      a <- yyds_CIE(lung, "age", "death", "sex", character(), family = fam)
    ))
    expected <- coef(a$final_model)["age"]
    if (family(a$final_model)$link == "logit") expected <- exp(expected)
    expect_equal(a$exposure_effect, expected)
    expect_identical(a$family, family(a$final_model)$family)
  }
  d <- expand.grid(x = c(-1, 1), z = c(-1, 1), b = c(-1, 1), i = 1:10)
  d$y <- ifelse(d$i <= 5, d$x, 3 * d$x) + d$b + 0.1 * d$z + 0.2 * d$i
  d$z[d$i > 5] <- NA_real_
  d$unrelated <- NA
  invisible(capture.output(a <- yyds_CIE(d, "x", "y", "b", "z", family = gaussian)))
  expect_equal(nobs(a$final_model), 40)
  expect_equal(a$removed_covariates, "z")
  expect_equal(unname(a$exposure_coef), 1)
  expect_equal(a$removal_log$pct_change, 0, tolerance = 1e-8)
})

test_that("subgroup totals are local and no covariate can fill an empty exposure level", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  set.seed(114)
  d <- data.frame(
    time = rexp(120), death = rbinom(120, 1, .4), age = rnorm(120), x = rnorm(120),
    g1 = factor(rep(c("No", "Yes"), each = 60)),
    g2 = factor(rep(c("No", "Yes", "Yes"), 40)),
    group = c(rep(c("Q1", "Q2"), 30), rep(c("Q1", "Q2", "Q3"), 20))
  )
  a <- suppressMessages(yyds_sub_analysis(
    d, time = "time", status = "death", exposure = "x", adjust_vars = "age",
    stratify_vars = c("g1", "g2")
  ))
  no <- trimws(a$table$Subgroup) == "No"
  expect_equal(a$table$total_event_N[no], c("21/60", "14/40"))
  fit <- survival::coxph(survival::Surv(time, death) ~ x + age, subset(d, g1 == "No"))
  points <- attr(a$plot, "plot_data")
  first <- which(points$Stratum == "g1" & trimws(points$Subgroup) == "No")
  expect_length(first, 1L)
  expect_equal(as.numeric(points[first, c("hr", "lower", "upper")]),
               unname(exp(c(coef(fit)["x"], confint(fit)["x", ]))), tolerance = 1e-12)
  expect_identical(a$table[["HR (95% CI)"]][which(no)[1L]],
                   yyds_table2(fit)[["HR (95% CI)"]][1L])

  # Q3 exists in the raw data but is lost in the model after NA omission.
  d$group[1L] <- "Q3"
  d$age[1L] <- NA_real_
  design <- survey::svydesign(ids = ~1, weights = ~1, data = d)
  for (weighted in c(FALSE, TRUE)) {
    a <- suppressMessages(yyds_sub_analysis(
      data = d, design = if (weighted) design, family_type = "binomial",
      status = "death", exposure = "group", adjust_vars = "age",
      stratify_vars = "g1", ref = TRUE
    ))
    group <- subset(a$table, trimws(Subgroup) == "No")
    expect_equal(trimws(group$group), c("Q1", "Q2"))
    expect_equal(group$total_event_N, rep(paste0(sum(d$death[2:60]), "/59"), 2))
    expect_false(any(trimws(a$table$group) == "age", na.rm = TRUE))
    points <- attr(a$plot, "plot_data")
    pick <- trimws(points$Subgroup) == "No" & trimws(points$group) == "Q2"
    model <- if (weighted) {
      survey::svyglm(death ~ group + age, subset(design, g1 == "No"), family = quasibinomial())
    } else {
      glm(death ~ group + age, data = subset(d, g1 == "No"), family = binomial())
    }
    expect_equal(points$or[which(pick)], unname(exp(coef(model)["groupQ2"])), tolerance = 1e-10)
  }
  # The empty level must not make the otherwise estimable survey Cox fit singular.
  a <- suppressMessages(yyds_sub_analysis(
    design = design, time = "time", status = "death", exposure = "group",
    adjust_vars = "age", stratify_vars = "g1"
  ))
  group <- subset(a$table, trimws(Subgroup) == "No")
  expect_equal(trimws(group$group), c("Q1", "Q2"))
  expect_equal(group$total_event_N, rep(paste0(sum(d$death[2:60]), "/59"), 2))
  expect_equal(group[["HR (95% CI)"]][1], "Ref")
})

test_that("RCS selects the exposure tests wherever the spline appears", {
  withr::local_dir(withr::local_tempdir())
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  rcs <- rms::rcs
  Surv <- survival::Surv
  set.seed(110)
  d <- data.frame(x = rnorm(220), age = rnorm(220),
                  death = rbinom(220, 1, .4), time = rexp(220))
  dd <- rms::datadist(d)
  withr::local_options(list(datadist = dd))
  for (fit in list(rms::lrm(death ~ age + rcs(x, 4), d),
                   rms::ols(time ~ age + rcs(x, 4), d),
                   rms::cph(Surv(time, death) ~ age + rcs(x, 4), d),
                   rms::lrm(death ~ age * rcs(x, 4), d))) {
    tests <- stats::anova(fit, x)
    invisible(capture.output(ans <- yyds_rcs(fit, dist_type = "none")))
    expect_equal(attr(ans$predictions, "p_overall"), unname(tests[1L, "P"]))
    expect_equal(attr(ans$predictions, "p_nonlinear"),
                 unname(tests[grep("^ Nonlinear", rownames(tests))[1L], "P"]))
    expect_identical(getOption("datadist"), dd)
  }
})
