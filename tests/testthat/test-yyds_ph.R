test_that("PH statistics match cox.zph for complete cases and multi-level terms", {
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age + factor(ph.ecog),
    data = survival::lung
  )
  expected <- survival::cox.zph(fit)
  ph <- yyds_ph(fit, plot = FALSE)

  expect_null(ph$plot)
  expect_s3_class(ph$test, "cox.zph")
  expect_identical(ph$table$Variable, rownames(expected$table))
  expect_identical(tail(ph$table$Variable, 1), "GLOBAL")
  expect_equal(ph$table$df[2], 3)
  expect_equal(unname(as.matrix(ph$table[-1])), unname(expected$table))
  expect_equal(nrow(ph$test$y), fit$nevent)
})

test_that("selecting plots preserves the full test, residuals and survival curves", {
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age + factor(sex),
    data = survival::lung, x = TRUE
  )
  all_terms <- yyds_ph(fit)
  ph <- yyds_ph(fit, vars = "factor(sex)")
  expect_identical(ph$table, all_terms$table)
  expect_true(inherits(ph$plot, "ggplot"))
  expect_equal(nlevels(all_terms$plot$data$panel), 2)
  expect_equal(nlevels(ph$plot$data$panel), 1)
  expect_equal(ph$plot$data$x, ph$test$x)
  expect_equal(ph$plot$data$y, unname(ph$test$y[, 2]))
  expected <- graphics::plot(ph$test, var = 2, plot = FALSE)
  layers <- ggplot2::ggplot_build(ph$plot)$data
  expect_equal(layers[[3]]$y, expected$y[, 1])
  expect_equal(layers[[2]]$ymax, expected$y[, 2])
  expect_equal(layers[[2]]$ymin, expected$y[, 3])
  expect_error(yyds_ph(fit, vars = "GLOBAL"), "vars")
})

test_that("one predictor still has a global test and a single panel", {
  fit <- survival::coxph(survival::Surv(time, status) ~ age, data = survival::lung)
  ph <- yyds_ph(fit)
  expect_equal(ph$table$Variable, c("age", "GLOBAL"))
  expect_equal(nrow(ph$plot$data), fit$nevent)
  expect_error(yyds_ph(yyds_table2(fit, time_unit = "days")), "coxph")
})

test_that("ordinary PH p-values are not reported for survey-weighted models", {
  d <- survival::lung
  d$weight <- rep(c(1, 2), length.out = nrow(d))
  design <- survey::svydesign(ids = ~1, weights = ~weight, data = d)
  fit <- survey::svycoxph(survival::Surv(time, status) ~ age, design = design)
  expect_error(yyds_ph(fit), "svycoxph")
})
