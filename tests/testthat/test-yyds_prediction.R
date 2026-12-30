test_that("Logistic models share complete cases and compare each addition to Base", {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$wt[3] <- NA
  a <- yyds_prediction(
    data = d, outcome = "am", exposure = c("wt", "hp"), base_vars = "cyl",
    metrics = "all", thresholds = c(0.1, 0.2, 0.3)
  )
  expect_identical(a$sample$row, (1:32)[-3])
  expect_identical(names(a$models), c("Base", "Base + wt", "Base + hp"))
  expect_true(all(a$table$N == 31))
  expect_identical(a$table$C_index, a$table$AUC)
  expect_identical(a$table$C_lower, a$table$AUC_lower)
  expect_identical(a$table$Validation, rep("apparent", 3))
  y <- d$am[-3]
  for (i in 2:3) {
    p <- a$predictions[[i]]
    delta <- p - a$predictions[[1]]
    ranked <- outer(p[y == 1], p[y == 0], "-")
    expect_equal(a$table$AUC[i], mean((ranked > 0) + (ranked == 0) / 2))
    expect_equal(a$table$Brier[i], mean((y - p)^2))
    expect_equal(a$increment$Delta_AUC[i - 1], a$table$AUC[i] - a$table$AUC[1])
    expect_equal(a$increment$NRI[i - 1], mean(sign(delta[y == 1])) - mean(sign(delta[y == 0])))
    expect_equal(a$increment$IDI[i - 1], mean(delta[y == 1]) - mean(delta[y == 0]))
  }
  for (p in list(a$roc, a$calibration, a$dca)) expect_true(inherits(p, "ggplot"))
  for (threshold in c(0.1, 0.2, 0.3)) {
    positive <- a$predictions[[2]] >= threshold
    benefit <- mean(positive & y == 1) - mean(positive & y == 0) * threshold / (1 - threshold)
    curve <- a$dca$data
    expect_equal(curve$y[curve$x == threshold & curve$Model == "Base + wt"], benefit)
  }
})

test_that("stratified folds are shared, reproducible and scored out of sample", {
  d <- mtcars
  set.seed(7)
  seed_before <- .Random.seed
  run <- function() {
    yyds_prediction(
      d, outcome = "am", exposure = c("hp", "wt"), base_vars = "cyl",
      metrics = c("increment", "reclassification", "brier"),
      validation = "cv", folds = 4, seed = 42
    )
  }
  a <- run()
  expect_identical(.Random.seed, seed_before)
  expect_identical(a$sample, run()$sample)
  expect_identical(sort(unique(a$sample$fold)), 1:4)
  for (k in 1:4) {
    holdout <- a$sample$fold == k
    ref <- glm(am ~ cyl + hp, family = binomial(), data = d[!holdout, ])
    p <- predict(ref, newdata = d[holdout, ], type = "response")
    expect_equal(a$predictions[[2]][holdout], unname(p))
  }
  expect_equal(a$table$Brier[2], mean((a$predictions[[2]] - d$am)^2))
  expect_equal(a$increment$Delta_C, a$increment$Delta_AUC)
  expect_null(a$roc)
  expect_null(a$calibration)
  expect_null(a$dca)
})

test_that("Cox scores and discrimination match the fitted models", {
  d <- survival::lung
  d$death <- d$status - 1
  a <- yyds_prediction(
    d, "time", "death", c(Age = "age"), "sex",
    times = c("One year" = 365, "180 days" = 180),
    metrics = "all", thresholds = c(0.1, 0.2)
  )
  expect_equal(a$table$Model, rep(c("Base", "Base + Age"), each = 2))
  expect_equal(a$table$Time, rep(c(180, 365), 2))
  expect_equal(a$table$Events, rep(c(63, 121), 2))
  expected <- riskRegression::Score(
    list(M = a$models[[2]]), Surv(time, death) ~ 1,
    data = d, times = c(180, 365), contrasts = FALSE, null.model = FALSE
  )
  expect_equal(a$table$AUC[3:4], expected$AUC$score$AUC)
  expect_equal(a$table$Brier[3:4], expected$Brier$score$Brier)
  expect_equal(a$table$C_index[3], survival::concordance(a$models[[2]])$concordance)
  expect_equal(a$increment$Delta_AUC, a$table$AUC[3:4] - a$table$AUC[1:2])
  for (p in list(a$roc, a$calibration, a$dca)) {
    expect_equal(levels(p$data$Time), c("180 days", "One year"))
    expect_equal(nrow(ggplot2::ggplot_build(p)$layout$layout), 2)
  }
})

test_that("Cox validation predictions do not use events from the held-out fold", {
  d <- survival::lung
  d$death <- as.integer(d$status == 2)
  a <- yyds_prediction(
    d, "time", "death", "age", "sex", times = 180,
    validation = "cv", folds = 3, metrics = c("auc", "cindex", "reclassification")
  )
  for (k in 1:3) {
    test <- a$sample$fold == k
    ref <- survival::coxph(
      survival::Surv(time, death) ~ sex + age, data = d[!test, ], x = TRUE, y = TRUE
    )
    predicted <- riskRegression::predictRisk(ref, newdata = d[test, ], times = 180)
    expect_equal(a$predictions[[2]][test, 1], as.vector(predicted))
  }
  expect_true(all(is.finite(a$increment$NRI)))
})

test_that("continuous NRI and IDI use censoring weights, ties and event times", {
  # At 5, cases have weights 1, 4/3 after one of the four at risk is censored.
  d <- data.frame(time = c(9, 1, 5, 2, 7), status = c(1, 1, 1, 0, 0))
  r <- list(matrix(rep(0.5, 5)), matrix(c(0.4, 0.4, 0.7, 0.8, 0.5)))
  changes <- prediction_changes(d, r, 5)
  expect_equal(unname(changes[1, "NRI"]), 1 / 7 + 0.5)
  expect_equal(unname(changes[1, "IDI"]), (-0.1 * 3 + 0.2 * 4) / 7 + 0.05)
})

test_that("metric selection and conflicting inputs are handled explicitly", {
  a <- yyds_prediction(mtcars, outcome = "am", exposure = "wt", metrics = "auc")
  expect_null(a$increment)
  expect_null(a$dca)
  expect_false("C_index" %in% names(a$table))
  expect_error(yyds_prediction(mtcars, outcome = "am", exposure = "am"), "重复")
  expect_error(yyds_prediction(mtcars, outcome = "cyl", exposure = "wt"), "0 和 1")
  expect_error(yyds_prediction(mtcars, outcome = "am", exposure = "wt", metrics = "increment"), "base_vars")
  expect_error(yyds_prediction(mtcars, "mpg", "am", "wt", times = 100), "times")
  expect_error(yyds_prediction(mtcars, outcome = "am", exposure = "wt", times = 5), "time_var")
})
