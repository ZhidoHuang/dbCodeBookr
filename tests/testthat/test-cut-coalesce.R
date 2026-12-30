test_that("fixed cut labels agree with the assignment of each boundary", {
  d <- data.frame(age = c(39, 40, 41, 60, 61, NA))
  group <- function(value, right = TRUE) {
    as.character(yyds_cut(d, "age", value = value, right = right, verbose = FALSE)$ageq)
  }
  expect_identical(group(60), c("≤60", "≤60", "≤60", "≤60", ">60", NA))
  expect_identical(group(60, FALSE), c("<60", "<60", "<60", "≥60", "≥60", NA))
  expect_identical(group(c(40, 60)), c("≤40", "≤40", "40–60", "40–60", ">60", NA))
  expect_identical(group(c(40, 60), FALSE), c("<40", "40–60", "40–60", "≥60", "≥60", NA))
})

test_that("ordinary and survey quantiles keep labels in increasing order", {
  d <- data.frame(x = 1:9, w = rep(1, 9))
  design <- survey::svydesign(ids = ~1, weights = ~w, data = d)
  for (right in c(TRUE, FALSE)) {
    p <- c(.25, .50, .75)
    labels <- c("0–25th", "25–50th", "50–75th", "75–100th")
    a <- yyds_cut(d, "x", probs = p, right = right, verbose = FALSE)
    b <- yyds_cut(design = design, vars = "x", probs = p, right = right, verbose = FALSE)
    expect_identical(levels(a$xq), labels)
    expect_identical(levels(b$variables$xq), labels)
    reference <- cut(d$x, c(-Inf, 3, 5, 7, Inf), labels = labels, right = right)
    expect_identical(a$xq, reference)
    expect_identical(b$variables$xq, reference)
  }
  q <- yyds_cut(d, "x", ncut = 4, verbose = FALSE)
  expect_identical(levels(q$xq), paste0("Q", 1:4))
})

test_that("tied quantiles do not silently reuse an old grouping", {
  d <- data.frame(x = c(rep(0, 6), 1, 2), y = 1:8)
  expect_warning(out <- yyds_cut(d, c("x", "y"), ncut = 4, verbose = FALSE), "x .*分位点重合")
  expect_false("xq" %in% names(out))
  expect_true("yq" %in% names(out))
  d$xq <- "old"
  expect_error(yyds_cut(d, "x", ncut = 4, verbose = FALSE), "分位点重合.*xq")
  expect_identical(d$xq, rep("old", 8))
})

test_that("key order determines priority without moving the original columns", {
  d <- data.frame(year = c(1, 1, 2, 2), v_2 = c(20, NA, 30, NA), v_1 = c(10, 5, NA, NA))
  key <- c("_1", "_2")
  expect_silent(out <- yyds_coalesce(d, key))
  expect_identical(out, data.frame(year = d$year, v = c(10, 5, 30, NA)))
  expect_identical(yyds_coalesce(d[c("year", "v_1", "v_2")], key), out)
  expect_identical(yyds_coalesce(d, rev(key))$v, c(20, 5, 30, NA))
  log <- capture.output(checked <- yyds_coalesce(d, key, valid_var = "year"))
  expect_identical(checked, out)
  expect_true(any(grepl("year.*v_1.*v_2", log)))
  kept <- yyds_coalesce(d, key, remove_original = FALSE)
  expect_identical(kept$v, out$v)
  expect_identical(names(kept), c("year", "v", "v_2", "v_1"))
  expect_identical(kept[names(d)], d)
})

test_that("each prefix, suffix and substring group uses its own available keys", {
  d <- data.frame(x_c = c(30, 31, 32), y_b = c(4, NA, 5),
                  x_b = c(20, 21, NA), y_c = c(6, 7, NA), x_a = c(10, NA, NA))
  out <- yyds_coalesce(d)
  expect_identical(out$x, c(10, 21, 32))
  expect_identical(out$y, c(4, 7, 5))
  expect_identical(yyds_coalesce(d, c("_c", "_a", "_b"))$y, c(6, 7, 5))

  names(d) <- c("c.x", "b.y", "b.x", "c.y", "a.x")
  expect_identical(yyds_coalesce(d, c("a.", "b.", "c."), "starts_with"), out)
  names(d) <- c("x[c]1", "y[b]1", "x[b]1", "y[c]1", "x[a]1")
  middle <- yyds_coalesce(d, c("[a]", "[b]", "[c]"), "contains")
  expect_identical(middle$x1, out$x)
  expect_identical(middle$y1, out$y)
})

test_that("mutually exclusive waves give the same values in either order", {
  d <- data.frame(wave = 1:3, x_2 = c(NA, 20, NA), x_1 = c(10, NA, NA))
  expect_identical(yyds_coalesce(d, c("_1", "_2")), yyds_coalesce(d, c("_2", "_1")))
  d <- data.frame(x_1 = 1, x_w1 = 2, x_w2 = 3)
  expect_identical(yyds_coalesce(d, c("1", "_w2", "_w1"))$x, 3)
})
