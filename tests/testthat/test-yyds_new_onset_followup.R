test_that("diseases can start in different survey waves", {
  d <- data.frame(
    id = "007",
    wave = c(2015, 2011, 2013, 2018),
    iy = c(2015, 2012, 2013, 2018),
    im = c(7, 1, 9, 5),
    stroke = c(1, NA, 0, 0),
    heart = c(NA, 0, 0, NA)
  )

  calc <- function(mode) {
    yyds_new_onset_followup(
      d,
      c("stroke", "heart"),
      "id",
      "iy",
      "im",
      "wave",
      baseline = mode
    )
  }
  x <- calc("first_valid")
  expect_identical(
    names(x),
    c(
      "id",
      "stroke_year",
      "stroke",
      "stroke_followup",
      "heart_year",
      "heart",
      "heart_followup"
    )
  )
  expect_equal(x$id, "007")
  expect_equal(x$stroke_year, 2013)
  expect_equal(x$stroke, 1)
  expect_equal(x$stroke_followup, 22)
  expect_equal(x$heart_year, 2011)
  expect_equal(x$heart, 0)
  expect_equal(x$heart_followup, 20)

  y <- calc("first_visit")
  expect_equal(y$stroke_year, 2011)
  expect_true(is.na(y$stroke) && is.na(y$stroke_followup))
  expect_equal(y$heart_followup, 20)
})

test_that("only an initially negative person with later observations enters", {
  d <- data.frame(
    id = 1,
    year = c(2011, 2013, 2015),
    iyear = c(2011, 2013, 2015),
    imonth = 5,
    prior = c(NA, 1, 0),
    single = c(NA, 0, NA),
    unknown = NA_integer_,
    late = c(0, NA, 1),
    base = c(1, 0, 1)
  )
  x <- yyds_new_onset_followup(
    d,
    c("prior", "single", "unknown", "late", "base"),
    baseline = "first_valid"
  )
  expect_equal(x$prior_year, 2013)
  expect_equal(x$single_year, 2013)
  expect_true(is.na(x$unknown_year))
  for (k in c("prior", "single", "unknown", "base")) {
    expect_true(is.na(x[[k]]) && is.na(x[[paste0(k, "_followup")]]))
  }
  expect_equal(x$late, 1)
  expect_equal(x$late_followup, 48)
})

test_that("undated positives are never counted as event-free", {
  d <- data.frame(
    person = c("A", "A", "A", "A", NA, "B"),
    year = 2011:2016,
    iyear = 2011:2016,
    imonth = c(5, NA, 6, 3, 8, NA),
    a = c(0, 1, 0, 0, 1, 1),
    b = c(0, 1, 1, 1, 0, 1)
  )
  for (mode in c("first_valid", "first_visit")) {
    x <- yyds_new_onset_followup(
      d,
      c("a", "b"),
      id_col = "person",
      baseline = mode
    )
    expect_identical(x$person, "A")
    expect_equal(x$a_year, 2011)
    expect_true(is.na(x$a) && is.na(x$a_followup))
    expect_equal(x$b, 1)
    expect_equal(x$b_followup, 25)
  }
})

test_that("a tied baseline with a positive status cannot enter", {
  d <- data.frame(
    id = 2,
    year = 2011:2013,
    iyear = c(2012, 2012, 2013),
    imonth = c(6, 6, 1),
    a = c(0, 1, 0)
  )
  x <- yyds_new_onset_followup(d, "a", baseline = "first_valid")
  expect_equal(x$a_year, 2011)
  expect_true(is.na(x$a) && is.na(x$a_followup))
})

test_that("old calls retain the shared year, prior cases and zero follow-up", {
  d <- data.frame(
    id = c(3, 3, 2, 2, 1, 4),
    year = c(2013, 2011, 2011, 2013, 2011, 2013),
    imonth = 6,
    a = c(1, NA, 1, 0, 0, NA)
  )
  d$iyear <- d$year
  x <- yyds_new_onset_followup(d, "a")
  expect_named(x, c("id", "year", "a", "a_followup"))
  expect_equal(x$id, c(3, 2, 1, 4))
  expect_equal(x$year, c(2011, 2011, 2011, 2013))
  expect_equal(x$a, c(1, 1, 0, NA))
  expect_equal(x$a_followup, c(24, NA, 0, NA))
})

test_that("invalid inputs cannot silently become a non-event", {
  d <- data.frame(id = 1, year = 2011, iyear = 2011, imonth = 5, a = 99)
  expect_error(yyds_new_onset_followup(d, "a", baseline = "first_valid"), "0.1")
  d$imonth <- 13
  expect_error(yyds_new_onset_followup(d, "a", baseline = "first_visit"), "12")
  expect_error(yyds_new_onset_followup(d, "a", baseline = "unknown"))
})
