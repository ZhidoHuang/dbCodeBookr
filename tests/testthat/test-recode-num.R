test_that("numeric factor labels are converted to values, not level codes", {
  skip_if(rstudioapi::isAvailable(), "requires console output")
  x <- factor(c("20", "10", NA, "20"), levels = c("10", "20", "unused"))
  code <- capture.output(result <- withVisible(suppressMessages(recode.num(x))))
  expect_identical(result$value, x)
  expect_false(result$visible)
  expect_identical(trimws(code), c(
    "# recode.num(x)", "x <- as.character(x)", "x <- as.numeric(x)"
  ))
  eval(parse(text = code))
  expect_identical(x, c(20, 10, NA, 20))
})

test_that("factor labels appear once in the editable case_when template", {
  skip_if(rstudioapi::isAvailable(), "requires console output")
  df <- data.frame(age = factor(c("10", "20", "Unknown", NA, "Unknown")))
  code <- capture.output(result <- recode.num(df$age))
  expect_identical(result, df$age)
  expect_identical(trimws(code), c(
    "# recode.num(df$age)", "df$age <- as.character(df$age)",
    "df$age <- case_when(", 'df$age == "Unknown" ~ "Unknown",',
    "TRUE ~ df$age", ") %>% as.numeric()"
  ))
  # 模拟使用者在模板中指定 Unknown 的处理方式。
  code <- sub('~ "Unknown"', "~ NA_character_", code, fixed = TRUE)
  case_when <- dplyr::case_when
  `%>%` <- dplyr::`%>%`
  eval(parse(text = code))
  expect_identical(df$age, c(10, 20, NA, NA, NA))
})

test_that("numeric and character inputs keep their original behavior", {
  skip_if(rstudioapi::isAvailable(), "requires console output")
  x <- c(10, 20, NA)
  expect_length(capture.output(suppressMessages(recode.num(x))), 0L)
  x <- c("10", "20", NA)
  code <- capture.output(suppressMessages(recode.num(x)))
  expect_identical(trimws(code), c("# recode.num(x)", "x <- as.numeric(x)"))
  x <- c(x, "Unknown")
  expect_identical(trimws(capture.output(recode.num(x))), c(
    "# recode.num(x)", "x <- case_when(", 'x == "Unknown" ~ "Unknown",',
    "TRUE ~ x", ") %>% as.numeric()"
  ))
})
