test_that("category links resolve uniquely when normalized names collide", {
  categories <- c(
    "基本人口特征", "地区与户籍", "家庭与婚姻", "教育",
    "A/B", "A?B", "A-B-1", "Demographics"
  )
  heat <- data.frame(
    category = factor(categories, levels = categories),
    Variable = paste0("v", seq_along(categories)),
    check.names = FALSE
  )
  heat[["2015"]] <- seq_along(categories)
  meta <- data.frame(
    Variable = heat$Variable,
    original_vars = heat$Variable,
    easylabel = categories,
    detail = "Example"
  )

  rendered <- generate_html_definition_long(heat, meta)
  group_ids <- regmatches(
    rendered,
    gregexpr('(?<=<details id=")cat-[^"]+', rendered, perl = TRUE)
  )[[1]]
  group_links <- regmatches(
    rendered,
    gregexpr('(?<=href="#)cat-[^"]+', rendered, perl = TRUE)
  )[[1]]

  expect_length(group_ids, length(categories))
  expect_identical(anyDuplicated(group_ids), 0L)
  expect_identical(sort(group_links), sort(group_ids))
  expect_true("cat-Demographics" %in% group_ids)
})

test_that("SHARE Corona surveys are heatmap periods and other labels stay descriptive", {
  heat <- data.frame(category = "Follow-up", Variable = "event", check.names = FALSE)
  heat[["Wave 9"]] <- 3
  heat[["Corona Survey 1"]] <- 57479
  heat[["Corona Survey 2"]] <- 49263
  heat[["Corona Survey 1 note"]] <- "Interview"
  meta <- data.frame(Variable = "event", original_vars = "a", easylabel = "event", detail = "Label")
  result <- generate_html_definition_long(heat, meta)
  expect_match(result, "<th>Corona Survey 1 note</th><th>Wave 9</th><th>Corona Survey 1</th><th>Corona Survey 2</th>", fixed = TRUE)
  expect_equal(lengths(regmatches(result, gregexpr('class="year-cell"', result, fixed = TRUE))), 3L)
  expect_match(result, ">57,479</td>", fixed = TRUE)
  expect_match(result, ">49,263</td>", fixed = TRUE)
})
