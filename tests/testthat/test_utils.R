context("test_null_or")

test_that("testing that null or operator works", {
  `%||%` <- IDEAFilter:::`%||%`
  expect_true(NULL %||% TRUE)
  expect_true(TRUE %||% NULL)
})

test_that("escape_json_string escapes backslashes, quotes, and control chars", {
  escape_json_string <- IDEAFilter:::escape_json_string
  expect_equal(escape_json_string(character(0)), character(0))
  expect_equal(escape_json_string(NA_character_), NA_character_)
  expect_equal(escape_json_string("\\"), "\\\\")
  expect_equal(escape_json_string("\\a"), "\\\\a")
  expect_equal(escape_json_string("\"quoted\""), "\\\"quoted\\\"")
  expect_equal(escape_json_string("a\nb\rc\td\be\ff"), "a\\nb\\rc\\td\\be\\ff")
  expect_equal(escape_json_string("\a"), "\\u0007")
})

test_that("proportionSelectInput escapes backslashes and control chars in JSON labels", {
  proportionSelectInput <- IDEAFilter:::proportionSelectInput
  vec <- c("j", "\\", "\\a", "\a", "\"q\"", "line1\nline2", "tab\there")
  html <- as.character(shiny::isolate(
    proportionSelectInput("param", NULL, vec = vec, multiple = TRUE)
  ))

  expect_true(grepl('<option value="\\">', html, fixed = TRUE))
  expect_true(grepl('"name": "\\\\"', html, fixed = TRUE))
  expect_true(grepl('"name": "\\\\a"', html, fixed = TRUE))
  expect_true(grepl('"name": "\\u0007"', html, fixed = TRUE))
  expect_true(grepl('"name": "\\\"q\\\""', html, fixed = TRUE))
  expect_true(grepl('"name": "line1\\nline2"', html, fixed = TRUE))
  expect_true(grepl('"name": "tab\\there"', html, fixed = TRUE))
})

test_that("columnSelectInput escapes backslashes and quotes in JSON labels", {
  columnSelectInput <- IDEAFilter:::columnSelectInput
  df <- data.frame(a = c("x", "y"), b = c("1", "2"), stringsAsFactors = FALSE)
  names(df) <- c("col\\1", "col\"2")
  attr(df[[1]], "label") <- "path\\to\\\"file\"\nend"

  html <- as.character(shiny::isolate(columnSelectInput("col", NULL, data = df)))

  expect_true(grepl('"name": "col\\\\1"', html, fixed = TRUE))
  expect_true(grepl('"label": "path\\\\to\\\\\\"file\\"\\nend"', html, fixed = TRUE))
  expect_true(grepl('"name": "col\\"2"', html, fixed = TRUE))
})

test_that("IDEAFilter filters string columns containing backslashes", {
  df <- data.frame(
    some_numbers = 1:5,
    column_with_backslash = c("j", "\\", "\\a", "\a", "m"),
    stringsAsFactors = FALSE
  )

  shiny::testServer(
    IDEAFilter::IDEAFilter,
    args = list(data = df),
    {
      session$setInputs(add_filter_select = "")
      session$setInputs(add_filter_select = "column_with_backslash")
      session$setInputs(`filter_1-vector_filter-param` = c("\\", "\a"))
      res <- session$getReturned()()
      expect_equal(nrow(res), 2L)
      expect_equal(res$column_with_backslash, c("\\", "\a"))
    }
  )
})
