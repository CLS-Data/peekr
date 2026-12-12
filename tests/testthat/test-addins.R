fake_ctx <- function(text, contents = "", row = 1, col = 1) function(...) list(
  contents = contents,
  selection = list(list(text = text, range = list(start = c(row = row, column = col)))))

test_that("add-in finds the selection or the name under the cursor", {
  local_mocked_bindings(getSourceEditorContext = fake_ctx("mydata"), .package = "rstudioapi")
  expect_equal(.bw_editor_target(), "mydata")
  local_mocked_bindings(getSourceEditorContext = fake_ctx("", contents = "summary(mydata$age)", row = 1, col = 11),
                        .package = "rstudioapi")
  expect_equal(.bw_editor_target(), "mydata")
  local_mocked_bindings(getSourceEditorContext = function(...) stop("no editor"), .package = "rstudioapi")
  expect_equal(.bw_editor_target(), "")
})

test_that("add-in browses the selected data frame in the background", {
  skip_on_cran()
  withr_viewer <- options(viewer = function(url, ...) NULL, browse.port = 7813)
  on.exit({ browse_close(quiet = TRUE); options(withr_viewer) }, add = TRUE)
  assign("mydata", df, envir = globalenv()); on.exit(rm("mydata", envir = globalenv()), add = TRUE)
  local_mocked_bindings(getSourceEditorContext = fake_ctx("mydata"), .package = "rstudioapi")
  suppressMessages(browse_addin())
  expect_identical(browse_data(), df)
  expect_true(isTRUE(.bw_state$running))
  local_mocked_bindings(getSourceEditorContext = fake_ctx("letters"), .package = "rstudioapi")
  expect_message(browse_addin(), "not a data frame")
  local_mocked_bindings(getSourceEditorContext = fake_ctx("mydata[mydata$sex == 1, ]"), .package = "rstudioapi")
  suppressMessages(browse_addin())
  expect_equal(nrow(browse_data()), sum(df$sex == 1))
})

test_that("browse(file =) reads a .dta file, and errors readably on a bad one", {
  skip_on_cran()
  old <- options(viewer = function(url, ...) NULL, browse.port = 7814)
  on.exit({ browse_close(quiet = TRUE); options(old) }, add = TRUE)
  suppressMessages(browse(file = good))
  expect_equal(nrow(browse_data()), 200)
  expect_error(browse(file = bad), "parse|read")
  browse_close(quiet = TRUE)
  expect_false(isTRUE(.bw_state$running))
  testServer(.bw_server(df, NULL, "f", init_file = good), {
    session$flushReact(); session$setInputs(reload = 1)
    expect_equal(rv$version, 1L); expect_equal(rv$msg, "")
  })
})

test_that("the example dataset and .dta file match", {
  path <- system.file("extdata", "cohort_example.dta", package = "peekr")
  expect_true(file.exists(path))
  d <- haven::read_dta(path)
  expect_equal(dim(d), dim(cohort_example))
  det <- .bw_var_details(cohort_example, "income")
  expect_equal(det$view, "hist")
  expect_gt(det$n_code, 0)
})
