# Converted from the development test script; ok() is expect_true() with a label (see helper-fixtures.R).

test_that("labelled data", {
  testServer(.bw_server(df, NULL, "df"), {
    session$flushReact()
    ok(identical(output$title, "df") && identical(output$counts, "200 obs \u00b7 6 vars"), paste("title:", output$title, output$counts))
    ok(nrow(shown_vars()) == 6, "all vars listed")
    # simulate render to populate grid state
    gs$df <- rv$df; gs$cols <- grid_cols(); gs$labels <- TRUE
    p <- page_fun(NULL, params())
    ok(p$recordsTotal == 200 && nrow(p$data) == 5 && ncol(p$data) == 7, "page dims")
    ok(p$data[1, 3] %in% c("[1] Male", "[2] Female"), paste("label cell:", p$data[1,3]))
    ok(p$data[1, 4] == "[-9] Refused", paste("age label:", p$data[1,4]))
    ok(p$data[5, 4] == "[NA] Not asked", paste("tagged NA label:", p$data[5,4]))
    ok(p$data[1, 2] == "100000001", paste("id format:", p$data[1,2]))
    ok(grepl("bw-na", p$data[1, 5]), "NA shown as .")
    ok(p$data[1,7] %in% c("[1] a","[2] b"), "factor label")
    gs$labels <- FALSE
    p <- page_fun(NULL, params())
    ok(p$data[1, 3] %in% c("1","2") && p$data[1,4] == "-9", "raw values")
    ok(grepl("\\.a", p$data[5, 4]), paste("tagged NA raw:", p$data[5,4]))
    ok(!any(grepl("<&>", p$data[, 6], fixed = TRUE)), "html escaped")
    # sorting by score desc
    p <- page_fun(NULL, params(order = list(`0` = list(column = "4", dir = "desc"))))
    ok(as.integer(p$data[1,1]) == which.max(df$score), "sort desc")
    # search: name, var label, value label, regex
    session$setInputs(search = "female"); session$elapse(400)
    ok(identical(matches(), "sex"), paste("value label search:", paste(matches(), collapse=",")))
    session$setInputs(search = "^TOWN"); session$elapse(400)
    ok(identical(matches(), "town"), "regex name search case-insensitive")
    session$setInputs(search = "interview|residence"); session$elapse(400)
    ok(identical(matches(), c("age","town")), "regex label search")
    session$setInputs(only_matches = TRUE)
    ok(identical(grid_cols(), c("age","town")), "grid restricted to matches")
    session$setInputs(search = "(", only_matches = FALSE); session$elapse(400); session$flushReact()
    ok(grepl("Search error", rv$msg), paste("bad regex message:", rv$msg))
    session$setInputs(search = ""); session$elapse(400)
    # select a variable -> details
    session$setInputs(vars_rows_selected = 3)   # age
    d <- details()
    ok(d$name == "age" && d$label == "Age at interview", "details name/label")
    ok(d$n_miss == 1 && !is.null(d$stats) && !is.null(d$val_labels), "age: stats + value labels")
    ok(d$stats$Value[1] == "198", paste("stats exclude labelled codes, N =", d$stats$Value[1]))
    session$setInputs(vars_rows_selected = 2)   # sex
    ok(!is.null(details()$freq) && is.null(details()$stats), "sex: freq table")
    ok(all(grepl("^\\[", details()$freq$table$Value)), "freq shows [code] label")
    ok(identical(df, df_copy) && identical(rv$df, df_copy), "data unchanged")
  })
})

test_that("no labels", {
  testServer(.bw_server(plain, NULL, "plain"), {
    session$flushReact()
    ok(all(shown_vars()$label == ""), "no-label vars blank labels")
    gs$df <- rv$df; gs$cols <- grid_cols(); gs$labels <- TRUE
    p <- page_fun(NULL, params())
    ok(identical(p$data[1, ], c("1","1","a")), "plain page")
    session$setInputs(search = "y"); session$elapse(400)
    ok(identical(matches(), "y"), "search on unlabelled")
    session$setInputs(vars_rows_selected = 1)
    ok(!is.null(details()$freq) && is.null(details()$val_labels), "plain details")
  })
})

test_that("vars subset, empty start, loading good and bad files", {
  testServer(.bw_server(df, c("age","sex"), "df"), {
    session$flushReact(); ok(identical(grid_cols(), c("age","sex")), "vars subset")
  })
  testServer(.bw_server(), {
    session$flushReact()
    ok(output$title == "No data loaded" && output$counts == "" && is.null(rv$df), "empty start")
    session$setInputs(path = bad, open_path = 1)
    ok(grepl("Could not read bad.dta", rv$msg) && is.null(rv$df), paste("bad dta msg:", rv$msg))
    session$setInputs(reload = 1)
    ok(grepl("Nothing to reload", rv$msg), "reload without file")
    session$setInputs(path = good, open_path = 2)
    ok(nrow(rv$df) == 200 && rv$msg == "" && output$title == "good.dta" && grepl("200 obs", output$counts), output$title)
    ok(var_label(rv$df$sex) == "Sex of cohort member", "labels survive read_dta")
    session$setInputs(reload = 2); ok(rv$version == 2L, "reload re-reads")
    session$setInputs(path = "/nonexistent/x.dta", open_path = 3)
    ok(grepl("File not found", rv$msg) && nrow(rv$df) == 200, "missing file keeps data")
    session$setInputs(done = 1)
    ok(environment(finish)$stopped, "done stops app")
  })
  testServer(.bw_server(df, NULL, "df"), { session$setInputs(search = "zzzqqq"); session$elapse(400)
    ok(length(matches()) == 0 && nrow(shown_vars()) == 0, "no-match search") })
})

test_that("multi-select, kept across searches (vars: id sex age score town grp)", {
  testServer(.bw_server(df, NULL, "df"), {
    session$flushReact()
    set_search <- function(x) { session$setInputs(search = x); session$elapse(400) }
    set_search("sex of")
    ok(identical(shown_vars()$name, "sex"), "search finds sex")
    session$setInputs(vars_rows_selected = 1)
    ok(identical(selected_vars(), "sex") && identical(selected_var(), "sex"), "select sex")
    set_search("")                                  # clear search
    session$setInputs(vars_rows_selected = 2)       # client re-selects row 2 after redraw
    ok(identical(selected_vars(), "sex") && identical(selected_var(), "sex"), "kept after clearing search")
    set_search("town")
    session$setInputs(vars_rows_selected = NULL)    # sex hidden: nothing selected on screen
    ok(identical(selected_vars(), "sex"), "hidden selection kept")
    session$setInputs(vars_rows_selected = 1)
    ok(identical(selected_vars(), c("sex", "town")) && identical(selected_var(), "town"),
       paste("add town, data order:", paste(selected_vars(), collapse = ",")))
    set_search(""); session$setInputs(vars_rows_selected = c(2, 5))
    ok(identical(selected_vars(), c("sex", "town")), "both kept after clearing")
    session$setInputs(vars_rows_selected = 2)       # deselect town
    ok(identical(selected_vars(), "sex") && identical(selected_var(), "sex"), "deselect falls back")
    set_search("^(age|score)$"); session$setInputs(sel_all = 1)
    ok(identical(selected_vars(), c("sex", "age", "score")), "All adds shown vars")
    session$setInputs(sel_none = 1)
    ok(length(selected_vars()) == 0 && is.null(selected_var()), "None clears all")
    set_search(""); session$setInputs(vars_rows_selected = 3)
    rv$version <- rv$version + 1L; session$flushReact()
    ok(length(selected_vars()) == 0, "new data clears selection")
  })
})

test_that("percent base, views, defaults (CLS-style codes)", {
  d <- .bw_var_details(cls, "sex")
  ok(d$view == "freq" && pct_of(d, "[1] Male") == "44.4" && pct_of(d, "[-9] Refused") == "",
     "auto base: codes excluded from Percent")
  ok(d$freq$table$`% all`[d$freq$table$Value == "[-9] Refused"] == "2.0", "% all includes codes")
  ok(identical(d$freq$excluded, c(TRUE, TRUE, FALSE, FALSE, TRUE)), "excluded rows flagged (codes + missing)")
  d <- .bw_var_details(cls, "sex", base = "all")
  ok(pct_of(d, "[1] Male") == "43.0" && pct_of(d, "[-9] Refused") == "2.2", "all-values base")
  d <- .bw_var_details(cls, "sex", base = "min", min = 2)
  ok(pct_of(d, "[2] Female") == "100.0" && pct_of(d, "[1] Male") == "", "custom minimum")
  d <- .bw_var_details(cls, "sex", base = "min", min = NA)
  ok(pct_of(d, "[-9] Refused") == "2.2", "blank minimum = all values")
  d <- .bw_var_details(cls, "income")
  ok(d$view == "hist" && length(d$hist) == 95 && min(d$hist) >= 100, "income: auto histogram without codes")
  ok(d$stats$Value[1] == "95", "stats on base only")
  ok(nrow(d$excluded$table) == 4 && all(d$excluded$table$Percent == ""), "excluded codes listed under histogram")
  ok(grepl("4 excluded, 1 missing", d$base_note), d$base_note)
  d <- .bw_var_details(cls, "income", view = "freq")
  ok(d$view == "freq" && nrow(d$freq$table) > 30, "income forced to frequencies")
  d <- .bw_var_details(cls, "income", base = "min", min = 500, view = "hist")
  ok(all(d$hist >= 500), "histogram respects minimum")
  d <- .bw_var_details(cls, "sex", view = "hist")
  ok(d$view == "hist" && all(d$hist %in% 1:2), "categorical forced to histogram")
  d <- .bw_var_details(cls, "z")
  ok(d$view == "hist" && min(d$hist) < 0, "auto keeps unlabelled negatives (z-scores)")
  d <- .bw_var_details(cls, "grp")
  ok(!d$numeric && d$freq$table$Percent[1] == "63.2" && d$freq$table$Percent[3] == "", "factor: % of non-missing")
  testServer(.bw_server(cls, NULL, "cls"), {
    session$flushReact()
    session$setInputs(vars_rows_selected = 2)          # sex
    ok(details()$view == "freq", "server: default view")
    session$setInputs(pct_base = "all")
    ok(pct_of(details(), "[-9] Refused") == "2.2", "server: base input")
    session$setInputs(pct_base = "min", pct_min = 2)
    ok(pct_of(details(), "[1] Male") == "", "server: min input")
    session$setInputs(det_view = "hist")
    ok(details()$view == "hist", "server: view input")
    session$setInputs(vars_rows_selected = 4)          # grp (factor)
    ok(details()$view == "hist" && !is.null(details()$bars), "server: factor as histogram")
  })
  options(browse.percent_base = "min", browse.percent_min = 1, browse.details_view = "hist")
  ui <- as.character(.bw_ui())
  ok(grepl('value="min" selected', ui) && grepl('value="1"', ui) && grepl('value="hist" checked', ui),
     "UI defaults from options")
  options(browse.percent_base = NULL, browse.percent_min = NULL, browse.details_view = NULL)
  btn <- regmatches(u <- as.character(.bw_ui()), regexpr('<button[^>]*id="reload"[^>]*>', u))
  ok(grepl("disabled", btn), "Reload disabled initially")
  d <- .bw_var_details(cls, "income", base = "min", min = 500, view = "hist")
  ex <- d$excluded$table
  ok(nrow(ex) == 5 && grepl("Other values < 500", ex$Value[5]) &&
     as.integer(gsub(",", "", ex$Freq[5])) == sum(cls$income >= 0 & cls$income < 500, na.rm = TRUE),
     paste("excluded: codes + missing + lumped other:", paste(ex$Value, collapse = " | ")))
})

test_that("stable port for remembered pane sizes, with fallback", {
  skip_on_cran()
  options(viewer = function(url, ...) assign("last_url", url, globalenv()), browse.port = 7812)
  suppressMessages(browse(data.frame(x = 1))); u1 <- last_url
  suppressMessages(browse(data.frame(x = 2))); u2 <- last_url
  ok(identical(u1, u2) && grepl(":7812$", u1), paste("stable port:", u1, u2))
  browse_close(quiet = TRUE)
  blocker <- httpuv::startServer("127.0.0.1", 7812, list())   # port 7799 now taken by someone else
  r <- tryCatch({ suppressMessages(browse(data.frame(x = 3))); "ok" }, error = function(e) conditionMessage(e))
  ok(r == "ok" && !grepl(":7812$", last_url), paste("falls back when port busy:", last_url))
  browse_close(quiet = TRUE); httpuv::stopServer(blocker)
})

test_that("Missing: NA only vs NA + negative codes", {
  d <- .bw_var_details(cls, "sex")
  ok(d$missing == "na" && d$n_miss == 7 && is.null(d$miss_detail) && d$n_code == 3, "missing default: NA only")
  d <- .bw_var_details(cls, "sex", missing = "codes")
  ok(d$n_miss == 10 && nrow(d$miss_detail) == 3 &&
     identical(d$miss_detail$Value, c("[-9] Refused", "[-1] N/A", ".")), paste("missing + codes:", paste(d$miss_detail$Value, collapse = "|")))
  d <- .bw_var_details(cls, "z", missing = "codes")
  ok(d$n_miss == 0 && d$n_code == 0, "unlabelled negatives are not codes")
  # haven user-defined missing (SPSS-style) and tagged NA count as missing either way
  d <- .bw_var_details(sp, "q")
  ok(d$n_miss == 3 && grepl("3 missing", d$base_note), paste("spss user NA counted as missing:", d$base_note))
  ft <- d$freq$table
  ok(ft$Percent[ft$Value == "[-9] Refused (missing)"] == "" && ft$Percent[ft$Value == "99 (missing)"] == "" &&
     ft$Percent[ft$Value == "1"] == "33.3",
     paste("spss user NA out of Percent:", paste(ft$Value, ft$Percent, collapse = "|")))
  d <- .bw_var_details(sp, "q", missing = "codes")
  ok(d$n_miss == 4 && any(grepl("\\[-8\\] DK", d$miss_detail$Value)), "spss: + unlabelled-as-missing code -8")
  d <- .bw_var_details(sp, "t", missing = "codes")
  ok(d$n_miss == 2 && any(grepl("Not asked", d$miss_detail$Value)), "tagged NA + code in breakdown")
  testServer(.bw_server(cls, NULL, "cls"), {
    session$flushReact()
    session$setInputs(vars_rows_selected = 2)
    ok(details()$n_miss == 7, "server: missing default")
    session$setInputs(miss_mode = "codes")
    ok(details()$n_miss == 10, "server: missing + codes")
    html <- as.character(output$details$html)
    ok(grepl("NA + negative codes", html, fixed = TRUE) && grepl("bw-sub", html), "server: breakdown rendered")
    session$setInputs(vars_rows_selected = 1)          # income: histogram
    html <- as.character(output$details$html)
    ok(grepl("bw-desc", html) && grepl(">Mean<", html) && grepl(">Median<", html), "descriptives under histogram")
  })
  options(browse.missing = "codes"); ok(grepl('value="codes" checked', as.character(.bw_ui())), "missing default from option"); options(browse.missing = NULL)
})

test_that("Remembered folder", {
  .bw_state$last_dir <- NULL; unlink(.bw_dir_file())
  ok(is.null(.bw_last_dir()), "no remembered folder at first")
  testServer(.bw_server(), {
    session$setInputs(path = good, open_path = 1)
    ok(identical(.bw_last_dir(), dirname(normalizePath(good))), "folder remembered after load")
  })
  .bw_state$last_dir <- NULL                          # new R session: read from disk
  ok(identical(.bw_last_dir(), dirname(normalizePath(good))), "folder persisted to config file")
  options(browse.remember_dir = FALSE); .bw_state$last_dir <- NULL
  ok(is.null(.bw_last_dir()), "remember_dir = FALSE ignores the file"); options(browse.remember_dir = NULL)
})

test_that("Drag and drop (upload)", {
  up <- tempfile(fileext = ".dta"); invisible(file.copy(good, up))
  testServer(.bw_server(), {
    ok(getOption("shiny.maxRequestSize") >= 1024^3, "upload limit raised")
    session$setInputs(drop_file = data.frame(name = "my data.dta", size = file.size(up), type = "", datapath = up))
    ok(nrow(rv$df) == 200 && rv$name == "my data.dta" && is.null(rv$file) && rv$uploaded, "dropped file loaded")
    ok(grepl("uploaded copy", output$counts), output$counts)
    ok(!file.exists(up), "temp upload removed")
    session$setInputs(reload = 1)
    ok(grepl("not available for a dropped file", rv$msg), rv$msg)
    txt <- tempfile(fileext = ".csv"); writeLines("a", txt)
    session$setInputs(drop_file = data.frame(name = "x.csv", size = 2, type = "", datapath = txt))
    ok(grepl("not a .dta", rv$msg) && rv$name == "my data.dta", "non-dta drop refused")
    session$setInputs(path = good, open_path = 1)
    ok(!rv$uploaded && !is.null(rv$file), "open from disk after drop re-enables reload")
  })
})

test_that("regression: empty start, vars table reports an empty selection", {
  r <- tryCatch({ testServer(.bw_server(), {
    session$setInputs(vars_rows_selected = integer()); session$flushReact()
    ok(identical(sel_names(), character()), "empty start: selection stays character()")
  }); "ok" }, error = function(e) conditionMessage(e))
  ok(r == "ok", paste("empty start does not crash:", r))
})

test_that("cumulative percent follows the Percent base", {
  cum_of <- function(d, val) d$freq$table$`Cum. %`[d$freq$table$Value == val]
  d <- .bw_var_details(cls, "sex")                 # codes outside the base
  expect_equal(cum_of(d, "[1] Male"), "44.4")
  expect_equal(cum_of(d, "[2] Female"), "100.0")
  expect_equal(cum_of(d, "[-9] Refused"), "")
  expect_equal(cum_of(d, "."), "")
  d <- .bw_var_details(cls, "sex", base = "all")   # codes now included, listed first
  expect_equal(cum_of(d, "[-9] Refused"), "2.2")
  expect_equal(cum_of(d, "[2] Female"), "100.0")
  d <- .bw_var_details(cls, "sex", base = "min", min = 2)
  expect_equal(cum_of(d, "[1] Male"), "")
  expect_equal(cum_of(d, "[2] Female"), "100.0")
  d <- .bw_var_details(cls, "grp")                 # factor: non-missing
  expect_equal(d$freq$table$`Cum. %`, c("63.2", "100.0", ""))
  tab <- .bw_var_details(cls, "income", view = "freq")$freq$table
  inb <- nzchar(tab$Percent)
  expect_equal(tail(tab$`Cum. %`[inb], 1), "100.0")
})

test_that("clicking a grid cell focuses its variable", {
  testServer(.bw_server(df, NULL, "df"), {         # vars: id sex age score town grp
    session$flushReact()
    output$grid                                    # render: sets the grid columns
    session$setInputs(grid_click = list(col = 3, add = FALSE))
    expect_equal(selected_var(), "age"); expect_equal(sel_names(), "age")
    session$setInputs(grid_click = list(col = 2, add = FALSE))   # selection moves
    expect_equal(sel_names(), "sex"); expect_equal(selected_var(), "sex")
    session$setInputs(grid_click = list(col = 4, add = TRUE))    # modifier: add
    expect_equal(sel_names(), c("sex", "score")); expect_equal(selected_var(), "score")
    session$setInputs(grid_click = list(col = 5, add = FALSE))   # several selected: focus only
    expect_equal(sel_names(), c("sex", "score")); expect_equal(selected_var(), "town")
    session$setInputs(vars_rows_selected = c(2, 4))              # list echo keeps the focus
    expect_equal(selected_var(), "town")
    session$setInputs(grid_click = list(col = 4, add = TRUE))    # modifier: remove
    expect_equal(sel_names(), "sex")
    session$setInputs(grid_click = list(col = 0, add = FALSE))   # row-number column: ignored
    expect_equal(sel_names(), "sex")
    session$setInputs(search = "zzz_no_match"); session$elapse(400)
    session$setInputs(grid_click = list(col = 6, add = FALSE))   # hidden by the search
    expect_equal(selected_var(), "grp")
    expect_match(as.character(output$details$html), "hidden by the current search")
  })
})

test_that("theme switch: live change, saved choice, overrides", {
  .bw_state$theme <- NULL; unlink(.bw_theme_file())
  old <- options(browse.theme = NULL); on.exit(options(old), add = TRUE)
  expect_equal(.bw_theme_mode(), "auto")
  testServer(.bw_server(df, NULL, "df", theme = "light"), {
    expect_equal(cur_theme(), "light")
    session$setInputs(theme_mode = "light")        # initial value from the page: ignored
    session$setInputs(theme_mode = "dark")
    expect_equal(cur_theme(), "dark")
    session$setInputs(theme_mode = "light")
    expect_equal(cur_theme(), "light")
    session$setInputs(theme_mode = "dark")
  })
  expect_equal(.bw_saved_theme(), "dark")
  .bw_state$theme <- NULL                          # new R session: read from disk
  expect_equal(.bw_theme_mode(), "dark")
  options(browse.theme = "light")
  expect_equal(.bw_theme_mode(), "light")          # option beats the saved choice
  expect_equal(.bw_theme_mode("auto"), "auto")     # argument beats both
  expect_error(.bw_theme_mode("purple"))
  ui <- htmltools::renderTags(.bw_ui("dark", mode = "dark"))
  expect_match(ui$html, 'value="dark" checked')
  expect_match(ui$head, "classList.add\\('bw-dark'\\)")
  .bw_state$theme <- NULL; unlink(.bw_theme_file())
})

test_that("histogram bins and hover", {
  b <- .bw_hist_bins(c(1, 1, 2, 5), labels = c(Male = 1, Female = 2))
  ok(b$single && identical(b$n, c(2L, 1L, 0L, 0L, 1L)) &&
     identical(b$text[1:3], c("[1] Male", "[2] Female", "3")), "whole numbers: one bar per value, labelled")
  ok(all(b$hi - b$lo == 1) && b$lo[1] == 0.5, "one-value bars centred on the value")
  b <- .bw_hist_bins(0:1000)
  w <- b$hi - b$lo
  ok(!b$single && all(w == w[1]) && w[1] %in% c(2, 5, 10, 20, 50) && b$text[1] == paste0("0–", w[1] - 1) &&
     sum(b$n) == 1001, paste("wide integer range: equal whole-number bars:", b$text[1]))
  b <- .bw_hist_bins(seq(-2, 2, length.out = 500))
  ok(!b$is_int && sum(b$n) == 500 && grepl("^\\[.*\\)$", b$text[1]) && grepl("\\]$", tail(b$text, 1)) &&
     length(b$n) >= 8 && length(b$n) <= 45, "continuous: pretty [a, b) bins")
  ok(is.null(.bw_hist_bins(numeric())), "no values: no bins")
  ok(.bw_hist_bins(c(3, 3))$n == 2, "a single value")
  d <- .bw_var_details(cls, "sex", view = "hist")
  ok(all(c("Male", "Female") %in% names(d$hist_labels)), "value labels passed to histogram")
  testServer(.bw_server(cls, NULL, "cls"), {
    session$flushReact()
    session$setInputs(vars_rows_selected = 2, det_view = "hist")    # sex: values 1, 2
    b <- hist_bins()
    session$setInputs(hist_hover = list(x = 1, y = 1, coords_css = list(x = 50, y = 80)))
    html <- as.character(output$hist_tip$html)
    n1 <- sum(cls$sex == 1, na.rm = TRUE)
    ok(grepl("[1] Male", html, fixed = TRUE) && grepl(paste0("N = ", n1), html) &&
       grepl(sprintf("%.1f%%", 100 * n1 / sum(cls$sex %in% 1:2)), html, fixed = TRUE),
       paste("hover tooltip:", html))
    session$setInputs(hist_hover = list(x = 1, y = 1e6, coords_css = list(x = 50, y = 5)))
    ok(is.null(output$hist_tip$html) || !grepl("bw-tip", as.character(output$hist_tip$html)), "no tooltip above the bar")
  })
  ok(grepl("bw-ico", as.character(.bw_ui())) && !grepl("fa-sun", as.character(.bw_ui())), "light theme uses the sun icon")
})

test_that("factors and characters: levels and histograms", {
  f <- data.frame(g = factor(c("a", "a", "c", NA), levels = c("a", "b", "c")),
                  s = c("x", "y", "y", NA), stringsAsFactors = FALSE)
  m <- data.frame(many = as.character(1:60), stringsAsFactors = FALSE)
  d <- .bw_var_details(f, "g")
  ok(identical(d$levels$Level, c("a", "b", "c")) && identical(d$levels$Code, 1:3), "factor levels listed")
  ok(d$view == "freq" && "[2] b" %in% d$freq$table$Value, "auto: frequencies, empty level included")
  d <- .bw_var_details(f, "g", view = "hist")
  ok(d$view == "hist" && identical(d$bars$n, c(2L, 0L, 1L)) && identical(d$bars$text, c("[1] a", "[2] b", "[3] c")) &&
     isTRUE(all.equal(d$bars$pct, c(200, 0, 100) / 3)), "factor histogram: a bar per level, empty ones too")
  ok(is.null(d$freq) && d$excluded$table$Value == "." && grepl("1 missing", d$base_note), "missing listed under the histogram")
  d <- .bw_var_details(f, "s", view = "hist")
  ok(is.null(d$levels) && identical(d$bars$text, c("y", "x")) && identical(d$bars$n, 2:1), "character histogram, most common first")
  d <- .bw_var_details(m, "many", view = "hist")
  ok(d$view == "freq" && grepl("too many for a histogram", d$freq$note), "too many values: frequencies instead")
  ok(.bw_var_details(m, "many", view = "hist", max_bars = 60)$view == "hist", "max_bars")
  d <- .bw_var_details(data.frame(g = factor(c(NA, NA), levels = "a")), "g", view = "hist")
  ok(d$view == "hist" && d$bars$n == 0, "all missing: an empty bar")
  testServer(.bw_server(f, NULL, "f"), {
    session$flushReact()
    session$setInputs(vars_rows_selected = 1, det_view = "hist")
    html <- as.character(output$details$html)
    ok(grepl(">Levels<", html) && regexpr(">Levels<", html) < regexpr(">Histogram<", html) &&
       grepl("Not in histogram", html), "server: levels section above the histogram")
    session$setInputs(hist_hover = list(x = 2, y = 0, coords_css = list(x = 50, y = 80)))
    ok(grepl("[2] b", as.character(output$hist_tip$html), fixed = TRUE) &&
       grepl("N = 0", as.character(output$hist_tip$html)), "hover on an empty level")
  })
})

test_that("natural-language search: metadata only, ranking, settings", {
  skip_if_not_installed("curl"); skip_if_not_installed("jsonlite")
  # Fake embedding service: a few topic dimensions; records what is sent.
  sent <- new.env(); sent$bodies <- list(); sent$headers <- list()
  vec <- function(t) c(grepl("income|money|earn", t, TRUE), grepl("\\bage\\b|old", t, TRUE),
                       grepl("smok|cigar", t, TRUE), 0.05)
  fake <- function(url, body = NULL, headers = character(), timeout = 120) {
    sent$bodies[[length(sent$bodies) + 1]] <- body; sent$headers[[length(sent$headers) + 1]] <- headers
    if (grepl("/api/tags$", url))
      return(list(models = list(list(name = "nomic-embed-text", capabilities = list("embedding")),
                                list(name = "llama3", capabilities = list("completion")))))
    inp <- unlist(body$input)
    if (grepl("/api/embed$", url)) return(list(embeddings = lapply(inp, vec)))
    d <- lapply(seq_along(inp), function(i) list(index = i - 1L, embedding = vec(inp[i])))
    list(data = rev(d))                          # out of order on purpose
  }
  local_mocked_bindings(.bw_http = fake, .bw_http_async = function(url, body = NULL, headers = character(),
                                                                   done, fail, timeout = 300)
    done(fake(url, body, headers)))
  .bw_state$nl_cache <- NULL; .bw_state$nl_cfg <- NULL; .bw_state$nl_key <- NULL
  d <- data.frame(id = 1:3, inc = c(10, 20, 30), smk = c("never smoked", "SECRETVALUE", "daily"),
                  stringsAsFactors = FALSE)
  attr(d$inc, "label") <- "Household income"; attr(d$smk, "label") <- "Smoking status (verbatim)"
  d$age <- haven::labelled(c(30, -9, 40), c(Refused = -9, Ninety = 90), label = "Age at interview")
  tx <- .bw_var_texts(d)
  ok(identical(tx[3], "smk: Smoking status (verbatim)") && !any(grepl("SECRETVALUE|never smoked", tx)),
     "character values are never part of the text")
  ok(identical(tx[4], "age: Age at interview. Values: Ninety"), paste("negative codes left out:", tx[4]))
  ok(.bw_is_local_host("http://localhost:11434") && .bw_is_local_host("127.0.0.1:11434") &&
     !.bw_is_local_host("http://gpu.example.org:11434"), "local Ollama address")
  ok(identical(.bw_ollama_models("http://localhost:11434"), "nomic-embed-text"), "only embedding models listed")
  cfg <- list(provider = "openrouter", model = "qwen/qwen3-embedding-8b", key = "test-key")
  sent$bodies <- list(); sent$headers <- list()
  m <- .bw_embed(c("income", "age", "smoking"), cfg)
  ok(which.max(m[1, ]) == 1 && which.max(m[3, ]) == 3 && isTRUE(all.equal(rowSums(m^2), rep(1, 3))),
     "openrouter: rows back in input order, unit length")
  ok(identical(sent$headers[[1]][["Authorization"]], "Bearer test-key") && sent$bodies[[1]]$dimensions == 1024,
     "openrouter: key in header, qwen3 shortened to 1024 dimensions")
  sent$bodies <- list()
  s <- .bw_nl_rank(d, "how much money people earn", cfg)
  ok(names(s)[1] == "inc", paste("ranking:", paste(names(s), collapse = ",")))
  ok(grepl("^Instruct:", tail(unlist(sent$bodies[[length(sent$bodies)]]$input), 1)), "qwen3 query instruction")
  n_calls <- length(sent$bodies); .bw_nl_rank(d, "age", cfg)
  ok(length(sent$bodies) == n_calls + 1, "variable embeddings cached: only the query is sent again")
  ok(!any(grepl("SECRETVALUE", unlist(lapply(sent$bodies, function(b) b$input)))), "no data values sent")

  testServer(.bw_server(d, NULL, "d"), {
    session$flushReact()
    session$setInputs(search_mode = "nl")
    ok(is.null(nl_cfg()), "dialog first: nothing set up")
    session$setInputs(nl_provider = "openrouter", nl_or_model = "qwen/qwen3-embedding-8b",
                      nl_key = "pasted-key", nl_ok = FALSE, nl_confirm = 1)
    ok(is.null(nl_cfg()), "not without ticking the box")
    session$setInputs(nl_ok = TRUE, nl_confirm = 2)
    ok(identical(nl_cfg()$key, "pasted-key") && identical(.bw_state$nl_key, "pasted-key") &&
       is.null(.bw_state$nl_cfg$key), "key kept for the session, not in the saved settings")
    ok(!nl_q$inflight && nzchar(output$nl_status), "variables embedded when settings are confirmed")
    session$setInputs(search = "smoking habits", search_go = list(q = "smoking habits", t = 1))
    sv <- shown_vars()
    ok(nrow(sv) == 4 && sv$name[1] == "smk" && "score" %in% names(sv), "all variables ranked, best first, with scores")
    ok(setequal(matches(), names(d)), "fewer than 25 variables: all count as matches")
    ok(grepl("OpenRouter", output$nl_status) && grepl("Ranked", output$nl_status), output$nl_status)
    session$setInputs(search = "")
    ok(is.null(nl_scores()) && nrow(shown_vars()) == 4, "clearing the search clears the ranking")
    session$setInputs(search_mode = "regex", search = "^inc"); session$elapse(400)
    ok(identical(matches(), "inc") && !"score" %in% names(shown_vars()), "back to regex")
  })
  .bw_state$nl_cache <- NULL; .bw_state$nl_cfg <- NULL; .bw_state$nl_key <- NULL
})

test_that("natural-language search: OpenRouter key from the environment", {
  skip_if_not_installed("curl"); skip_if_not_installed("jsonlite")
  old <- Sys.getenv("OPENROUTER_API_KEY", NA)
  on.exit(if (is.na(old)) Sys.unsetenv("OPENROUTER_API_KEY") else Sys.setenv(OPENROUTER_API_KEY = old))
  Sys.setenv(OPENROUTER_API_KEY = "env-key"); .bw_state$nl_key <- NULL
  sent_key <- NULL
  local_mocked_bindings(.bw_openrouter_models = function() stop("offline"),
    .bw_http_async = function(url, body = NULL, headers = character(), done, fail, timeout = 300) {
      sent_key <<- headers[["Authorization"]]
      done(list(data = lapply(seq_along(body$input) - 1, function(i) list(index = i, embedding = list(1, 0)))))
    })
  testServer(.bw_server(data.frame(x = 1), NULL, "d"), {
    session$setInputs(search_mode = "nl", nl_provider = "openrouter", nl_or_model = "m",
                      nl_key = "", nl_ok = TRUE, nl_confirm = 1)
    ok(identical(nl_cfg()$key, "env-key") && is.null(.bw_state$nl_key), "env var used when no key typed")
    ok(identical(sent_key, "Bearer env-key"), "model checked with that key")
  })
  .bw_state$nl_cfg <- NULL
})

test_that("natural-language search: a search made while busy waits its turn", {
  skip_if_not_installed("curl"); skip_if_not_installed("jsonlite")
  queue <- list()                                 # requests held until released
  local_mocked_bindings(.bw_http_async = function(url, body = NULL, headers = character(), done, fail, timeout = 300) {
    inp <- unlist(body$input)
    queue[[length(queue) + 1]] <<- function() done(list(embeddings = lapply(inp, function(t)
      c(grepl("inc", t), grepl("age", t), 0.1))))
  })
  .bw_state$nl_cache <- NULL
  d <- data.frame(inc = 1, age = 2)
  testServer(.bw_server(d, NULL, "d"), {
    session$setInputs(search_mode = "nl", nl_provider = "ollama", nl_host = "http://localhost:11434",
                      nl_ol_model = "m", nl_ok = TRUE, nl_confirm = 1)
    ok(nl_checking() && is.null(nl_cfg()) && grepl("Checking", nl_check_msg()), "model checked first")
    queue[[1]]()                                   # check passes -> set up, preparing
    ok(!nl_checking() && !is.null(nl_cfg()), "set up after the check")
    ok(nl_q$inflight && length(queue) == 2 && grepl("Embedding 2 variables", nl_busy()), "preparing in the background")
    session$setInputs(search = "age", search_go = list(q = "age", t = 1))
    ok(identical(nl_q$pending, "age") && length(queue) == 2, "search queued, not sent twice")
    queue[[2]]()                                   # variables embedded -> queued search starts
    ok(length(queue) == 3 && nl_q$inflight, "queued search sent after preparing")
    queue[[3]]()
    ok(!nl_q$inflight && names(nl_scores())[1] == "age" && !nzchar(nl_busy()), "search result arrives")
  })
  .bw_state$nl_cache <- NULL; .bw_state$nl_cfg <- NULL
})

test_that("Open .dta: system dialog outside the Viewer, button re-enabled after", {
  calls <- list()
  local_mocked_bindings(.bw_pick_file = function(dir = NULL, in_viewer = TRUE) {
    calls[[length(calls) + 1]] <<- in_viewer; NULL })
  testServer(.bw_server(), {
    session$setInputs(bw_in_frame = FALSE, load = 1); session$flushReact()
    ok(length(calls) == 1 && identical(calls[[1]], FALSE), "dialog run, not in the Viewer")
    ok(!picking, "ready for the next click")
    session$setInputs(bw_in_frame = TRUE, load = 2); session$flushReact()
    ok(length(calls) == 2 && isTRUE(calls[[2]]), "in the Viewer: RStudio's dialog allowed")
  })
})

test_that("unlabelled negative codes count as missing codes; genuine negatives kept", {
  ages <- c(30, 40, 50, -1, -8, -9, NA, 45)                 # no value labels
  d <- data.frame(age = ages, z = c(-1.2, 0.3, -1, 2, -0.5, 1, NA, 0),
                  chg = c(-3, -1, 0, 2, 5, -12, 1, 0))
  expect_setequal(.bw_miss_codes(ages, numeric()), c(-1, -8, -9))
  expect_length(.bw_miss_codes(d$z, numeric()), 0)          # other negatives: genuine
  expect_length(.bw_miss_codes(d$chg, numeric()), 0)        # -12 is not a code
  expect_setequal(.bw_miss_codes(c(5, 10, -999, -998, -99, -1), numeric()), c(-999, -998, -99, -1))
  expect_length(.bw_miss_codes(c(5, -999, -500), numeric()), 0)   # -500: genuine
  # labelled codes still count, alongside unlabelled ones
  expect_setequal(.bw_miss_codes(c(1, -1, -7), c(`Refused` = -9)), c(-9, -1, -7))

  h <- .bw_var_details(d, "age", view = "hist")
  ok(identical(sort(h$hist), c(30, 40, 45, 50)), "histogram leaves out -1, -8, -9")
  ok(grepl("n = 4). 3 excluded, 1 missing", h$base_note, fixed = TRUE), h$base_note)
  ok(all(c("-9", "-8", "-1") %in% h$excluded$table$Value), "codes listed as excluded")
  f <- .bw_var_details(d, "age", view = "freq")$freq$table
  ok(f$Percent[f$Value == "-1"] == "" && f$Percent[f$Value == "30"] == "25.0", "Percent base")
  ok(.bw_var_details(d, "age", missing = "codes")$n_miss == 4, "NA + codes")
  ok(length(.bw_var_details(d, "z", view = "hist")$hist) == 7, "z-scores keep negatives")
  old <- options(browse.missing_codes = c(-1, -8)); on.exit(options(old))
  ok(length(.bw_var_details(d, "age", view = "hist")$hist) == 7, "option narrows the set")
})

test_that("Excl. values: user-listed codes, positive or negative", {
  p <- .bw_parse_values("-9:-7, 99 999;  -1,abc 2:x")
  expect_setequal(p$values, c(-9, -8, -7, 99, 999, -1))
  expect_equal(p$bad, c("abc", "2:x"))
  expect_length(.bw_parse_values("")$values, 0)

  d <- data.frame(x = c(1, 2, 3, 99, 99, 999, -8, NA))
  h <- .bw_var_details(d, "x", base = "list", view = "hist", excl = c(99, 999))
  ok(identical(sort(h$hist), c(-8, 1, 2, 3)), "listed values left out, others kept")
  ok(grepl("except 99, 999 (n = 4). 3 excluded", h$base_note, fixed = TRUE), h$base_note)
  ok(all(c("99", "999") %in% h$excluded$table$Value) &&
       !any(grepl("Other", h$excluded$table$Value)), "listed values shown one by one")
  f <- .bw_var_details(d, "x", base = "list", view = "freq", excl = 99)$freq$table
  ok(f$Percent[f$Value == "99"] == "" && f$Percent[f$Value == "1"] == "20.0", "Percent base")
  m <- .bw_var_details(d, "x", base = "list", missing = "codes", excl = c(99, -8))
  ok(m$n_miss == 4 && m$code_kind == "listed values", "NA + codes uses the listed values")
  ok(.bw_var_details(d, "x", base = "list", excl = numeric())$base_note |>
       grepl(pattern = "no values listed"), "nothing listed: all values")

  testServer(.bw_server(d, NULL, "d"), {
    session$setInputs(search = ""); session$elapse(500)
    session$setInputs(pct_base = "list", pct_excl = "99, 999, zz", det_view = "hist",
                      miss_mode = "codes")
    session$elapse(500)
    session$setInputs(vars_rows_selected = 1)
    ok(identical(sort(details()$hist), c(-8, 1, 2, 3)), "server: listed values excluded")
    ok(grepl("Not understood (ignored): zz", details()$base_note, fixed = TRUE), "bad entry noted")
    ok(grepl("NA + listed values", as.character(output$details$html), fixed = TRUE), "Missing says listed values")
  })
})

test_that("natural-language search: model prompts, OpenRouter list, failed check", {
  skip_if_not_installed("curl"); skip_if_not_installed("jsonlite")
  q <- .bw_nl_profile("qwen/qwen3-embedding-8b")
  ok(grepl("^Instruct:", q$query) && identical(q$dims, 1024L) && q$doc == "", "qwen3 profile")
  ok(.bw_nl_profile("nomic-embed-text:latest")$doc == "search_document: ", "nomic doc prefix")
  ok(.bw_nl_profile("intfloat/multilingual-e5-large")$query == "query: ", "e5 query prefix")
  ok(.bw_nl_profile("embeddinggemma:300m")$query == "task: search result | query: ", "embeddinggemma")
  u <- .bw_nl_profile("some-future-embedder")
  ok(u$query == "" && u$doc == "" && is.null(u$dims), "unknown model: no prefixes")
  old <- options(browse.nl_query_prefix = "Q: ", browse.nl_doc_prefix = "D: "); on.exit(options(old))
  ok(.bw_nl_query("x", "anything") == "Q: x" &&
       startsWith(.bw_nl_docs(data.frame(a = 1), "anything"), "D: a"), "options override")
  options(old)

  .bw_state$or_models <- NULL
  local_mocked_bindings(.bw_http = function(url, ...) list(data = list(
    list(id = "b/expensive", pricing = list(prompt = "0.00000013")),
    list(id = "a/cheap", pricing = list(prompt = "0.00000001")),
    list(id = "c/gratis:free", pricing = list(prompt = "0")))))
  m <- .bw_openrouter_models()
  ok(identical(m$id, c("a/cheap", "b/expensive")) && abs(m$price[1] - 0.01) < 1e-9,
     "cheapest first, free left out, US$ per million")
  .bw_state$or_models <- NULL

  # a model that fails keeps the dialog open with the error, and sets nothing up
  local_mocked_bindings(.bw_http_async = function(url, body = NULL, headers = character(), done, fail, timeout = 300)
    fail(simpleError("model \"nope\" not found")))
  testServer(.bw_server(data.frame(x = 1), NULL, "d"), {
    session$setInputs(search_mode = "nl", nl_provider = "ollama", nl_host = "http://localhost:11434",
                      nl_ol_model = "nope", nl_ok = TRUE, nl_confirm = 1)
    ok(is.null(nl_cfg()) && !nl_checking() && grepl("didn't work.*not found", nl_check_msg()),
       paste("failed check reported:", nl_check_msg()))
  })
  .bw_state$nl_cfg <- NULL
})

test_that("value labels are listed in value order, tagged NAs last", {
  x <- labelled(c(1, 2, -9, -8), c(Yes = 1, No = 2, Refused = -9, "Not asked" = tagged_na("a"),
                                   "Don't know" = -8))
  d <- .bw_var_details(data.frame(x = x), "x")
  ok(identical(d$val_labels$Label, c("Refused", "Don't know", "Yes", "No", "Not asked")),
     "value labels sorted by value")
})
