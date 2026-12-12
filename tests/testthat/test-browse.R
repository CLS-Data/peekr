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
