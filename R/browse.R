# browse.R -- a data browser for labelled data in R (Shiny), package peekr
#
# Usage:
#   library(peekr)        # or put this in ~/.Rprofile
#   browse(df)                  # browse a data frame
#   browse(df, vars = c(age, sex))   # start with a subset of columns
#   browse(file = "x.dta")      # read a Stata file and browse it
#   browse()                    # start empty, then "Load .dta" in the title bar
#   browse_data()               # data open in the browser (e.g. after Load .dta)
#   browse_close()              # close the background browser
# Add-ins (RStudio Addins menu; Positron "R: Run RStudio Addin"): see addins.R.
#
# By default the browser runs in the background: the console stays free while
# it is open. options(browse.background = FALSE) gives the classic blocking
# gadget (Done then returns the data, so df <- browse() works).
#
# Layout: data grid on the left (server-side paging, so only the visible page
# is ever formatted), variables list + search top right, variable details
# bottom right. Drag the grey bars between panes to resize them (double-click
# to reset); sizes are remembered. The data are never modified.
#
# Needs: shiny, miniUI, DT, haven, labelled, rstudioapi and their
# dependencies (all CRAN; listed in DESCRIPTION).

# ---- Package check -----------------------------------------------------------
.bw_check_packages <- function() {
  pkgs <- c("shiny", "miniUI", "DT", "haven", "labelled",
            "rstudioapi", "rlang", "htmltools", "tidyselect", "later", "httpuv")
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("browse() needs these packages: ", paste(missing, collapse = ", "),
         "\nInstall with: install.packages(c(",
         paste0('"', missing, '"', collapse = ", "), "))", call. = FALSE)
  }
  invisible(TRUE)
}

if (getRversion() < "4.4.0") `%||%` <- function(a, b) if (is.null(a)) b else a

# ---- Cell formatting (applied to one page of rows only) -----------------------
# Missing values are shown Stata-style as "." (".a" etc. for tagged NAs).
.bw_na_html <- function(x, is_na) {
  txt <- rep(".", sum(is_na))
  if (is.double(x)) {
    tg <- haven::na_tag(x[is_na])
    txt[!is.na(tg)] <- paste0(".", tg[!is.na(tg)])
  }
  paste0("<span class='bw-na'>", txt, "</span>")
}

# Format one column slice as HTML-escaped text. `labels = TRUE` shows value
# labels as "[1] Male" (haven::as_factor(levels = "both")).
.bw_fmt_col <- function(x, labels) {
  is_na <- is.na(x)
  if (labels && haven::is.labelled(x)) {
    out <- as.character(haven::as_factor(x, levels = "both"))
    is_na <- is.na(out)               # labelled tagged NAs show their label
  } else if (is.factor(x)) {
    out <- if (labels) paste0("[", as.integer(x), "] ", as.character(x))
           else as.character(as.integer(x))
  } else if (is.double(x) && !inherits(x, c("Date", "POSIXt", "difftime"))) {
    v <- as.vector(unclass(x))
    out <- trimws(formatC(v, digits = 7, format = "fg"))
  } else if (is.list(x)) {
    out <- vapply(x, function(e) paste(format(e), collapse = ", "), "")
  } else {
    out <- as.character(x)
  }
  out <- htmltools::htmlEscape(out)
  if (any(is_na)) out[is_na] <- .bw_na_html(x, is_na)
  out
}

# Build the character matrix DT expects for one page: obs number + columns.
.bw_fmt_page <- function(df, cols, ids, labels) {
  if (!length(ids)) return(matrix(character(0), 0, length(cols) + 1))
  m <- vapply(cols, function(v) .bw_fmt_col(df[[v]][ids], labels),
              character(length(ids)))
  if (!is.matrix(m)) m <- matrix(m, nrow = length(ids))
  unname(cbind(as.character(ids), m))
}

# ---- Variable metadata -------------------------------------------------------
.bw_var_label <- function(x) {
  l <- attr(x, "label", exact = TRUE)
  if (is.null(l) || !length(l)) "" else as.character(l)[1]
}

.bw_var_table <- function(df) {
  if (is.null(df)) return(data.frame(name = character(), label = character()))
  data.frame(name = names(df),
             label = vapply(df, .bw_var_label, ""),
             stringsAsFactors = FALSE, row.names = NULL)
}

# Variables matching a search: names, variable labels and value labels,
# case-insensitive regex, via labelled::look_for(). Returns names in data order.
.bw_search_vars <- function(df, pattern) {
  if (is.null(df) || !nzchar(trimws(pattern))) return(names(df))
  res <- suppressWarnings(labelled::look_for(df, trimws(pattern), labels = TRUE, values = TRUE,
                            ignore.case = TRUE, details = "none"))
  if (!"variable" %in% names(res)) return(character())   # no matches
  intersect(names(df), as.character(res[["variable"]]))
}

# One-line, readable error text (rlang errors span several lines).
.bw_err <- function(e) {
  m <- gsub("\033\\[[0-9;]*m", "", conditionMessage(e))   # strip ANSI colours
  trimws(gsub("\\s*\n\\s*", " ", m))
}

# ---- Variable details --------------------------------------------------------
# Small HTML table. `row_class` (optional) styles rows, e.g. excluded values.
.bw_html_table <- function(d, class = "bw-tbl", row_class = NULL) {
  htmltools::tags$table(
    class = class,
    htmltools::tags$thead(htmltools::tags$tr(lapply(names(d), htmltools::tags$th))),
    htmltools::tags$tbody(lapply(seq_len(nrow(d)), function(i)
      htmltools::tags$tr(class = if (!is.null(row_class)) row_class[i],
        lapply(d[i, , drop = TRUE], function(v) htmltools::tags$td(as.character(v))))))
  )
}

.bw_fmt_num <- function(v) trimws(formatC(v, digits = 7, format = "fg"))
.bw_count <- function(k) format(k, big.mark = ",", trim = TRUE)
.bw_pct <- function(k, n) if (n > 0) sprintf("%.1f", 100 * k / n) else rep("", length(k))
# Cumulative percent over the rows in the base (in table order); blank for
# rows outside the base. Reaches 100.0 at the last row in the base.
.bw_cum <- function(cnt, inb) {
  n <- sum(cnt[inb]); out <- rep("", length(cnt))
  if (n > 0) out[inb] <- sprintf("%.1f", 100 * cumsum(cnt[inb]) / n)
  out
}

# Negative missing-type codes (-1 Not applicable, -8 Don't know, -9 Refused...)
# among the values `v`: labelled negative values, plus unlabelled ones from
# getOption("browse.missing_codes", .bw_default_codes) -- the latter only when every
# negative value of the variable is one of them, so variables with genuine
# negative values (z-scores, differences with other negatives) are left alone.
# -1 to -9, and the -9x, -99x and -999x codes some datasets use (-99, -999...)
.bw_default_codes <- c(-9:-1, -99:-91, -999:-991, -9999:-9991)
.bw_miss_codes <- function(v, codes) {
  lab <- codes[!is.na(codes) & codes < 0]
  neg <- unique(v[!is.na(v) & v < 0])
  set <- getOption("browse.missing_codes", .bw_default_codes)
  if (length(neg) && all(neg %in% c(set, lab))) union(lab, neg) else lab
}

# Which non-missing values form the base for Percent, the histogram and the
# summary statistics:
#   "auto": all except negative missing-type codes (.bw_miss_codes(): the
#           value labels' negative codes, or unlabelled ones such as -1 to
#           -9 and -999).
#           Genuine negative values (e.g. z-scores) are kept.
#   "list": all except the values the user listed (`codes` are then those
#           values, positive or negative; see .bw_parse_values())
#   "min":  values >= min (min left blank: all values)
#   "all":  all non-missing values
# Missing values (NA) are never in the base.
.bw_in_base <- function(v, codes, base = "auto", min = 0) {
  ok <- !is.na(v)
  switch(base,
    all = ok,
    list = ok & !(v %in% codes),
    min = if (is.null(min) || is.na(min)) ok else ok & v >= min,
    ok & !(v < 0 & v %in% codes))
}

.bw_base_text <- function(base, min, excl = numeric()) {
  switch(base,
    all = "all non-missing values",
    list = if (!length(excl)) "all non-missing values (no values listed)"
           else paste0("non-missing values except ",
                       paste(.bw_fmt_num(utils::head(sort(excl), 12)), collapse = ", "),
                       if (length(excl) > 12) ", \u2026"),
    min = if (is.null(min) || is.na(min)) "all non-missing values"
          else paste0("values \u2265 ", .bw_fmt_num(min)),
    "non-missing values except negative codes")
}

# Values typed in "Excl. values": numbers separated by commas or spaces, and
# whole-number ranges a:b, e.g. "-9:-1, 99, 999". Returns the values and
# the parts that are not numbers.
.bw_parse_values <- function(txt) {
  parts <- strsplit(trimws(txt %||% ""), "[,;[:space:]]+")[[1]]
  parts <- parts[nzchar(parts)]
  vals <- list(); bad <- character()
  for (p in parts) {
    r <- regmatches(p, regexec("^(-?[0-9.]+):(-?[0-9.]+)$", p))[[1]]
    if (length(r) == 3) {
      a <- suppressWarnings(as.numeric(r[2])); b <- suppressWarnings(as.numeric(r[3]))
      if (!anyNA(c(a, b)) && a == round(a) && b == round(b) && abs(b - a) <= 1e5)
        vals[[length(vals) + 1]] <- seq(a, b)
      else bad <- c(bad, p)
    } else {
      x <- suppressWarnings(as.numeric(p))
      if (is.na(x)) bad <- c(bad, p) else vals[[length(vals) + 1]] <- x
    }
  }
  list(values = unique(unlist(vals) %||% numeric()), bad = bad)
}

# Frequency table for a numeric (or labelled numeric) variable. Every value
# is listed with its count; Percent uses only values in the base (blank for
# excluded values and missing); "% all" uses all observations.
.bw_freq_num <- function(x, vl, base = "auto", min = 0, n_all = length(x),
                         max_rows = 100, excl = numeric()) {
  v <- as.vector(unclass(x)); miss <- is.na(v)
  # User-defined missing values (haven::labelled_spss na_values/na_range):
  # is.na(x) is TRUE for them but they still have a value. Listed by value,
  # marked "(missing)", never in the base.
  user_na <- unique(v[is.na(x) & !miss])
  lv <- if (length(vl)) as.vector(unclass(vl)) else numeric()
  codes <- lv[!is.na(lv)]
  code_lab <- if (length(vl)) names(vl)[!is.na(lv)] else character()
  tab <- table(v[!miss])                                # sorted numerically
  vals <- as.numeric(names(tab)); cnt <- as.vector(tab)
  vtxt <- .bw_fmt_num(vals)
  lab <- code_lab[match(vals, codes)]
  value <- ifelse(is.na(lab), vtxt, paste0("[", vtxt, "] ", lab))
  is_una <- vals %in% user_na
  value[is_una] <- paste(value[is_una], "(missing)")
  inb <- .bw_in_base(vals, if (identical(base, "list")) excl else .bw_miss_codes(vals, codes),
                     base, min) & !is_una
  if (any(miss)) {                                      # missing, split by tag
    tg <- if (is.double(v)) haven::na_tag(x[miss]) else rep(NA_character_, sum(miss))
    key <- ifelse(is.na(tg), "", tg)
    mt <- table(key)
    na_tags <- if (length(vl)) haven::na_tag(vl) else character()
    mlab <- vapply(names(mt), function(k) {
      if (!nzchar(k)) return(".")
      l <- names(vl)[which(na_tags == k)]
      if (length(l)) paste0("[.", k, "] ", l[1]) else paste0(".", k)
    }, "")
    value <- c(value, unname(mlab)); cnt <- c(cnt, as.vector(mt))
    inb <- c(inb, rep(FALSE, length(mt)))
  }
  n_base <- sum(cnt[inb])
  d <- data.frame(Value = value, Freq = .bw_count(cnt),
                  Percent = ifelse(inb, .bw_pct(cnt, n_base), ""),
                  `Cum. %` = .bw_cum(cnt, inb),
                  `% all` = .bw_pct(cnt, n_all),
                  check.names = FALSE, stringsAsFactors = FALSE)
  note <- NULL
  if (nrow(d) > max_rows) {
    note <- sprintf("Showing the first %d of %s distinct values.", max_rows, .bw_count(nrow(d)))
    keep <- seq_len(max_rows); d <- d[keep, ]; inb <- inb[keep]
  }
  list(table = d, excluded = !inb, note = note, n_base = n_base)
}

# Frequency table for factors, character and logical variables: Percent of
# non-missing values, plus "% all".
.bw_freq_cat <- function(x, max_rows = 100) {
  if (is.factor(x)) levels(x) <- paste0("[", seq_along(levels(x)), "] ", levels(x))
  tab <- table(x, useNA = "ifany")
  value <- names(tab); cnt <- as.vector(tab); miss <- is.na(value)
  value[miss] <- "."
  if (is.character(x) || is.logical(x)) {               # most common first
    o <- order(miss, -cnt); value <- value[o]; cnt <- cnt[o]; miss <- miss[o]
  }
  d <- data.frame(Value = value, Freq = .bw_count(cnt),
                  Percent = ifelse(miss, "", .bw_pct(cnt, sum(cnt[!miss]))),
                  `Cum. %` = .bw_cum(cnt, !miss),
                  `% all` = .bw_pct(cnt, length(x)),
                  check.names = FALSE, stringsAsFactors = FALSE)
  note <- NULL
  if (nrow(d) > max_rows) {
    note <- sprintf("Showing %d of %s values.", max_rows, .bw_count(nrow(d)))
    keep <- seq_len(max_rows); d <- d[keep, ]; miss <- miss[keep]
  }
  list(table = d, excluded = miss, note = note, n_base = sum(!is.na(x)), count = cnt)
}

# Summary stats (like Stata's summarize, detail).
.bw_stats <- function(v) {
  if (!length(v)) return(data.frame(Statistic = "N", Value = "0"))
  q <- stats::quantile(v, c(.05, .25, .5, .75, .95), names = FALSE, type = 7)
  data.frame(
    Statistic = c("N", "Mean", "SD", "Min", "p5", "p25", "Median", "p75", "p95", "Max"),
    Value = trimws(formatC(c(length(v), mean(v), stats::sd(v), min(v), q, max(v)),
                           digits = 6, format = "fg")),
    stringsAsFactors = FALSE)
}

# Histogram bins for the values `v` behind the histogram.
#   Whole numbers spanning at most `max_single` values: one bar per value,
#   centred on it (so 1-5 scales, ages, counts read as discrete values).
#   Wider whole-number ranges: bars of a whole number of values (2, 5, 10,
#   20, 50 ...; at least ~20 bars), so every bar spans the same number of values.
#   Other data: "pretty" breaks; bars are [a, b), the last [a, b].
# The number of bars comes from the Freedman-Diaconis rule, kept within
# 10-40. `labels`: named value labels, shown for one-value bars.
# Returns lo/hi/n/pct/text per bar (text: what the hover tooltip shows).
.bw_hist_bins <- function(v, labels = NULL, max_single = 100) {
  v <- v[is.finite(v)]; n <- length(v)
  if (!n) return(NULL)
  rng <- range(v); span <- rng[2] - rng[1]
  is_int <- all(v == round(v))
  h <- 2 * stats::IQR(v) / n^(1/3)
  nb <- if (span > 0 && h > 0) ceiling(span / h) else ceiling(log2(n) + 1)
  nb <- min(max(nb, 10), 40)
  if (is_int) {
    if (span + 1 <= max_single) w <- 1
    else {
      nbi <- max(nb, 20); k <- 10^floor(log10((span + 1) / nbi))
      m <- c(1, 2, 5, 10) * k                  # the nice width closest to nbi bars
      w <- max(1, m[which.min(abs((span + 1) / m - nbi))])
    }
    lo0 <- floor(rng[1] / w) * w
    breaks <- seq(lo0, by = w, length.out = floor((rng[2] - lo0) / w) + 2) - 0.5
  } else if (span == 0) {
    breaks <- rng[1] + c(-0.5, 0.5)
  } else {
    breaks <- pretty(rng, nb)
  }
  k <- length(breaks) - 1
  cnt <- tabulate(findInterval(v, breaks, rightmost.closed = TRUE), nbins = k)
  lo <- breaks[-(k + 1)]; hi <- breaks[-1]
  single <- is_int && w == 1
  text <- if (single) {
    val <- lo + 0.5; txt <- .bw_fmt_num(val)
    lab <- if (length(labels)) names(labels)[match(val, unclass(labels))] else NA
    ifelse(is.na(lab), txt, paste0("[", txt, "] ", lab))
  } else if (is_int) {
    paste0(.bw_fmt_num(lo + 0.5), "\u2013", .bw_fmt_num(hi - 0.5))
  } else {
    paste0("[", .bw_fmt_num(lo), ", ", .bw_fmt_num(hi), c(rep(")", k - 1), "]"))
  }
  list(lo = lo, hi = hi, n = cnt, pct = 100 * cnt / n, text = text,
       single = single, is_int = is_int, n_total = n)
}

# Short axis labels: 1,500 / 25k / 1.2M.
.bw_short_num <- function(x) {
  a <- abs(x)
  ifelse(a >= 1e6, paste0(signif(x / 1e6, 3), "M"),
         ifelse(a >= 1e4, paste0(signif(x / 1e3, 3), "k"),
                format(x, big.mark = ",", scientific = FALSE, trim = TRUE)))
}

# Everything shown in the details panel for one variable; a list consumed by
# the UI renderer. `base`/`min` choose the values behind Percent, the
# histogram and the statistics (see .bw_in_base). `view`: "freq", "hist" or
# "auto" (numeric: histogram when the base has more than 30 distinct values;
# other types: frequencies). Other types get a bar per value with "hist",
# unless they have more than `max_bars` distinct values.
.bw_var_details <- function(df, var, base = "auto", min = 0, view = "auto",
                            missing = "na", max_bars = 50, excl = numeric()) {
  x <- df[[var]]
  n <- length(x); n_miss <- sum(is.na(x))   # NA, tagged NA, user-defined missing
  vl <- if (haven::is.labelled(x)) labelled::val_labels(x) else NULL
  # value labels in value order (stored order is often positives first,
  # then the negative missing codes); tagged NAs last
  if (length(vl)) vl <- vl[order(unclass(vl), na.last = TRUE)]
  out <- list(
    name = var, label = .bw_var_label(x),
    class = paste(class(x), collapse = ", "), type = typeof(x),
    n = n, n_miss = n_miss,
    val_labels = if (length(vl))
      data.frame(Value = format(unname(vl)), Label = names(vl),
                 stringsAsFactors = FALSE) else NULL,
    numeric = FALSE, view = "freq", freq = NULL, stats = NULL, hist = NULL,
    hist_labels = if (length(vl)) vl[!is.na(unclass(vl))] else NULL,
    excluded = NULL, base_note = NULL, missing = "na", n_code = 0L,
    miss_detail = NULL)

  if (is.numeric(x) && !is.factor(x)) {
    out$numeric <- TRUE
    v <- as.vector(unclass(x))
    lv <- if (length(vl)) as.vector(unclass(vl)) else numeric()
    # Missing-value codes: the values listed in "Excl. values" when that is
    # the Percent base, otherwise negative codes (-1 Not applicable, -8 Don't
    # know, ...: the codes the default base leaves out).
    listed_base <- identical(base, "list")
    codes <- if (listed_base) excl else .bw_miss_codes(v, lv[!is.na(lv)])
    is_na <- is.na(x)
    # "Missing": NA only (default), or NA plus those codes.
    is_code <- !is_na & v %in% codes & (listed_base | v < 0)
    out$code_kind <- if (listed_base) "listed values" else "negative codes"
    out$n_code <- sum(is_code)
    if (identical(missing, "codes")) {
      out$missing <- "codes"
      out$n_miss <- n_miss + out$n_code
      if (out$n_miss > 0)
        out$miss_detail <- .bw_freq_num(x[is_na | is_code], vl, base = "min",
                                        min = Inf, n_all = n)$table[, c("Value", "Freq", "% all")]
    }
    inb <- .bw_in_base(v, codes, base, min) & !is_na
    vb <- v[inb]
    n_excl <- sum(!is_na & !inb)
    out$view <- if (view %in% c("freq", "hist")) view
                else if (length(unique(vb)) > 30) "hist" else "freq"
    out$base_note <- sprintf("Base: %s (n = %s). %s excluded, %s missing.",
      .bw_base_text(base, min, excl), .bw_count(length(vb)), .bw_count(n_excl), .bw_count(n_miss))
    if (out$view == "freq") {
      out$freq <- .bw_freq_num(x, vl, base, min, excl = excl)
    } else {
      out$stats <- .bw_stats(vb)
      out$hist <- vb
      if (n_excl || n_miss) {                 # what the histogram leaves out:
        # labelled codes and missing listed one by one, other values lumped
        listed <- is_na | (!inb & v %in% codes)
        other <- sum(!listed & !inb)
        ex <- .bw_freq_num(x[listed], vl, base = "min", min = Inf, n_all = n)$table
        if (other) ex <- rbind(ex, data.frame(
          Value = if (identical(base, "min")) paste("Other values <", .bw_fmt_num(min))
                  else "Other excluded values",
          Freq = .bw_count(other), Percent = "", `Cum. %` = "", `% all` = .bw_pct(other, n),
          check.names = FALSE, stringsAsFactors = FALSE))
        out$excluded <- list(table = ex)
      }
    }
  } else {
    # Factors, character, logical (and list columns, as text). A factor's
    # levels are listed first, so empty levels are easy to spot. "hist" is a
    # bar per level/value in frequency-table order (levels with no
    # observations included), if there are at most `max_bars` of them.
    if (is.factor(x))
      out$levels <- data.frame(Code = seq_along(levels(x)), Level = levels(x),
                               stringsAsFactors = FALSE)
    xc <- if (is.list(x)) vapply(x, function(e) paste(format(e), collapse = ", "), "") else x
    fr <- .bw_freq_cat(xc, max_rows = Inf)
    keep <- !fr$excluded; k <- sum(keep); n_ok <- sum(fr$count[keep])
    if (identical(view, "hist") && k > max_bars)
      out$view_note <- sprintf("%s distinct values: too many for a histogram, showing frequencies.",
                               .bw_count(k))
    if (identical(view, "hist") && k >= 1 && k <= max_bars) {
      out$view <- "hist"
      cnt <- fr$count[keep]
      out$bars <- list(lo = seq_len(k) - 0.5, hi = seq_len(k) + 0.5, n = cnt,
        pct = if (n_ok) 100 * cnt / n_ok else 0 * cnt, text = fr$table$Value[keep],
        single = TRUE, is_int = TRUE, n_total = n_ok,
        # axis: level/value text if it fits, else the factor code / position
        at_lab = if (is.factor(x)) levels(x) else fr$table$Value[keep],
        at_code = as.character(seq_len(k)))
      out$base_note <- sprintf("Base: non-missing values (n = %s). %s missing.",
                               .bw_count(n_ok), .bw_count(n_miss))
      if (any(!keep)) out$excluded <- list(table = fr$table[!keep, , drop = FALSE])
    } else {
      out$freq <- .bw_freq_cat(xc)
      if (!is.null(out$view_note))
        out$freq$note <- paste(c(out$view_note, out$freq$note), collapse = " ")
    }
  }
  out
}

# ---- Remembered folder ---------------------------------------------------------
# The folder of the last file opened from disk, so the picker starts there.
# Kept for the R session and, unless options(browse.remember_dir = FALSE), in
# a one-line file under tools::R_user_dir() so it survives restarts.
.bw_pkg <- "peekr"
.bw_dir_file <- function() file.path(tools::R_user_dir(.bw_pkg, "config"), "last_dir")

.bw_last_dir <- function() {
  d <- .bw_state$last_dir
  if (is.null(d) && isTRUE(getOption("browse.remember_dir", TRUE))) {
    f <- .bw_dir_file()
    if (file.exists(f)) d <- tryCatch(readLines(f, n = 1, warn = FALSE), error = function(e) NULL)
  }
  if (length(d) == 1 && !is.na(d) && dir.exists(d)) d else NULL
}

.bw_set_last_dir <- function(dir) {
  .bw_state$last_dir <- dir
  if (isTRUE(getOption("browse.remember_dir", TRUE))) try({
    f <- .bw_dir_file()
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    writeLines(dir, f)
  }, silent = TRUE)
  invisible(dir)
}

# Theme choice from the in-app Light / Dark / Auto switch, kept the same way.
.bw_theme_file <- function() file.path(tools::R_user_dir(.bw_pkg, "config"), "theme")
.bw_saved_theme <- function() {
  t <- .bw_state$theme
  if (is.null(t) && isTRUE(getOption("browse.remember_dir", TRUE))) {
    f <- .bw_theme_file()
    if (file.exists(f)) t <- tryCatch(readLines(f, n = 1, warn = FALSE), error = function(e) NULL)
  }
  if (length(t) == 1 && t %in% c("auto", "light", "dark")) t else NULL
}
.bw_save_theme <- function(mode) {
  .bw_state$theme <- mode
  if (isTRUE(getOption("browse.remember_dir", TRUE))) try({
    f <- .bw_theme_file()
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    writeLines(mode, f)
  }, silent = TRUE)
  invisible(mode)
}
# Theme mode to start with: browse(theme =), then options(browse.theme), then
# the last choice made with the in-app switch, then "auto".
.bw_theme_mode <- function(theme = NULL) {
  m <- theme %||% getOption("browse.theme") %||% .bw_saved_theme() %||% "auto"
  match.arg(m, c("auto", "light", "dark"))
}

# ---- Native file picker ------------------------------------------------------
# Opens in `dir` where the dialog allows it:
#   RStudio (and Positron's rstudioapi support): rstudioapi::selectFile(path =)
#   macOS otherwise: the Finder dialog via osascript (default location)
#   Windows otherwise: choose.files(default = "<dir>/*.dta")
#   elsewhere: file.choose(), which has no start folder.
# `in_viewer`: the app is shown in the RStudio/Positron Viewer. When it is in
# a separate web browser, RStudio's dialog would open behind it, so the
# system's own dialog is used (on macOS brought to the front).
.bw_pick_file <- function(dir = .bw_last_dir(), in_viewer = TRUE) {
  if (isTRUE(in_viewer) && requireNamespace("rstudioapi", quietly = TRUE) &&
      isTRUE(tryCatch(rstudioapi::isAvailable() && rstudioapi::hasFun("selectFile"),
                      error = function(e) FALSE))) {
    p <- tryCatch(rstudioapi::selectFile(caption = "Open .dta file",
                                         path = dir %||% rstudioapi::getActiveProject() %||% getwd(),
                                         filter = "Stata files (*.dta)"),
                  error = function(e) "__failed__")
    if (!identical(p, "__failed__")) return(p)   # NULL if user cancelled
  }
  sys <- Sys.info()[["sysname"]]
  if (identical(sys, "Darwin")) {
    loc <- if (!is.null(dir))
      sprintf(' default location (POSIX file "%s")', gsub('(["\\\\])', "\\\\\\1", dir)) else ""
    p <- suppressWarnings(tryCatch(system2("osascript", c("-e", shQuote(sprintf(
      'activate\nPOSIX path of (choose file with prompt "Open .dta file" of type {"dta"}%s)', loc))),
      stdout = TRUE, stderr = FALSE), error = function(e) character()))
    return(if (length(p) && nzchar(p[1])) p[1] else NULL)
  }
  if (identical(sys, "Windows")) {
    p <- utils::choose.files(
      default = if (!is.null(dir)) file.path(normalizePath(dir), "*.dta") else "",
      caption = "Open .dta file", multi = FALSE,
      filters = cbind("Stata files (*.dta)", "*.dta"))
    return(if (length(p)) p[1] else NULL)
  }
  tryCatch(file.choose(), error = function(e) NULL)
}

# ---- UI ----------------------------------------------------------------------
# Look: modelled on RStudio's panes (light "Modern" and dark themes). All
# colours are CSS variables; html.bw-dark switches to the dark set.
.bw_css <- "
:root {
  --ui-font: -apple-system, BlinkMacSystemFont, 'Segoe UI', 'Helvetica Neue', Arial, sans-serif;
  --mono: 'SF Mono', Menlo, Monaco, Consolas, 'Liberation Mono', monospace;
  --bg: #ffffff;  --chrome: #f3f4f5;  --head: #f0f1f2;  --border: #d6d9dc;  --grid: #eceef0;
  --text: #2b2f33;  --muted: #6c737a;  --na: #a3a9ae;  --accent: #3e7cc0;
  --stripe: rgba(0,0,0,0.022);  --hover: rgba(62,124,192,0.08);
  --sel: #d3e3f6;  --sel-text: #18324f;  --hl: #fff2bf;  --hl-head: #ffe28c;
  --btn: #ffffff;  --btn-border: #c6cbd0;  --input: #ffffff;  --error: #b3261e;
  --bar: #9fbbdb;
}
html.bw-dark {
  color-scheme: dark;
  --bg: #1e2226;  --chrome: #282d32;  --head: #2b3036;  --border: #3a4148;  --grid: #2e343a;
  --text: #d5d9dd;  --muted: #8e979f;  --na: #69727a;  --accent: #6aa7e8;
  --stripe: rgba(255,255,255,0.025);  --hover: rgba(106,167,232,0.10);
  --sel: #23415f;  --sel-text: #e7eef6;  --hl: #4a4022;  --hl-head: #5e5020;
  --btn: #2f353b;  --btn-border: #4a525a;  --input: #252a2f;  --error: #ff8a80;
  --bar: #4f7eab;
}
/* DataTables' own colour variables (r, g, b). Set on body because DT's
   stylesheet loads later and defines them on :root. */
body { --dt-row-selected: 211, 227, 246;  --dt-row-selected-text: 24, 50, 79;
  --dt-row-selected-link: 24, 50, 79;  --dt-row-stripe: 0, 0, 0;  --dt-row-hover: 62, 124, 192; }
html.bw-dark body { --dt-row-selected: 35, 65, 95;  --dt-row-selected-text: 231, 238, 246;
  --dt-row-selected-link: 231, 238, 246;  --dt-row-stripe: 255, 255, 255;  --dt-row-hover: 106, 167, 232; }
html, body, .gadget-container, .gadget-content, .gadget-scroll {
  background: var(--bg) !important; color: var(--text); font-family: var(--ui-font); font-size: 12px; }

/* Title bar */
.gadget-title { background: var(--chrome) !important; border-bottom: 1px solid var(--border) !important;
  box-shadow: none !important; height: 40px; }
.gadget-title h1 { color: var(--text); font-size: 13px; font-weight: 600; line-height: 40px; }
.gadget-title h1 .shiny-text-output { font-weight: 600; }
.bw-titlebar { display: flex; align-items: center; gap: 12px; padding: 0 10px; text-align: left; }
.bw-tb-group { display: flex; align-items: center; gap: 4px; flex: 0 0 auto; }
.bw-tb-title { flex: 1 1 auto; min-width: 0; overflow: hidden; white-space: nowrap; text-overflow: ellipsis; }
.bw-tb-name { font-weight: 600; font-size: 13px; color: var(--text); }
.bw-tb-counts { color: var(--muted); margin-left: 10px; }
.bw-titlebar .btn .fa, .bw-titlebar .btn svg { margin-right: 2px; }
.bw-titlebar #reload { padding: 3px 8px; }
.bw-titlebar .btn[disabled] { opacity: .45; cursor: not-allowed; }

/* Buttons, links, inputs */
.btn-default { background: var(--btn) !important; color: var(--text) !important;
  border: 1px solid var(--btn-border) !important; border-radius: 3px; box-shadow: none !important; text-shadow: none; }
.btn-default:hover { border-color: var(--accent) !important; }
.btn-primary { background: var(--accent) !important; border-color: var(--accent) !important; color: #fff !important;
  border-radius: 3px; box-shadow: none !important; }
.btn-sm, .gadget-title .btn { font-size: 12px; padding: 3px 10px; }
a, a:hover, a:focus { color: var(--accent); }
.form-control { background: var(--input); color: var(--text); border: 1px solid var(--btn-border);
  border-radius: 3px; box-shadow: none; height: 28px; font-size: 12px; padding: 3px 8px; }
.form-control:focus { border-color: var(--accent); box-shadow: 0 0 0 2px var(--hover); }
.form-control::placeholder { color: var(--muted); }
.checkbox label { font-size: 12px; color: var(--text); }
.shiny-notification { background: var(--chrome); color: var(--text); border: 1px solid var(--border); }

/* Layout: panes with RStudio-style header strips */
.bw-wrap { display:flex; height:100%; padding:6px; box-sizing:border-box; }
.bw-left { flex: 0 0 68%; min-width:150px; display:flex; flex-direction:column; position: relative; }
/* drag-and-drop */
.bw-drop { display: none; position: absolute; inset: 8px; z-index: 50; pointer-events: none;
  border: 2px dashed var(--accent); border-radius: 6px; background: var(--chrome);
  opacity: .93; align-items: center; justify-content: center; font-size: 15px; color: var(--text); }
body.bw-dragging .bw-drop { display: flex; }
#bw-upload { display: none; position: fixed; left: 12px; bottom: 12px; z-index: 60; width: 340px;
  padding: 8px 10px 2px; background: var(--bg); border: 1px solid var(--border); border-radius: 4px;
  box-shadow: 0 2px 8px rgba(0,0,0,.15); }
#bw-upload.bw-on { display: block; }
#bw-upload .input-group, #bw-upload > div > label { display: none; }
#bw-upload .form-group, #bw-upload .shiny-input-container { margin: 0; }
#bw-upload .progress { margin: 4px 0 6px; height: 14px; }
.bw-up-name { color: var(--text); white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
.bw-right { flex: 1 1 auto; min-width:150px; display:flex; flex-direction:column; }
.bw-pane { display:flex; flex-direction:column; min-height:0; background: var(--bg);
  border: 1px solid var(--border); border-radius: 4px; overflow: hidden; }
.bw-pane-head { flex: 0 0 auto; display:flex; align-items:center; gap:8px; flex-wrap:wrap;
  min-height: 30px; padding: 3px 8px; background: var(--chrome); border-bottom: 1px solid var(--border); }
.bw-pane-title { font-weight: 600; color: var(--text); margin-right: 4px; }
.bw-pane-head .form-group, .bw-pane-head .checkbox { margin: 0; }
.bw-spacer { flex: 1 1 auto; }
.bw-left > .bw-pane { flex: 1 1 auto; }
.bw-pane-vars { flex: 0 0 45%; min-height: 90px; }
.bw-pane-details { flex: 1 1 auto; min-height: 60px; }
.bw-vars { flex: 1 1 auto; min-height: 0; overflow: hidden; }
.bw-vars tbody tr.bw-active td:first-child { box-shadow: inset 3px 0 0 var(--accent); }
#grid .dataTables_scrollBody tbody td { cursor: cell; }
.bw-details { flex: 1 1 auto; min-height: 0; overflow: auto; padding: 6px 10px; }
.bw-search { margin-bottom: 6px; display:flex; flex-direction:column; gap:2px; }
.bw-search .form-group { margin: 0; }
.bw-mode-seg .form-group, .bw-mode-seg .shiny-input-container { margin: 0 0 4px 0; width: auto !important; }
.bw-nl-bar { display: flex; align-items: center; gap: 6px; flex-wrap: wrap; margin-top: 2px; }
.bw-exp { font-size: 10.5px; font-weight: 600; letter-spacing: .03em; text-transform: uppercase;
  padding: 0 5px; border-radius: 3px; background: var(--hl); color: var(--text); }
.bw-warn { border-left: 3px solid #d9a400; background: var(--chrome); padding: 6px 10px; margin: 8px 0; }
.bw-warn ul { padding-left: 18px; margin: 4px 0 0 0; }
.modal-content { background: var(--bg); color: var(--text); border-color: var(--border); }
.modal-header, .modal-footer { border-color: var(--border); }
.modal-title { font-size: 15px; font-weight: 600; }
.bw-key-note { color: var(--muted); margin: 0 0 6px 0; }
.bw-status { color: var(--muted); font-size: 12px; }
.bw-msg { color: var(--error); font-size: 12px; padding: 0 8px; }
.bw-msg:not(:empty) .shiny-text-output:not(:empty) { display: block; padding: 4px 0; }
.bw-muted { color: var(--muted); }
.bw-empty { margin:auto; text-align:center; color: var(--muted); font-size: 14px; }
.bw-na { color: var(--na); }
.bw-selbar { gap: 6px; }
.bw-selbar .btn-xs { padding: 0 6px; font-size: 11px; line-height: 18px; }
.bw-selbar #bw-selinfo { margin-left: auto; }

/* Drag handles: vertical between grid and right panes, horizontal between
   variables list and details. Sizes are remembered (browser localStorage). */
.bw-gutter-v { flex: 0 0 7px; cursor: col-resize; }
.bw-gutter-h { flex: 0 0 7px; cursor: row-resize; }
.bw-gutter-v:hover, .bw-gutter-h:hover, .bw-dragging { background: var(--hover); border-radius: 3px; }

/* DataTables (DT 1.13): neutral headers, faint lines, accent selection */
.dataTables_wrapper, table.dataTable { color: var(--text); font-size: 12px; }
table.dataTable { border-collapse: separate; }
table.dataTable thead th { background: var(--head); color: var(--text); font-weight: 600;
  font-family: var(--ui-font); border-bottom: 1px solid var(--border) !important;
  padding: 5px 18px 5px 8px !important; }
table.dataTable tbody td { padding: 3px 8px !important; border-color: var(--grid) !important; }
table.dataTable tbody tr { background: var(--bg); }
table.dataTable.cell-border tbody td, table.dataTable.cell-border thead th {
  border-right: 1px solid var(--grid) !important; border-top: 1px solid var(--grid) !important; }
table.dataTable.stripe > tbody > tr.odd > *, table.dataTable.display > tbody > tr.odd > * {
  box-shadow: inset 0 0 0 9999px var(--stripe); }
table.dataTable.hover > tbody > tr:hover > *, table.dataTable.display > tbody > tr:hover > * {
  box-shadow: inset 0 0 0 9999px var(--hover) !important; }
table.dataTable > tbody > tr.selected > * { box-shadow: inset 0 0 0 9999px var(--sel) !important;
  color: var(--sel-text) !important; }
html table.dataTable tr.selected td { background-color: var(--sel) !important; }
table.dataTable td, table.dataTable th { white-space: nowrap; }
.dataTables_scrollBody { background: var(--bg); border-bottom: none !important; }
.dataTables_scrollHead { background: var(--head); }
table.dataTable.no-footer { border-bottom: none !important; }
#grid table.dataTable tbody td { font-family: var(--mono); font-size: 11.5px;
  max-width: 280px; overflow: hidden; text-overflow: ellipsis; }
#grid table.dataTable tbody td:first-child { color: var(--muted); background: var(--head); }
#vars table.dataTable tbody td:first-child { font-family: var(--mono); font-size: 11.5px; }
#vars table.dataTable tbody td { cursor: pointer; }
.dataTables_wrapper .dataTables_info, .dataTables_wrapper .dataTables_length,
.dataTables_wrapper .dataTables_paginate { color: var(--muted) !important; font-size: 12px;
  padding: 5px 8px 0 8px !important; }
.dataTables_wrapper .dataTables_length select { background: var(--input); color: var(--text);
  border: 1px solid var(--btn-border); border-radius: 3px; padding: 1px 4px; }
.dataTables_wrapper .dataTables_paginate .paginate_button { color: var(--text) !important;
  border: 1px solid transparent !important; border-radius: 3px; padding: 1px 8px !important;
  background: none !important; }
.dataTables_wrapper .dataTables_paginate .paginate_button:hover { background: var(--hover) !important;
  border-color: var(--border) !important; color: var(--text) !important; }
.dataTables_wrapper .dataTables_paginate .paginate_button.current,
.dataTables_wrapper .dataTables_paginate .paginate_button.current:hover {
  background: var(--sel) !important; border-color: var(--border) !important; color: var(--sel-text) !important; }
.dataTables_wrapper .dataTables_paginate .paginate_button.disabled { color: var(--na) !important; }
.dataTables_wrapper .dataTables_processing { background: var(--chrome); color: var(--text);
  border: 1px solid var(--border); box-shadow: none; }
.dataTables_wrapper .dataTables_processing > div:last-child > div { background: var(--accent); }

/* Jump-to-column highlight */
#grid table.dataTable tbody td.bw-hl { box-shadow: inset 0 0 0 9999px var(--hl) !important; }
#grid table.dataTable thead th.bw-hl { background: var(--hl-head) !important; }

/* Details panel */
.bw-details h4 { margin: 12px 0 4px 0; font-size: 11px; font-weight: 600; letter-spacing: .04em;
  text-transform: uppercase; color: var(--muted); }
.bw-details h4:first-child { margin-top: 2px; }
.bw-tbl { border-collapse: collapse; margin: 2px 0 6px 0; width: 100%; }
.bw-tbl th { text-align: left; font-weight: 600; color: var(--muted); border-bottom: 1px solid var(--border);
  padding: 2px 8px 2px 0; }
.bw-tbl td { border-bottom: 1px solid var(--grid); padding: 2px 8px 2px 0; text-align: left;
  font-variant-numeric: tabular-nums; }
.bw-tbl tr:last-child td { border-bottom: none; }
.bw-kv td { border-bottom: none; padding: 1px 8px 1px 0; }
.bw-kv td:first-child { color: var(--muted); width: 70px; }
.bw-kv td.bw-code { font-family: var(--mono); font-size: 11.5px; }
.bw-tbl tr.bw-excl td { color: var(--muted); }
.bw-kv tr.bw-sub td { color: var(--muted); font-size: 11.5px; padding-top: 0; padding-bottom: 0; }
.bw-kv tr.bw-sub td { padding-left: 14px; }
.bw-sub-lab { display: inline-block; min-width: 150px; }
.bw-kv td:first-child { white-space: nowrap; }
.bw-ctl-grp { display: inline-flex; align-items: center; gap: 6px; }
.bw-num-only { display: contents; }
.bw-ctl-grp.bw-num-only { display: inline-flex; }
.bw-det-ctrls.bw-cat .bw-num-only { display: none; }
.bw-desc { margin-top: 2px; }
.bw-desc th, .bw-desc td { text-align: right; padding-left: 4px; padding-right: 4px; }
.bw-note { color: var(--muted); margin: 6px 0 0 0; }
.bw-details:focus { outline: none; }
/* Details controls: Percent base, min, view */
.bw-det-ctrls { flex: 0 0 auto; display: flex; align-items: center; gap: 6px; flex-wrap: wrap;
  padding: 4px 8px; border-bottom: 1px solid var(--border); }
.bw-det-ctrls .form-group, .bw-det-ctrls .shiny-input-container { margin: 0; width: auto !important; }
.bw-det-ctrls select.form-control { height: 24px; padding: 0 4px; width: auto; }
.bw-det-ctrls input.form-control { height: 24px; padding: 0 4px; width: 58px; }
.bw-det-ctrls #pct_excl { width: 130px; }
.bw-det-ctrls input:disabled, .bw-min-lab.bw-off { opacity: .4; }
.form-control[disabled] { background: var(--chrome); }
.bw-ctl-lab { color: var(--muted); }
.bw-seg .shiny-options-group { display: inline-flex; border: 1px solid var(--btn-border); border-radius: 3px; overflow: hidden; }
.bw-seg .radio-inline { margin: 0 !important; padding: 0; }
.bw-seg .radio-inline input { display: none; }
.bw-seg .radio-inline span { display: inline-block; padding: 1px 8px; cursor: pointer; background: var(--btn); color: var(--text); }
.bw-seg .radio-inline + .radio-inline span { border-left: 1px solid var(--btn-border); }
.bw-seg .radio-inline input:checked + span { background: var(--sel); color: var(--sel-text); }
.bw-theme-seg { margin-right: 8px; }
.bw-ico { vertical-align: -0.125em; }
.bw-hist-wrap { position: relative; }
.bw-tip { position: absolute; z-index: 10; pointer-events: none; white-space: nowrap;
  background: var(--chrome); color: var(--text); border: 1px solid var(--border);
  border-radius: 3px; padding: 3px 7px; box-shadow: 0 1px 4px rgba(0,0,0,.15); }
.bw-tip-val { font-weight: 600; }
.bw-theme-seg .radio-inline span { padding: 2px 7px; }
.bw-theme-seg .form-group, .bw-theme-seg .shiny-input-container { margin: 0; width: auto !important; }
"

# Scrolls the grid to a column and highlights it (re-applied after each redraw).
.bw_js <- "
function bwApplyHL() {
  var m = window.bwHL; if (!m) return;
  var $c = $('#' + m.id);
  $c.find('.bw-hl').removeClass('bw-hl');
  if (m.col < 0) return;
  $c.find('.dataTables_scrollHead thead th').eq(m.col).addClass('bw-hl');
  $c.find('.dataTables_scrollBody tbody tr').each(function() {
    $(this).children().eq(m.col).addClass('bw-hl');
  });
}
Shiny.addCustomMessageHandler('bw_theme', function(m) {
  document.documentElement.classList.toggle('bw-dark', !!m.dark);
});
Shiny.addCustomMessageHandler('bw_jump', function(m) {
  window.bwHL = m; bwApplyHL();
  if (m.col < 0 || m.scroll === false) return;
  var $c = $('#' + m.id);
  var th = $c.find('.dataTables_scrollHead thead th').eq(m.col);
  if (th.length) $c.find('.dataTables_scrollBody').scrollLeft(Math.max(0, th[0].offsetLeft - 60));
});
$(document).on('draw.dt', function() { bwApplyHL(); });
// Clicking a data cell or column header focuses that variable (column 0 is
// the row number). Cmd/Ctrl/Shift-click adds it to or removes it from the selection.
$(document).on('click', '#grid .dataTables_scrollBody tbody td, #grid .dataTables_scrollHead thead th', function(e) {
  var col = this.cellIndex;
  if (!(col >= 1) || $(this).hasClass('dataTables_empty')) return;
  Shiny.setInputValue('grid_click', {col: col, add: !!(e.metaKey || e.ctrlKey || e.shiftKey)},
                      {priority: 'event'});
});
$(document).on('keyup', '#path', function(e) { if (e.key === 'Enter') $('#open_path').click(); });

// ---- Title bar: Reload enabled only when a file is loaded ----
Shiny.addCustomMessageHandler('bw_file', function(m) {
  $('#reload').prop('disabled', !m.enabled)
    .attr('title', m.enabled ? 'Reload ' + m.path + ' from disk' :
          m.uploaded ? 'Reload unavailable: a dropped file is an uploaded copy. Use Open .dta to load it from disk.' :
          'Reload: no file loaded');
  $('.bw-tb-name').attr('title', m.path || '');
});
// ---- Open .dta ----
// Disable the button while the server's file dialog is open (re-enabled by
// bw_pick_done), and tell the server whether the app is in a Viewer pane
// (an iframe) or a browser window of its own.
$(document).on('click', '#load', function() { $(this).prop('disabled', true); });
Shiny.addCustomMessageHandler('bw_pick_done', function(m) { $('#load').prop('disabled', false); });
$(document).on('shiny:connected', function() {
  var framed = true; try { framed = window.self !== window.top; } catch (e) {}
  Shiny.setInputValue('bw_in_frame', framed);
});
// ---- Search mode ----
// Natural-language search runs on Enter (each search may call an API).
Shiny.addCustomMessageHandler('bw_search_mode', function(m) {
  $('#search').attr('placeholder', m.placeholder);
  $('#bw-nl-bar').css('display', m.nl ? 'flex' : 'none');
});
$(document).on('keydown', '#search', function(e) {
  if (e.key === 'Enter') {
    e.preventDefault();
    Shiny.setInputValue('search_go', {q: this.value, t: Date.now()}, {priority: 'event'});
  }
});
// ---- Details controls ----
function bwMinState() {
  var b = $('#pct_base').val(), on = b === 'min';
  $('#pct_min').prop('disabled', !on); $('.bw-min-lab').toggleClass('bw-off', !on);
  $('.bw-min-grp').css('display', b === 'list' ? 'none' : 'contents');
  $('.bw-excl-grp').css('display', b === 'list' ? 'contents' : 'none');
}
Shiny.addCustomMessageHandler('bw_det_ctrls', function(m) {
  $('#bw-det-ctrls').css('display', m.show ? 'flex' : 'none').toggleClass('bw-cat', !m.num);
  bwMinState();
});
$(document).on('change', '#pct_base', bwMinState);

// ---- Drag and drop a .dta file ----
// The page only receives the file's contents (never its path), which Shiny
// uploads through the hidden #drop_file input.
(function() {
  var depth = 0;
  function hasFiles(e) {
    var t = e.originalEvent && e.originalEvent.dataTransfer;
    return t && Array.prototype.indexOf.call(t.types || [], 'Files') >= 0;
  }
  function size(b) {
    return b > 1e9 ? (b / 1e9).toFixed(1) + ' GB' : b > 1e6 ? (b / 1e6).toFixed(0) + ' MB' :
           Math.max(1, Math.round(b / 1e3)) + ' KB';
  }
  $(document).on('dragenter', function(e) {
    if (!hasFiles(e)) return; depth++; $('body').addClass('bw-dragging');
  });
  $(document).on('dragleave', function(e) {
    if (!hasFiles(e)) return; depth = Math.max(0, depth - 1);
    if (!depth) $('body').removeClass('bw-dragging');
  });
  $(document).on('dragover', function(e) {   // needed for drop; also stops the
    if (!hasFiles(e)) return;                 // viewer navigating to the file
    e.preventDefault(); e.originalEvent.dataTransfer.dropEffect = 'copy';
  });
  $(document).on('drop', function(e) {
    if (!hasFiles(e)) return;
    e.preventDefault(); depth = 0; $('body').removeClass('bw-dragging');
    var fs = e.originalEvent.dataTransfer.files;
    if (!fs || !fs.length) return;
    if (fs.length > 1 || !/\\.dta$/i.test(fs[0].name)) {
      Shiny.setInputValue('drop_bad', fs.length > 1 ? 'Drop one .dta file at a time.' :
                          fs[0].name + ' is not a .dta file.', {priority: 'event'});
      return;
    }
    var el = document.getElementById('drop_file');
    el.files = fs;
    $('#bw-upload').addClass('bw-on').find('.bw-up-name')
      .text('Uploading ' + fs[0].name + ' (' + size(fs[0].size) + ')');
    $(el).trigger('change');
  });
  Shiny.addCustomMessageHandler('bw_upload_done', function(m) {
    $('#bw-upload').removeClass('bw-on');
  });
})();

// ---- Copy selected variable names ----
// window.bwSel holds the selected names (sent from R in data order).
Shiny.addCustomMessageHandler('bw_sel', function(m) {
  window.bwSel = [].concat(m.names || []);
  var changed = window.bwActive !== (m.active || '');
  window.bwActive = m.active || '';
  $('#bw-selinfo').text(window.bwSel.length ? window.bwSel.length + ' selected' : '');
  bwMarkActive(); if (changed) bwScrollToActive();
});
// Mark the focused variable in the list (a bar on the left), selected or not.
function bwMarkActive() {
  $('.bw-vars tbody tr').each(function() {
    $(this).toggleClass('bw-active', !!window.bwActive && $(this).children().first().text() === window.bwActive);
  });
}
$(document).on('draw.dt', function(e) { if ($(e.target).closest('.bw-vars').length) bwMarkActive(); });
// After the list is redrawn (e.g. search cleared), scroll the active variable into view.
function bwScrollToActive() {
  if (!window.bwActive) return;
  var body = $('.bw-vars .dataTables_scrollBody'); if (!body.length) return;
  body.find('tbody tr').each(function() {
    if ($(this).children().first().text() === window.bwActive) {
      body.scrollTop(Math.max(0, this.offsetTop - body.height() / 3)); return false;
    }
  });
}
var bwReserved = ['if','else','repeat','while','function','for','next','break','TRUE','FALSE',
  'NULL','Inf','NaN','NA','NA_integer_','NA_real_','NA_character_','in'];
function bwSyntactic(n) {
  return /^([A-Za-z]|[.](?![0-9]))[A-Za-z0-9._]*$/.test(n) && bwReserved.indexOf(n) < 0;
}
function bwFormat(names, style) {
  if (style === 'vector')
    return 'c(' + names.map(function(n) {
      return '\"' + n.replace(/\\\\/g, '\\\\\\\\').replace(/\"/g, '\\\\\"') + '\"'; }).join(', ') + ')';
  return names.map(function(n) { return bwSyntactic(n) ? n : '`' + n.replace(/`/g, '\\\\`') + '`'; }).join(', ');
}
function bwCopyText(text, done) {
  function fallback() {
    var ta = document.createElement('textarea'); ta.value = text;
    ta.style.position = 'fixed'; ta.style.opacity = '0'; document.body.appendChild(ta);
    ta.focus(); ta.select();
    var ok = false; try { ok = document.execCommand('copy'); } catch (e) {}
    document.body.removeChild(ta);
    if (!ok) window.prompt('Copy with Ctrl/Cmd+C:', text);
    done(ok);
  }
  if (navigator.clipboard && window.isSecureContext)
    navigator.clipboard.writeText(text).then(function() { done(true); }, fallback);
  else fallback();
}
$(document).on('click', '.bw-copy', function() {
  var names = window.bwSel || [];
  if (!names.length) { $('#bw-selinfo').text('Select variables first'); return; }
  var text = bwFormat(names, $(this).data('style'));
  window.bwLastCopied = text;
  bwCopyText(text, function(ok) {
    $('#bw-selinfo').text(ok ? 'Copied ' + names.length + ' name' + (names.length > 1 ? 's' : '') : '');
  });
});

// ---- Resizable panes ----
// Fit the variables table's scroll area to its (resizable) box.
function bwFitVars() {
  var $b = $('.bw-vars'); if (!$b.length) return;
  var head = $b.find('.dataTables_scrollHead').outerHeight() || 0;
  var h = Math.max(30, $b.innerHeight() - head - 2);
  $b.find('.dataTables_scrollBody').css({'max-height': h + 'px', 'height': h + 'px'});
}
function bwRelayout() {
  bwFitVars();
  if ($.fn.dataTable) $.fn.dataTable.tables({visible: true, api: true}).columns.adjust();
}
function bwSetSizes(leftPct, varsPx) {
  if (leftPct) $('.bw-left').css('flex-basis', leftPct + '%');
  if (varsPx) $('.bw-pane-vars').css('flex-basis', varsPx + 'px');
}
$(function() {
  bwSetSizes(parseFloat(localStorage.getItem('bw-left-pct')), parseFloat(localStorage.getItem('bw-vars-px')));
  function drag(sel, onMove, onEnd) {
    $(document).on('pointerdown', sel, function(e) {
      var g = this; g.setPointerCapture(e.pointerId); $(g).addClass('bw-dragging');
      e.preventDefault();
      function move(ev) { onMove(ev); bwFitVars(); }
      function up(ev) {
        g.releasePointerCapture(e.pointerId); $(g).removeClass('bw-dragging');
        g.removeEventListener('pointermove', move); g.removeEventListener('pointerup', up);
        onEnd(); bwRelayout();
      }
      g.addEventListener('pointermove', move); g.addEventListener('pointerup', up);
    });
  }
  // Left/right split: width of the grid as % of the window
  drag('.bw-gutter-v', function(ev) {
    var w = $('.bw-wrap'); var pct = 100 * (ev.clientX - w.offset().left) / w.width();
    bwSetSizes(Math.min(90, Math.max(20, pct)), null);
  }, function() {
    localStorage.setItem('bw-left-pct', parseFloat($('.bw-left')[0].style.flexBasis));
  });
  // Variables list / details split: height of the variables list in px
  drag('.bw-gutter-h', function(ev) {
    var v = $('.bw-pane-vars'); var r = $('.bw-right');
    var px = ev.clientY - v.offset().top;
    bwSetSizes(null, Math.min(r.height() - 100, Math.max(90, px)));
  }, function() {
    localStorage.setItem('bw-vars-px', parseFloat($('.bw-pane-vars')[0].style.flexBasis));
  });
  // Double-click a handle to reset to the default sizes
  $(document).on('dblclick', '.bw-gutter-v', function() {
    localStorage.removeItem('bw-left-pct'); $('.bw-left').css('flex-basis', ''); bwRelayout(); });
  $(document).on('dblclick', '.bw-gutter-h', function() {
    localStorage.removeItem('bw-vars-px'); $('.bw-pane-vars').css('flex-basis', ''); bwRelayout(); });
  $(window).on('resize', bwFitVars);
});
$(document).on('init.dt', function(e) {
  if ($(e.target).closest('.bw-vars').length) { bwFitVars(); setTimeout(bwScrollToActive, 0); }
});
$(document).on('draw.dt', function(e) { if ($(e.target).closest('.bw-vars').length) bwFitVars(); });

// Background mode: replace the page once the browser has been closed.
Shiny.addCustomMessageHandler('bw_closed', function(m) {
  var d = document.createElement('div');
  d.className = 'bw-empty'; d.style.paddingTop = '20vh';
  d.innerHTML = 'Browser closed.<br><br>Run <code>df &lt;- browse_data()</code> in the console to get the data it had open.';
  document.body.innerHTML = ''; document.body.appendChild(d);
});
"

# Sun for the Light theme button: Font Awesome's "sun" has triangular rays
# and reads as a settings cog at this size.
.bw_sun_icon <- function() htmltools::HTML(paste0(
  '<svg class="bw-ico" viewBox="0 0 16 16" width="1em" height="1em" aria-hidden="true">',
  '<circle cx="8" cy="8" r="3.1" fill="currentColor"/>',
  '<path d="M8 .9v2M8 13.1v2M.9 8h2M13.1 8h2M3 3l1.4 1.4M11.6 11.6L13 13M3 13l1.4-1.4M11.6 4.4L13 3" ',
  'stroke="currentColor" stroke-width="1.5" stroke-linecap="round" fill="none"/></svg>'))

.bw_ui <- function(theme = "light", mode = theme) {
  miniUI::miniPage(
    shiny::tags$head(
      # Set the theme class before anything is drawn (no light flash in dark mode)
      shiny::tags$script(shiny::HTML(if (identical(theme, "dark"))
        "document.documentElement.classList.add('bw-dark');" else "")),
      shiny::tags$style(shiny::HTML(.bw_css)),
      shiny::tags$script(shiny::HTML(.bw_js))),
    # Title bar: file actions + dataset name/size on the left, Done on the right.
    # Reload starts disabled; the server enables it once a file is loaded.
    shiny::div(class = "gadget-title bw-titlebar",
      shiny::div(class = "bw-tb-group",
        shiny::actionButton("load", "Open .dta", icon = shiny::icon("folder-open"),
                            class = "btn-sm", title = "Open a Stata .dta file (replaces the current data)"),
        htmltools::tagAppendAttributes(disabled = NA,
          shiny::actionButton("reload", NULL, icon = shiny::icon("rotate-right"),
                              class = "btn-sm", title = "Reload: no file loaded"))),
      shiny::div(class = "bw-tb-title",
        shiny::span(class = "bw-tb-name", shiny::textOutput("title", inline = TRUE)),
        shiny::span(class = "bw-tb-counts", shiny::textOutput("counts", inline = TRUE))),
      shiny::div(class = "bw-tb-group",
        # Theme switch: Light / Dark / Auto (follow RStudio or Positron)
        shiny::div(class = "bw-seg bw-theme-seg",
          shiny::radioButtons("theme_mode", NULL, inline = TRUE,
            choiceNames = list(
              shiny::span(title = "Light theme", .bw_sun_icon()),
              shiny::span(title = "Dark theme", shiny::icon("moon")),
              shiny::span(title = "Auto: follow the RStudio or Positron theme",
                          shiny::icon("circle-half-stroke"))),
            choiceValues = c("light", "dark", "auto"),
            selected = if (mode %in% c("light", "dark", "auto")) mode else "auto")),
        shiny::actionButton("done", "Done", class = "btn-primary btn-sm",
                            title = "Close the browser"))),
    # Dropped files go through this (hidden) upload input; only its progress
    # bar is shown, in a small box, while a drop is uploading.
    shiny::div(id = "bw-upload", shiny::div(class = "bw-up-name"),
      shiny::fileInput("drop_file", NULL, accept = ".dta", width = "100%")),
    miniUI::miniContentPanel(
      padding = 0, scrollable = FALSE,
      shiny::div(class = "bw-wrap",
        # Left: data pane (header strip + grid)
        shiny::div(class = "bw-left",
          shiny::div(class = "bw-pane",
            shiny::div(class = "bw-pane-head",
              shiny::span(class = "bw-pane-title", "Data"),
              shiny::checkboxInput("labels", "Value labels", value = TRUE),
              shiny::span(class = "bw-spacer"),
              shiny::span(class = "bw-status", shiny::textOutput("rowinfo", inline = TRUE))),
            shiny::div(class = "bw-msg", shiny::textOutput("msg", inline = TRUE)),
            shiny::uiOutput("grid_ui", style = "flex:1 1 auto; min-height:0;"),
            # Drag-and-drop: overlay shown while a file is dragged over the window
            shiny::div(class = "bw-drop", shiny::div("Drop a .dta file to open it")))),
        shiny::div(class = "bw-gutter-v", title = "Drag to resize; double-click to reset"),
        # Right: search, variables pane, details pane
        shiny::div(class = "bw-right",
          shiny::div(class = "bw-search",
            # Search mode: regular expressions, or natural language (experimental;
            # see R/nlsearch.R), which runs when Enter is pressed.
            shiny::div(class = "bw-seg bw-mode-seg",
              shiny::radioButtons("search_mode", NULL, inline = TRUE,
                choiceNames = list(
                  shiny::span(title = "Search names, labels and value labels with a regular expression", "Regex"),
                  shiny::span(title = "Experimental: rank variables by meaning using an embedding model", "Natural language")),
                choiceValues = c("regex", "nl"), selected = "regex")),
            shiny::textInput("search", NULL, placeholder = "Search names, labels, value labels (regex)",
                             width = "100%"),
            shiny::div(id = "bw-nl-bar", class = "bw-nl-bar", style = "display:none;",
              shiny::span(class = "bw-exp", "Experimental"),
              shiny::span(class = "bw-status", shiny::textOutput("nl_status", inline = TRUE)),
              shiny::actionLink("nl_settings", "Settings")),
            shiny::checkboxInput("only_matches", "Show only matching columns in the grid", value = FALSE)),
          shiny::div(class = "bw-pane bw-pane-vars",
            # Header: multi-select + copy names (copying happens in the browser, see .bw_js)
            shiny::div(class = "bw-pane-head bw-selbar",
              shiny::span(class = "bw-pane-title", "Variables"),
              shiny::actionLink("sel_all", "All"), shiny::span(class = "bw-muted", "|"),
              shiny::actionLink("sel_none", "None"),
              shiny::tags$button(type = "button", class = "btn btn-default btn-xs bw-copy",
                `data-style` = "vector", title = 'Copy selected names as c("x", "y")', 'c("x", "y")'),
              shiny::tags$button(type = "button", class = "btn btn-default btn-xs bw-copy",
                `data-style` = "plain", title = "Copy selected names as x, y (e.g. for select())", "x, y"),
              shiny::span(id = "bw-selinfo", class = "bw-status")),
            shiny::div(class = "bw-vars", DT::DTOutput("vars", height = "100%"))),
          shiny::div(class = "bw-gutter-h", title = "Drag to resize; double-click to reset"),
          shiny::div(class = "bw-pane bw-pane-details",
            shiny::div(class = "bw-pane-head", shiny::span(class = "bw-pane-title", "Details")),
            # Shown once a variable is selected; the Percent and Missing
            # controls only for numeric variables (the server toggles them).
            # Defaults: options(browse.percent_base, browse.percent_min, browse.details_view)
            shiny::div(id = "bw-det-ctrls", class = "bw-det-ctrls", style = "display:none;",
              shiny::span(class = "bw-num-only",
              shiny::span(class = "bw-ctl-lab", "Percent of"),
              shiny::selectInput("pct_base", NULL, selectize = FALSE, width = "auto",
                choices = c("Excl. negative codes" = "auto", "Excl. values\u2026" = "list",
                            "Values \u2265 min" = "min", "All values" = "all"),
                selected = getOption("browse.percent_base", "auto")),
              shiny::span(class = "bw-min-grp",
                shiny::span(class = "bw-ctl-lab bw-min-lab", "min"),
                shiny::numericInput("pct_min", NULL, value = getOption("browse.percent_min", 0),
                                    width = "64px")),
              shiny::span(class = "bw-excl-grp", style = "display:none;",
                title = "Values to leave out, e.g. -9:-1, 99, 999 (a:b is a range)",
                shiny::textInput("pct_excl", NULL, value = getOption("browse.exclude_values", ""),
                                 placeholder = "e.g. -9:-1, 99", width = "130px"))),
              shiny::div(class = "bw-seg",
                shiny::radioButtons("det_view", NULL, inline = TRUE,
                  choices = c(Auto = "auto", Freq = "freq", Hist = "hist"),
                  selected = getOption("browse.details_view", "auto"))),
              shiny::span(class = "bw-ctl-grp bw-num-only",   # label + toggle wrap together
                title = "Count missing-value codes as missing: negative codes (e.g. -1 Not applicable, -9 Refused), or the listed values with Percent of: Excl. values",
                shiny::span(class = "bw-ctl-lab", "Missing"),
                shiny::div(class = "bw-seg",
                  shiny::radioButtons("miss_mode", NULL, inline = TRUE,
                    choices = c("NA" = "na", "NA + codes" = "codes"),
                    selected = getOption("browse.missing", "na"))))),
            shiny::div(class = "bw-details", shiny::uiOutput("details")))))
    )
  )
}

# ---- Server ------------------------------------------------------------------
# Factory so the server can be tested with shiny::testServer().
.bw_server <- function(init_df = NULL, init_vars = NULL, init_name = NULL,
                       page_length = 50, on_done = NULL, init_file = NULL,
                       theme = "light") {
  function(input, output, session) {
    # Theme: `theme` is the mode to start in ("auto", "light" or "dark"); the
    # in-app switch changes it live (CSS class + histogram colours) and saves it.
    cur_theme <- shiny::reactiveVal(.bw_detect_theme(if (theme %in% c("auto", "light", "dark")) theme else "light"))
    shiny::observeEvent(input$theme_mode, {
      cur_theme(.bw_detect_theme(input$theme_mode))
      session$sendCustomMessage("bw_theme", list(dark = cur_theme() == "dark"))
      .bw_save_theme(input$theme_mode)
    }, ignoreInit = TRUE)
    # Current dataset and where it came from
    rv <- shiny::reactiveValues(df = init_df, file = init_file,
                                name = init_name %||% "data", msg = "",
                                version = 0L, uploaded = FALSE)
    # Allow large dropped files (Shiny's default upload limit is 5 MB);
    # the previous limit is restored when the browser closes.
    old_max <- getOption("shiny.maxRequestSize")
    max_up <- getOption("browse.max_upload", 64 * 1024^3)
    if (is.null(old_max) || old_max < max_up) {
      options(shiny.maxRequestSize = max_up)
      session$onSessionEnded(function() options(shiny.maxRequestSize = old_max))
    }
    if (is.null(init_df)) rv$name <- NULL

    # Grid state read by the DT page function (outside the reactive graph).
    gs <- new.env(parent = emptyenv())
    gs$df <- init_df; gs$cols <- character()
    gs$labels <- TRUE; gs$version <- 0L; gs$sort_key <- NULL; gs$sort_idx <- NULL
    proxy <- DT::dataTableProxy("grid")

    # --- Loading ------------------------------------------------------------
    # `name`/`uploaded`: for dropped files, which arrive as a temporary copy
    # (browsers never reveal a dropped file's original path).
    load_file <- function(path, name = basename(path), uploaded = FALSE) {
      if (is.null(path) || !nzchar(path)) return(invisible(FALSE))
      path <- path.expand(path)
      if (!file.exists(path)) { rv$msg <- paste("File not found:", path); return(invisible(FALSE)) }
      id <- shiny::showNotification(paste("Reading", name, "..."),
                                    duration = NULL, type = "message")
      on.exit(shiny::removeNotification(id), add = TRUE)
      d <- tryCatch(haven::read_dta(path), error = function(e) e)
      if (inherits(d, "error")) {
        rv$msg <- paste0("Could not read ", name, ": ", .bw_err(d))
        return(invisible(FALSE))
      }
      rv$df <- d; rv$name <- name; rv$uploaded <- uploaded
      rv$file <- if (uploaded) NULL else normalizePath(path)
      if (!uploaded) .bw_set_last_dir(dirname(rv$file))   # picker starts here next time
      rv$msg <- ""
      rv$version <- rv$version + 1L
      invisible(TRUE)
    }
    # Open .dta: the file dialog blocks R until it closes, and may open behind
    # the browser window. So: say so in the app first (the picker runs after
    # this message has been sent), and keep the button disabled meanwhile
    # (the browser disables it on click), so extra clicks can't queue dialogs.
    picking <- FALSE
    shiny::observeEvent(input$load, {
      if (picking) return()
      picking <<- TRUE
      shiny::showNotification(id = "bw_pick", duration = NULL, type = "message",
        "Choose a .dta file in the file dialog. It may have opened behind this window.")
      in_viewer <- !identical(input$bw_in_frame, FALSE)
      session$onFlushed(function() {
        on.exit({
          picking <<- FALSE
          shiny::removeNotification("bw_pick", session)
          session$sendCustomMessage("bw_pick_done", list())
        })
        load_file(.bw_pick_file(in_viewer = in_viewer))
      }, once = TRUE)
    })
    # Drag-and-drop: Shiny has saved an uploaded copy in a temp file.
    shiny::observeEvent(input$drop_file, {
      f <- input$drop_file
      on.exit({ unlink(f$datapath); session$sendCustomMessage("bw_upload_done", list()) })
      if (!grepl("\\.dta$", f$name, ignore.case = TRUE))
        rv$msg <- paste(f$name, "is not a .dta file.")
      else load_file(f$datapath, name = f$name, uploaded = TRUE)
    })
    shiny::observeEvent(input$drop_bad, rv$msg <- input$drop_bad)
    shiny::observeEvent(input$open_path, load_file(input$path))  # path box fallback
    shiny::observeEvent(input$reload, {
      if (is.null(rv$file)) rv$msg <- if (isTRUE(rv$uploaded))
        "Reload is not available for a dropped file (only a copy was uploaded). Use Open .dta to load it from disk."
        else "Nothing to reload: no file was loaded from disk."
      else load_file(rv$file)
    })

    # --- Header -------------------------------------------------------------
    output$title <- shiny::renderText(if (is.null(rv$df)) "No data loaded" else rv$name)
    output$counts <- shiny::renderText({
      if (is.null(rv$df)) return("")
      paste0(sprintf("%s obs \u00b7 %s vars", .bw_count(nrow(rv$df)), .bw_count(ncol(rv$df))),
             if (isTRUE(rv$uploaded)) " \u00b7 uploaded copy" else "")
    })
    # Enable Reload only when there is a file to re-read; path as tooltip.
    shiny::observe(session$sendCustomMessage("bw_file", list(
      enabled = !is.null(rv$file), path = rv$file %||% "",
      uploaded = isTRUE(rv$uploaded))))
    output$msg <- shiny::renderText(rv$msg)
    output$rowinfo <- shiny::renderText({
      if (is.null(rv$df)) return("")
      sprintf("%s rows", format(nrow(rv$df), big.mark = ","))
    })

    # --- Variables list + search -------------------------------------------
    var_tbl <- shiny::reactive({ rv$version; .bw_var_table(rv$df) })
    search_txt <- shiny::debounce(shiny::reactive(input$search %||% ""), 300)
    search_err <- shiny::reactiveVal("")

    # Natural-language search (experimental; R/nlsearch.R). Settings are
    # confirmed once per browser session (with the "allowed" check box); the
    # dialog is pre-filled from earlier choices in this R session.
    nl_mode <- shiny::reactive(identical(input$search_mode, "nl"))
    nl_cfg <- shiny::reactiveVal(NULL)
    nl_scores <- shiny::reactiveVal(NULL)          # named similarities, best first
    nl_top <- getOption("browse.nl_top", 25)       # how many count as matches
    nl_busy <- shiny::reactiveVal("")             # status while a request runs
    shiny::observeEvent(rv$version, {
      nl_scores(NULL)
      if (nl_mode() && !is.null(nl_cfg())) run_nl(prepare = TRUE)   # new data
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$search_mode, {
      nl <- nl_mode()
      session$sendCustomMessage("bw_search_mode", list(nl = nl,
        placeholder = if (nl) "Describe what you are looking for, then press Enter"
                      else "Search names, labels, value labels (regex)"))
      nl_scores(NULL)
      if (nl && is.null(nl_cfg())) show_nl_dialog()
      else if (nl) run_nl(input$search)
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$nl_settings, show_nl_dialog())
    shiny::observeEvent(input$search, {
      if (nl_mode() && !nzchar(trimws(input$search %||% ""))) nl_scores(NULL)
    })
    shiny::observeEvent(input$search_go, if (nl_mode()) run_nl(input$search_go$q))
    # Requests run in the background (.bw_nl_rank_async), so the app stays
    # usable while Ollama loads a model or variables are embedded. One at a
    # time: a search made meanwhile waits and runs next (the latest only).
    # `prepare`: only embed the variables (done when the settings are confirmed
    # or new data are loaded), so the first search is quick.
    nl_q <- new.env()                               # request queue state
    nl_checking <- shiny::reactiveVal(FALSE)        # model check on confirm
    nl_check_msg <- shiny::reactiveVal("")
    nl_q$inflight <- FALSE; nl_q$pending <- NULL; nl_q$check <- 0
    run_nl <- function(q = "", prepare = FALSE) {
      q <- trimws(q %||% ""); cfg <- shiny::isolate(nl_cfg())
      df <- shiny::isolate(rv$df); ver <- shiny::isolate(rv$version)
      if (is.null(cfg) || is.null(df)) return(invisible())
      if (!prepare && !nzchar(q)) { nl_scores(NULL); return(invisible()) }
      if (nl_q$inflight) {
        if (!prepare) { nl_q$pending <- q; nl_busy("Waiting for the variables to be embedded\u2026") }
        return(invisible())
      }
      nl_q$inflight <- TRUE
      nl_busy(if (prepare) "Preparing\u2026" else "Searching\u2026")
      finish <- function() {
        nl_q$inflight <- FALSE; nl_busy("")
        if (!is.null(nl_q$pending)) { p <- nl_q$pending; nl_q$pending <- NULL; run_nl(p) }
      }
      .bw_nl_rank_async(df, if (prepare) NULL else q, cfg,
        progress = function(n) nl_busy(sprintf("Embedding %s variables\u2026%s", .bw_count(n),
          if (identical(cfg$provider, "ollama")) " The first time can take a minute while Ollama loads the model." else "")),
        done = function(s) {
          if (!prepare && identical(ver, shiny::isolate(rv$version))) { rv$msg <- ""; nl_scores(s) }
          finish()
        },
        fail = function(e) {
          rv$msg <- paste("Natural-language search failed:", .bw_err(e))
          if (!prepare) nl_scores(NULL)
          finish()
        })
      invisible()
    }
    output$nl_status <- shiny::renderText({
      cfg <- nl_cfg()
      if (is.null(cfg)) return("Not set up.")
      if (nzchar(nl_busy())) return(nl_busy())
      src <- paste(if (identical(cfg$provider, "ollama")) "Ollama" else "OpenRouter", "\u00b7", cfg$model)
      s <- nl_scores()
      if (is.null(s)) paste0(src, ". Press Enter to search.")
      else sprintf("%s. Ranked by similarity; the top %d count as matches.", src, min(nl_top, length(s)))
    })
    show_nl_dialog <- function() {
      nl_check_msg(""); nl_checking(FALSE)
      prev <- .bw_state$nl_cfg %||% list(provider = getOption("browse.nl_provider", "openrouter"))
      miss <- .bw_nl_missing()
      shiny::showModal(shiny::modalDialog(
        title = "Natural-language search (experimental)", easyClose = FALSE,
        shiny::p("Ranks variables by how closely their metadata matches a description in plain",
                 "English, using an embedding model. It is experimental: check what it finds."),
        shiny::p(shiny::strong("What is sent:"), "variable names, variable labels, value labels",
                 "and factor levels, plus your search text. Never data values."),
        shiny::div(class = "bw-warn",
          shiny::strong("Make sure this is allowed for your data before you use it."),
          shiny::tags$ul(
            shiny::tags$li("The CLS Research Data Access Framework (section 7.6) allows only variable",
              "names and structures from publicly available CLS metadata and data dictionaries",
              "to be sent to cloud AI services such as OpenRouter. Do not use OpenRouter for",
              "data released through the CLS Data Access Committee, unreleased data, or data",
              "in a secure environment."),
            shiny::tags$li("Ollama running on this computer keeps the metadata on your machine."),
            shiny::tags$li("Declare any use of AI tools in your data access application. Other data",
              "owners have their own rules."))),
        if (length(miss)) shiny::p(class = "bw-msg", sprintf(
          "Natural-language search needs the %s package%s: install.packages(%s)",
          paste(miss, collapse = " and "), if (length(miss) > 1) "s" else "",
          paste0("c(", paste0('"', miss, '"', collapse = ", "), ")"))),
        shiny::radioButtons("nl_provider", "Embedding model from", selected = prev$provider,
          choices = c("OpenRouter (your API key)" = "openrouter", "Ollama (on this computer)" = "ollama")),
        shiny::conditionalPanel("input.nl_provider == 'openrouter'",
          shiny::uiOutput("nl_or_ui"),
          shiny::passwordInput("nl_key", "API key", width = "100%",
            placeholder = if (nzchar(.bw_state$nl_key %||% "")) "(using the key entered earlier)"
                          else if (nzchar(Sys.getenv("OPENROUTER_API_KEY"))) "(using OPENROUTER_API_KEY)"
                          else "sk-or-..."),
          shiny::p(class = "bw-key-note", "A key typed here is kept in memory for this R session",
                   "only, never saved. Or set OPENROUTER_API_KEY in your .Renviron.")),
        shiny::conditionalPanel("input.nl_provider == 'ollama'",
          shiny::textInput("nl_host", "Ollama address", width = "100%",
                           value = prev$host %||% .bw_ollama_host()),
          shiny::uiOutput("nl_ollama_ui"),
          shiny::actionLink("nl_ol_refresh", "Refresh the list of models")),
        shiny::checkboxInput("nl_ok", width = "100%",
          "I have checked that sending this dataset's metadata to the chosen service is allowed"),
        shiny::uiOutput("nl_check"),
        footer = shiny::tagList(shiny::actionButton("nl_cancel", "Cancel"),
          shiny::actionButton("nl_confirm", "Use natural language", class = "btn-primary"))))
    }
    # OpenRouter's embedding models, cheapest first, with prices; typing any
    # other model ID is allowed. Falls back to a text box if the list can't
    # be fetched.
    output$nl_or_ui <- shiny::renderUI({
      prev <- .bw_state$nl_cfg
      want <- if (identical(prev$provider, "openrouter") && length(prev$model)) prev$model
              else .bw_nl_default_model("openrouter")
      ms <- if (length(.bw_nl_missing())) NULL
            else tryCatch(.bw_openrouter_models(), error = function(e) NULL)
      if (is.null(ms))
        return(shiny::textInput("nl_or_model", "Model (OpenRouter model ID)", value = want, width = "100%"))
      ids <- unique(c(if (!want %in% ms$id) want, ms$id))
      lab <- ifelse(ids %in% ms$id,
                    sprintf("%s  ($%s per million tokens)", ids,
                            format(ms$price[match(ids, ms$id)], drop0trailing = TRUE, trim = TRUE)),
                    ids)
      shiny::tagList(
        shiny::selectizeInput("nl_or_model", "Model", choices = stats::setNames(ids, lab),
          selected = want, width = "100%", options = list(create = TRUE)),
        shiny::p(class = "bw-key-note", "Cheapest first. You can also type another OpenRouter model ID."))
    })
    output$nl_ollama_ui <- shiny::renderUI({
      input$nl_ol_refresh
      host <- input$nl_host %||% .bw_ollama_host()
      if (length(.bw_nl_missing())) return(NULL)
      far <- if (!.bw_is_local_host(host)) shiny::p(class = "bw-msg",
        "This address is not on this computer, so metadata will leave your machine:",
        "the rules for cloud services apply.")
      ms <- tryCatch(.bw_ollama_models(host), error = function(e) e)
      if (inherits(ms, "error"))
        return(shiny::tagList(far, shiny::p(class = "bw-msg",
          paste0("Can't reach Ollama at ", host, ". Is it running? (", .bw_err(ms), ")"))))
      if (!length(ms))
        return(shiny::tagList(far, shiny::p(class = "bw-msg",
          "No embedding models found in Ollama. Install one in a terminal, for example",
          shiny::tags$code("ollama pull embeddinggemma"), "or",
          shiny::tags$code("ollama pull qwen3-embedding:0.6b"), ", then click Refresh.")))
      prev <- .bw_state$nl_cfg
      sel <- if (identical(prev$provider, "ollama") && isTRUE(prev$model %in% ms)) prev$model
             else if (.bw_nl_default_model("ollama") %in% ms) .bw_nl_default_model("ollama") else ms[1]
      shiny::tagList(far, shiny::selectInput("nl_ol_model", "Model", choices = ms, selected = sel))
    })
    shiny::observeEvent(input$nl_cancel, {
      nl_q$check <- nl_q$check + 1; nl_checking(FALSE); nl_check_msg("")   # drop a running check
      shiny::removeModal()
      if (is.null(nl_cfg())) shiny::updateRadioButtons(session, "search_mode", selected = "regex")
    })
    shiny::observeEvent(input$nl_confirm, {
      fail <- function(m) shiny::showNotification(m, type = "warning", duration = 6)
      if (length(.bw_nl_missing())) return(fail("Install the packages listed first."))
      if (!isTRUE(input$nl_ok)) return(fail("Tick the box to confirm that sending the metadata is allowed."))
      new_key <- NULL
      if (identical(input$nl_provider, "ollama")) {
        cfg <- list(provider = "ollama", model = input$nl_ol_model %||% "", host = input$nl_host)
      } else {
        new_key <- trimws(input$nl_key %||% "")
        # a key typed now, else one typed earlier in this R session, else the env var
        key <- if (nzchar(new_key)) new_key else .bw_state$nl_key %||% ""
        if (!nzchar(key)) key <- Sys.getenv("OPENROUTER_API_KEY")
        if (!nzchar(key)) return(fail("Enter an OpenRouter API key, or set OPENROUTER_API_KEY."))
        cfg <- list(provider = "openrouter", model = trimws(input$nl_or_model %||% ""), key = key)
      }
      if (!nzchar(cfg$model)) return(fail("Choose a model."))
      if (nl_checking()) return()
      # Try the model on one phrase before closing the dialog, so a wrong
      # model name or key shows up here (in the background: the app stays
      # usable while Ollama loads the model).
      nl_checking(TRUE); nl_q$check <- nl_q$check + 1; id <- nl_q$check
      nl_check_msg(paste("Checking the model\u2026",
        if (identical(cfg$provider, "ollama")) "The first time can take a minute while Ollama loads it." else ""))
      .bw_embed_async("variable search test", cfg,
        done = function(m) {
          if (!identical(id, nl_q$check)) return()            # cancelled meanwhile
          nl_checking(FALSE); nl_check_msg("")
          if (nzchar(new_key %||% "")) .bw_state$nl_key <- new_key        # this R session only
          .bw_state$nl_cfg <- cfg[names(cfg) != "key"]                    # pre-fills the dialog
          nl_cfg(cfg); shiny::removeModal(session)
          run_nl(prepare = TRUE)                   # embed the variables now
          run_nl(shiny::isolate(input$search))     # (queued behind it)
        },
        fail = function(e) {
          if (!identical(id, nl_q$check)) return()
          nl_checking(FALSE)
          nl_check_msg(paste0("The model didn't work: ", .bw_err(e)))
        })
    })
    output$nl_check <- shiny::renderUI({
      m <- nl_check_msg()
      if (nzchar(m)) shiny::p(class = if (nl_checking()) "bw-muted" else "bw-msg", m)
    })

    matches <- shiny::reactive({
      rv$version
      if (nl_mode()) {                     # the top-ranked variables
        s <- nl_scores()
        if (is.null(s)) return(names(rv$df))
        return(intersect(names(rv$df), names(s)[seq_len(min(nl_top, length(s)))]))
      }
      r <- tryCatch(.bw_search_vars(rv$df, search_txt()), error = function(e) e)
      if (inherits(r, "error")) {
        search_err(paste("Search error:", .bw_err(r))); return(names(rv$df))
      }
      search_err(""); r
    })
    shown_vars <- shiny::reactive({
      vt <- var_tbl()
      s <- if (nl_mode()) nl_scores()
      if (!is.null(s)) {                   # natural language: all, best first
        vt <- vt[match(intersect(names(s), vt$name), vt$name), , drop = FALSE]
        vt <- data.frame(name = vt$name, score = sprintf("%.2f", s[vt$name]),
                         label = vt$label, stringsAsFactors = FALSE)
        return(vt)
      }
      vt[vt$name %in% matches(), , drop = FALSE]
    })
    # Selection is kept by *name*, so it survives searching: select a variable,
    # change or clear the search, and it stays selected (and highlighted).
    sel_names <- shiny::reactiveVal(character())   # all selected, shown or not
    active_var <- shiny::reactiveVal(NULL)         # drives details + grid jump
    shiny::observeEvent(rv$version, { sel_names(character()); active_var(NULL) },
                        ignoreInit = TRUE, priority = 100)   # new data: clear selection

    output$vars <- DT::renderDT({
      sv <- shown_vars()
      pre <- which(sv$name %in% shiny::isolate(sel_names()))   # re-select after search
      DT::datatable(sv, rownames = FALSE,
                    selection = list(mode = "multiple", selected = pre),
                    class = "compact hover",
                    colnames = if (ncol(sv) > 2) c("Variable", "Score", "Label")
                               else c("Variable", "Label"),
                    options = list(dom = "t", paging = FALSE, scrollY = "30vh",
                                   scrollX = TRUE, ordering = FALSE,
                                   language = list(emptyTable = "No matching variables")))
    }, server = FALSE)
    # Click rows to (de)select. Rows hidden by the search keep their state.
    # The details panel and grid jump follow the most recently added variable.
    vars_proxy <- DT::dataTableProxy("vars")
    set_selection <- function(new) {
      old <- sel_names()
      new <- as.character(intersect(names(rv$df), new))   # data order
      added <- setdiff(new, old)
      if (length(added)) active_var(added[length(added)])
      else if (!is.null(active_var()) && active_var() %in% old && !active_var() %in% new)
        active_var(if (length(new)) new[length(new)] else NULL)
      sel_names(new)
    }
    shiny::observeEvent(input$vars_rows_selected, {
      sv <- shiny::isolate(shown_vars())
      s <- input$vars_rows_selected; s <- s[s <= nrow(sv)]
      set_selection(c(setdiff(sel_names(), sv$name), sv$name[s]))
    }, ignoreNULL = FALSE, ignoreInit = TRUE)
    selected_vars <- shiny::reactive(sel_names())
    selected_var <- shiny::reactive(active_var())
    shiny::observe(session$sendCustomMessage("bw_sel", list(
      names = I(as.character(selected_vars())), active = selected_var() %||% "")))
    shiny::observeEvent(input$sel_all, {             # add everything shown
      set_selection(c(sel_names(), shown_vars()$name))
      DT::selectRows(vars_proxy, seq_len(nrow(shown_vars())))
    })
    shiny::observeEvent(input$sel_none, {            # clear everything
      set_selection(character()); active_var(NULL)
      DT::selectRows(vars_proxy, integer())
    })

    # --- Grid -----------------------------------------------------------------
    # Columns: the `vars` subset (or all), optionally restricted to search matches.
    base_cols <- shiny::reactive({
      rv$version
      if (is.null(rv$df)) return(character())
      if (!is.null(init_vars) && rv$version == 0L) init_vars else names(rv$df)
    })
    grid_cols <- shiny::reactive({
      cols <- base_cols()
      if (isTRUE(input$only_matches)) {
        m <- intersect(cols, matches())
        if (length(m)) cols <- m
      }
      cols
    })

    # DT server-side page function: formats only the requested page.
    page_fun <- function(data, params) {
      df <- gs$df; cols <- gs$cols
      nr <- if (is.null(df)) 0L else nrow(df)
      # Sorting on one column (raw values); order cached until the grid changes.
      ord <- params$order
      sidx <- NULL
      if (length(ord) && nr > 0) {
        j <- as.integer(ord[[1]]$column); dir <- ord[[1]]$dir
        key <- paste(gs$version, j, dir, paste(cols, collapse = ","))
        if (!identical(gs$sort_key, key)) {
          if (j == 0) {
            o <- seq_len(nr); if (identical(dir, "desc")) o <- rev(o)
          } else {
            x <- df[[cols[j]]]
            if (is.factor(x)) x <- as.integer(x)
            x <- as.vector(unclass(x))
            o <- order(x, decreasing = identical(dir, "desc"), na.last = TRUE,
                       method = "radix")
          }
          gs$sort_key <- key; gs$sort_idx <- o
        }
        sidx <- gs$sort_idx
      }
      start <- as.integer(params$start %||% 0L)
      len <- as.integer(params$length %||% page_length)
      if (is.na(len) || len < 0) len <- nr
      pos <- if (start < nr) seq.int(start + 1L, min(nr, start + len)) else integer()
      if (!is.null(sidx)) pos <- sidx[pos]
      list(draw = as.integer(params$draw %||% 0L), recordsTotal = nr,
           recordsFiltered = nr,
           data = if (is.null(df)) list() else .bw_fmt_page(df, cols, pos, gs$labels),
           DT_rows_all = pos, DT_rows_current = pos)   # page only: never ship 1M ids
    }

    output$grid_ui <- shiny::renderUI({
      if (is.null(rv$df))
        return(shiny::div(class = "bw-empty", style = "padding-top:15vh;",
          shiny::p(shiny::strong("No data loaded.")),
          shiny::p(shiny::HTML("Click <strong>Open .dta</strong>, drop a .dta file here, or type a path:")),
          shiny::div(style = "display:inline-flex; gap:6px;",
            shiny::textInput("path", NULL, placeholder = "/path/to/file.dta", width = "360px"),
            shiny::actionButton("open_path", "Open"))))
      DT::DTOutput("grid", height = "100%")
    })

    output$grid <- DT::renderDT({
      shiny::req(rv$df)
      cols <- grid_cols()
      gs$df <- rv$df; gs$cols <- cols
      gs$labels <- isTRUE(shiny::isolate(input$labels %||% TRUE))
      gs$version <- gs$version + 1L      # new sort-cache key (no RNG use)
      gs$sort_key <- NULL
      labs <- vapply(cols, function(v) .bw_var_label(rv$df[[v]]), "")
      head <- htmltools::tags$table(htmltools::tags$thead(htmltools::tags$tr(
        htmltools::tags$th("#", title = "Observation number"),
        lapply(seq_along(cols), function(i)
          htmltools::tags$th(cols[i], title = if (nzchar(labs[i])) labs[i] else NULL)))))
      proto <- as.data.frame(matrix(character(0), 0, length(cols) + 1))
      DT::datatable(proto, container = head, rownames = FALSE, escape = FALSE,
        selection = "none", class = "compact stripe cell-border nowrap",
        options = list(pageLength = page_length,
                       lengthMenu = c(25, 50, 100, 250, 500),
                       scrollX = TRUE, scrollY = "calc(100vh - 190px)",
                       searching = FALSE, ordering = TRUE, order = list(),
                       autoWidth = FALSE, deferRender = TRUE, processing = TRUE,
                       dom = "rtlip"))
    }, server = TRUE, funcFilter = page_fun)

    # Value-label toggle: reload data in place (keeps the current page).
    shiny::observeEvent(input$labels, {
      gs$labels <- isTRUE(input$labels)
      DT::reloadData(proxy, resetPaging = FALSE, clearSelection = "none")
    }, ignoreInit = TRUE)

    shiny::observe(if (nzchar(search_err())) rv$msg <- search_err())

    # --- Jump to / highlight selected column -----------------------------------
    # (No horizontal scroll when the variable was chosen by clicking the grid:
    # the column is already in view.)
    gs$no_scroll <- FALSE
    shiny::observe({
      v <- selected_var(); cols <- grid_cols()
      col <- if (is.null(v)) -1L else match(v, cols, nomatch = -1L)
      session$sendCustomMessage("bw_jump", list(id = session$ns("grid"),
                                                col = if (col > 0) col else -1L,
                                                scroll = !isTRUE(gs$no_scroll)))
      gs$no_scroll <- FALSE
    })

    # --- Grid -> variable list: clicking a cell or header focuses its variable --
    # Plain click: with 0-1 variables selected the selection moves to the
    # clicked variable; with several selected they are kept and the clicked
    # variable is only focused (Details, highlight). Cmd/Ctrl/Shift-click adds
    # the variable to the selection, or removes it.
    shiny::observeEvent(input$grid_click, {
      j <- suppressWarnings(as.integer(input$grid_click$col))
      cols <- gs$cols
      if (length(j) != 1 || is.na(j) || j < 1 || j > length(cols)) return()
      v <- cols[j]; add <- isTRUE(input$grid_click$add)
      cur <- sel_names()
      new <- if (add) { if (v %in% cur) setdiff(cur, v) else c(cur, v) }
             else if (length(cur) <= 1) v else cur
      gs$no_scroll <- TRUE
      set_selection(new)
      if (!add || v %in% new) active_var(v)
      if (!setequal(new, cur)) {
        sv <- shown_vars()
        DT::selectRows(vars_proxy, which(sv$name %in% sel_names()))
      }
    })

    # --- Details panel --------------------------------------------------------
    excl_txt <- shiny::debounce(shiny::reactive(input$pct_excl %||% ""), 400)
    excl_vals <- shiny::reactive(.bw_parse_values(excl_txt()))
    details <- shiny::reactive({
      v <- selected_var(); shiny::req(v, rv$df)
      d <- .bw_var_details(rv$df, v, base = input$pct_base %||% "auto",
                      min = input$pct_min %||% 0, view = input$det_view %||% "auto",
                      missing = input$miss_mode %||% "na", excl = excl_vals()$values)
      bad <- excl_vals()$bad
      if (identical(input$pct_base, "list") && length(bad) && !is.null(d$base_note))
        d$base_note <- paste0(d$base_note, " Not understood (ignored): ",
                              paste(bad, collapse = ", "), ".")
      d
    })
    # Show the details controls once a variable is selected; Percent of and
    # Missing only for numeric variables.
    shiny::observe({
      v <- selected_var()
      show <- !is.null(v) && !is.null(rv$df) && v %in% names(rv$df)
      num <- show && is.numeric(rv$df[[v]]) && !is.factor(rv$df[[v]])
      session$sendCustomMessage("bw_det_ctrls", list(show = show, num = num))
    })
    output$details <- shiny::renderUI({
      if (is.null(rv$df) || is.null(selected_var()))
        return(shiny::p(class = "bw-muted", "Click a variable to see its details."))
      d <- details()
      hidden <- !selected_var() %in% shown_vars()$name
      kv <- data.frame(k = c("Name", "Label", "Class", "Type", "N", "Missing"),
                       v = c(d$name, d$label, d$class, d$type,
                             format(d$n, big.mark = ","),
                             paste0(sprintf("%s (%.1f%%)", format(d$n_miss, big.mark = ","),
                                            if (d$n) 100 * d$n_miss / d$n else 0),
                                    if (d$missing == "codes") paste(", NA +", d$code_kind) else "")))
      kv_rows <- lapply(seq_len(nrow(kv)), function(i)
        htmltools::tags$tr(htmltools::tags$td(kv$k[i]),
                           htmltools::tags$td(class = if (i == 1) "bw-code", kv$v[i])))
      md <- d$miss_detail                     # breakdown by NA type and code
      if (!is.null(md) && nrow(md) > 1)
        kv_rows <- c(kv_rows, lapply(seq_len(nrow(md)), function(i)
          htmltools::tags$tr(class = "bw-sub", htmltools::tags$td(colspan = 2,
            htmltools::tags$span(class = "bw-sub-lab", md$Value[i]),
            sprintf("%s (%s%%)", md$Freq[i], md[["% all"]][i])))))
      hist_view <- !is.null(d$hist) || !is.null(d$bars)
      shiny::tagList(
        if (hidden) shiny::p(class = "bw-note", "Not in the variable list: hidden by the current search."),
        htmltools::tags$table(class = "bw-tbl bw-kv", kv_rows),
        if (!is.null(d$val_labels)) shiny::tagList(shiny::h4("Value labels"),
                                                   .bw_html_table(d$val_labels)),
        if (!is.null(d$levels)) shiny::tagList(shiny::h4("Levels"),
                                               .bw_html_table(d$levels)),
        if (!is.null(d$base_note) && !hist_view) shiny::p(class = "bw-note", d$base_note),
        if (hist_view) shiny::tagList(shiny::h4("Histogram"),
          shiny::div(class = "bw-hist-wrap",
            shiny::plotOutput("hist", height = "160px",
              hover = shiny::hoverOpts("hist_hover", delay = 50, delayType = "throttle",
                                       nullOutside = TRUE)),
            shiny::uiOutput("hist_tip")),
          if (!is.null(d$stats)) .bw_desc_tables(d$stats),   # descriptives under the plot
          shiny::p(class = "bw-note", d$base_note)),
        if (!is.null(d$excluded)) shiny::tagList(shiny::h4("Not in histogram"),
          .bw_html_table(d$excluded$table[, c("Value", "Freq", "% all")],
                         row_class = rep("bw-excl", nrow(d$excluded$table)))),
        if (!is.null(d$freq)) shiny::tagList(shiny::h4("Frequencies"),
          if (!is.null(d$freq$note)) shiny::p(class = "bw-muted", d$freq$note),
          .bw_html_table(d$freq$table,
                         row_class = ifelse(d$freq$excluded, "bw-excl", "")))
      )
    })
    hist_bins <- shiny::reactive({
      d <- details()
      if (!is.null(d$bars)) return(d$bars)       # factor / character: precomputed
      shiny::req(length(d$hist) > 1)
      .bw_hist_bins(d$hist, d$hist_labels)
    })
    output$hist <- shiny::renderPlot({
      b <- hist_bins()
      dark <- identical(cur_theme(), "dark")
      pal <- if (dark) c(bar = "#4f7eab", axis = "#8e979f", bg = "#1e2226")
             else c(bar = "#9fbbdb", axis = "#6c737a", bg = "#ffffff")
      op <- graphics::par(mar = c(2, 3, 0.5, 0.5), cex = 0.7, col.axis = pal[["axis"]],
                          fg = pal[["axis"]], las = 1, mgp = c(3, 0.5, 0))
      on.exit(graphics::par(op))
      ymax <- max(b$n, 1)
      graphics::plot.new()
      graphics::plot.window(xlim = c(min(b$lo), max(b$hi)), ylim = c(0, ymax * 1.04),
                            xaxs = "i", yaxs = "i")
      gap <- if (b$single) 0.12 else 0         # one bar per value: small gaps
      graphics::rect(b$lo + gap, 0, b$hi - gap, b$n, col = pal[["bar"]],
                     border = if (b$single) NA else pal[["bg"]], lwd = 0.5)
      if (!is.null(b$at_lab)) {                # one bar per level / value
        at <- seq_along(b$n)
        lab <- substr(b$at_lab, 1, 15)
        # the text if every label fits under its bar, else codes / positions
        if (max(graphics::strwidth(lab)) > 0.92) lab <- b$at_code
        graphics::axis(1, at = at, labels = lab, lwd = 0, lwd.ticks = 1, tcl = -0.25)
      } else {
        at <- if (b$single && length(b$lo) <= 15) b$lo + 0.5
              else { a <- pretty(c(min(b$lo), max(b$hi)), 6)
                     if (b$is_int) a <- a[a == round(a)]
                     a[a >= min(b$lo) & a <= max(b$hi)] }
        graphics::axis(1, at = at, labels = .bw_short_num(at), lwd = 0, lwd.ticks = 1, tcl = -0.25)
      }
      yat <- pretty(c(0, ymax), 4); yat <- yat[yat <= ymax * 1.04 & yat == round(yat)]
      graphics::axis(2, at = yat, labels = .bw_short_num(yat), lwd = 0, lwd.ticks = 1, tcl = -0.25)
      graphics::abline(h = 0, col = pal[["axis"]], lwd = 0.5)
    }, bg = "transparent")
    # Hover: the bar under the pointer, with its value(s), N and percent.
    output$hist_tip <- shiny::renderUI({
      h <- input$hist_hover; b <- hist_bins()
      if (is.null(h) || is.null(b) || is.null(h$x) || is.null(h$y)) return(NULL)
      i <- findInterval(h$x, c(b$lo, max(b$hi)), rightmost.closed = TRUE)
      if (i < 1 || i > length(b$n)) return(NULL)
      # over the bar (short bars get a little extra height to aim at)
      if (h$y < 0 || h$y > max(b$n[i], 0.05 * max(b$n))) return(NULL)
      cx <- h$coords_css$x %||% 0; cy <- h$coords_css$y %||% 0
      w <- tryCatch(h$range$right / h$img_css_ratio$x, error = function(e) NULL)
      flip <- length(w) == 1 && is.finite(w) && cx > w / 2   # keep it inside the plot
      shiny::div(class = "bw-tip",
        style = sprintf("left:%.0fpx; top:%.0fpx; transform:translate(%s, -100%%);",
                        cx + if (flip) -10 else 10, cy - 4, if (flip) "-100%" else "0"),
        shiny::div(class = "bw-tip-val", b$text[i]),
        shiny::div(sprintf("N = %s \u00b7 %.1f%%", .bw_count(b$n[i]), b$pct[i])))
    })

    # Remember the current data so browse_data() can return it (no copy made).
    shiny::observe(.bw_state$df <- rv$df)

    # --- Done -----------------------------------------------------------------
    stopped <- FALSE
    finish <- function() {
      if (stopped) return(invisible())
      stopped <<- TRUE
      df <- shiny::isolate(rv$df)
      if (is.function(on_done)) on_done(session, df)       # background mode
      else shiny::stopApp(invisible(df))                   # gadget mode
    }
    shiny::observeEvent(input$done, finish())
    shiny::observeEvent(input$cancel, finish())
    # Gadget mode: closing the browser tab also frees the console.
    if (!is.function(on_done)) session$onSessionEnded(finish)
  }
}

# Compact descriptives under the histogram: two small one-row tables
# (N, Mean, SD, Min, Max / p5, p25, Median, p75, p95) from .bw_stats().
.bw_desc_tables <- function(stats) {
  val <- stats::setNames(stats$Value, stats$Statistic)
  one <- function(k) {
    d <- as.data.frame(as.list(unname(val[k])), stringsAsFactors = FALSE)
    names(d) <- k
    .bw_html_table(d, class = "bw-tbl bw-desc")
  }
  if (length(val) < 10) return(one(names(val)))
  shiny::tagList(one(c("N", "Mean", "SD", "Min", "Max")),
                 one(c("p5", "p25", "Median", "p75", "p95")))
}

#' Build the browser app without running it
#'
#' Returns the browser as a Shiny app object, for example to run it with
#' [shiny::runApp()] in a browser of your choice or to embed it in a larger
#' app. Most people want [browse()] instead.
#'
#' @param df,vars,name,page_length,file See [browse()]; here `vars` is a
#'   character vector of column names.
#' @param on_done A function `function(session, data)` called when Done is
#'   clicked, or `NULL` to stop the app and return the data.
#' @param theme `"auto"` (follow RStudio or Positron), `"light"` or `"dark"`:
#'   the theme to start in; the in-app switch can change it.
#' @return A `shiny.appobj`.
#' @seealso [browse()]
#' @examples
#' app <- browse_app(cohort_example, vars = c("id", "sex", "income"))
#' class(app)
#' if (interactive()) shiny::runApp(app)
#' @export
browse_app <- function(df = NULL, vars = NULL, name = NULL, page_length = 50,
                       on_done = NULL, file = NULL, theme = "light") {
  theme <- match.arg(theme, c("auto", "light", "dark"))
  shiny::shinyApp(.bw_ui(.bw_detect_theme(theme), mode = theme),
                  .bw_server(df, vars, name, page_length, on_done, file, theme))
}

# ---- Theme -------------------------------------------------------------------
# "auto": dark if the IDE uses a dark theme. RStudio reports it through
# rstudioapi::getThemeInfo(); Positron may too (via its rstudioapi shims), and
# otherwise we read the colour theme from Positron's settings.json. Anything
# else gets the light theme. Override with theme = or options(browse.theme =).
.bw_detect_theme <- function(theme = "auto") {
  theme <- match.arg(theme, c("auto", "light", "dark"))
  if (theme != "auto") return(theme)
  info <- tryCatch(
    if (rstudioapi::isAvailable() && rstudioapi::hasFun("getThemeInfo"))
      rstudioapi::getThemeInfo(),
    error = function(e) NULL)
  if (!is.null(info$dark)) return(if (isTRUE(info$dark)) "dark" else "light")
  if (nzchar(Sys.getenv("POSITRON"))) {
    dark <- .bw_positron_dark()
    if (!is.na(dark)) return(if (dark) "dark" else "light")
  }
  "light"
}

# TRUE/FALSE from Positron's workbench.colorTheme setting; NA if unknown.
.bw_positron_dark <- function() {
  dir <- switch(Sys.info()[["sysname"]],
    Darwin  = "~/Library/Application Support/Positron/User",
    Windows = file.path(Sys.getenv("APPDATA"), "Positron", "User"),
    "~/.config/Positron/User")
  f <- file.path(dir, "settings.json")
  if (!file.exists(f)) return(NA)
  txt <- tryCatch(paste(readLines(f, warn = FALSE), collapse = "\n"), error = function(e) "")
  m <- regmatches(txt, regexpr('"workbench\\.colorTheme"\\s*:\\s*"[^"]*"', txt))
  if (!length(m)) return(NA)
  grepl("dark", sub('.*:\\s*"', "", m), ignore.case = TRUE)
}

# ---- Background mode ---------------------------------------------------------
# The app runs in this R session without blocking the console: an httpuv server
# answers the browser, and a `later` loop flushes Shiny's reactive queue every
# 50 ms whenever the console is idle. The data are shared, not copied. While R
# is busy running your code the browser waits, then catches up.
# This uses a few shiny internals (the same ones runApp() uses); if they are
# missing in some future shiny version, browse() falls back to gadget mode.
.bw_state <- new.env(parent = emptyenv())   # df, server, running, gen

# Run expr without moving the user's random-number stream (set.seed results
# must not change because a browser was opened).
.bw_keep_seed <- function(expr) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had) old <- get(".Random.seed", envir = globalenv())
  on.exit(if (had) assign(".Random.seed", old, envir = globalenv())
          else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
            rm(".Random.seed", envir = globalenv()))
  expr
}

.bw_bg_supported <- function() {
  s <- asNamespace("shiny")
  need <- c("createAppHandlers", "HandlerManager", "workerId",
            "timerCallbacks", "flushReact", "flushPendingSessions", ".globals")
  all(vapply(need, exists, logical(1), envir = s, inherits = FALSE)) &&
    requireNamespace("later", quietly = TRUE) &&
    requireNamespace("httpuv", quietly = TRUE)
}

# Like shiny's startApp(), but with a private handler manager, so other Shiny
# apps you run meanwhile neither see nor clear this one.
.bw_start_server <- function(app, port) {
  s <- asNamespace("shiny")
  # Settings runApp() normally makes; DT's server-side data URLs need them.
  if (is.null(s$workerId())) s$workerId("")
  if (is.null(shiny::getShinyOption("appToken")))
    shiny::shinyOptions(appToken = .bw_keep_seed(
      paste(sample(c(letters, 0:9), 16, TRUE), collapse = "")))
  appObj <- shiny::as.shiny.appobj(app)
  h <- s$createAppHandlers(appObj$httpHandler, appObj$serverFuncSource)
  hm <- s$HandlerManager$new()
  hm$addHandler(h$http, "/", tail = TRUE)
  hm$addWSHandler(h$ws, "/", tail = TRUE)
  happ <- hm$createHttpuvApp()
  happ$staticPaths <- c(appObj$staticPaths,
                        list(session = httpuv::excludeStaticPath(),
                             shared = system.file(package = "shiny", "www", "shared")),
                        s$.globals$resourcePaths)
  happ$staticPathOptions <- httpuv::staticPathOptions(html_charset = "utf-8")
  httpuv::startServer("127.0.0.1", port, happ)
}

.bw_port <- function() as.integer(getOption("browse.port", 7799L))

.bw_bg_run <- function(app) {
  browse_close(quiet = TRUE)                 # one background browser at a time
  s <- asNamespace("shiny")
  # A fixed port keeps the browser's remembered pane sizes (stored per
  # address); fall back to a random free port if it is taken.
  port <- .bw_port()
  server <- tryCatch(.bw_start_server(app, port), error = function(e) NULL)
  if (is.null(server)) {
    port <- .bw_keep_seed(httpuv::randomPort())
    server <- .bw_start_server(app, port)
  }
  .bw_state$server <- server
  .bw_state$running <- TRUE
  gen <- .bw_state$gen <- (.bw_state$gen %||% 0) + 1
  tick <- function() {
    if (!isTRUE(.bw_state$running) || !identical(.bw_state$gen, gen)) return(invisible())
    tryCatch({
      s$timerCallbacks$executeElapsed(); s$flushReact(); s$flushPendingSessions()
    }, error = function(e) message("browse: ", conditionMessage(e)))
    later::later(tick, 0.05)
  }
  tick()
  url <- paste0("http://127.0.0.1:", port)
  viewer <- getOption("viewer")              # RStudio / Positron Viewer pane
  if (is.function(viewer)) viewer(url) else utils::browseURL(url)
  invisible(url)
}

#' Close the background browser
#'
#' Closes the browser opened by [browse()] in background mode (the same as
#' clicking Done). The data stay available from [browse_data()].
#'
#' @param quiet If `TRUE`, no message is printed.
#' @return `NULL`, invisibly.
#' @seealso [browse()], [browse_data()]
#' @examples
#' browse_close()
#' @export
browse_close <- function(quiet = FALSE) {
  if (isTRUE(.bw_state$running)) {
    .bw_state$running <- FALSE
    try(httpuv::stopServer(.bw_state$server), silent = TRUE)
    .bw_state$server <- NULL
    if (!quiet) message("browse: closed.")
  } else if (!quiet) message("browse: no background browser open.")
  invisible()
}

#' Get the data open in the browser
#'
#' Returns the data frame currently (or last) shown in the browser, for
#' example a file opened with the Open .dta button or dropped onto the
#' browser in background mode: `df <- browse_data()`. No copy is made, and
#' the data are never modified by the browser.
#'
#' @return A data frame, or `NULL` if nothing has been browsed in this R
#'   session.
#' @seealso [browse()]
#' @examples
#' df <- browse_data()
#' is.null(df)
#' @export
browse_data <- function() invisible(.bw_state$df)

# ---- Main entry point --------------------------------------------------------
#' Browse a data frame
#'
#' Opens an interactive data browser in the Viewer pane (RStudio, Positron)
#' or a web browser, in the spirit of Stata's Browse window. It has:
#'
#' * a data grid showing value labels or raw codes, paged on the server so it
#'   stays fast with millions of rows;
#' * a variable list searchable by name, variable label and value labels
#'   (regular expressions, or natural language: experimental, see below),
#'   with multi-select and buttons to copy the
#'   selected names as `c("x", "y")` or `x, y`;
#' * a details pane with labels, missing values, frequencies or a
#'   histogram with descriptive statistics, and options to set aside negative
#'   missing-value codes (e.g. -9 Refused);
#' * buttons to open a `.dta` file (the picker remembers the last folder) or
#'   reload it, and drag-and-drop of `.dta` files.
#'
#' The data are never modified.
#'
#' @section Options:
#' Defaults can be set with [options()], e.g. in `~/.Rprofile`:
#' * `browse.background` (`TRUE`): see `background`.
#' * `browse.theme`: see `theme`. Without it, the last choice made with the
#'   in-app theme switch is used (saved with the remembered folder).
#' * `browse.percent_base` (`"auto"`): values behind Percent, the histogram
#'   and the statistics: `"auto"` (all but negative missing-type codes),
#'   `"list"` (all but the values in `browse.exclude_values`), `"min"`
#'   (values at or above `browse.percent_min`) or `"all"`.
#' * `browse.exclude_values` (`""`): values for `"list"` ("Excl. values" in
#'   the app), positive or negative, e.g. `"-9:-1, 99, 999"` (`a:b` is a
#'   range of whole numbers). With it, Missing "NA + codes" also counts these
#'   values as missing.
#' * `browse.missing_codes` (`c(-9:-1, -99:-91, -999:-991, -9999:-9991)`):
#'   unlabelled negative values treated as
#'   missing-type codes by `"auto"` and by Missing "NA + codes". Labelled
#'   negative values always are. Unlabelled ones only when all of a
#'   variable's negative values are in this set, so variables with genuine
#'   negative values (e.g. z-scores) keep them.
#' * `browse.percent_min` (`0`), `browse.details_view` (`"auto"`, `"freq"`
#'   or `"hist"`), `browse.missing` (`"na"` or `"codes"`).
#' * `browse.remember_dir` (`TRUE`): remember the folder of the last file
#'   opened, across sessions, in a file under [tools::R_user_dir()].
#' * `browse.port` (`7799`), `browse.max_upload` (bytes; for dropped files).
#' * Natural-language search (experimental): `browse.nl_provider`
#'   (`"openrouter"` or `"ollama"`), `browse.nl_model` (OpenRouter model,
#'   `"qwen/qwen3-embedding-8b"`), `browse.nl_ollama_model`,
#'   `browse.ollama_host` (`"http://localhost:11434"`), `browse.nl_top` (`25`:
#'   how many top-ranked variables count as matches),
#'   `browse.nl_query_prefix` and `browse.nl_doc_prefix` (text put before the
#'   search and before each variable's metadata; by default the prompts
#'   known for the model, e.g. `"search_query: "` for nomic models, else
#'   none). Needs the curl and jsonlite packages; the OpenRouter key is read
#'   from `OPENROUTER_API_KEY` or typed in the app (kept for the R session
#'   only).
#'
#' @section Natural-language search:
#' The search box can also rank variables by meaning (Natural language,
#' experimental), using an embedding model from OpenRouter (with your own API
#' key) or from Ollama on your computer. Variable names, variable labels, value
#' labels and factor levels are sent, never data values. Make sure this is
#' allowed for your data: for CLS data, the CLS Research Data Access Framework
#' allows only metadata from publicly available CLS data dictionaries to be
#' sent to cloud AI services, and any use of AI tools must be declared in your
#' data access application.
#'
#' @param df data frame (or NULL to start empty and load a .dta file).
#' @param vars optional columns to show, tidyselect style: vars = c(age, sex).
#' @param file path to a .dta file to read and browse (instead of `df`).
#' @param name name shown in the title bar (default: the expression or file name).
#' @param page_length rows per page in the grid.
#' @param theme `"auto"` (match the RStudio or Positron theme), `"light"` or
#'   `"dark"`. `NULL` (default) uses `options(browse.theme)`, or else the last
#'   choice made with the Light / Dark / Auto switch in the title bar, or else
#'   `"auto"`. The switch changes the theme while the browser is open.
#' @param background TRUE (default): keep the console free while the browser is
#'   open. FALSE: classic gadget that blocks the console until Done.
#'   Set the default with options(browse.background = FALSE).
#' @return df, invisibly and unmodified. In gadget mode, the data loaded in the
#'   browser (so df <- browse() works); in background mode use browse_data().
#' @seealso [browse_data()], [browse_close()], [browse_app()], [cohort_example]
#' @examples
#' if (interactive()) {
#'   browse(cohort_example)
#'   browse(cohort_example, vars = c(id, sex, income))
#'
#'   # Read a .dta file and browse it; get the data back afterwards
#'   path <- system.file("extdata", "cohort_example.dta", package = "peekr")
#'   browse(file = path)
#'   df <- browse_data()
#'   browse_close()
#' }
#' @export
browse <- function(df = NULL, vars = NULL, file = NULL, name = NULL,
                   page_length = 50,
                   background = getOption("browse.background", TRUE),
                   theme = NULL) {
  .bw_check_packages()
  theme <- .bw_theme_mode(theme)
  if (is.null(name) && !is.null(df))
    name <- paste(deparse(substitute(df)), collapse = "")
  if (!is.null(file)) {
    file <- normalizePath(path.expand(file), mustWork = TRUE)
    message("browse: reading ", basename(file), " ...")
    df <- haven::read_dta(file)
    name <- name %||% basename(file)
  }
  init_vars <- NULL
  if (!is.null(df)) {
    if (!is.data.frame(df)) df <- as.data.frame(df)
    vq <- rlang::enquo(vars)
    if (!rlang::quo_is_null(vq))
      init_vars <- names(tidyselect::eval_select(vq, df))
  }
  .bw_state$df <- df

  if (isTRUE(background) && .bw_bg_supported()) {
    on_done <- function(session, data) {
      session$sendCustomMessage("bw_closed", list())
      later::later(function() browse_close(quiet = TRUE), 0.5)  # let the message go out
    }
    .bw_bg_run(browse_app(df, init_vars, name, page_length, on_done, file, theme))
    message("browse: open in the background - the console is free. ",
            "Done or browse_close() closes it; browse_data() returns its data.")
    return(invisible(df))
  }
  if (isTRUE(background)) message("browse: background mode unavailable; using gadget mode.")
  gadget_app <- browse_app(df, init_vars, name, page_length, file = file, theme = theme)
  run <- function(port) shiny::runGadget(gadget_app, port = port,
    viewer = shiny::paneViewer(minHeight = 600),   # RStudio/Positron Viewer, else browser
    stopOnCancel = FALSE)
  free <- tryCatch({ httpuv::stopServer(httpuv::startServer("127.0.0.1", .bw_port(), list())); TRUE },
                   error = function(e) FALSE)
  res <- run(if (free) .bw_port() else NULL)      # NULL: shiny picks a port
  invisible(res %||% df)
}
