
<!-- README.md is generated from README.Rmd. Please edit that file. -->

# peekr

<!-- badges: start -->

[![R-CMD-check](https://github.com/CLS-Data/peekr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/CLS-Data/peekr/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

peekr is an interactive, spreadsheet-style browser for data frames with
value labels, such as survey and cohort data read from `.dta` files with
[haven](https://haven.tidyverse.org). It is inspired by the Browse
window of Stata. It opens in the RStudio or Positron Viewer (or a web
browser) and leaves the console free while you work.

<figure>
<img src="man/figures/browse-light.jpg"
alt="peekr showing the example data: clicking a cell selects its variable and shows its frequencies" />
<figcaption aria-hidden="true">peekr showing the example data: clicking
a cell selects its variable and shows its frequencies</figcaption>
</figure>

- **Data grid** showing value labels or raw codes, paged on the server,
  so it stays fast with a million rows and hundreds of variables.
- **Variable search** across names, variable labels and value labels
  (regular expressions). Click a cell in the grid to jump to its
  variable. Select several variables and copy their names as
  `c("x", "y")` or `x, y`. Experimental: search in plain English, using
  an embedding model from OpenRouter (your own key) or Ollama. Only
  metadata is sent, never data; check your data access conditions allow
  it (see the vignette).
- **Details** for each variable: labels, missing values, frequencies or
  a histogram with descriptive statistics, with percent and cumulative
  percent. Negative missing-value codes (`-9 Refused`,
  `-1 Not applicable`…) can be kept out of percentages and counted as
  missing.
- **Open `.dta` files** with a file picker that remembers the last
  folder, or by dragging a file onto the browser.
- **Light, dark or automatic** theme (following RStudio or Positron),
  switchable in the title bar, and resizable panes.
- **Add-ins** for RStudio and Positron: browse the data frame under the
  cursor with a keyboard shortcut.

The data are never modified.

## Installation

Install the development version from GitHub:

``` r
# install.packages("remotes")
remotes::install_github("CLS-Data/peekr")
```

## Usage

``` r
library(peekr)

browse(cohort_example)                       # a built-in synthetic example
browse(cohort_example, vars = c(id, income)) # start with some columns
browse(file = "survey.dta")                  # read a .dta file and browse it
browse()                                     # empty: open or drop a file

df <- browse_data()                          # the data open in the browser
browse_close()                               # close it (or click Done)
```

See `vignette("peekr")` for a tour, the options and the add-ins.

## Disclaimer

peekr is an independent project. It is not affiliated with, sponsored by
or endorsed by StataCorp LLC. Stata is a registered trademark of
StataCorp LLC.
