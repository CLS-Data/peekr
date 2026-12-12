# peekr 0.1.0

* First public release.
* `browse()` opens an interactive browser for labelled data frames and `.dta`
  files: a paged data grid with value labels; variable search across names,
  labels and value labels; multi-select with copying of names; and a details
  pane with frequencies, histograms and descriptive statistics.
* Negative missing-value codes can be kept out of percentages and counted as
  missing. haven's tagged and user-defined missing values are always
  treated as missing.
* `.dta` files can be opened from a picker that remembers the last folder, or
  by drag-and-drop.
* Background mode keeps the console free; `browse_data()` and
  `browse_close()` manage the open browser.
* Clicking a grid cell selects its variable.
* Frequency tables include a cumulative percent.
* A Light / Dark / Auto theme switch; Auto follows RStudio or Positron.
* RStudio add-ins: "Browse data" and "Browse .dta file".
