# peekr (development version)

* The Value labels section in Details lists labels in value order (e.g.
  -9, -8, 1, 2), not in the order they were stored.

* Experimental natural-language variable search: switch the search to
  Natural language, describe what you are looking for and press Enter.
  Variables are ranked by similarity using embeddings from OpenRouter (your
  own API key) or a local Ollama model. Only metadata is sent (names, labels,
  value labels, factor levels), never data values; the app reminds you to
  check this is allowed for your data. Needs the curl and jsonlite packages
  (now in Suggests).
  The app lists OpenRouter's embedding models with their prices (cheapest
  first), and the Ollama models installed (with a Refresh link). The model
  is tried on a test phrase when you confirm, so a wrong model or key shows
  up straight away. Models known to work best with a prompt (Qwen3, nomic,
  e5, EmbeddingGemma, mxbai, BGE, Arctic) get it automatically; other
  models work without one, and `options(browse.nl_query_prefix,
  browse.nl_doc_prefix)` set your own.
  Requests run in the background, so the app stays usable while the
  variables are embedded (the first Ollama request can take a minute while
  the model loads); the variables are embedded as soon as it is set up.
* *Excl. negative codes* and Missing *NA + codes* also cover unlabelled
  negative codes: -1 to -9, -91 to -99, -991 to -999 and -9991 to -9999,
  when those are a variable's only negative values
  (set with `options(browse.missing_codes)`). Before, only labelled negative
  values counted. Variables with other negative values keep them.
* New *Excl. values…* choice under Percent of: type the values to leave
  out, positive or negative (e.g. `-9:-1, 99, 999`), for missing-value codes
  the default doesn't catch. Missing *NA + codes* then counts those values
  as missing. Default with `options(browse.exclude_values)`.
* Open .dta, when the app is in a web browser rather than the RStudio or
  Positron Viewer, uses the system file dialog and brings it to the front
  (on macOS). The app says a dialog is open (it may still be behind the
  window), and the button is disabled until it closes, so extra clicks no
  longer open the dialog again.
* The histogram has better default bins. Whole-number variables with up to
  100 distinct values get one bar per value; wider whole-number ranges get
  bars of an equal whole number of values; other variables get round break
  points.
* Hovering over a histogram bar shows its value (with value label) or range,
  its N and its percent.
* The Light theme button shows a sun (it looked like a settings cog).
* Factors, character and logical variables can be shown as a histogram
  (Hist): one bar per level or value, unless there are more than 50.
* Factors get a Levels section above the frequencies or histogram, so empty
  levels are easy to spot.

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
