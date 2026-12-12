# Add-ins: listed in inst/rstudio/addins.dcf, so they appear in RStudio's
# Addins menu and in Positron's command palette ("R: Run RStudio Addin").
# Bind them to a keyboard shortcut in either IDE (see README.md).

# The selected text in the editor, or else the R name under the cursor.
.bw_editor_target <- function() {
  ctx <- tryCatch(rstudioapi::getSourceEditorContext(), error = function(e) NULL)
  if (is.null(ctx) || !length(ctx$selection)) return("")
  sel <- ctx$selection[[1]]
  if (nzchar(trimws(sel$text))) return(trimws(sel$text))
  # Nothing selected: take the identifier around the cursor
  row <- sel$range$start[["row"]]; col <- sel$range$start[["column"]]
  line <- if (row >= 1 && row <= length(ctx$contents)) ctx$contents[[row]] else ""
  m <- gregexpr("[A-Za-z.][A-Za-z0-9._]*", line)[[1]]
  if (m[1] == -1) return("")
  ends <- m + attr(m, "match.length")
  hit <- which(m <= col & ends >= col)
  if (length(hit)) substring(line, m[hit[1]], ends[hit[1]] - 1) else ""
}

#' Add-in: browse the selected data frame
#'
#' Browses the data frame named (or produced by the expression) selected in
#' the editor, or the object name under the cursor. With nothing usable
#' selected, opens an empty browser where you can load a .dta file.
#' In RStudio, run it from the Addins menu or bind it to a keyboard shortcut
#' (Tools > Modify Keyboard Shortcuts). In Positron, use the command palette
#' ("R: Run RStudio Addin") or a key binding (see the package README).
#' @return Called for its side effect: opens the browser.
#' @seealso [browse()]
#' @examples
#' if (interactive()) browse_addin()
#' @export
browse_addin <- function() {
  target <- .bw_editor_target()
  if (!nzchar(target)) return(invisible(browse()))
  obj <- tryCatch(eval(parse(text = target), envir = globalenv()),
                  error = function(e) e)
  if (inherits(obj, "error") || !is.data.frame(obj)) {
    message("browse: '", target, "' is not a data frame; opening an empty browser.")
    return(invisible(browse()))
  }
  invisible(browse(obj, name = target))
}

#' Add-in: pick a .dta file and browse it
#'
#' Opens the native file picker; the chosen file is read with
#' [haven::read_dta()] and browsed. Get the data afterwards with
#' [browse_data()].
#' @return Called for its side effect: opens the browser.
#' @seealso [browse()]
#' @examples
#' if (interactive()) browse_file_addin()
#' @export
browse_file_addin <- function() {
  path <- .bw_pick_file()
  if (is.null(path) || !nzchar(path)) return(invisible())
  res <- tryCatch(browse(file = path), error = function(e) {
    message("browse: could not read ", basename(path), ": ", conditionMessage(e))
  })
  invisible(res)
}
