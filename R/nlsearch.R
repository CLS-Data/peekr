# ---- Natural-language variable search (experimental) --------------------------
# Variables are ranked by the cosine similarity between an embedding of the
# query and an embedding of each variable's metadata. Embeddings come from
# OpenRouter (the user's own key) or a local Ollama server.
#
# Only metadata is ever sent: variable names, variable labels, value labels
# and factor levels -- never data values (character columns contribute their
# name and label only). Embeddings are kept in memory for the R session; the
# API key, if pasted in the app, too. Nothing is written to disk.
#
# Needs the suggested packages curl and jsonlite.

.bw_nl_pkgs <- c("curl", "jsonlite")
.bw_nl_missing <- function() .bw_nl_pkgs[!vapply(.bw_nl_pkgs, requireNamespace, TRUE, quietly = TRUE)]

.bw_openrouter_url <- "https://openrouter.ai/api/v1/embeddings"
.bw_nl_default_model <- function(provider) {
  if (identical(provider, "ollama")) getOption("browse.nl_ollama_model", "")
  else getOption("browse.nl_model", "qwen/qwen3-embedding-8b")
}
.bw_ollama_host <- function() sub("/+$", "", getOption("browse.ollama_host",
  Sys.getenv("OLLAMA_HOST", "http://localhost:11434")))
.bw_ollama_url <- function(host) {
  if (!grepl("^https?://", host)) host <- paste0("http://", host)
  sub("/+$", "", host)
}
# Ollama is only "local" (allowed for non-public metadata) on this machine.
.bw_is_local_host <- function(host)
  grepl("^(https?://)?(localhost|127\\.[0-9.]+|\\[::1\\]|0\\.0\\.0\\.0)(:[0-9]+)?/?$", host)

# The text embedded for each variable: metadata only.
.bw_var_texts <- function(df, max_chars = 1500) {
  vapply(names(df), function(v) {
    x <- df[[v]]
    lab <- .bw_var_label(x)
    vl <- if (haven::is.labelled(x)) labelled::val_labels(x) else NULL
    # value labels, leaving out negative missing-value codes (-9 Refused ...),
    # which are the same on every variable and only add noise
    vals <- if (length(vl)) names(vl)[!(is.numeric(vl) & !is.na(vl) & unclass(vl) < 0)]
            else if (is.factor(x)) levels(x) else character()
    s <- v
    if (nzchar(lab)) s <- paste0(s, ": ", lab)
    if (length(vals)) s <- paste0(s, ". Values: ", paste(vals, collapse = "; "))
    substr(s, 1, max_chars)
  }, "", USE.NAMES = FALSE)
}

# One JSON request (POST with a body, else GET). Kept separate so tests can
# replace it. Errors carry the server's message.
.bw_http <- function(url, body = NULL, headers = character(), timeout = 120) {
  h <- curl::new_handle(timeout = timeout, useragent = "peekr (R package)")
  hdr <- c(headers, if (!is.null(body)) c("Content-Type" = "application/json"))
  if (length(hdr)) curl::handle_setheaders(h, .list = as.list(hdr))
  if (!is.null(body))
    curl::handle_setopt(h, copypostfields = jsonlite::toJSON(body, auto_unbox = TRUE, digits = NA))
  r <- curl::curl_fetch_memory(url, handle = h)
  txt <- rawToChar(r$content); Encoding(txt) <- "UTF-8"
  out <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
  if (r$status_code >= 400 || is.null(out)) {
    msg <- out$error$message %||% out$error %||% substr(txt, 1, 200)
    stop(sprintf("HTTP %d from %s: %s", r$status_code, sub("^(https?://[^/]+).*", "\\1", url),
                 if (is.character(msg)) msg else "request failed"), call. = FALSE)
  }
  out
}

# Embedding models installed in Ollama (those reporting the "embedding"
# capability, or with "embed" in the name).
.bw_ollama_models <- function(host = .bw_ollama_host()) {
  r <- .bw_http(paste0(.bw_ollama_url(host), "/api/tags"), timeout = 5)
  ms <- r$models %||% list()
  keep <- vapply(ms, function(m) "embedding" %in% unlist(m$capabilities) ||
                   grepl("embed", m$name, ignore.case = TRUE), TRUE)
  vapply(ms[keep], function(m) m$name, "")
}

# Qwen3 embeddings: retrieval queries work better with an instruction, and
# they can be shortened to 1024 dimensions (much less memory, same ranking
# quality for this use).
.bw_is_qwen3 <- function(model) grepl("qwen3-embedding", model, ignore.case = TRUE)

# Embeddings for `texts` as a matrix with unit-length rows.
.bw_embed <- function(texts, cfg, batch = 128) {
  if (!length(texts)) return(matrix(numeric(), 0, 0))
  dims <- if (.bw_is_qwen3(cfg$model)) 1024L else NULL
  one <- function(tx) {
    if (identical(cfg$provider, "ollama")) {
      r <- .bw_http(paste0(.bw_ollama_url(cfg$host), "/api/embed"),
                    c(list(model = cfg$model, input = as.list(tx)), if (!is.null(dims)) list(dimensions = dims)))
      e <- r$embeddings
    } else {
      if (!nzchar(cfg$key %||% "")) stop("No OpenRouter API key.", call. = FALSE)
      r <- .bw_http(.bw_openrouter_url,
                    c(list(model = cfg$model, input = as.list(tx)), if (!is.null(dims)) list(dimensions = dims)),
                    c(Authorization = paste("Bearer", cfg$key), `X-Title` = "peekr"))
      d <- r$data
      idx <- vapply(d, function(e) as.integer(e$index %||% NA), 1L)
      if (!anyNA(idx)) d <- d[order(idx)]
      e <- lapply(d, function(z) z$embedding)
    }
    if (length(e) != length(tx)) stop("The embedding service returned the wrong number of results.", call. = FALSE)
    do.call(rbind, lapply(e, function(v) as.numeric(unlist(v))))
  }
  groups <- split(seq_along(texts), ceiling(seq_along(texts) / batch))
  m <- do.call(rbind, lapply(groups, function(g) one(texts[g])))
  if (!is.null(dims) && ncol(m) > dims) m <- m[, seq_len(dims), drop = FALSE]
  m / pmax(sqrt(rowSums(m^2)), 1e-12)
}

.bw_nl_query <- function(q, model) {
  if (!.bw_is_qwen3(model)) return(q)
  paste0("Instruct: Given a description of what a researcher is looking for, ",
         "find matching survey variables\nQuery: ", q)
}

# Variable embeddings, cached in memory per provider, model and text, so
# reopening or reloading a dataset only embeds new or changed variables.
.bw_nl_cache <- function() {
  if (is.null(.bw_state$nl_cache)) .bw_state$nl_cache <- new.env(parent = emptyenv())
  .bw_state$nl_cache
}
.bw_var_embeddings <- function(texts, cfg, progress = NULL) {
  cache <- .bw_nl_cache()
  key <- paste(cfg$provider, cfg$model, texts, sep = "\u001f")
  todo <- which(!vapply(key, exists, TRUE, envir = cache, inherits = FALSE))
  todo <- todo[!duplicated(key[todo])]
  if (length(todo)) {
    if (is.function(progress)) progress(length(todo))
    m <- .bw_embed(texts[todo], cfg)
    for (i in seq_along(todo)) assign(key[todo[i]], m[i, ], envir = cache)
  }
  do.call(rbind, mget(key, envir = cache))
}

# Similarity of each variable to the query, named by variable, best first.
.bw_nl_rank <- function(df, query, cfg, progress = NULL) {
  texts <- .bw_var_texts(df)
  vm <- .bw_var_embeddings(texts, cfg, progress)
  qv <- .bw_embed(.bw_nl_query(query, cfg$model), cfg)[1, ]
  if (length(qv) != ncol(vm)) stop("Query and variable embeddings differ in size.", call. = FALSE)
  s <- stats::setNames(drop(vm %*% qv), names(df))
  sort(s, decreasing = TRUE)
}
