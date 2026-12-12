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
  .bw_http_parse(curl::curl_fetch_memory(url, handle = .bw_http_handle(body, headers, timeout)), url)
}

# The same without blocking R: the request runs in the background (polled
# from the `later` event loop that Shiny and the console use), so the app
# stays usable; `done(result)` or `fail(error)` is called when it finishes.
.bw_http_async <- function(url, body = NULL, headers = character(), done, fail, timeout = 300) {
  pool <- curl::new_pool()
  curl::curl_fetch_multi(url, handle = .bw_http_handle(body, headers, timeout), pool = pool,
    done = function(r) {
      res <- tryCatch(.bw_http_parse(r, url), error = function(e) e)
      if (inherits(res, "error")) fail(res) else done(res)
    },
    fail = function(msg) fail(simpleError(msg)))
  poll <- function() {
    st <- tryCatch(curl::multi_run(timeout = 0, poll = TRUE, pool = pool),
                   error = function(e) { fail(e); list(pending = 0) })
    if (st$pending > 0) later::later(poll, 0.05)
  }
  poll()
  invisible()
}

.bw_http_handle <- function(body, headers, timeout) {
  h <- curl::new_handle(timeout = timeout, useragent = "peekr (R package)")
  hdr <- c(headers, if (!is.null(body)) c("Content-Type" = "application/json"))
  if (length(hdr)) curl::handle_setheaders(h, .list = as.list(hdr))
  if (!is.null(body))
    curl::handle_setopt(h, copypostfields = jsonlite::toJSON(body, auto_unbox = TRUE, digits = NA))
  h
}

.bw_http_parse <- function(r, url) {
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

# Model-specific prompts. Many embedding models are trained with a prefix on
# search queries (and some on the documents searched); using it improves the
# ranking. Matched on the model name, first match wins; a model not listed
# gets no prefixes, which still works. `dims` shortens the embeddings (only
# for models trained for that). A new model family is one more row here, and
# options(browse.nl_query_prefix, browse.nl_doc_prefix) override for any model.
.bw_nl_retrieval <- "Represent this sentence for searching relevant passages: "
.bw_nl_profiles <- list(
  list(pattern = "qwen3-embedding", dims = 1024L,
       query = paste0("Instruct: Given a description of what a researcher is looking for, ",
                      "find matching survey variables\nQuery: ")),
  list(pattern = "nomic-embed", query = "search_query: ", doc = "search_document: "),
  list(pattern = "embeddinggemma", query = "task: search result | query: ",
       doc = "title: none | text: "),
  list(pattern = "(^|[/:-])e5[-:]|multilingual-e5", query = "query: ", doc = "passage: "),
  list(pattern = "mxbai-embed-large|snowflake-arctic-embed|bge-(small|base|large)-(en|zh)",
       query = .bw_nl_retrieval)
)
.bw_nl_profile <- function(model) {
  hit <- Find(function(p) grepl(p$pattern, model %||% "", ignore.case = TRUE), .bw_nl_profiles)
  list(query = getOption("browse.nl_query_prefix", hit$query %||% ""),
       doc   = getOption("browse.nl_doc_prefix", hit$doc %||% ""),
       dims  = hit$dims)
}

# One embedding request for the texts `tx`: url, body, headers.
.bw_embed_req <- function(tx, cfg) {
  dims <- .bw_nl_profile(cfg$model)$dims
  body <- c(list(model = cfg$model, input = as.list(tx)), if (!is.null(dims)) list(dimensions = dims))
  if (identical(cfg$provider, "ollama"))
    return(list(url = paste0(.bw_ollama_url(cfg$host), "/api/embed"), body = body))
  if (!nzchar(cfg$key %||% "")) stop("No OpenRouter API key.", call. = FALSE)
  list(url = .bw_openrouter_url, body = body,
       headers = c(Authorization = paste("Bearer", cfg$key), `X-Title` = "peekr"))
}
# Its response as a matrix, one row per text.
.bw_embed_parse <- function(r, n, cfg) {
  if (identical(cfg$provider, "ollama")) e <- r$embeddings
  else {
    d <- r$data
    idx <- vapply(d, function(e) as.integer(e$index %||% NA), 1L)
    if (!anyNA(idx)) d <- d[order(idx)]
    e <- lapply(d, function(z) z$embedding)
  }
  if (length(e) != n) stop("The embedding service returned the wrong number of results.", call. = FALSE)
  do.call(rbind, lapply(e, function(v) as.numeric(unlist(v))))
}
.bw_embed_norm <- function(m, cfg) {
  dims <- .bw_nl_profile(cfg$model)$dims
  if (!is.null(dims) && ncol(m) > dims) m <- m[, seq_len(dims), drop = FALSE]
  m / pmax(sqrt(rowSums(m^2)), 1e-12)
}
.bw_batches <- function(n, batch = 128) split(seq_len(n), ceiling(seq_len(n) / batch))

# Embeddings for `texts` as a matrix with unit-length rows.
.bw_embed <- function(texts, cfg, batch = 128) {
  if (!length(texts)) return(matrix(numeric(), 0, 0))
  m <- do.call(rbind, lapply(.bw_batches(length(texts), batch), function(g) {
    q <- .bw_embed_req(texts[g], cfg)
    .bw_embed_parse(.bw_http(q$url, q$body, q$headers %||% character()), length(g), cfg)
  }))
  .bw_embed_norm(m, cfg)
}

# The same without blocking: batches one after another, then done(matrix).
.bw_embed_async <- function(texts, cfg, done, fail, batch = 128) {
  groups <- .bw_batches(length(texts), batch); parts <- vector("list", length(groups))
  step <- function(i) {
    if (i > length(groups)) return(done(.bw_embed_norm(do.call(rbind, parts), cfg)))
    g <- groups[[i]]
    q <- tryCatch(.bw_embed_req(texts[g], cfg), error = function(e) e)
    if (inherits(q, "error")) return(fail(q))
    .bw_http_async(q$url, q$body, q$headers %||% character(), fail = fail, done = function(r) {
      m <- tryCatch(.bw_embed_parse(r, length(g), cfg), error = function(e) e)
      if (inherits(m, "error")) return(fail(m))
      parts[[i]] <<- m; step(i + 1)
    })
  }
  if (!length(texts)) done(matrix(numeric(), 0, 0)) else step(1)
}

.bw_nl_query <- function(q, model) paste0(.bw_nl_profile(model)$query, q)
# The variable texts as embedded (with the model's document prefix, if any).
.bw_nl_docs <- function(df, model) paste0(.bw_nl_profile(model)$doc, .bw_var_texts(df))

# OpenRouter's embedding models with their price (US$ per million input
# tokens), cheapest first. The list is public (no key needed) and fetched
# once per R session, so new models appear without a peekr update. Free
# models are left out: free tiers can have looser data-use terms.
.bw_openrouter_models <- function() {
  if (!is.null(.bw_state$or_models)) return(.bw_state$or_models)
  r <- .bw_http(sub("/embeddings$", "/embeddings/models", .bw_openrouter_url), timeout = 8)
  d <- r$data %||% list()
  id <- vapply(d, function(m) as.character(m$id %||% NA), "")
  price <- vapply(d, function(m) suppressWarnings(as.numeric(m$pricing$prompt %||% NA)), 1) * 1e6
  keep <- !is.na(id) & !is.na(price) & price > 0 & !grepl(":free$", id)
  out <- data.frame(id = id[keep], price = price[keep], stringsAsFactors = FALSE)
  out <- out[order(out$price, out$id), , drop = FALSE]
  if (!nrow(out)) stop("OpenRouter listed no embedding models.", call. = FALSE)
  .bw_state$or_models <- out
  out
}

# Variable embeddings, cached in memory per provider, model and text, so
# reopening or reloading a dataset only embeds new or changed variables.
.bw_nl_cache <- function() {
  if (is.null(.bw_state$nl_cache)) .bw_state$nl_cache <- new.env(parent = emptyenv())
  .bw_state$nl_cache
}
.bw_var_embeddings <- function(texts, cfg, progress = NULL) {
  cache <- .bw_nl_cache()
  k <- .bw_nl_todo(texts, cfg); key <- k$key; todo <- k$todo
  if (length(todo)) {
    if (is.function(progress)) progress(length(todo))
    m <- .bw_embed(texts[todo], cfg)
    for (i in seq_along(todo)) assign(key[todo[i]], m[i, ], envir = cache)
  }
  do.call(rbind, mget(key, envir = cache))
}

# Variables not yet embedded (cache keys and texts).
.bw_nl_todo <- function(texts, cfg) {
  cache <- .bw_nl_cache()
  key <- paste(cfg$provider, cfg$model, texts, sep = "\u001f")
  todo <- which(!vapply(key, exists, TRUE, envir = cache, inherits = FALSE))
  todo <- todo[!duplicated(key[todo])]
  list(key = key, todo = todo)
}

# Non-blocking .bw_nl_rank(). `query = NULL` only embeds the variables (done
# with NULL), e.g. to load the model and prepare before the first search.
# `progress(n)` is called before n variables are embedded.
.bw_nl_rank_async <- function(df, query, cfg, done, fail, progress = NULL) {
  texts <- .bw_nl_docs(df, cfg$model); cache <- .bw_nl_cache()
  k <- .bw_nl_todo(texts, cfg)
  ranked <- function() {
    if (is.null(query)) return(done(NULL))
    vm <- do.call(rbind, mget(k$key, envir = cache))
    .bw_embed_async(.bw_nl_query(query, cfg$model), cfg, fail = fail, done = function(qm) {
      if (ncol(qm) != ncol(vm)) return(fail(simpleError("Query and variable embeddings differ in size.")))
      done(sort(stats::setNames(drop(vm %*% qm[1, ]), names(df)), decreasing = TRUE))
    })
  }
  if (!length(k$todo)) return(ranked())
  if (is.function(progress)) progress(length(k$todo))
  .bw_embed_async(texts[k$todo], cfg, fail = fail, done = function(m) {
    for (i in seq_along(k$todo)) assign(k$key[k$todo[i]], m[i, ], envir = cache)
    ranked()
  })
}

# Similarity of each variable to the query, named by variable, best first.
.bw_nl_rank <- function(df, query, cfg, progress = NULL) {
  texts <- .bw_nl_docs(df, cfg$model)
  vm <- .bw_var_embeddings(texts, cfg, progress)
  qv <- .bw_embed(.bw_nl_query(query, cfg$model), cfg)[1, ]
  if (length(qv) != ncol(vm)) stop("Query and variable embeddings differ in size.", call. = FALSE)
  s <- stats::setNames(drop(vm %*% qv), names(df))
  sort(s, decreasing = TRUE)
}
