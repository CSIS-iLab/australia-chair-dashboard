# ---- Frozen data: record every download, replay it for a past edition --------
#
# Why: each quarterly edition should be rebuildable later, in a newer design,
# from exactly the data it was built from (statistical agencies revise past
# figures, so downloading again gives different numbers). See '3. Editions.R'
# for freezing an edition and rebuilding it.
#
# How: this file hooks R's download functions (download.file, url(), and the
# curl package that httr, httr2, readabs, readr, jsonlite and WDI use).
#   - Normal runs (record mode, the default once this file is sourced): every
#     response is also saved under "Frozen data/_current/net/", keyed by its
#     URL, and each script's start time is logged in "_current/runs.csv".
#   - Rebuild runs (DASHBOARD_FROZEN = an edition id, e.g. "2026-12-02"): no
#     download is made. Each request is answered from that edition's saved
#     copy in "Frozen data/<id>/net/"; a request with no saved copy stops with
#     an error naming the URL (and is listed in "_misses.csv"). The clock
#     (Sys.time, Sys.Date) is set back to when each script last ran for that
#     edition, so "latest year" logic and file-age checks decide as they did.
#
# '1. Refresh all data.R' sources this file in its first section, so running
# that section before a single script also records it.

if (!exists(".frozen_env", envir = globalenv())) assign(".frozen_env", new.env(), envir = globalenv())
local({
  fe <- get(".frozen_env", envir = globalenv())
  root <- Sys.getenv("DASHBOARD_DIR")
  if (!nzchar(root)) stop("Set DASHBOARD_DIR first (section 1 of '1. Refresh all data.R').")

  frozen_id <- Sys.getenv("DASHBOARD_FROZEN")
  fe$mode <- if (nzchar(frozen_id)) "replay" else "record"
  fe$frozen_root <- Sys.getenv("DASHBOARD_FROZEN_ROOT", file.path(root, "Frozen data"))
  fe$net_dir <- if (fe$mode == "replay") file.path(fe$frozen_root, frozen_id, "net")
                else file.path(fe$frozen_root, "_current", "net")
  fe$runs_file <- if (fe$mode == "replay") file.path(fe$frozen_root, frozen_id, "runs.csv")
                  else file.path(fe$frozen_root, "_current", "runs.csv")
  fe$miss_file <- file.path(root, "_misses.csv")
  if (fe$mode == "replay" && !dir.exists(fe$net_dir))
    stop("Frozen data: no saved downloads for edition ", frozen_id, " (", fe$net_dir, ")")
  dir.create(fe$net_dir, recursive = TRUE, showWarnings = FALSE)
  fe$offset <- 0   # seconds the clock is set back (replay mode)

  # Originals, kept once even if this file is sourced again
  if (is.null(fe$orig)) fe$orig <- list(
    download.file   = utils::download.file,
    url             = base::url,
    fetch_memory    = curl::curl_fetch_memory,
    fetch_disk      = curl::curl_fetch_disk,
    curl_download   = curl::curl_download,
    curl            = curl::curl,
    Sys.time        = base::Sys.time,
    req_perform     = httr2::req_perform
  )
  o <- fe$orig

  # API keys must not be written into the index of saved downloads
  redact <- function(u) gsub("((?:UserID|api_key|apikey|key|token)=)[^&]+", "\\1REDACTED", u, perl = TRUE, ignore.case = TRUE)
  # The key is the URL plus, for httr2 requests, the method (if not GET) and
  # the body: the BLS API is asked for each decade at one URL with different
  # bodies (set by the req_perform hook below while its request runs)
  key_of <- function(u) digest::digest(paste0(u, fe$req_extra %||% ""), algo = "sha1", serialize = FALSE)
  `%||%` <- function(a, b) if (is.null(a)) b else a
  rec_path <- function(u) file.path(fe$net_dir, paste0(key_of(u), ".rds"))

  save_rec <- function(u, kind, bytes, meta = NULL) {
    if (fe$mode != "record") return(invisible())
    p <- rec_path(u)
    # A HEAD request (empty body) must not replace a saved GET of the same URL
    if (!length(bytes) && file.exists(p) && length(readRDS(p)$bytes)) return(invisible())
    saveRDS(list(url = redact(u), kind = kind, bytes = bytes, meta = meta,
                 when = format(o$Sys.time(), "%Y-%m-%d %H:%M:%S")), p, compress = "xz")
    cat(sprintf('"%s","%s","%s",%d,"%s"\n', key_of(u), kind, gsub('"', "'", redact(u)), length(bytes),
                format(o$Sys.time(), "%Y-%m-%d %H:%M:%S")),
        file = file.path(fe$net_dir, "index.csv"), append = TRUE)
  }
  get_rec <- function(u) {
    p <- rec_path(u)
    if (!file.exists(p)) {
      cat(sprintf('"%s","%s"\n', gsub('"', "'", redact(u)), Sys.getenv("DASHBOARD_SCRIPT")),
          file = fe$miss_file, append = TRUE)
      stop("Frozen data: no saved copy of ", redact(u),
           " for edition ", Sys.getenv("DASHBOARD_FROZEN"), ". Nothing is downloaded in a frozen rebuild.", call. = FALSE)
    }
    readRDS(p)
  }
  read_bytes <- function(f) if (file.exists(f)) readBin(f, "raw", file.size(f)) else raw(0)
  is_web <- function(u) is.character(u) && length(u) == 1 && grepl("^(https?|ftp)://", u, ignore.case = TRUE)

  # Answer a URL as a local file connection (for url() and curl::curl())
  as_file_con <- function(u, open, handle = NULL) {
    if (fe$mode == "replay") bytes <- get_rec(u)$bytes
    else {
      res <- if (is.null(handle)) o$fetch_memory(u) else o$fetch_memory(u, handle = handle)
      if (res$status_code >= 400) stop("HTTP error ", res$status_code, " for ", redact(u), call. = FALSE)
      bytes <- res$content
      save_rec(u, "connection", bytes)
    }
    tmp <- tempfile(); writeBin(bytes, tmp)
    file(tmp, open = open)
  }

  hooks <- list(
    utils = list(download.file = function(url, destfile, method, quiet = FALSE, mode = "w",
                                          cacheOK = TRUE, extra = getOption("download.file.extra"),
                                          headers = NULL, ...) {
      if (!is_web(url[1]) || length(url) > 1) return(o$download.file(url, destfile, method, quiet, mode, cacheOK, extra, headers, ...))
      if (fe$mode == "replay") { writeBin(get_rec(url)$bytes, destfile); return(invisible(0L)) }
      st <- o$download.file(url, destfile, method, quiet, mode, cacheOK, extra, headers, ...)
      if (identical(as.integer(st), 0L)) save_rec(url, "download.file", read_bytes(destfile))
      invisible(st)
    }),
    base = list(url = function(description, open = "", blocking = TRUE,
                               encoding = getOption("encoding"), method = getOption("url.method", "default"),
                               headers = NULL) {
      if (!is_web(description)) return(o$url(description, open, blocking, encoding, method, headers))
      as_file_con(description, open)
    }),
    httr2 = list(req_perform = function(req, ...) {
      m <- req$method %||% (if (is.null(req$body)) "GET" else "POST")
      body <- req$body$data
      fe$req_extra <- paste0(if (!identical(toupper(m), "GET")) paste0(" ", toupper(m)),
                             if (!is.null(body)) paste0(" body:", digest::digest(body, algo = "sha1")))
      on.exit(fe$req_extra <- NULL)
      o$req_perform(req, ...)
    }),
    curl = list(
      curl_fetch_memory = function(url, handle = curl::new_handle()) {
        if (fe$mode == "replay") { r <- get_rec(url); m <- r$meta; m$content <- r$bytes; return(m) }
        res <- o$fetch_memory(url, handle = handle)
        save_rec(url, "fetch_memory", res$content, res[setdiff(names(res), "content")])
        res
      },
      curl_fetch_disk = function(url, path, handle = curl::new_handle()) {
        if (fe$mode == "replay") { r <- get_rec(url); writeBin(r$bytes, path); m <- r$meta; m$content <- normalizePath(path); return(m) }
        res <- o$fetch_disk(url, path, handle = handle)
        save_rec(url, "fetch_disk", read_bytes(path), res[setdiff(names(res), "content")])
        res
      },
      curl_download = function(url, destfile, quiet = TRUE, mode = "wb", handle = curl::new_handle()) {
        if (fe$mode == "replay") { writeBin(get_rec(url)$bytes, destfile); return(invisible(destfile)) }
        out <- o$curl_download(url, destfile, quiet = quiet, mode = mode, handle = handle)
        save_rec(url, "curl_download", read_bytes(destfile))
        invisible(out)
      },
      curl = function(url = "https://hb.cran.dev/get", open = "", handle = curl::new_handle()) {
        if (!is_web(url)) return(o$curl(url, open, handle))
        as_file_con(url, open, handle)
      })
  )
  # Replay mode only: the clock reads as it did when the script last ran
  if (fe$mode == "replay") hooks$base$Sys.time <- function() o$Sys.time() - get(".frozen_env", envir = globalenv())$offset

  put <- function(env, name, fn) {
    if (!exists(name, envir = env, inherits = FALSE)) return()
    locked <- bindingIsLocked(name, env)
    if (locked) unlockBinding(name, env)
    assign(name, fn, envir = env)
    if (locked) lockBinding(name, env)
  }
  for (pkg in names(hooks)) for (nm in names(hooks[[pkg]])) {
    put(asNamespace(pkg), nm, hooks[[pkg]][[nm]])
    if (pkg == "base") put(baseenv(), nm, hooks[[pkg]][[nm]])
    pe <- paste0("package:", pkg)
    if (pe %in% search()) put(as.environment(pe), nm, hooks[[pkg]][[nm]])
  }
  message("Frozen data: ", if (fe$mode == "replay") paste0("rebuilding from the frozen ", frozen_id,
          " edition (no downloads)") else "recording downloads for the next frozen edition")
})

# Call at the start of each chart script run (the runner does this). Record
# mode logs when the script ran; replay mode sets the clock back to then.
.frozen_script_start <- function(script) {
  fe <- get(".frozen_env", envir = globalenv())
  Sys.setenv(DASHBOARD_SCRIPT = script)
  if (fe$mode == "record") {
    runs <- if (file.exists(fe$runs_file)) utils::read.csv(fe$runs_file, stringsAsFactors = FALSE)
            else data.frame(script = character(), started = character())
    runs <- rbind(runs[runs$script != script, , drop = FALSE],
                  data.frame(script = script, started = format(fe$orig$Sys.time(), "%Y-%m-%d %H:%M:%S")))
    dir.create(dirname(fe$runs_file), recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(runs, fe$runs_file, row.names = FALSE)
  } else {
    runs <- utils::read.csv(fe$runs_file, stringsAsFactors = FALSE)
    when <- runs$started[runs$script == script]
    if (!length(when)) stop("Frozen data: ", script, " was not run for this edition, so it cannot be rebuilt from it.")
    fe$offset <- as.numeric(difftime(fe$orig$Sys.time(), as.POSIXct(when), units = "secs"))
    message("Frozen data: clock set to ", when, " for ", script)
  }
  invisible()
}
