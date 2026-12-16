# ---- Quarterly editions: keep each quarter's dashboard so people can go back --
#
# Each "edition" is the dashboard as it stood between two release dates. The
# release dates live in editions/release_dates.csv: one row per edition, set
# to the ABS national accounts (5206.0) release dates. To change when editions
# roll over, edit that file (add, move or delete dates; the label column is
# what readers see in the Edition menu). Nothing else needs changing.
#
# How it works
#   - '2. Australia Chair Tool.qmd' stamps the rendered dashboard with the
#     edition it belongs to (the latest release date on or before the day it
#     is rendered).
#   - '1. Refresh all data.R' calls archive_previous_edition() before it
#     refreshes anything. If the published dashboard belongs to an earlier
#     edition than today's, a copy of it is filed in editions/ (e.g.
#     editions/2026-09-02.html, with its trade charts in editions/2026-09-02/)
#     and listed in editions/editions.json.
#   - The Edition menu in the dashboard's top bar reads editions.json, so
#     older editions (and the dashboard itself) always see the full list. The
#     menu shows only when the list has at least one edition.
#   - At the same moment, the data the edition was built from is frozen in
#     "Frozen data/<id>/" so it can be rebuilt later in a newer design (see
#     "Frozen data" at the end of this file).
#   - '4. Render and publish.R' copies editions/ into docs/ with the dashboard.
#
# Size: each edition is a full copy of the dashboard (about 80 MB). GitHub
# Pages sites are limited to 1 GB, so about ten editions fit alongside the
# live dashboard. Older ones can be moved elsewhere later (delete the file and
# its line in editions.json).

EDITIONS_DIR  <- file.path(Sys.getenv("DASHBOARD_DIR"), "editions")
RELEASE_FILE  <- file.path(EDITIONS_DIR, "release_dates.csv")
MANIFEST_FILE <- file.path(EDITIONS_DIR, "editions.json")
LIVE_HTML     <- file.path(Sys.getenv("DASHBOARD_DIR"), "2. Australia Chair Tool.html")

# The edition a given day falls in: the latest release date on or before it.
edition_for <- function(day = Sys.Date()) {
  rel <- utils::read.csv(RELEASE_FILE, stringsAsFactors = FALSE)
  rel$release_date <- as.Date(rel$release_date)
  rel <- rel[order(rel$release_date), ]
  i <- max(c(0, which(rel$release_date <= as.Date(day))))
  if (i == 0) {
    # Before the first date in the file: use the first row's label
    return(list(id = format(rel$release_date[1]), label = rel$label[1], data_to = rel$data_to[1]))
  }
  list(id = format(rel$release_date[i]), label = rel$label[i], data_to = rel$data_to[i])
}

# The stamp the .qmd writes into the dashboard's Overview header ("September
# 2026 edition"); its data- attributes are read by the Edition menu.
edition_stamp <- function(ed = edition_for()) {
  sprintf('<span id="csis-edition" data-id="%s" data-label="%s" data-data-to="%s" data-archived="false">%s edition</span>',
          ed$id, ed$label, ed$data_to, ed$label)
}

read_manifest <- function() {
  if (!file.exists(MANIFEST_FILE)) return(list())
  jsonlite::fromJSON(MANIFEST_FILE, simplifyDataFrame = FALSE)
}

write_manifest <- function(m) {
  m <- m[order(vapply(m, `[[`, "", "id"), decreasing = TRUE)]
  writeLines(jsonlite::toJSON(m, auto_unbox = TRUE, pretty = TRUE), MANIFEST_FILE)
}

# Files the published dashboard as an edition if a new release date has passed
# since it was rendered. Safe to run any number of times.
archive_previous_edition <- function(today = Sys.Date()) {
  dir.create(EDITIONS_DIR, showWarnings = FALSE)
  if (!file.exists(LIVE_HTML)) return(invisible(NULL))
  html <- readChar(LIVE_HTML, file.size(LIVE_HTML), useBytes = TRUE)
  stamp <- regmatches(html, regexpr('<span id="csis-edition"[^>]*>', html, useBytes = TRUE))
  if (!length(stamp)) {
    message("Editions: the dashboard has no edition stamp yet (rendered before editions were set up); nothing to file.")
    return(invisible(NULL))
  }
  live_id <- sub('.*data-id="([^"]+)".*', "\\1", stamp)
  now_id  <- edition_for(today)$id
  if (live_id >= now_id) {
    message("Editions: the dashboard is already the ", live_id, " edition; nothing to file.")
    return(invisible(NULL))
  }
  # Freeze the data this edition was built from, before anything new is downloaded
  tryCatch(freeze_edition_data(live_id),
           error = function(e) warning("Frozen data: could not freeze the ", live_id, " edition: ",
                                       conditionMessage(e), call. = FALSE, immediate. = TRUE))
  dest <- file.path(EDITIONS_DIR, paste0(live_id, ".html"))
  if (!file.exists(dest)) {
    archived <- sub('data-archived="false"', 'data-archived="true"', stamp, fixed = TRUE)
    html <- gsub(stamp, archived, html, fixed = TRUE, useBytes = TRUE)
    # The Trade in Goods and Trade in Services charts are not embedded in the
    # HTML: each <img> names its file in data-png="Trade/...". Those files are
    # redrawn by the next refresh, so the edition keeps its own copies in
    # editions/<id>/Trade/ and its HTML points there.
    pngs <- unique(sub('data-png="', "", regmatches(html, gregexpr('data-png="Trade/[^"]+', html, useBytes = TRUE))[[1]], fixed = TRUE))
    if (length(pngs)) {
      root <- Sys.getenv("DASHBOARD_DIR")
      # Prefer the copies GitHub Pages serves (docs/), which match the published dashboard
      src <- ifelse(file.exists(file.path(root, "docs", pngs)), file.path(root, "docs", pngs), file.path(root, pngs))
      dir.create(file.path(EDITIONS_DIR, live_id, "Trade"), recursive = TRUE, showWarnings = FALSE)
      ok <- file.copy(src, file.path(EDITIONS_DIR, live_id, pngs), overwrite = FALSE, copy.date = TRUE)
      if (any(!file.exists(src))) warning("Editions: ", sum(!file.exists(src)), " trade chart(s) not found for the ", live_id, " edition")
      html <- gsub('data-png="Trade/', paste0('data-png="', live_id, '/Trade/'), html, fixed = TRUE, useBytes = TRUE)
    }
    # Past Editions links point into editions/; the edition itself lives there
    html <- gsub('href="editions/', 'href="', html, fixed = TRUE, useBytes = TRUE)
    writeChar(html, dest, eos = NULL, useBytes = TRUE)
    message("Editions: filed the ", live_id, " edition as editions/", basename(dest),
            if (length(pngs)) paste0(" (with ", length(pngs), " trade charts in editions/", live_id, "/Trade/)"))
  }
  m <- read_manifest()
  if (!live_id %in% vapply(m, `[[`, "", "id")) {
    ed <- edition_for(as.Date(live_id))
    m[[length(m) + 1]] <- list(id = live_id, label = ed$label, data_to = ed$data_to,
                               file = basename(dest))
    write_manifest(m)
  }
  invisible(dest)
}


# ---- Frozen data: each edition keeps the data it was built from ---------------
# (Dec 2026) Statistical agencies revise past figures, so data downloaded
# again later gives different numbers. To keep each edition rebuildable, in a
# newer design, from exactly the data it used:
#   - '0. Frozen data.R' records every download the chart scripts make (in
#     "Frozen data/_current/") during normal refreshes.
#   - When a new quarter starts, archive_previous_edition() calls
#     freeze_edition_data() before anything is downloaded: the chart folders'
#     input files and the recorded downloads are copied to "Frozen data/<id>/"
#     with a manifest (file, size, modified time, sha256, code commit).
#   - rebuild_edition("<id>", scripts) copies the current code and that
#     frozen data into a separate folder and runs the scripts there with
#     DASHBOARD_FROZEN set: nothing is downloaded, and every request is
#     answered from the frozen copy (a missing one stops with its URL).
#     Render that folder to get the edition in today's design.
#   - Data that changes within a quarter is frozen too, before each refresh,
#     as a later snapshot of the same edition: see "Data updates within an
#     edition" below.
# "Frozen data/" is not in git (about 0.5 GB an edition). Back it up with the
# rest of the project folder (e.g. to OneDrive or a shared drive).

FROZEN_ROOT    <- file.path(Sys.getenv("DASHBOARD_DIR"), "Frozen data")
FROZEN_FOLDERS <- c("Overview", "Economy", "Data centres", "Tech", "Energy", "Trade", "Migration",
                    "Patents", "Investment", "Critical minerals", "Minerals")
# Chart outputs, which a rebuild redraws, are not frozen
FROZEN_SKIP    <- "(\\.png$|_hover\\.json$|\\.pdf$|(^|/)\\.DS_Store$|(^|/)~\\$)"
# Very large source files that the scripts only read through a small extract
# kept next to them (E-3 rows from the DOL workbooks, U.S. rows from the Home
# Affairs workbooks), plus the IP RAPID patent files (about 13 GB; the Patents
# script is not part of the quarterly refresh). These are frozen as empty
# files with the same name, so the scripts see them and use the extract.
FROZEN_STUBS   <- paste0("^(Migration/data-raw/dol/.*\\.xlsx|Migration/data-raw/dol\\.zip|",
                         "Migration/data-raw/home_affairs/.*\\.xlsx|Patents/iprapid/.*|Patents/output/.*\\.(csv|rds))$")

# API keys and other credentials: never copied into a frozen edition
FROZEN_SECRETS <- "(api[_-]?key|apikey|token|secret|credential|password)[^/]*\\.(txt|json|env)$|^\\.Renviron$"

frozen_files <- function(root = Sys.getenv("DASHBOARD_DIR")) {
  f <- unlist(lapply(FROZEN_FOLDERS, function(d)
    if (dir.exists(file.path(root, d))) file.path(d, list.files(file.path(root, d), recursive = TRUE, all.files = TRUE))))
  f[!grepl(FROZEN_SKIP, f)]
}

# The API keys in use: from the key files and the environment (never printed)
frozen_key_values <- function(root, key_files = character()) {
  k <- c(vapply(file.path(root, key_files), function(f)
           tryCatch(trimws(readLines(f, n = 1, warn = FALSE)), error = function(e) ""), ""),
         Sys.getenv(c("BEA_API_KEY", "CENSUS_API_KEY", "OPENALEX_KEY")))
  unique(k[nchar(k) >= 8 & k != "REDACTED"])
}

# Replace each key with REDACTED in every text file under dir (binary files,
# such as xlsx and zip, are skipped); returns the files changed, relative to dir
scrub_frozen_keys <- function(dir, keys) {
  if (!length(keys)) return(character())
  fs <- list.files(dir, recursive = TRUE, all.files = TRUE)
  changed <- character()
  for (f in fs) {
    p <- file.path(dir, f); n <- file.size(p)
    if (!n || n > 2e8) next
    b <- readBin(p, "raw", n)
    if (any(b[seq_len(min(n, 8000))] == as.raw(0))) next
    t <- rawToChar(b); t0 <- t
    for (k in keys) t <- gsub(k, "REDACTED", t, fixed = TRUE, useBytes = TRUE)
    if (!identical(t, t0)) {
      mt <- file.mtime(p); writeBin(charToRaw(t), p); Sys.setFileTime(p, mt)
      changed <- c(changed, f)
    }
  }
  changed
}

# ---- Data updates within an edition (Dec 2026). New data can come into the
# dashboard between release dates (e.g. the ABS financial-year trade tables of
# 16 December 2026). A refresh overwrites the chart folders' input files, so
# the data from before the update is frozen first, as a later snapshot of the
# same edition. Snapshots are never overwritten:
#   "Frozen data/2026-12-02/"             the edition's first snapshot
#   "Frozen data/2026-12-02_2026-12-16/"  the data as it stood on 16 December,
#                                         frozen because it had changed since
#                                         the snapshot before
#   - '1. Refresh all data.R' calls freeze_data_update() right after
#     archive_previous_edition(), before anything is downloaded. It freezes
#     only if the input files or recorded downloads differ from the
#     edition's latest snapshot, and stops the refresh if it cannot freeze.
#   - Before refreshing a single chart script by hand, run
#     freeze_data_update("what is about to change") in the same way.
#   - At the next release date, archive_previous_edition() freezes the
#     edition once more, so its last snapshot is the data it ended with.
#   - list_frozen() lists every snapshot with its date, note and code
#     commit; frozen_versions("2026-12-02") lists one edition's snapshots,
#     oldest first. rebuild_edition() takes any snapshot's name. A later
#     snapshot also carries the earlier one's recorded downloads (newer
#     recordings of the same address replace older ones), so each snapshot
#     rebuilds on its own.

# The edition of the dashboard as published (its stamp), else today's edition
live_edition_id <- function() {
  if (file.exists(LIVE_HTML)) {
    html  <- readChar(LIVE_HTML, file.size(LIVE_HTML), useBytes = TRUE)
    stamp <- regmatches(html, regexpr('<span id="csis-edition"[^>]*>', html, useBytes = TRUE))
    if (length(stamp)) return(sub('.*data-id="([^"]+)".*', "\\1", stamp))
  }
  edition_for()$id
}

# An edition's frozen snapshots, oldest first
frozen_versions <- function(id) {
  d <- list.dirs(FROZEN_ROOT, full.names = FALSE, recursive = FALSE)
  sort(d[(d == id | startsWith(d, paste0(id, "_"))) & !grepl("\\.partial$", d)])
}

# Every snapshot in "Frozen data/", with the date, note and code commit from its README
list_frozen <- function() {
  d <- list.dirs(FROZEN_ROOT, full.names = FALSE, recursive = FALSE)
  d <- sort(d[!d %in% "_current" & !grepl("\\.partial$", d)])
  field <- function(x, key) { v <- sub(paste0("^", key, ":\\s*"), "", grep(paste0("^", key, ":"), x, value = TRUE)); if (length(v)) v[1] else "" }
  out <- do.call(rbind, lapply(d, function(v) {
    rd <- file.path(FROZEN_ROOT, v, "README.txt")
    x  <- if (file.exists(rd)) readLines(rd, warn = FALSE) else character()
    data.frame(snapshot = v, frozen = field(x, "frozen"), commit = substr(field(x, "code commit"), 1, 8),
               MB = round(sum(file.size(list.files(file.path(FROZEN_ROOT, v), recursive = TRUE, full.names = TRUE))) / 1e6),
               note = field(x, "note"), stringsAsFactors = FALSE)
  }))
  print(out, right = FALSE, row.names = FALSE)
  invisible(out)
}

# TRUE if the chart folders' input files, or the downloads recorded since the
# last freeze, differ from a frozen snapshot. Files with the same size and
# modified time are taken as unchanged; the others are compared by sha256.
frozen_data_changed <- function(snapshot, root = Sys.getenv("DASHBOARD_DIR")) {
  man_file <- file.path(snapshot, "manifest.csv")
  if (!file.exists(man_file)) return(TRUE)
  man   <- utils::read.csv(man_file, stringsAsFactors = FALSE)
  files <- frozen_files(root)
  if (!setequal(files, man$file)) return(TRUE)
  man   <- man[match(files, man$file), ]
  info  <- file.info(file.path(root, files))
  plain <- man$frozen_as == "copy"
  differ <- plain & (info$size != man$size | format(info$mtime, "%Y-%m-%d %H:%M:%S") != man$modified)
  for (i in which(differ))
    if (!identical(digest::digest(file = file.path(root, files[i]), algo = "sha256"), man$sha256[i])) return(TRUE)
  new_net <- list.files(file.path(FROZEN_ROOT, "_current", "net"), "\\.rds$")
  any(!new_net %in% list.files(file.path(snapshot, "net"), "\\.rds$"))
}

# Freeze the published edition's data now, if it has changed since its latest
# snapshot (see "Data updates within an edition" above)
freeze_data_update <- function(note = "", root = Sys.getenv("DASHBOARD_DIR")) {
  freeze_edition_data(live_edition_id(), root = root, note = note)
}

freeze_edition_data <- function(id, root = Sys.getenv("DASHBOARD_DIR"), note = "") {
  dest <- file.path(FROZEN_ROOT, id)
  prev <- frozen_versions(id)
  last <- if (length(prev)) file.path(FROZEN_ROOT, prev[length(prev)]) else NULL
  if (!is.null(last)) {
    if (!frozen_data_changed(last, root)) {
      message("Frozen data: the ", id, " edition's data is unchanged since ", basename(last), "; nothing to freeze.")
      return(invisible(last))
    }
    dest <- file.path(FROZEN_ROOT, paste0(id, "_", format(Sys.Date())))
    if (dir.exists(dest)) dest <- paste0(dest, format(Sys.time(), "-%H%M%S"))
    message("Frozen data: the ", id, " edition's data has changed since ", basename(last),
            "; freezing it as ", basename(dest), " ...")
  } else message("Frozen data: freezing the data of the ", id, " edition ...")
  files <- frozen_files(root)
  # Placeholders only where the scripts have what they need without the file
  extract <- ifelse(grepl("^Migration/data-raw/dol/.*\\.xlsx$", files),
                    file.path("Migration/data-raw/dol_e3", sub("\\.xlsx$", "_e3.csv", basename(files))),
             ifelse(grepl("^Migration/data-raw/home_affairs/.*\\.xlsx$", files), sub("\\.xlsx$", "_us.csv", files), NA))
  stub  <- grepl(FROZEN_STUBS, files) & (is.na(extract) | file.exists(file.path(root, extract)))
  # API key files are never copied: they are frozen as a file reading REDACTED
  # (a rebuild needs no key; see '0. Frozen data.R')
  secret <- grepl(FROZEN_SECRETS, basename(files), ignore.case = TRUE)
  stub <- stub & !secret
  tmp <- paste0(dest, ".partial")
  unlink(tmp, recursive = TRUE)
  for (d in unique(dirname(files))) dir.create(file.path(tmp, "files", d), recursive = TRUE, showWarnings = FALSE)
  cp <- !stub & !secret
  ok <- file.copy(file.path(root, files[cp]), file.path(tmp, "files", files[cp]), copy.date = TRUE)
  if (!all(ok)) stop("Frozen data: could not copy ", sum(!ok), " files, e.g. ", files[cp][!ok][1])
  for (f in files[secret]) writeLines("REDACTED", file.path(tmp, "files", f))
  # Downloaded files can repeat the key they were asked with (the BEA's JSON
  # does): blank every key in the copies
  keys <- frozen_key_values(root, files[secret])
  blanked <- files %in% scrub_frozen_keys(file.path(tmp, "files"), keys)
  for (f in files[stub]) {
    file.create(file.path(tmp, "files", f))
    Sys.setFileTime(file.path(tmp, "files", f), file.mtime(file.path(root, f)))
  }
  # Recorded downloads and script run times since the last freeze
  # (a later snapshot of an edition starts from the one before, so it is
  # complete on its own; newer recordings replace older ones of the same address)
  cur <- file.path(FROZEN_ROOT, "_current")
  # net/index.csv has no header: one row per recording, keyed by its first
  # field; the newest row for each key is kept
  index <- character()
  net_from <- c(if (!is.null(last)) file.path(last, "net"), file.path(cur, "net"))
  for (nd in net_from[dir.exists(net_from)]) {
    dir.create(file.path(tmp, "net"), showWarnings = FALSE)
    nf <- list.files(nd, full.names = TRUE)
    nf <- nf[basename(nf) != "index.csv"]
    if (!all(file.copy(nf, file.path(tmp, "net"), overwrite = TRUE, copy.date = TRUE)))
      stop("Frozen data: could not copy the recorded downloads in ", nd)
    if (file.exists(file.path(nd, "index.csv"))) index <- c(index, readLines(file.path(nd, "index.csv"), warn = FALSE))
  }
  if (length(index)) {
    key <- sub(",.*", "", index)
    writeLines(index[!duplicated(key, fromLast = TRUE)], file.path(tmp, "net", "index.csv"))
  }
  # runs.csv: one row per script, its latest run (a rebuild sets its clock from it)
  runs_from <- c(if (!is.null(last)) file.path(last, "runs.csv"), file.path(cur, "runs.csv"))
  runs <- do.call(rbind, lapply(runs_from[file.exists(runs_from)], utils::read.csv, stringsAsFactors = FALSE))
  if (!is.null(runs) && nrow(runs)) {
    runs <- runs[order(as.POSIXct(runs$started)), ]
    utils::write.csv(runs[!duplicated(runs$script, fromLast = TRUE), ], file.path(tmp, "runs.csv"), row.names = FALSE)
  }
  info <- file.info(file.path(root, files))
  man <- data.frame(file = files, frozen_as = ifelse(secret, "REDACTED (API key)", ifelse(stub, "empty placeholder",
                                       ifelse(blanked, "copy, API key blanked", "copy"))),
                    size = info$size, modified = format(info$mtime, "%Y-%m-%d %H:%M:%S"),
                    sha256 = ifelse(stub | secret, NA, unname(vapply(file.path(tmp, "files", files),
                      function(p) if (file.size(p)) digest::digest(file = p, algo = "sha256") else "", ""))))
  utils::write.csv(man, file.path(tmp, "manifest.csv"), row.names = FALSE)
  commit <- tryCatch(system2("git", c("-C", shQuote(root), "rev-parse", "HEAD"), stdout = TRUE), error = function(e) NA)
  writeLines(c(paste("edition:", id),
               if (!is.null(last)) paste("snapshot:", basename(dest), "(a later snapshot; the one before is", paste0(basename(last), ")")),
               paste("frozen:", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
               paste("code commit:", commit), if (nzchar(note)) paste("note:", note)),
             file.path(tmp, "README.txt"))
  file.rename(tmp, dest)
  # Start recording afresh for the next edition
  unlink(file.path(cur, "net"), recursive = TRUE)
  unlink(file.path(cur, "runs.csv"))
  size <- sum(file.size(list.files(dest, recursive = TRUE, full.names = TRUE)))
  message("Frozen data: froze ", length(files), " files (", sum(stub), " as placeholders) and ",
          length(list.files(file.path(dest, "net"), "\\.rds$")), " recorded downloads in ",
          dest, " (", round(size / 1e6), " MB)")
  invisible(dest)
}

# Rebuild charts for a frozen edition in a separate folder (the dashboard
# folder itself is not touched). Uses the current code unless commit is given.
# id: an edition ("2026-12-02", its first snapshot) or any later snapshot
# ("2026-12-02_2026-12-16"); list_frozen() shows them all.
rebuild_edition <- function(id, scripts, build_dir = file.path(tempdir(), paste0("rebuild-", id)),
                            commit = NULL, root = Sys.getenv("DASHBOARD_DIR")) {
  src <- file.path(FROZEN_ROOT, id)
  if (!dir.exists(src)) stop("Frozen data: no frozen data for the ", id, " edition in ", FROZEN_ROOT,
                             ". Snapshots: ", paste(frozen_versions(sub("_.*", "", id)), collapse = ", "))
  unlink(build_dir, recursive = TRUE); dir.create(build_dir, recursive = TRUE)
  if (is.null(commit)) {                      # the code as it is now
    code <- system2("git", c("-C", shQuote(root), "ls-files"), stdout = TRUE)
    code <- code[!grepl("^(docs|editions)/", code)]
    for (d in unique(dirname(code))) dir.create(file.path(build_dir, d), recursive = TRUE, showWarnings = FALSE)
    invisible(file.copy(file.path(root, code), file.path(build_dir, code), copy.date = TRUE))
  } else {
    system2("git", c("-C", shQuote(root), "archive", commit, "|", "tar", "-x", "-C", shQuote(build_dir)))
  }
  files <- list.files(file.path(src, "files"), recursive = TRUE, all.files = TRUE)
  for (d in unique(dirname(files))) dir.create(file.path(build_dir, d), recursive = TRUE, showWarnings = FALSE)
  invisible(file.copy(file.path(src, "files", files), file.path(build_dir, files), overwrite = TRUE, copy.date = TRUE))
  args <- c(shQuote(file.path(root, "3. Editions run.R")), vapply(scripts, shQuote, ""))
  env  <- c(paste0("DASHBOARD_DIR=", shQuote(build_dir)), paste0("DASHBOARD_FROZEN=", shQuote(id)),
            paste0("DASHBOARD_FROZEN_ROOT=", shQuote(FROZEN_ROOT)),
            # no API keys: a frozen rebuild downloads nothing, so it needs none
            "BEA_API_KEY=''", "CENSUS_API_KEY=''", "OPENALEX_KEY=''")
  status <- system2(file.path(R.home("bin"), "Rscript"), args, env = env)
  message("Frozen data: rebuilt in ", build_dir, if (status != 0) " (with errors; see above)")
  invisible(build_dir)
}
