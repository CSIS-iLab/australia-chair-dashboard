# Runs chart scripts in the folder named by DASHBOARD_DIR, for
# rebuild_edition() in '3. Editions.R':
#   Rscript "3. Editions run.R" "1b. Economy.R" "1f. Trade.R" ...
# With DASHBOARD_FROZEN set to an edition id, nothing is downloaded: every
# request is answered from that edition's frozen data. Without it, downloads
# are recorded as in a normal refresh.
if (!nzchar(Sys.getenv("DASHBOARD_DIR"))) stop("Set DASHBOARD_DIR to the folder to run in.")
source(file.path(Sys.getenv("DASHBOARD_DIR"), "0. Frozen data.R"))
.log <- NULL
for (.s in commandArgs(trailingOnly = TRUE)) {
  setwd(Sys.getenv("DASHBOARD_DIR"))
  message("\n==== ", .s, " ====")
  if ("showtext" %in% loadedNamespaces()) showtext::showtext_auto(FALSE)
  .frozen_script_start(.s)
  .res <- tryCatch({ source(file.path(Sys.getenv("DASHBOARD_DIR"), .s)); "OK" },
                   error = function(e) paste("FAILED:", conditionMessage(e)))
  message("RESULT ", .s, ": ", .res)
  .log <- rbind(.log, data.frame(script = .s, result = .res))
}
setwd(Sys.getenv("DASHBOARD_DIR"))
print(.log, right = FALSE)
if (file.exists("_misses.csv")) {
  m <- unique(readLines("_misses.csv"))
  message("\nFrozen data: ", length(m), " request(s) had no saved copy (listed in _misses.csv):\n",
          paste(head(m, 20), collapse = "\n"))
}
