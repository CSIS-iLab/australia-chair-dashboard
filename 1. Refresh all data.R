# ---- 1. Folder path: the only line to change on a new computer ---------------
# Every other script reads the folder from here. To run one script on its
# own, run this section first (select it and press Ctrl+Enter).

# (A rebuild of a frozen edition sets DASHBOARD_DIR itself; see '3. Editions.R')
DASHBOARD_DIR <- if (nzchar(Sys.getenv("DASHBOARD_DIR"))) Sys.getenv("DASHBOARD_DIR") else Filter(dir.exists, c(
  "C:/Users/Angelina/Documents/CSIS/Dashboard",   # Windows PC
  "/Users/angelina/Documents/CSIS/Dashboard"      # MacBook Air
))[1]
if (is.na(DASHBOARD_DIR)) DASHBOARD_DIR <- "(not found)"

if (!dir.exists(DASHBOARD_DIR))
  stop("DASHBOARD_DIR doesn't exist: ", DASHBOARD_DIR,
       "\nEdit the path in section 1 of this script.")

# Stored as an environment variable so it survives scripts that begin with
# rm(list = ls()).
Sys.setenv(DASHBOARD_DIR = normalizePath(DASHBOARD_DIR, winslash = "/"))

# Record every download, so this quarter's data can be frozen with its
# edition (see '0. Frozen data.R' and '3. Editions.R')
source(file.path(Sys.getenv("DASHBOARD_DIR"), "0. Frozen data.R"))


# ---- 2. Scripts to run, in order ---------------------------------------------
# Put # in front of a line to skip that script.

.scripts <- c(
  "1a. Overview.R",            # front page charts
  "1b. Economy.R",
  "1c. Data centres.R",
  "1d. Tech.R",
  "1e. Energy.R",
  "1f. Trade.R",
  "1g. Migration.R",
#  "1h. Patents.R",             # the slowest: downloads a ~1.3 GB zip from IP RAPID
                               # (reused for 30 days). Put # in front to skip it.
  "1i. Investment.R",
  "1j. Critical minerals.R",    # USGS world shares; reused once downloaded
  "1l. Quarterly.R"             # quarterly trade, GDP growth, terms of trade and
                                # BEA direct investment (needs Investment/raw/bea_api_key.txt)
)


# ---- 3. Run everything (no need to edit below this line) ---------------------
# Each script starts from the dashboard folder. If one fails, the rest still
# run. Names start with "." so rm(list = ls()) inside a script can't delete them.

# Before anything changes, file the published dashboard as an edition if a
# new ABS national accounts release date has passed since it was made
# (see '3. Editions.R'; the dates are in editions/release_dates.csv).
source(file.path(Sys.getenv("DASHBOARD_DIR"), "3. Editions.R"))
archive_previous_edition()

# Then keep the data as it stands now, if it has changed since the edition's
# latest frozen snapshot (a data update within a quarter), so it can still be
# rebuilt after this refresh overwrites it. If it can't be kept, nothing is
# refreshed. Before refreshing one chart script on its own, run
# freeze_data_update("what is about to change") the same way.
tryCatch(freeze_data_update("Taken automatically before a refresh"),
         error = function(e) stop("Frozen data: could not keep a copy of the current data, so nothing was refreshed: ",
                                  conditionMessage(e), call. = FALSE))

.log <- NULL
for (.s in .scripts) {
  setwd(Sys.getenv("DASHBOARD_DIR"))
  message("\n==== ", .s, " ====")
  .t0  <- Sys.time()
  # Scripts that use showtext set its dpi to match their own ggsave() dpi.
  # Switch it off before each script so that setting can't carry over and
  # blow up (or shrink) the text in the next script's charts.
  if ("showtext" %in% loadedNamespaces()) showtext::showtext_auto(FALSE)
  .frozen_script_start(.s)
  .res <- tryCatch({
    source(file.path(Sys.getenv("DASHBOARD_DIR"), .s))
    "OK"
  }, error = function(e) paste("FAILED:", conditionMessage(e)))
  .log <- rbind(.log, data.frame(
    script  = .s,
    result  = .res,
    minutes = round(as.numeric(difftime(Sys.time(), .t0, units = "mins")), 1)
  ))
}

setwd(Sys.getenv("DASHBOARD_DIR"))
message("\n==== Summary ====")
print(.log, right = FALSE)
message("\nNext step: open '2. Australia Chair Tool.qmd' and click Render.")
