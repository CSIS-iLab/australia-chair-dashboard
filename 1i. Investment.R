rm(list = ls())
# The dashboard folder is set once, in section 1 of '1. Refresh all data.R'.
# To run this script on its own, run that section first.
if (Sys.getenv("DASHBOARD_DIR") == "")
  stop("Dashboard folder not set. Run section 1 of '1. Refresh all data.R' first.")
setwd(file.path(Sys.getenv("DASHBOARD_DIR"), "Investment"))
source(file.path(Sys.getenv("DASHBOARD_DIR"), "0. Exchange rates.R"))   # A$/US$ toggle
source(file.path(Sys.getenv("DASHBOARD_DIR"), "0. Takeaways.R"))       # line under each chart
# ==============================================================================
# Foreign investment.R  -  two-way investment between Australia and its partners
#
# Source: ABS, International Investment Position, Australia: Supplementary
#         Statistics. Table 2 (foreign investment in Australia, level) and
#         Table 5 (Australian investment abroad, level), $ million.
#
# One click: downloads the latest Tables-all.zip from the ABS, extracts the two
# tables, finds the total level of investment for the latest year and draws
# Investment/iip_levels_latest.png for the dashboard. No files are prepared by hand.
#
# The ABS publishes this once a year (early May, for the previous calendar
# year). The script looks for the newest release itself, so it does not need
# editing when the 2026 tables come out.
# ==============================================================================

library(httr2)
library(readxl)
library(dplyr)
library(ggplot2)
source(file.path(Sys.getenv("DASHBOARD_DIR"), "0. Chart data.R"))   # <chart>_data.csv beside each chart
library(scales)

DASHBOARD_DIR <- Sys.getenv("DASHBOARD_DIR")
RAW_DIR <- file.path(DASHBOARD_DIR, "Investment", "raw")   # downloads (not for GitHub)
OUT_DIR <- file.path(DASHBOARD_DIR, "Investment")
dir.create(RAW_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

IIP_BASE <- paste0("https://www.abs.gov.au/statistics/economy/international-trade/",
                   "international-investment-position-australia-supplementary-statistics")
MAX_AGE_DAYS  <- 30       # re-check the ABS for a new release after this many days
FORCE_REFRESH <- FALSE    # TRUE = download again now

# Partners shown on the chart: display name = pattern matching the ABS row label
PARTNERS <- c(
  "United States"  = "^United States of America|^United States$",
  "United Kingdom" = "^United Kingdom",
  "Japan"          = "^Japan",
  "New Zealand"    = "^New Zealand",
  "Canada"         = "^Canada",
  "Hong Kong"      = "^Hong Kong",
  "China"          = "^China \\(excl|^China$"
)
TOTAL_PATTERN <- "^Total all countries"


# ------------------------------------------------------------------------------
# 1. Download the latest Tables-all.zip
# ------------------------------------------------------------------------------
# Release folders are named by reference year (.../2025/Tables-all.zip). The
# newest one that exists is used, checking this year and the three before it.

zip_file <- file.path(RAW_DIR, "iip_tables_all.zip")

is_fresh <- function(path) {
  !FORCE_REFRESH && file.exists(path) &&
    difftime(Sys.time(), file.mtime(path), units = "days") < MAX_AGE_DAYS
}
is_real_zip <- function(path) {
  file.exists(path) && file.size(path) > 1e5 &&
    identical(readBin(path, "raw", 2), charToRaw("PK"))
}

find_latest_zip <- function() {
  this_year <- as.integer(format(Sys.Date(), "%Y"))
  for (y in this_year:(this_year - 3)) {
    url  <- sprintf("%s/%d/Tables-all.zip", IIP_BASE, y)
    resp <- request(url) |>
      req_method("HEAD") |>
      req_error(is_error = function(r) FALSE) |>
      req_perform()
    if (resp_status(resp) == 200) return(url)
  }
  stop("No Tables-all.zip found for the last four reference years under\n", IIP_BASE)
}

if (is_fresh(zip_file) && is_real_zip(zip_file)) {
  message("IIP: using copy from ", format(file.mtime(zip_file), "%d %b %Y"))
} else {
  ok <- tryCatch({
    url <- find_latest_zip()
    message("IIP: downloading ", url)
    tmp <- paste0(zip_file, ".part")
    request(url) |> req_timeout(600) |> req_retry(max_tries = 3) |> req_perform(path = tmp)
    if (!is_real_zip(tmp)) { unlink(tmp); stop("download was not a zip file") }
    unlink(zip_file)
    file.rename(tmp, zip_file)
  }, error = function(e) { message("IIP download failed: ", conditionMessage(e)); FALSE })
  
  if (isFALSE(ok)) {
    if (is_real_zip(zip_file)) {
      warning("Could not download from the ABS. Using the existing copy from ",
              format(file.mtime(zip_file), "%d %b %Y"), ".", call. = FALSE)
    } else {
      stop("Could not download from the ABS and there is no local copy.", call. = FALSE)
    }
  }
}

# Extract Tables 2 and 5 (files 5352002_YYYY.xlsx and 5352005_YYYY.xlsx)
inside   <- unzip(zip_file, list = TRUE)$Name
pick     <- function(prefix) {
  hit <- inside[grepl(paste0("^", prefix, "_.*\\.xlsx$"), basename(inside))]
  if (!length(hit)) stop(prefix, " not found in the zip. It contains: ",
                         paste(basename(inside), collapse = ", "))
  hit[1]
}
tab_files <- c(foreign = pick("5352002"), abroad = pick("5352005"),
               ind_foreign = pick("53520015"), ind_abroad = pick("53520017"))
unzip(zip_file, files = tab_files, exdir = RAW_DIR, junkpaths = TRUE)
tab_paths <- file.path(RAW_DIR, basename(tab_files))
names(tab_paths) <- names(tab_files)


# ------------------------------------------------------------------------------
# 2. Read the total level of investment by partner
# ------------------------------------------------------------------------------
# Rather than relying on fixed rows and columns, which the ABS changes from
# time to time, the reader:
#   * finds the row of years above the data and takes the latest year;
#   * among that year's columns, takes the one where "Total all countries" is
#     largest. Total investment is always at least as big as any one type
#     (direct, portfolio...), so this is the "Total" column;
#   * reads each partner's value from the same column and block of rows.
# The sheet, column and total it used are printed, so they can be checked
# against the ABS release page.

cell_num <- function(x) suppressWarnings(as.numeric(gsub("[,$ ]", "", x)))

cell_year <- function(x) {
  x  <- trimws(as.character(x)); x[is.na(x)] <- ""
  yr <- rep(NA_integer_, length(x))
  n  <- suppressWarnings(as.numeric(x))
  plain <- !is.na(n) & n >= 1900 & n <= 2100 & n == round(n)
  yr[plain] <- as.integer(n[plain])
  ser <- !is.na(n) & is.na(yr) & n > 20000 & n < 80000            # Excel date
  yr[ser] <- as.integer(format(as.Date(n[ser], origin = "1899-12-30"), "%Y"))
  txt <- is.na(n) & nchar(x) <= 14 & grepl("(19|20)\\d{2}", x)    # "Dec-2025", "2025 ($m)"
  yr[txt] <- as.integer(regmatches(x[txt], regexpr("(19|20)\\d{2}", x[txt])))
  yr
}

fill_forward <- function(v) {
  for (i in seq_along(v)[-1]) if (is.na(v[i])) v[i] <- v[i - 1]
  v
}

# First text (non-number) cell in each row = the row's label
row_labels <- function(g) {
  apply(g, 1, function(r) {
    r <- trimws(r)
    r <- r[!is.na(r) & r != "" & is.na(cell_num(r))]
    if (length(r)) r[1] else NA_character_
  })
}

extract_level <- function(path) {
  best <- NULL
  for (sh in excel_sheets(path)) {
    g <- as.matrix(suppressMessages(read_excel(path, sheet = sh, col_names = FALSE,
                                               col_types = "text", .name_repair = "minimal")))
    if (nrow(g) < 5 || ncol(g) < 2) next
    labs     <- row_labels(g)
    tot_rows <- which(grepl(TOTAL_PATTERN, labs, ignore.case = TRUE))
    if (!length(tot_rows)) next
    
    # Year header: the row above the data with the most year-like cells
    zone   <- g[seq_len(max(1, min(tot_rows) - 1)), , drop = FALSE]
    yr_mat <- matrix(cell_year(as.vector(zone)), nrow = nrow(zone))
    counts <- rowSums(!is.na(yr_mat))
    if (max(counts) < 2) next
    yrs    <- fill_forward(yr_mat[which.max(counts), ])   # handles merged year cells
    latest <- max(yrs, na.rm = TRUE)
    
    # Compared by size, ignoring sign: the ABS records investment abroad
    # (assets) as negative numbers
    for (tr in tot_rows) for (cc in which(yrs == latest)) {
      v <- abs(cell_num(g[tr, cc]))
      if (!is.na(v) && (is.null(best) || v > best$total))
        best <- list(sheet = sh, row = tr, col = cc, total = v, year = latest,
                     grid = g, labs = labs, tot_rows = tot_rows)
    }
  }
  if (is.null(best))
    stop(basename(path), ": could not find a 'Total all countries' row with a year header.")
  
  # Partner rows: the block of rows belonging to the chosen total. If total
  # rows sit above their countries, the block runs down to the next total;
  # if they sit below, it runs up to the previous one.
  n    <- nrow(best$grid)
  nxt  <- c(best$tot_rows[best$tot_rows > best$row], n + 1)[1]
  prv  <- c(rev(best$tot_rows[best$tot_rows < best$row]), 0)[1]
  find <- function(rows) vapply(PARTNERS, function(p) {
    hit <- rows[!is.na(best$labs[rows]) & grepl(p, best$labs[rows], perl = TRUE)]
    if (length(hit)) hit[1] else NA_integer_
  }, integer(1))
  
  is_partner    <- Reduce(`|`, lapply(PARTNERS, function(p)
    !is.na(best$labs) & grepl(p, best$labs, perl = TRUE)))
  totals_on_top <- min(best$tot_rows) < min(c(which(is_partner), n + 1))
  
  block <- if (totals_on_top) {
    if (nxt - 1 > best$row) (best$row + 1):(nxt - 1) else integer(0)
  } else {
    if (best$row - 1 > prv) (prv + 1):(best$row - 1) else integer(0)
  }
  hits <- find(block)
  if (anyNA(hits))
    warning(basename(path), ": partners not found: ",
            paste(names(PARTNERS)[is.na(hits)], collapse = ", "), call. = FALSE)
  
  message(sprintf("%s: sheet '%s', column %d, %d total = $%sm",
                  basename(path), best$sheet, best$col, best$year,
                  format(round(best$total), big.mark = ",")))
  
  data.frame(
    partner = names(PARTNERS),
    year    = best$year,
    value_m = vapply(hits, function(r) if (is.na(r)) NA_real_ else
      abs(cell_num(best$grid[r, best$col])), numeric(1)),
    total_m = best$total
  )
}

foreign <- extract_level(tab_paths[["foreign"]])
abroad  <- extract_level(tab_paths[["abroad"]])

stopifnot("Tables 2 and 5 report different latest years" =
            unique(foreign$year) == unique(abroad$year))
YEAR <- unique(foreign$year)

if (anyNA(c(foreign$value_m, abroad$value_m)))
  warning("Some partner values are missing; their bars will not be drawn.", call. = FALSE)

iip <- bind_rows(
  foreign |> mutate(direction = "Foreign investment in Australia"),
  abroad  |> mutate(direction = "Australian investment abroad")
) |>
  mutate(value_bn = value_m / 1000,
         # Positions are stocks at 31 December, so US$ uses the rate on that date.
         usd_per_aud  = fx_on(as.Date(paste0(year, "-12-31"))),
         value_bn_usd = value_bn * usd_per_aud)

write.csv(iip, file.path(OUT_DIR, "iip_levels_latest.csv"), row.names = FALSE)


# ------------------------------------------------------------------------------
# 3. Chart
# ------------------------------------------------------------------------------
# Paired bars from zero for each partner, ordered by Australian investment
# abroad (largest at the top). Within each pair, investment abroad sits on top.

csis_navy <- "#00205B"; csis_teal <- "#0098A8"; csis_grey <- "#565A5C"; csis_red <- "#D2232A"

font_family <- tryCatch({
  sysfonts::font_add_google("Source Sans 3", "source_sans")
  showtext::showtext_auto()
  showtext::showtext_opts(dpi = 200)
  "source_sans"
}, error = function(e) "sans")          # offline: fall back to the default font

# ggplot draws the first factor level at the bottom, so sort ascending
partner_order <- iip |>
  filter(direction == "Australian investment abroad") |>
  arrange(value_bn) |>
  pull(partner)

# Drawn twice, in A$ and US$ (at the exchange rate on 31 December).
make_iip <- function(cur) {
plot_dat <- iip |>
  mutate(
    value_bn  = if (cur == "USD") value_bn_usd else value_bn,
    partner   = factor(partner, levels = partner_order),
    # second level is drawn on top within each pair
    direction = factor(direction, levels = c("Foreign investment in Australia",
                                             "Australian investment abroad")),
    # bar labels: billions, or trillions (one decimal) from 1,000bn
    label     = ifelse(value_bn >= 1000,
                       sprintf("%s%.1ftn", cur_sym[[cur]], value_bn / 1000),
                       sprintf("%s%sbn", cur_sym[[cur]], trimws(format(round(value_bn), big.mark = ","))))
  )

x_max <- max(plot_dat$value_bn, na.rm = TRUE) * 1.2    # headroom for value labels

ggplot(plot_dat, aes(x = value_bn, y = partner, fill = direction)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75, na.rm = TRUE) +
  # value at the end of each bar (also in the hover pop-ups)
  geom_text(aes(label = label), position = position_dodge(width = 0.8), hjust = -0.12,
            size = 3.1, colour = csis_grey, family = font_family, na.rm = TRUE) +
  # Australian investment in navy, foreign investment in Australia in red
  # (Foreign Investment page rule: Australia as investor navy, U.S. or foreign investor red)
  scale_fill_manual(values = c("Australian investment abroad"    = csis_navy,
                               "Foreign investment in Australia" = csis_red),
                    breaks = c("Australian investment abroad",
                               "Foreign investment in Australia")) +
  scale_x_continuous(labels = dollar_format(prefix = cur_sym[[cur]], suffix = "bn", big.mark = ","),
                     limits = c(0, x_max),
                     expand = expansion(mult = c(0, 0))) +
  labs(
    title    = sprintf("Two-way investment between Australia and selected major partners, %d", YEAR),
    subtitle = sprintf("Level of investment, %s billion, at 31 December %d", cur_sym[[cur]], YEAR),
    caption  = paste("Source: ABS, International Investment Position, Australia.",
                     if (cur == "USD") "
Converted to US$ at the RBA exchange rate on 31 December." else ""),
    x = NULL, y = NULL, fill = NULL
  ) +
  theme_minimal(base_size = 12, base_family = font_family) +
  theme(
    plot.title         = element_text(face = "bold", colour = csis_navy, size = rel(1.2)),
    plot.subtitle      = element_text(colour = csis_grey, margin = margin(b = 8)),
    plot.caption       = element_text(colour = csis_grey, hjust = 0, size = rel(0.75)),
    plot.title.position   = "plot",
    plot.caption.position = "plot",
    legend.position    = "top",
    legend.justification = "left",
    panel.grid.major.y = element_blank(),
    axis.line.y        = element_line(colour = csis_grey, linewidth = 0.4),
    panel.grid.minor   = element_blank(),
    axis.text          = element_text(colour = csis_grey),
    plot.margin        = margin(10, 25, 10, 10)    # room for the last axis label
  )
}

save_both(make_iip, file.path(OUT_DIR, "iip_levels_latest.png"),
          function(p, f) ggsave(f, p, width = 9, height = 5.5, dpi = 200, bg = "white"))



# ------------------------------------------------------------------------------
# 3b. U.S. over time (Dec 2026): the "Over Time" view of Positions: By Partner
# ------------------------------------------------------------------------------
# The same Tables 2 and 5 carry every year the ABS publishes (from 2001), one
# column per year. Each country's first row is its total (all types of
# investment); the United States row is read for every year.
read_us_series <- function(path) {
  g <- as.matrix(suppressMessages(read_excel(path, sheet = 2, col_names = FALSE,
                                             col_types = "text", .name_repair = "minimal")))
  yr_row <- which.max(rowSums(!is.na(matrix(cell_year(as.vector(g)), nrow = nrow(g)))))
  yrs <- cell_year(g[yr_row, ])
  r <- which(grepl(PARTNERS[["United States"]], trimws(g[, 1]), perl = TRUE))[1]
  stopifnot("United States row not found" = !is.na(r))
  cols <- which(!is.na(yrs))
  data.frame(year = yrs[cols], value_bn = abs(cell_num(g[r, cols])) / 1000) |>
    filter(!is.na(value_bn))
}
us_ts <- bind_rows(
  read_us_series(tab_paths[["abroad"]])  |> mutate(direction = "Australian investment in the U.S."),
  read_us_series(tab_paths[["foreign"]]) |> mutate(direction = "U.S. investment in Australia")
) |>
  mutate(usd_per_aud = fx_on(as.Date(paste0(year, "-12-31"))),
         direction = factor(direction, levels = c("Australian investment in the U.S.", "U.S. investment in Australia")))
stopifnot("U.S. series do not end in the chart's year" = max(us_ts$year) == YEAR)
write.csv(us_ts, file.path(OUT_DIR, "iip_us_over_time.csv"), row.names = FALSE)
US_FROM <- min(us_ts$year)

make_iip_us_ts <- function(cur) {
  d <- us_ts |> mutate(value_bn = if (cur == "USD") value_bn * usd_per_aud else value_bn)
  last <- d |> filter(year == max(year)) |> mutate(label = bar_label_ts(value_bn, cur))
  ggplot(d, aes(year, value_bn, colour = direction)) +
    geom_line(linewidth = 1.1) +
    geom_point(data = last, size = 2.4) +
    geom_text(data = last, aes(label = label), hjust = -0.15, size = 3.3,
              family = font_family, show.legend = FALSE) +
    scale_colour_manual(values = c("Australian investment in the U.S." = csis_navy,
                                   "U.S. investment in Australia"      = csis_red)) +
    scale_y_continuous(labels = dollar_format(prefix = cur_sym[[cur]], suffix = "bn", big.mark = ","),
                       limits = c(0, NA), expand = expansion(mult = c(0, 0.06))) +
    scale_x_continuous(breaks = seq(2000, 2030, 5), expand = expansion(mult = c(0.02, 0.14))) +
    labs(
      title    = "Two-way investment between Australia and the U.S.",
      subtitle = sprintf("At 31 December each year, %s billion, %d\u2013%d", cur_sym[[cur]], US_FROM, YEAR),
      caption  = paste("Source: ABS, International Investment Position, Australia:",
                       "Supplementary Statistics, Tables 2 and 5. All types of investment.",
                       if (cur == "USD") "\nConverted to US$ at the RBA exchange rate on 31 December." else ""),
      x = NULL, y = NULL, colour = NULL
    ) +
    theme_minimal(base_size = 12, base_family = font_family) +
    theme(
      plot.title         = element_text(face = "bold", colour = csis_navy, size = rel(1.2)),
      plot.subtitle      = element_text(colour = csis_grey, margin = margin(b = 8)),
      plot.caption       = element_text(colour = csis_grey, hjust = 0, size = rel(0.75)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      legend.position    = "top",
      legend.justification = "left",
      panel.grid.minor   = element_blank(),
      panel.grid.major.x = element_blank(),
      axis.text          = element_text(colour = csis_grey),
      plot.margin        = margin(10, 25, 10, 10)
    )
}
bar_label_ts <- function(v, cur) ifelse(v >= 1000, sprintf("%s%.1ftn", cur_sym[[cur]], v / 1000),
                                        sprintf("%s%sbn", cur_sym[[cur]], trimws(format(round(v), big.mark = ","))))
save_both(make_iip_us_ts, file.path(OUT_DIR, "iip_us_over_time.png"),
          function(p, f) ggsave(f, p, width = 9, height = 5.5, dpi = 200, bg = "white"))

# ------------------------------------------------------------------------------
# 3c. Investment in the U.S. by investing country (Dec 2026), U.S. data
# ------------------------------------------------------------------------------
# Investment held in the U.S. = direct + portfolio, by investing country:
#   Direct:    U.S. BEA, foreign direct investment position in the U.S. on a
#              historical-cost basis, by country of the foreign parent, at 31
#              December (BEA API, MNE dataset, series 22). Needs the BEA key
#              (Investment/raw/bea_api_key.txt, as in '1l. Quarterly.R').
#   Portfolio: U.S. Treasury / Federal Reserve Board, TIC annual survey of
#              foreign holdings of U.S. securities (equity and debt), at 30
#              June (shlhistdat.html, every survey year on one page).
# Two charts on the Foreign Investment page, group "Investment in the U.S.":
#   us_investment_growth_{total,direct,portfolio}.png  growth since 2015
#     (2015 = 100), Australia against the five largest investors, in US$ (one
#     version; an index does not change with the A$/US$ toggle)
#   au_investment_in_us_by_type.png (+ _usd)  Australia's direct and
#     portfolio investment in the U.S., stacked
# Financial centers are left out of the comparison: holdings there mostly
# belong to investors elsewhere. Without a BEA key, or if either download
# fails, the section is skipped and the dashboard keeps the last charts made.
GROWTH_BASE <- 2015
FIN_CENTERS <- c("Cayman Islands", "Luxembourg", "Ireland", "Switzerland", "Belgium", "Bermuda",
                 "British Virgin Islands", "Bahamas", "Guernsey", "Jersey", "Netherlands",
                 "Hong Kong", "Singapore")

us_in_ok <- tryCatch({
  key <- Sys.getenv("BEA_API_KEY")
  kf  <- file.path(RAW_DIR, "bea_api_key.txt")
  if (!nzchar(key) && file.exists(kf)) key <- trimws(readLines(kf, warn = FALSE)[1])
  if (!nzchar(key)) stop("no BEA API key")

  # Direct investment position by country (US$ million)
  bea_file <- file.path(RAW_DIR, "bea_fdius_position_by_country.json")
  if (FORCE_REFRESH || !file.exists(bea_file) ||
      difftime(Sys.time(), file.mtime(bea_file), units = "days") > MAX_AGE_DAYS)
    utils::download.file(paste0("https://apps.bea.gov/api/data?UserID=", key,
                                "&method=GetData&DataSetName=MNE&DirectionOfInvestment=Inward",
                                "&Classification=Country&SeriesID=22&Country=all&Year=all&ResultFormat=JSON"),
                         bea_file, quiet = TRUE)
  bea_dir <- jsonlite::fromJSON(bea_file)$BEAAPI$Results$Data |>
    transmute(country = Row, year = as.integer(Year),
              direct = suppressWarnings(as.numeric(DataValueUnformatted)) / 1000) |>   # US$ billion
    filter(!is.na(direct)) |>
    distinct(country, year, .keep_all = TRUE)

  # Portfolio holdings by country (US$ million), every June survey
  tic_file <- file.path(RAW_DIR, "tic_shlhistdat.html")
  if (FORCE_REFRESH || !file.exists(tic_file) ||
      difftime(Sys.time(), file.mtime(tic_file), units = "days") > MAX_AGE_DAYS)
    utils::download.file("https://ticdata.treasury.gov/resource-center/data-chart-center/tic/Documents/shlhistdat.html",
                         tic_file, quiet = TRUE, headers = c(`User-Agent` = "Mozilla/5.0"))
  rows <- xml2::xml_find_all(xml2::read_html(tic_file), "//tr")
  cells <- lapply(rows, function(r) trimws(xml2::xml_text(xml2::xml_find_all(r, "./td|./th"))))
  hdr <- which(vapply(cells, function(x) sum(grepl("^Jun-[0-9]{2}$", x)) > 20, TRUE))[1]
  dates <- cells[[hdr]]
  col_first <- which(grepl("^Jun-[0-9]{2}$", dates) & !duplicated(dates))   # first column of each June survey
  tic_num <- function(x) { x <- gsub(",", "", x); x[x == "*"] <- "0"; suppressWarnings(as.numeric(x)) }
  tic_port <- bind_rows(lapply(cells[(hdr + 3):length(cells)], function(x) {
    if (length(x) < max(col_first) || !nzchar(x[2])) return(NULL)
    data.frame(country = x[2], year = 2000L + as.integer(sub("Jun-", "", dates[col_first])),
               portfolio = tic_num(x[col_first]) / 1000)
  })) |>
    mutate(country = gsub("[^A-Za-z ,.&()'-]", "", country),               # stray non-breaking spaces
           country = trimws(sub("\\s*\\(.*\\)$", "", trimws(country))),
           country = recode(country, "China, mainland" = "China", "Korea, South" = "South Korea",
                            "Total" = "All Countries Total")) |>
    filter(!is.na(portfolio)) |>
    distinct(country, year, .keep_all = TRUE)

  us_in <- inner_join(bea_dir, tic_port, by = c("country", "year")) |>
    mutate(total = direct + portfolio, financial_center = country %in% FIN_CENTERS)
  US_IN_LAST <- max(us_in$year[us_in$country == "Australia"])
  stopifnot("Australia missing from the BEA or Treasury data" = US_IN_LAST >= GROWTH_BASE + 5)
  write.csv(us_in |> filter(country != "All Countries Total") |> arrange(country, year),
            file.path(OUT_DIR, "us_investment_by_country.csv"), row.names = FALSE)
  TRUE
}, error = function(e) { message("Investment in the U.S. charts skipped: ", conditionMessage(e)); FALSE })

if (us_in_ok) {
  # The five largest investors in the latest year, financial centers excluded,
  # with data in every year from the base year
  have_all <- us_in |> filter(year >= GROWTH_BASE, year <= US_IN_LAST) |> count(country) |>
    filter(n == US_IN_LAST - GROWTH_BASE + 1) |> pull(country)
  top5 <- us_in |> filter(year == US_IN_LAST, !financial_center, country != "All Countries Total",
                          country != "Australia", country %in% have_all) |>
    slice_max(total, n = 5) |> pull(country)
  grow <- us_in |> filter(country %in% c(top5, "Australia"), year >= GROWTH_BASE, year <= US_IN_LAST) |>
    tidyr::pivot_longer(c(total, direct, portfolio), names_to = "measure", values_to = "value") |>
    group_by(country, measure) |>
    mutate(idx = 100 * value / value[year == GROWTH_BASE]) |> ungroup() |>
    mutate(is_au = country == "Australia",
           label_name = country)   # "United Kingdom" in full, as on every other chart (was "U.K." until Dec 2026)
  MEASURE_TXT <- c(total = "Direct plus portfolio investment", direct = "Direct investment",
                   portfolio = "Portfolio investment")
  # Footnotes are kept short; the caveats on U.S. data are in the page's Definitions
  US_IN_SRC <- "Sources: U.S. BEA (direct investment); U.S. Treasury, TIC survey (portfolio holdings)."
  # Each growth chart cites only the source it draws on (Dec 2026)
  GROWTH_SRC <- c(total     = US_IN_SRC,
                  direct    = "Source: U.S. BEA, foreign direct investment in the U.S., historical-cost basis.",
                  portfolio = "Source: U.S. Treasury, TIC annual survey of foreign holdings of U.S. securities (at 30 June).")
  make_growth <- function(m) {
    x <- grow |> filter(measure == m)
    ends <- x |> filter(year == US_IN_LAST)
    ggplot(x, aes(year, idx, group = country)) +
      geom_hline(yintercept = 100, colour = csis_grey, linewidth = 0.4) +
      geom_line(data = filter(x, !is_au), colour = "#A7A9AC", linewidth = 0.8) +
      geom_line(data = filter(x, is_au), colour = csis_navy, linewidth = 1.5) +
      ggrepel::geom_text_repel(data = ends, aes(label = label_name),   # names only, no index values (Dec 2026)
                               colour = ifelse(ends$is_au, csis_navy, csis_grey),
                               fontface = ifelse(ends$is_au, "bold", "plain"),
                               family = font_family, size = 3.5, hjust = 0, nudge_x = 0.4, direction = "y",
                               xlim = c(US_IN_LAST + 0.3, NA), segment.colour = NA, min.segment.length = Inf) +
      scale_x_continuous(breaks = seq(GROWTH_BASE, US_IN_LAST, 2), expand = expansion(mult = c(0.01, 0.26))) +
      labs(title = "Growth of investment in the U.S. by Australia and the five largest investors",
           subtitle = sprintf("%s, index (%d = 100)", MEASURE_TXT[[m]], GROWTH_BASE),
           caption = paste0(GROWTH_SRC[[m]],
                            "\nLargest investors in ", US_IN_LAST, ", excluding financial centers such as the Cayman Islands. ",
                            "U.S. data may understate Australia (see Definitions)."),
           x = NULL, y = NULL) +
      theme_minimal(base_size = 12, base_family = font_family) +
      theme(plot.title = element_text(face = "bold", colour = csis_navy, size = rel(1.2)),
            plot.subtitle = element_text(colour = csis_grey, margin = margin(b = 8)),
            plot.caption = element_text(colour = csis_grey, hjust = 0, size = rel(0.75)),
            plot.title.position = "plot", plot.caption.position = "plot",
            panel.grid.minor = element_blank(), axis.text = element_text(colour = csis_grey),
            plot.margin = margin(10, 15, 10, 10))
  }
  for (m in names(MEASURE_TXT))
    ggsave(file.path(OUT_DIR, paste0("us_investment_growth_", m, ".png")), make_growth(m),
           width = 9, height = 5.8, dpi = 200, bg = "white")

  # Australia: direct and portfolio, stacked. A$ at the RBA rate on the date of
  # each measure (31 December for direct, 30 June for portfolio)
  au_us <- us_in |> filter(country == "Australia", year >= 2002) |>
    mutate(fx_dir = fx_on(as.Date(paste0(year, "-12-31"))), fx_port = fx_on(as.Date(paste0(year, "-06-30"))))
  make_au_us <- function(cur) {
    x <- bind_rows(
      au_us |> transmute(year, type = "Direct", value_bn = if (cur == "AUD") direct / fx_dir else direct),
      au_us |> transmute(year, type = "Portfolio", value_bn = if (cur == "AUD") portfolio / fx_port else portfolio)) |>
      mutate(type = factor(type, levels = c("Portfolio", "Direct")))
    tot <- x |> group_by(year) |> summarise(value_bn = sum(value_bn), .groups = "drop")
    ggplot(x, aes(year, value_bn, fill = type)) +
      geom_col(width = 0.75) +
      geom_text(data = filter(tot, year == max(year)), aes(year, value_bn, label = bar_label_ts(value_bn, cur)),
                inherit.aes = FALSE, vjust = -0.5, size = 3.4, family = font_family, colour = "#2E2E2E", fontface = "bold") +
      # Two shades of blue: all of it is Australian investment (navy = Australia on this page)
      scale_fill_manual(values = c(Direct = csis_navy, Portfolio = "#6CA0DC"),
                        breaks = c("Direct", "Portfolio"), labels = c("Direct", "Portfolio (shares and bonds)")) +
      scale_y_continuous(labels = dollar_format(prefix = cur_sym[[cur]], suffix = "bn", big.mark = ","),
                         expand = expansion(mult = c(0, 0.08))) +
      scale_x_continuous(breaks = seq(2002, US_IN_LAST, 3)) +
      labs(title = "Australian investment in the U.S.",
           subtitle = sprintf("%s billion, %d–%d", cur_sym[[cur]], min(x$year), US_IN_LAST),
           caption = paste0(US_IN_SRC,
                            if (cur == "AUD") "\nConverted to A$ at the RBA exchange rate on 31 December (direct) and 30 June (portfolio)." else ""),
           x = NULL, y = NULL, fill = NULL) +
      theme_minimal(base_size = 12, base_family = font_family) +
      theme(plot.title = element_text(face = "bold", colour = csis_navy, size = rel(1.2)),
            plot.subtitle = element_text(colour = csis_grey, margin = margin(b = 8)),
            plot.caption = element_text(colour = csis_grey, hjust = 0, size = rel(0.75)),
            plot.title.position = "plot", plot.caption.position = "plot",
            legend.position = "top", legend.justification = "left",
            panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
            axis.text = element_text(colour = csis_grey), plot.margin = margin(10, 15, 10, 10))
  }
  save_both(make_au_us, file.path(OUT_DIR, "au_investment_in_us_by_type.png"),
            function(p, f) ggsave(f, p, width = 9, height = 5.5, dpi = 200, bg = "white"))

  # Lines under the charts. "Faster than each of the five largest" only when it is true
  local({
    g <- grow |> filter(year == US_IN_LAST) |> mutate(pct = idx - 100)
    for (m in names(MEASURE_TXT)) {
      gm <- g |> filter(measure == m)
      au <- gm$pct[gm$is_au]; others <- gm |> filter(!is_au) |> arrange(desc(pct))
      what <- c(total = "Australian investment in the U.S.", direct = "Australian direct investment in the U.S.",
                portfolio = "Australian portfolio investment in the U.S.")[[m]]
      txt <- if (all(au > others$pct))
        sprintf("%s grew %.0f%% from %d to %d, faster than each of the five largest investors (%s).",
                what, au, GROWTH_BASE, US_IN_LAST,
                paste(sprintf("%s %.0f%%", others$label_name, others$pct), collapse = ", "))
      else
        sprintf("%s grew %.0f%% from %d to %d; among the five largest investors, growth ranged from %.0f%% (%s) to %.0f%% (%s).",
                what, au, GROWTH_BASE, US_IN_LAST, min(others$pct), others$label_name[nrow(others)],
                max(others$pct), others$label_name[1])
      takeaway(paste0("Investment/us_investment_growth_", m, ".png"), txt)
    }
    l <- au_us |> filter(year == max(year))
    line_c <- function(cur) {
      d <- if (cur == "AUD") c(l$direct / l$fx_dir, l$portfolio / l$fx_port) else c(l$direct, l$portfolio)
      sprintf("Australian investment in the U.S. reached %s in %d: %s in portfolio holdings and %s in direct investment.",
              fmt_bn(sum(d), cur_sym[[cur]]), l$year, fmt_bn(d[2], cur_sym[[cur]]), fmt_bn(d[1], cur_sym[[cur]]))
    }
    takeaway("Investment/au_investment_in_us_by_type.png", line_c("AUD"), line_c("USD"))
  })
}

# ------------------------------------------------------------------------------
# 4. By type of investment: direct, portfolio and other
# ------------------------------------------------------------------------------
# Direct investment (a lasting interest, 10% or more of voting power) behaves
# very differently from portfolio holdings of shares and bonds, so the total
# above is split by type. Same Tables 2 and 5: country names in the first
# column, types of investment in the second, one column per year.
# Other = financial derivatives, other investment (loans, deposits, trade
# credit) and, for assets, reserve assets.

read_by_type <- function(path) {
  g <- as.matrix(suppressMessages(read_excel(path, sheet = 2, col_names = FALSE,
                                             col_types = "text", .name_repair = "minimal")))
  yr_row <- which.max(rowSums(!is.na(matrix(cell_year(as.vector(g)), nrow = nrow(g)))))
  yrs    <- cell_year(g[yr_row, ])
  col    <- which(yrs == max(yrs, na.rm = TRUE))[1]
  country <- fill_forward(ifelse(is.na(g[, 1]) | trimws(g[, 1]) == "", NA, trimws(g[, 1])))
  data.frame(country = country, type = trimws(g[, 2]), value_m = abs(cell_num(g[, col])),
             year = max(yrs, na.rm = TRUE)) |>
    filter(!is.na(type))
}

type_group <- function(type) dplyr::case_when(
  grepl("^Direct investment( in Australia| abroad)?$", type)         ~ "Direct",
  grepl("^Portfolio investment (liabilities|assets)$", type)         ~ "Portfolio",
  grepl("^(Financial derivative|Other investment) (liabilities|assets)$|^Reserve assets$", type) ~ "Other",
  TRUE ~ NA_character_)

by_type <- bind_rows(
  read_by_type(tab_paths[["foreign"]]) |> mutate(direction = "Foreign investment in Australia"),
  read_by_type(tab_paths[["abroad"]])  |> mutate(direction = "Australian investment abroad")
) |>
  mutate(group = type_group(type)) |>
  filter(!is.na(group))
by_type$partner <- NA_character_
for (p in names(PARTNERS)) by_type$partner[grepl(PARTNERS[[p]], by_type$country, perl = TRUE)] <- p
by_type <- by_type |>
  filter(!is.na(partner)) |>
  group_by(direction, partner, group, year) |>
  summarise(value_bn = sum(value_m, na.rm = TRUE) / 1000,
            np = any(is.na(value_m)), .groups = "drop") |>
  mutate(usd_per_aud = fx_on(as.Date(paste0(year, "-12-31"))))
stopifnot("Types of investment not found in Tables 2 and 5" = nrow(by_type) > 0)
# The types the ABS publishes can add up to less than the partner's total (the
# By Partner chart), when it withholds a type (np). The rest is shown as its own
# segment, so each bar and its label give the same total as the By Partner chart
# (Dec 2026 check: the U.K., Japan and China were up to US$173bn short).
NP_GROUP <- "Not published by type"
by_type_np <- by_type |>
  group_by(direction, partner, year, usd_per_aud) |>
  summarise(published = sum(value_bn), .groups = "drop") |>
  inner_join(iip |> select(direction, partner, total = value_bn), by = c("direction", "partner")) |>
  mutate(value_bn = total - published) |>
  filter(value_bn > 0.5) |>
  transmute(direction, partner, group = NP_GROUP, year, value_bn, np = TRUE, usd_per_aud)
by_type <- bind_rows(by_type, by_type_np)
write.csv(by_type, file.path(OUT_DIR, "iip_by_type_latest.csv"), row.names = FALSE)

# Total labels at the end of the bars: billions, or trillions (one decimal) from 1,000bn
bar_label <- function(v, cur) ifelse(v >= 1000,
                                     sprintf("%s%.1ftn", cur_sym[[cur]], v / 1000),
                                     sprintf("%s%sbn", cur_sym[[cur]], trimws(format(round(v), big.mark = ","))))

make_iip_type <- function(cur) {
  d <- by_type |>
    mutate(value_bn = if (cur == "USD") value_bn * usd_per_aud else value_bn,
           partner  = factor(partner, levels = partner_order),
           group    = factor(group, levels = c(NP_GROUP, "Other", "Portfolio", "Direct")),
           direction = factor(direction, levels = c("Foreign investment in Australia",
                                                    "Australian investment abroad")))
  # one total per partner and direction, at the end of its stacked bar
  tot <- d |> group_by(direction, partner) |> summarise(value_bn = sum(value_bn), .groups = "drop") |>
    mutate(label = bar_label(value_bn, cur))
  ggplot(d, aes(value_bn, partner, fill = group)) +
    geom_col(width = 0.7) +
    geom_text(data = tot, aes(value_bn, partner, label = label), inherit.aes = FALSE, hjust = -0.12,
              size = 3.1, colour = csis_grey, family = font_family) +
    facet_wrap(~direction, ncol = 2) +
    scale_fill_manual(values = c(Direct = csis_navy, Portfolio = "#6CA0DC", Other = "#B1B3B3",
                                 setNames("#E3E4E5", NP_GROUP)),
                      breaks = intersect(c("Direct", "Portfolio", "Other", NP_GROUP), unique(as.character(d$group)))) +
    scale_x_continuous(labels = dollar_format(prefix = cur_sym[[cur]], suffix = "bn", big.mark = ","),
                       breaks = scales::breaks_pretty(n = 3),
                       expand = expansion(mult = c(0, 0.24))) +   # room for the total labels
    labs(
      title    = sprintf("Two-way investment by type, %d", YEAR),
      subtitle = sprintf("Level of investment, %s billion, at 31 December %d", cur_sym[[cur]], YEAR),
      caption  = paste0("Source: ABS, International Investment Position, Australia.",
                        if (any(by_type$group == NP_GROUP)) paste0("\n", NP_GROUP, ": the part of the total the ABS does not split by type, so each bar adds up to the total on the By Partner chart.") else "",
                        if (cur == "USD") "\nConverted to US$ at the RBA exchange rate on 31 December." else ""),
      x = NULL, y = NULL, fill = NULL
    ) +
    theme_minimal(base_size = 12, base_family = font_family) +
    theme(
      plot.title         = element_text(face = "bold", colour = csis_navy, size = rel(1.2)),
      plot.subtitle      = element_text(colour = csis_grey, margin = margin(b = 8)),
      plot.caption       = element_text(colour = csis_grey, hjust = 0, size = rel(0.75)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      legend.position    = "top",
      legend.justification = "left",
      strip.text         = element_text(face = "bold", colour = csis_navy, hjust = 0),
      panel.spacing.x    = unit(2.5, "lines"),
      panel.grid.major.y = element_blank(),
      panel.grid.minor   = element_blank(),
      axis.text          = element_text(colour = csis_grey),
      plot.margin        = margin(10, 25, 10, 10)
    )
}

save_both(make_iip_type, file.path(OUT_DIR, "iip_by_type_latest.png"),
          function(p, f) ggsave(f, p, width = 10, height = 5.5, dpi = 200, bg = "white"))

# Hover tooltips: each bar segment shows its value and the partner's total
for (cur in c("AUD", "USD")) {
  f <- file.path(OUT_DIR, "iip_by_type_latest.png")
  write_hover(make_iip_type(cur), if (cur == "USD") usd_file(f) else f,
              width = 10, height = 5.5, dpi = 200,
              spots = function(built) {
                d <- built$plot$data
                d$y <- as.integer(droplevels(d$partner))
                d$PANEL <- as.integer(d$direction)
                fmt <- function(v) scales::dollar(v, prefix = cur_sym[[cur]], suffix = "bn",
                                                  accuracy = 0.1, big.mark = ",")
                tot <- aggregate(value_bn ~ PANEL + y, d, sum)
                names(tot)[3] <- "total"
                d <- merge(d, tot)
                # Same stacking as geom_col: Direct at the left, then Portfolio, then Other
                d <- d[order(d$PANEL, d$y, -as.integer(d$group)), ]
                d$xmax <- ave(d$value_bn, d$PANEL, d$y, FUN = cumsum)
                d$xmin <- d$xmax - d$value_bn
                data.frame(PANEL = d$PANEL, xmin = d$xmin, xmax = d$xmax,
                           ymin = d$y - 0.35, ymax = d$y + 0.35,
                           text = paste0("<b>", d$partner, "</b><br>", d$direction, "<br>",
                                         d$group, ": ", fmt(d$value_bn), "<br>",
                                         "All types: ", fmt(d$total)))
              })
}

# ------------------------------------------------------------------------------
# 4b. Direct investment by broad industry
# ------------------------------------------------------------------------------
# Tables 15a and 17a: the level of direct investment at 31 December by ANZSIC
# division, for all partner countries together (the ABS does not publish
# industry by partner). Divisions are grouped into broad sectors; values the
# ABS does not publish (np) are counted in "Unallocated or not published",
# which is the published total less the published sectors.
SECTOR_OF <- c(
  "Mining" = "Mining",
  "Manufacturing" = "Manufacturing",
  "Financial and Insurance Services" = "Finance and insurance",
  "Rental, Hiring and Real Estate Services" = "Real estate",
  "Wholesale and Retail Trade" = "Wholesale and retail trade",
  "Electricity, Gas, Water and Waste Services" = "Utilities, transport and construction",
  "Transport, Postal and Warehousing" = "Utilities, transport and construction",
  "Construction" = "Utilities, transport and construction",
  "Information Media and Telecommunications" = "Information, professional and other services",
  "Professional, Scientific and Technical Services" = "Information, professional and other services",
  "Administrative and Support Services" = "Information, professional and other services",
  "Accommodation and Food Services" = "Information, professional and other services",
  "Health Care and Social Assistance" = "Information, professional and other services",
  "Education and Training" = "Information, professional and other services",
  "Arts and Recreation Services" = "Information, professional and other services",
  "Other Services" = "Information, professional and other services",
  "Public Administration and Safety" = "Information, professional and other services",
  "Agriculture, Forestry and Fishing" = "Agriculture, forestry and fishing"
)
UNALLOC <- "Unallocated or not published"

read_by_industry <- function(path) {
  g <- as.matrix(suppressMessages(read_excel(path, sheet = 2, col_names = FALSE,
                                             col_types = "text", .name_repair = "minimal")))
  # Years are in the row headed "Industry" (some values look like Excel dates)
  yr_row <- which(trimws(g[, 1]) == "Industry")[1]
  yrs    <- suppressWarnings(as.integer(g[yr_row, ]))
  col    <- which(yrs == max(yrs, na.rm = TRUE))[1]
  d <- data.frame(industry = trimws(g[, 1]), value_m = abs(cell_num(g[, col])),
                  year = max(yrs, na.rm = TRUE))
  total <- d$value_m[which(d$industry == "Total")[1]]
  stopifnot("Industry total not found" = length(total) == 1 && !is.na(total))
  s <- d |>
    filter(industry %in% names(SECTOR_OF), !is.na(value_m)) |>
    mutate(sector = unname(SECTOR_OF[industry])) |>
    group_by(sector, year) |>
    summarise(value_m = sum(value_m), .groups = "drop")
  bind_rows(s, data.frame(sector = UNALLOC, year = s$year[1], value_m = total - sum(s$value_m)))
}

by_ind <- bind_rows(
  read_by_industry(tab_paths[["ind_foreign"]]) |> mutate(direction = "Direct investment in Australia"),
  read_by_industry(tab_paths[["ind_abroad"]])  |> mutate(direction = "Australian direct investment abroad")
) |>
  mutate(value_bn = value_m / 1000,
         usd_per_aud = fx_on(as.Date(paste0(year, "-12-31"))))
stopifnot("Industry tables 15 and 17 not read" = n_distinct(by_ind$direction) == 2)
write.csv(by_ind, file.path(OUT_DIR, "iip_direct_by_industry_latest.csv"), row.names = FALSE)

# Sectors in order of their total across both directions, the remainder last
sector_order <- by_ind |>
  filter(sector != UNALLOC) |>
  group_by(sector) |> summarise(v = sum(value_bn), .groups = "drop") |>
  arrange(v) |> pull(sector)
sector_order <- c(UNALLOC, sector_order)

make_iip_industry <- function(cur) {
  d <- by_ind |>
    mutate(value_bn  = if (cur == "USD") value_bn * usd_per_aud else value_bn,
           sector    = factor(sector, levels = sector_order),
           shade     = sector == UNALLOC,
           direction = factor(direction, levels = c("Direct investment in Australia",
                                                    "Australian direct investment abroad")))
  ggplot(d, aes(value_bn, sector, fill = shade)) +
    geom_col(width = 0.7) +
    # total at the end of each bar (also in the hover pop-ups)
    geom_text(aes(label = bar_label(value_bn, cur)), hjust = -0.12,
              size = 3.1, colour = csis_grey, family = font_family) +
    facet_wrap(~direction, ncol = 2, labeller = label_wrap_gen(26)) +   # panel titles wrap, not clip
    scale_fill_manual(values = c(`FALSE` = csis_navy, `TRUE` = "#B1B3B3"), guide = "none") +
    scale_x_continuous(labels = dollar_format(prefix = cur_sym[[cur]], suffix = "bn", big.mark = ","),
                       breaks = scales::breaks_pretty(n = 3),
                       expand = expansion(mult = c(0, 0.3))) +   # room for the value labels
    labs(
      title    = sprintf("Direct investment by industry, %d", unique(by_ind$year)[1]),
      subtitle = sprintf("Level of direct investment, all partner countries, %s billion, at 31 December %d",
                         cur_sym[[cur]], unique(by_ind$year)[1]),
      caption  = paste0("Source: ABS, International Investment Position, Australia: Supplementary Statistics, Tables 15a and 17a",
                        " (industry of the Australian enterprise, ANZSIC divisions).",
                        "\nThe ABS does not publish industry by partner country, so this covers all countries, not just the U.S.",
                        " Direct investment only.",
                        "\nUnallocated or not published = the total less the industries the ABS publishes.",
                        if (cur == "USD") "\nConverted to US$ at the RBA exchange rate on 31 December." else ""),
      x = NULL, y = NULL
    ) +
    theme_minimal(base_size = 12, base_family = font_family) +
    theme(
      plot.title         = element_text(face = "bold", colour = csis_navy, size = rel(1.2)),
      plot.subtitle      = element_text(colour = csis_grey, margin = margin(b = 8)),
      plot.caption       = element_text(colour = csis_grey, hjust = 0, size = rel(0.75)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      strip.text         = element_text(face = "bold", colour = csis_navy, hjust = 0),
      panel.spacing.x    = unit(2.5, "lines"),
      panel.grid.major.y = element_blank(),
      panel.grid.minor   = element_blank(),
      axis.text          = element_text(colour = csis_grey),
      plot.margin        = margin(10, 25, 10, 10)
    )
}

save_both(make_iip_industry, file.path(OUT_DIR, "iip_direct_by_industry_latest.png"),
          function(p, f) ggsave(f, p, width = 10, height = 5.5, dpi = 200, bg = "white"))

# ------------------------------------------------------------------------------
# 5. Takeaways under each chart
# ------------------------------------------------------------------------------
local({
  inv <- iip |> filter(direction == "Foreign investment in Australia") |> arrange(desc(value_bn))
  out <- iip |> filter(direction == "Australian investment abroad") |> arrange(desc(value_bn))
  line <- function(cur) {
    k <- if (cur == "USD") inv$usd_per_aud[1] else 1
    us_in  <- inv$value_bn[inv$partner == "United States"] * k
    us_out <- out$value_bn[out$partner == "United States"] * k
    sprintf("U.S. investors held %s in Australia at the end of %d, %s; Australians held %s in the U.S.",
            fmt_bn(us_in, cur_sym[[cur]]), YEAR,
            if (inv$partner[1] == "United States") "more than any other country" else
              paste0("second to ", inv$partner[1]),
            fmt_bn(us_out, cur_sym[[cur]]))
  }
  takeaway("Investment/iip_levels_latest.png", line("AUD"), line("USD"))
  us_t <- by_type |> filter(partner == "United States")
  sh <- function(dir) { x <- us_t |> filter(direction == dir); 100 * sum(x$value_bn[x$group == "Direct"]) / sum(x$value_bn) }
  takeaway("Investment/iip_by_type_latest.png", sprintf(
    "Direct investment is %.0f%% of U.S. investment in Australia and %.0f%% of Australian investment in the U.S.; the rest is mostly portfolio holdings.",
    sh("Foreign investment in Australia"), sh("Australian investment abroad")))
})

message("Saved ", file.path(OUT_DIR, "iip_levels_latest.png"))