rm(list = ls())
# The dashboard folder is set once, in section 1 of '1. Refresh all data.R'.
# To run this script on its own, run that section first.
if (Sys.getenv("DASHBOARD_DIR") == "")
  stop("Dashboard folder not set. Run section 1 of '1. Refresh all data.R' first.")
setwd(file.path(Sys.getenv("DASHBOARD_DIR"), "Economy"))
source(file.path(Sys.getenv("DASHBOARD_DIR"), "0. Exchange rates.R"))   # A$/US$ toggle
source(file.path(Sys.getenv("DASHBOARD_DIR"), "0. Takeaways.R"))       # line under each chart

# Australian economy charts
#   1. Real GDP growth, Australia and Australia vs US
#   2. Real GDP index and labour productivity, Australia vs US
#   3. GVA by industry: levels and contributions to growth
#   5. Relative size: Australia vs US, US states and the OECD
#   (Two-way investment charts are made by '1i. Investment.R'.)
#
# Everything is downloaded (ABS via readabs; US data straight from BEA and
# BLS, no API keys needed; World Bank).

library(readabs)
library(lubridate)
library(WDI)
library(patchwork)
library(dplyr)
library(tidyr)
library(ggplot2)
source(file.path(Sys.getenv("DASHBOARD_DIR"), "0. Chart data.R"))   # <chart>_data.csv beside each chart
library(scales)
library(showtext)


# Style -------------------------------------------------------------------

DPI <- 150                 # 200 for the tall OECD chart (see save_plot)
font_add_google("Source Sans 3", "source_sans")
showtext_auto()
showtext_opts(dpi = DPI)   # must match the dpi used in ggsave

csis_colours <- c(
  navy   = "#00205B",
  red    = "#D2232A",
  teal   = "#0098A8",
  gold   = "#F2A900",
  grey   = "#565A5C",
  ltgrey = "#B1B3B3"
)

theme_csis <- function(base_size = 12) {
  theme_minimal(base_size = base_size, base_family = "source_sans") %+replace%
    theme(
      plot.title    = element_text(face = "bold", size = rel(1.25), hjust = 0,
                                   colour = csis_colours[["navy"]],
                                   margin = margin(b = 4)),
      plot.subtitle = element_text(hjust = 0, colour = csis_colours[["grey"]],
                                   margin = margin(b = 10)),
      plot.caption  = element_text(size = rel(0.75), hjust = 0,
                                   colour = csis_colours[["grey"]],
                                   margin = margin(t = 10)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      panel.grid.major.y = element_line(colour = "#E6E7E8", linewidth = 0.4),
      axis.line.x  = element_line(colour = csis_colours[["grey"]], linewidth = 0.4),
      axis.ticks.x = element_line(colour = csis_colours[["grey"]], linewidth = 0.4),
      axis.title   = element_text(colour = csis_colours[["grey"]], size = rel(0.85)),
      axis.text    = element_text(colour = csis_colours[["grey"]]),
      legend.position      = "top",
      legend.justification = "left",
      legend.title         = element_blank(),
      complete = TRUE
    )
}

scale_colour_csis <- function(...) {
  discrete_scale("colour", palette = function(n) unname(csis_colours)[seq_len(n)], ...)
}
scale_fill_csis <- function(...) {
  discrete_scale("fill", palette = function(n) unname(csis_colours)[seq_len(n)], ...)
}

# Horizontal bar charts: vertical gridlines only, no x axis line
theme_bars <- theme(
  panel.grid.major.y = element_blank(),
  panel.grid.major.x = element_line(colour = "#E6E7E8", linewidth = 0.4),
  axis.line.x  = element_blank(),
  axis.ticks.x = element_blank()
)

au_us_colours <- c("Australia"     = csis_colours[["navy"]],
                   "United States" = csis_colours[["red"]])

save_plot <- function(plot, file, width = 8, height = 4.5, dpi = DPI) {
  ggsave(file, plot, width = width, height = height, dpi = dpi, bg = "white")
}

# ---- US data: BEA and BLS --------------------------------------------------
# Downloads are kept in Economy/raw/ and fetched again when over a week old.
RAW_DIR <- "raw"
dir.create(RAW_DIR, showWarnings = FALSE)

# A failed download never touches the saved copy: the file is downloaded to a
# temporary file first and only replaces the saved one if it worked. If the
# download fails and a saved copy exists, the script carries on with it (and
# says so); it stops only when there is no copy at all.
#
# The OECD API (sdmx.oecd.org) sits behind Cloudflare, which turns away
# requests that claim to be a browser but aren't ("Mozilla/5.0" on its own is
# a well-known bot signature). OECD requests therefore say what they are, in
# R's own User-Agent; the BEA still gets "Mozilla/5.0", which it needs; the
# IMF gets R's default User-Agent (it refuses both).
fetch_us <- function(url, dest, max_age_days = 7) {
  if (file.exists(dest) &&
      difftime(Sys.time(), file.mtime(dest), units = "days") <= max_age_days) return(dest)
  message("Downloading ", basename(dest))
  ua  <- if (grepl("oecd\\.org", url)) paste0("R/", getRversion(), " (CSIS Australia Chair dashboard)") else "Mozilla/5.0"
  if (grepl("imf\\.org", url)) ua <- NULL   # the IMF refuses both of the above; R's own default works
  tmp <- tempfile(fileext = paste0(".", tools::file_ext(dest)))
  ok  <- tryCatch({
    utils::download.file(url, tmp, mode = "wb", quiet = TRUE,
                         headers = if (is.null(ua)) NULL else c(`User-Agent` = ua)) == 0 &&
      file.size(tmp) > 0 &&
      !grepl("<html", readChar(tmp, min(2000, file.size(tmp)), useBytes = TRUE), ignore.case = TRUE)
  }, error = function(e) { message("  ", conditionMessage(e)); FALSE }, warning = function(w) { message("  ", conditionMessage(w)); FALSE })
  if (isTRUE(ok)) {
    file.copy(tmp, dest, overwrite = TRUE)
  } else if (file.exists(dest)) {
    warning("Couldn't download ", basename(dest), "; using the copy saved ",
            format(file.mtime(dest), "%e %B %Y"), call. = FALSE)
  } else {
    stop("Couldn't download ", basename(dest), " and there is no saved copy in Economy/", dest,
         ".\nOpen this link in a web browser and save the file there:\n", url, call. = FALSE)
  }
  unlink(tmp)
  dest
}

# BEA NIPA quarterly flat file: one row per series code and quarter.
# A191RX = real GDP, millions of chained (2017) dollars, seasonally adjusted
# at annual rates (NIPA Table 1.1.6, line 1). Returns date (quarter start), value.
bea_nipa_q <- function(code) {
  f <- fetch_us("https://apps.bea.gov/national/Release/TXT/NipaDataQ.txt",
                file.path(RAW_DIR, "bea_NipaDataQ.txt"))
  d <- utils::read.csv(f, colClasses = "character", check.names = FALSE)
  names(d) <- c("code", "period", "value")
  d <- d[d$code == code, ]
  stopifnot("BEA series not found in NipaDataQ.txt" = nrow(d) > 0)
  data.frame(date  = as.Date(paste0(substr(d$period, 1, 4), "-",
                                    (as.integer(substr(d$period, 6, 6)) - 1) * 3 + 1, "-01")),
             value = as.numeric(gsub(",", "", d$value)))
}

# BLS public API, version 1 (no key: up to 10 years per request, 25 requests a
# day). Quarterly series; returns date (quarter start), value.
# The keyless BLS API allows 25 requests a day. When it refuses, the same
# series is read from FRED, which republishes it unchanged.
BLS_ON_FRED <- c(PRS84006093 = "OPHPBS")
bls_q <- function(series, from_year = 1995) {
  tryCatch(bls_api_q(series, from_year), error = function(e) {
    if (!series %in% names(BLS_ON_FRED)) stop(e)
    message("BLS unavailable (", conditionMessage(e), "); reading ", BLS_ON_FRED[[series]], " from FRED")
    d <- utils::read.csv(paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=", BLS_ON_FRED[[series]]))
    d <- data.frame(date = as.Date(d[[1]]), value = suppressWarnings(as.numeric(d[[2]])))
    d[!is.na(d$value) & d$date >= as.Date(paste0(from_year, "-01-01")), ]
  })
}

bls_api_q <- function(series, from_year = 1995) {
  to_year <- as.integer(format(Sys.Date(), "%Y"))
  starts  <- seq(from_year, to_year, by = 10)
  out <- lapply(starts, function(y0) {
    body <- sprintf('{"seriesid":["%s"],"startyear":"%d","endyear":"%d"}',
                    series, y0, min(y0 + 9, to_year))
    res <- httr2::request("https://api.bls.gov/publicAPI/v1/timeseries/data/") |>
      httr2::req_body_raw(body, type = "application/json") |>
      httr2::req_perform() |>
      httr2::resp_body_json(check_type = FALSE)   # BLS labels its JSON as text/plain
    if (res$status != "REQUEST_SUCCEEDED") stop("BLS: ", paste(unlist(res$message), collapse = " "))
    obs <- res$Results$series[[1]]$data
    data.frame(year   = vapply(obs, `[[`, "", "year"),
               period = vapply(obs, `[[`, "", "period"),
               value  = as.numeric(vapply(obs, `[[`, "", "value")))
  })
  d <- do.call(rbind, out)
  d <- d[grepl("^Q0[1-4]$", d$period), ]
  d$date <- as.Date(paste0(d$year, "-", (as.integer(substr(d$period, 3, 3)) - 1) * 3 + 1, "-01"))
  d <- d[order(d$date), c("date", "value")]
  d[!duplicated(d$date), ]
}

# Index each country's series to the average of base_year = 100. ABS dates
# quarters by their last month and BEA/BLS by their first, so both are floored
# to the quarter start.
index_to <- function(df, base_year) {
  df |>
    mutate(date = floor_date(date, "quarter")) |>
    arrange(country, date) |>
    group_by(country) |>
    mutate(base  = mean(value[year(date) == base_year], na.rm = TRUE),
           index = 100 * value / base) |>
    ungroup()
}

GDP_MEASURE_NOTE <- "\nChain volume measures (Australia) and chained dollars (U.S.), seasonally adjusted."

# Growth on top (through the year, zoomed so that ordinary years are visible)
# and level below (index, 2019 = 100), both from 2000, Australia against the
# US. Used for the dashboard's GDP, GDP per person and Productivity tabs so the
# three read the same way. df has date, value and country, quarterly.
GROWTH_YLIM <- c(-4.5, 6.5)
# zoom = FALSE draws the growth panel's full range (every quarter, COVID
# swings included); zoom = TRUE stops the axis at GROWTH_YLIM so ordinary
# years are easier to read. The dashboard's GDP tab has both and switches on
# click (Economy/gdp_au_us.png and gdp_au_us_zoom.png; see theme/chart-hover.lua).
# zoom_twin = TRUE marks the zoomed-in half of a click-to-zoom pair (its
# subtitle says "Zoomed in"); charts without a full-range twin keep the
# plain off-the-scale note.
# ylim sets the zoomed axis; a chart whose swings are smaller (Productivity)
# gets a tighter one so that zooming in is clearly a closer view.
# zoom_level = TRUE zooms the level panel in on the years since base_year.
growth_and_level <- function(df, title, measure, caption, base_year = 2019, zoom = TRUE, zoom_twin = FALSE,
                             ylim = GROWTH_YLIM, zoom_level = FALSE) {
  d <- df |>
    mutate(date = floor_date(date, "quarter")) |>
    arrange(country, date) |>
    group_by(country) |>
    mutate(yoy   = 100 * (value / lag(value, 4) - 1),
           index = 100 * value / mean(value[year(date) == base_year], na.rm = TRUE)) |>
    ungroup() |>
    filter(date >= as.Date("2000-01-01"))
  # Values beyond the zoomed axis, given in the subtitle
  off <- d |>
    filter(!is.na(yoy)) |>
    group_by(country) |>
    summarise(lo = if (any(yoy < ylim[1])) sprintf("%+.1f%%", min(yoy)) else NA_character_,
              hi = if (any(yoy > ylim[2])) sprintf("%+.1f%%", max(yoy)) else NA_character_,
              .groups = "drop") |>
    filter(!is.na(lo) | !is.na(hi)) |>
    mutate(txt = paste(sub("United States", "U.S.", country),
                       ifelse(is.na(lo), hi, ifelse(is.na(hi), lo, paste(lo, "to", hi)))))
  note <- if (!zoom || nrow(off) == 0) "" else
    if (zoom_twin) paste0(" Zoomed in. Off the scale: ", paste(off$txt, collapse = "; "), ".") else
      paste0(" The largest swings run off the scale (", paste(off$txt, collapse = "; "), ").")
  x_dates <- scale_x_date(breaks = seq(as.Date("2000-01-01"), Sys.Date(), by = "5 years"),
                          date_labels = "%Y", limits = range(d$date))
  growth <- ggplot(filter(d, !is.na(yoy)), aes(date, yoy, colour = country)) +
    geom_hline(yintercept = 0, colour = csis_colours[["grey"]], linewidth = 0.4) +
    geom_line(linewidth = 0.7) +
    scale_colour_manual(values = au_us_colours) +
    scale_y_continuous(labels = label_percent(scale = 1, accuracy = 1),
                       breaks = if (zoom) seq(2 * ceiling(ylim[1] / 2), 2 * floor(ylim[2] / 2), 2) else scales::breaks_width(5)) +
    x_dates +
    coord_cartesian(ylim = if (zoom) ylim else NULL) +
    labs(title = "Growth",
         subtitle = paste(strwrap(paste0("% change on the same quarter a year earlier.", note), 52), collapse = "\n"),
         x = NULL, y = NULL) +
    theme_csis()
  # Shown as % gain or loss since the base year (an index with base = 0%),
  # which reads more directly than index points
  dl <- if (zoom_level) filter(d, date >= as.Date(paste0(base_year, "-01-01"))) else d
  level <- ggplot(dl, aes(date, index - 100, colour = country)) +
    geom_hline(yintercept = 0, colour = csis_colours[["grey"]], linewidth = 0.4) +
    geom_line(linewidth = 0.7) +
    scale_colour_manual(values = au_us_colours) +
    scale_y_continuous(labels = function(x) ifelse(x > 0, paste0("+", x, "%"), paste0(x, "%"))) +
    (if (zoom_level) scale_x_date(breaks = seq(as.Date(paste0(base_year, "-01-01")), Sys.Date(), by = "1 year"),
                                  date_labels = "%Y", limits = range(dl$date)) else x_dates) +
    labs(title = "Level",
         subtitle = paste(strwrap(paste0("% change since ", base_year, ".",
                           if (zoom_level) paste0(" Zoomed in: ", base_year, " onwards.") else ""), 52), collapse = "\n"),
         x = NULL, y = NULL) +
    theme_csis() +
    # The legend is drawn over the growth panel only; here it is kept but
    # invisible, so that both panels start at the same height
    guides(colour = guide_legend(override.aes = list(colour = NA))) +
    theme(legend.text = element_text(colour = "transparent"))
  # Growth and level side by side under one title (Dec 2026: drawn at the
  # same size as the dashboard's other charts, 9 x 5 inches, so the text is
  # not shrunk to fit the card). The two subtitles line up, so both panels
  # start at the same height.
  n_sub <- function(p) length(strsplit(p$labels$subtitle, "\n", fixed = TRUE)[[1]])
  pad <- n_sub(growth) - n_sub(level)
  if (pad > 0) level <- level + labs(subtitle = paste0(level$labels$subtitle, strrep("\n ", pad)))
  if (pad < 0) growth <- growth + labs(subtitle = paste0(growth$labels$subtitle, strrep("\n ", -pad)))
  (growth | level) +
    plot_annotation(title = title, subtitle = "Quarterly data.",
                    caption = paste0(caption, " Level: % change from the ", base_year, " average."), theme = theme_csis())
}

# 1. Real GDP growth ------------------------------------------------------

# A2304402X = GDP, chain volume measures, seasonally adjusted, quarterly
gdp_au <- read_abs_series("A2304402X") |>
  select(date, value) |>
  arrange(date) |>
  mutate(country = "Australia")

gdp_us <- bea_nipa_q("A191RX") |> mutate(country = "United States")

p_gdp_au <- gdp_au |>
  mutate(qoq = 100 * (value / lag(value) - 1),
         yoy = 100 * (value / lag(value, 4) - 1)) |>
  pivot_longer(c(qoq, yoy), names_to = "measure", values_to = "growth") |>
  filter(!is.na(growth)) |>
  mutate(measure = recode(measure, qoq = "Quarterly", yoy = "Through the year")) |>
  ggplot(aes(date, growth, colour = measure)) +
  geom_hline(yintercept = 0, colour = csis_colours[["grey"]], linewidth = 0.4) +
  geom_line(linewidth = 0.7) +
  scale_colour_csis() +
  scale_y_continuous(labels = label_percent(scale = 1, accuracy = 1)) +
  scale_x_date(date_breaks = "5 years", date_labels = "%Y") +
  labs(title = "Australian real GDP growth",
       subtitle = "Quarterly and through the year",
       x = NULL, y = NULL,
       caption = "Source: ABS, Australian National Accounts (cat. no. 5206.0). Chain volume measures, seasonally adjusted.") +
  theme_csis()

save_plot(p_gdp_au, "gdp_growth.png")

gdp <- bind_rows(gdp_au, gdp_us) |>
  mutate(date = floor_date(date, "quarter")) |>
  arrange(country, date) |>
  group_by(country) |>
  mutate(yoy = 100 * (value / lag(value, 4) - 1)) |>
  ungroup() |>
  filter(!is.na(yoy))

stopifnot(n_distinct(gdp$country) == 2)

# Zoomed in so ordinary booms and busts are visible: the y axis stops at
# GROWTH_YLIM and the COVID-19 swings, which would flatten everything else,
# run off the scale (their size is given in the subtitle).
gdp_recent  <- gdp |> filter(date >= as.Date("2000-01-01"))
off_scale   <- gdp_recent |>
  filter(yoy < GROWTH_YLIM[1] | yoy > GROWTH_YLIM[2]) |>
  group_by(country) |>
  summarise(lo = min(yoy), hi = max(yoy), .groups = "drop")
off_note <- if (nrow(off_scale) == 0) "" else
  paste0("
COVID-19 swings run off the scale (",
         paste(sprintf("%s %+.1f%% to %+.1f%%", sub("United States", "U.S.", off_scale$country),
                       off_scale$lo, off_scale$hi), collapse = "; "), ").")

p_gdp <- gdp_recent |>
  ggplot(aes(date, yoy, colour = country)) +
  geom_hline(yintercept = 0, colour = csis_colours[["grey"]], linewidth = 0.4) +
  geom_line(linewidth = 0.7) +
  scale_colour_manual(values = au_us_colours) +
  scale_y_continuous(labels = label_percent(scale = 1, accuracy = 1), breaks = seq(-4, 6, 2)) +
  scale_x_date(breaks = seq(as.Date("2000-01-01"), Sys.Date(), by = "5 years"), date_labels = "%Y") +
  coord_cartesian(ylim = GROWTH_YLIM) +
  labs(title = "Australian and U.S. real GDP growth",
       subtitle = paste0("Through the year.", off_note),
       x = NULL, y = NULL,
       caption = paste0("Sources: ABS, Australian National Accounts (cat. no. 5206.0); U.S. BEA.",
                        GDP_MEASURE_NOTE)) +
  theme_csis()

save_plot(p_gdp, "gdp_growth_au_us.png")


# 2. GDP index and labour productivity ------------------------------------

gdp_base_year <- 2019

gdp_idx <- index_to(bind_rows(gdp_au, gdp_us), gdp_base_year)
stopifnot(!anyNA(gdp_idx$base))

p_gdp_idx <- gdp_idx |>
  filter(date >= as.Date("2000-01-01")) |>
  ggplot(aes(date, index, colour = country)) +
  geom_hline(yintercept = 100, colour = csis_colours[["ltgrey"]],
             linewidth = 0.4, linetype = "dashed") +
  geom_line(linewidth = 0.7) +
  scale_colour_manual(values = au_us_colours) +
  scale_y_continuous(labels = label_number(accuracy = 1)) +
  scale_x_date(breaks = seq(as.Date("2000-01-01"), Sys.Date(), by = "5 years"), date_labels = "%Y") +
  labs(title = "Real GDP, Australia and the United States",
       subtitle = paste0("Index, ", gdp_base_year, " = 100."),
       x = NULL, y = NULL,
       caption = paste0("Sources: ABS, Australian National Accounts (cat. no. 5206.0); ",
                        "U.S. BEA, NIPA Table 1.1.6.", GDP_MEASURE_NOTE)) +
  theme_csis()

save_plot(p_gdp_idx, "gdp_index_au_us.png")

# Growth and level together, for the dashboard's single "GDP" tab
# The level panels (GDP, GDP per person, Productivity) all show % change
# since 2019, the last full year before COVID; the charts start in 2000
# Each panel of the GDP, GDP per person and Productivity charts zooms on its
# own when clicked on the dashboard, so each chart is saved in four versions:
# <stem>.png (both full range), <stem>_zoom.png (growth zoomed),
# <stem>_izoom.png (level zoomed to the years since 2019) and
# <stem>_zoom_izoom.png (both). See theme/chart-hover.lua.
save_zoom_set <- function(df, title, measure, caption, stem, ylim) {
  for (g in c(FALSE, TRUE)) for (i in c(FALSE, TRUE)) {
    p <- growth_and_level(df, title, measure, caption, zoom = g, zoom_twin = g, ylim = ylim, zoom_level = i)
    save_plot(p, paste0(stem, if (g) "_zoom" else "", if (i) "_izoom" else "", ".png"), width = 9, height = 5)
  }
}
p_gdp_both <- growth_and_level(
  bind_rows(gdp_au, gdp_us), "Real GDP, Australia and the United States", "Real GDP",
  paste0("Sources: ABS, Australian National Accounts (cat. no. 5206.0); ",
         "U.S. BEA, NIPA Table 1.1.6.", GDP_MEASURE_NOTE), zoom_twin = TRUE, ylim = c(-1.5, 5.5))
save_plot(p_gdp_both, "gdp_au_us_zoom.png", width = 9, height = 5)
# Full range (every quarter on the scale), shown first on the dashboard;
# clicking the chart switches to the zoomed-in version above
p_gdp_full <- growth_and_level(
  bind_rows(gdp_au, gdp_us), "Real GDP, Australia and the United States", "Real GDP",
  paste0("Sources: ABS, Australian National Accounts (cat. no. 5206.0); ",
         "U.S. BEA, NIPA Table 1.1.6.", GDP_MEASURE_NOTE),
  zoom = FALSE)
save_plot(p_gdp_full, "gdp_au_us.png", width = 9, height = 5)
save_zoom_set(bind_rows(gdp_au, gdp_us), "Real GDP, Australia and the United States", "Real GDP",
              paste0("Sources: ABS, Australian National Accounts (cat. no. 5206.0); ",
                     "U.S. BEA, NIPA Table 1.1.6.", GDP_MEASURE_NOTE), "gdp_au_us", c(-1.5, 5.5))

# A closer look at recent growth: the same year-on-year line from 2022, on its
# own scale, so the quarter-to-quarter volatility since COVID is visible
GROWTH_RECENT_FROM <- as.Date("2022-01-01")
gdp_recent <- bind_rows(gdp_au, gdp_us) |>
  mutate(date = floor_date(date, "quarter")) |>
  arrange(country, date) |> group_by(country) |>
  mutate(yoy = 100 * (value / lag(value, 4) - 1)) |> ungroup() |>
  filter(date >= GROWTH_RECENT_FROM, !is.na(yoy))
qtr_lab <- function(d) paste0(format(d, "%Y"), " Q", (as.integer(format(d, "%m")) - 1) %/% 3 + 1)
p_gdp_recent <- ggplot(gdp_recent, aes(date, yoy, colour = country)) +
  geom_hline(yintercept = 0, colour = csis_colours[["grey"]], linewidth = 0.4) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.8) +
  scale_colour_manual(values = au_us_colours) +
  scale_y_continuous(labels = label_percent(scale = 1, accuracy = 0.5)) +
  scale_x_date(breaks = seq(GROWTH_RECENT_FROM, max(gdp_recent$date), by = "6 months"), labels = qtr_lab) +
  labs(title = "Real GDP growth since 2022, Australia and the United States",
       subtitle = "Quarterly data: % change on the same quarter a year earlier.",
       x = NULL, y = NULL,
       caption = paste0("Sources: ABS, Australian National Accounts (cat. no. 5206.0); ",
                        "U.S. BEA, NIPA Table 1.1.6.", GDP_MEASURE_NOTE)) +
  theme_csis()
save_plot(p_gdp_recent, "gdp_growth_recent_au_us.png")

# Australia: ABS A3606058X (output per hour worked)
# US: BLS PRS84006093, business sector labor productivity (output per hour
# of all workers), index
prod_base_year <- 2015

prod <- bind_rows(
  read_abs_series("A3606058X") |> select(date, value) |> mutate(country = "Australia"),
  bls_q("PRS84006093") |> mutate(country = "United States")
) |>
  index_to(prod_base_year)

stopifnot(n_distinct(prod$country) == 2, !anyNA(prod$base))

p_prod <- prod |>
  filter(date >= as.Date("2000-01-01")) |>
  ggplot(aes(date, index, colour = country)) +
  geom_hline(yintercept = 100, colour = csis_colours[["ltgrey"]],
             linewidth = 0.4, linetype = "dashed") +
  geom_line(linewidth = 0.7) +
  scale_colour_manual(values = au_us_colours) +
  scale_y_continuous(labels = label_number(accuracy = 1)) +
  scale_x_date(date_breaks = "5 years", date_labels = "%Y") +
  labs(title = "Labor productivity, Australia and the United States",
       subtitle = paste0("Output per hour worked. Index, ", prod_base_year, " = 100."),
       x = NULL, y = NULL,
       caption = paste("Sources: ABS, Australian System of National Accounts;",
                       "U.S. Bureau of Labor Statistics, Productivity and Costs.",
                       "\nSeasonally adjusted. Australia: market sector; United States: business sector.")) +
  theme_csis()

save_plot(p_prod, "productivity_au_us.png")

# Productivity levels: GDP per hour worked, whole economy, US$ at 2020 PPPs
# (constant prices), from the OECD Productivity Database. The index above
# shows growth; this shows the gap in levels.
oecd_pdb <- fetch_us(paste0("https://sdmx.oecd.org/public/rest/data/OECD.SDD.TPS,DSD_PDB@DF_PDB,/",
                            "AUS+USA.A.GDPHRS._T.USD_PPP_H.LR.N._Z.PPP?startPeriod=1990&format=csv"),
                     file.path(RAW_DIR, "oecd_gdp_per_hour.csv"))
prod_lv <- utils::read.csv(oecd_pdb) |>
  transmute(country = recode(REF_AREA, AUS = "Australia", USA = "United States"),
            year = as.integer(TIME_PERIOD), value = OBS_VALUE, base = BASE_PER) |>
  arrange(country, year)
stopifnot(n_distinct(prod_lv$country) == 2)
prod_lv_latest <- prod_lv |> group_by(country) |> slice_max(year, n = 1) |> ungroup()

p_prod_lv <- ggplot(prod_lv, aes(year, value, colour = country)) +
  geom_line(linewidth = 0.8) +
  geom_point(data = prod_lv_latest, size = 1.8) +
  geom_text(data = prod_lv_latest, aes(label = sprintf("$%.0f", value)),
            hjust = -0.3, size = 3.2, family = "source_sans", show.legend = FALSE) +
  scale_colour_manual(values = au_us_colours) +
  scale_y_continuous(labels = label_dollar(accuracy = 1), limits = c(0, NA),
                     expand = expansion(mult = c(0, 0.05))) +
  scale_x_continuous(breaks = seq(1990, 2030, 5), expand = expansion(mult = c(0.01, 0.06))) +
  labs(title = "GDP per hour worked, Australia and the United States",
       subtitle = paste0("Whole economy, U.S. dollars at constant ", prod_lv$base[1],
                         " purchasing power parities"),
       x = NULL, y = NULL,
       caption = paste("Source: OECD Productivity Database (GDP per hour worked).",
                       "\nPPPs adjust for price differences, so the same in A$ and US$ views.")) +
  theme_csis()

save_plot(p_prod_lv, "productivity_level_au_us.png")

# Growth and level together, for the dashboard's single "Productivity" tab
# (the PPP dollar level above is kept as its own chart)
# Full range shown first on the dashboard; clicking switches to the zoomed-in
# version (productivity_both_au_us_zoom.png), as for the GDP tabs
prod_caption <- paste("Sources: ABS, Australian System of National Accounts; U.S. Bureau of Labor Statistics, Productivity and Costs.",
                      "\nOutput per hour worked, seasonally adjusted. Australia: market sector; United States: business sector.")
p_prod_both <- growth_and_level(
  prod |> select(date, value, country), "Labor productivity, Australia and the United States",
  "Labor productivity", prod_caption, zoom_twin = TRUE, ylim = c(-2.5, 4.5))
save_plot(p_prod_both, "productivity_both_au_us_zoom.png", width = 9, height = 5)
p_prod_full <- growth_and_level(
  prod |> select(date, value, country), "Labor productivity, Australia and the United States",
  "Labor productivity", prod_caption, zoom = FALSE)
save_plot(p_prod_full, "productivity_both_au_us.png", width = 9, height = 5)
save_zoom_set(prod |> select(date, value, country), "Labor productivity, Australia and the United States",
              "Labor productivity", prod_caption, "productivity_both_au_us", c(-2.5, 4.5))

# Real GDP per person. Australia: ABS GDP per capita, chain volume measures,
# seasonally adjusted (5206.0 Table 1). US: BEA real GDP (A191RX) over
# population (B230RC, NIPA Table 2.1, thousands, midperiod).
pc_au <- read_abs("5206.0", tables = 1) |>
  filter(series == "GDP per capita: Chain volume measures ;",
         series_type == "Seasonally Adjusted") |>
  select(date, value) |> mutate(country = "Australia")
stopifnot(nrow(pc_au) > 0)
pc_us <- inner_join(bea_nipa_q("A191RX"), bea_nipa_q("B230RC"), by = "date",
                    suffix = c("_gdp", "_pop")) |>
  transmute(date, value = value_gdp / value_pop, country = "United States")
pc_idx <- index_to(bind_rows(pc_au, pc_us), gdp_base_year)

p_gdp_pc <- pc_idx |>
  filter(date >= as.Date("2000-01-01")) |>
  ggplot(aes(date, index, colour = country)) +
  geom_hline(yintercept = 100, colour = csis_colours[["ltgrey"]],
             linewidth = 0.4, linetype = "dashed") +
  geom_line(linewidth = 0.7) +
  scale_colour_manual(values = au_us_colours) +
  scale_y_continuous(labels = label_number(accuracy = 1)) +
  scale_x_date(breaks = seq(as.Date("2000-01-01"), Sys.Date(), by = "5 years"), date_labels = "%Y") +
  labs(title = "Real GDP per person, Australia and the United States",
       subtitle = paste0("Index, ", gdp_base_year, " = 100."),
       x = NULL, y = NULL,
       caption = paste0("Sources: ABS, Australian National Accounts (cat. no. 5206.0), Table 1; ",
                        "U.S. BEA, NIPA Tables 1.1.6 and 2.1 (real GDP over population).", GDP_MEASURE_NOTE)) +
  theme_csis()

save_plot(p_gdp_pc, "gdp_per_capita_index_au_us.png")

# Growth and level together, for the dashboard's "GDP per person" tab
# Full range shown first on the dashboard; clicking switches to the zoomed-in
# version (gdp_per_capita_au_us_zoom.png), as for the GDP tab
pc_caption <- paste0("Sources: ABS, Australian National Accounts (cat. no. 5206.0), Table 1; ",
                     "U.S. BEA, NIPA Tables 1.1.6 and 2.1 (real GDP over population).", GDP_MEASURE_NOTE)
p_gdp_pc_both <- growth_and_level(
  bind_rows(pc_au, pc_us), "Real GDP per person, Australia and the United States", "Real GDP per person",
  pc_caption, zoom_twin = TRUE, ylim = c(-2.5, 4.5))
save_plot(p_gdp_pc_both, "gdp_per_capita_au_us_zoom.png", width = 9, height = 5)
p_gdp_pc_full <- growth_and_level(
  bind_rows(pc_au, pc_us), "Real GDP per person, Australia and the United States", "Real GDP per person",
  pc_caption, zoom = FALSE)
save_plot(p_gdp_pc_full, "gdp_per_capita_au_us.png", width = 9, height = 5)
save_zoom_set(bind_rows(pc_au, pc_us), "Real GDP per person, Australia and the United States", "Real GDP per person",
              pc_caption, "gdp_per_capita_au_us", c(-2.5, 4.5))


# 3. GVA by industry ------------------------------------------------------

# 5206.0 Table 45: GVA by industry, current prices, quarterly. Keeps the 19
# ANZSIC divisions, i.e. series labelled with a division letter, e.g.
# "Mining (B) ;". Ownership of dwellings and the all-industries total have no
# division letter, so they drop out here.
gva <- read_abs("5206.0", tables = 45) |>
  filter(series_type == "Seasonally Adjusted",
         grepl("\\([A-S]\\)", series),
         !grepl("\\(\\d{2,}\\)", series),       # no subdivisions
         !is.na(value)) |>
  transmute(date,
            industry = trimws(sub("\\s*\\([A-S]\\).*$", "", series)),
            value) |>
  summarise(value = max(value), .by = c(date, industry))

stopifnot(n_distinct(gva$industry) == 19)

# Industry shares, Australia vs US, from harmonised data: OECD national
# accounts, value added by economic activity (Table 6A, ISIC Rev.4), current
# prices, national currency. ABS and BEA each classify their industries into
# ISIC for the OECD, so the two countries' industries line up without a
# concordance of ours. Government-run schools and hospitals count as
# education and health in both countries (classified by activity, not owner).
#
# Australia's OECD years are financial years labelled by the year they start
# (OECD "2024" = 2024-25, which matches ABS 5204.0 to within revisions).
# Owner-occupied housing (ISIC L68A, imputed rent) is left out, so shares are
# of the rest of value added and sum to 100%.
oecd_va <- fetch_us(paste0("https://sdmx.oecd.org/public/rest/data/OECD.SDD.NAD,DSD_NAMAIN10@DF_TABLE6,/",
                           "A.AUS+USA.S1.S1.B1G.........?startPeriod=2015&format=csv"),
                    file.path(RAW_DIR, "oecd_value_added_by_activity.csv"))
va <- utils::read.csv(oecd_va, stringsAsFactors = FALSE) |>
  filter(UNIT_MEASURE == "XDC", PRICE_BASE == "V") |>
  transmute(country = recode(REF_AREA, AUS = "Australia", USA = "United States"),
            year = as.integer(TIME_PERIOD), activity = ACTIVITY, value = OBS_VALUE) |>
  distinct(country, year, activity, .keep_all = TRUE)

# The 19 groups: ISIC sections, with electricity and water/waste together (as
# in ANZSIC), trade split into wholesale (incl. motor vehicle trade) and
# retail, and real estate without owner-occupied housing.
IND_GROUPS <- tribble(
  ~group,                                         ~parts,
  "Agriculture, forestry and fishing",            "A",
  "Mining",                                       "B",
  "Manufacturing",                                "C",
  "Electricity, gas, water and waste",            "D+E",
  "Construction",                                 "F",
  "Wholesale and motor vehicle trade",            "G-G47",
  "Retail trade",                                 "G47",
  "Transport and storage",                        "H",
  "Accommodation and food",                       "I",
  "Information and communication",               "J",
  "Finance and insurance",                        "K",
  "Real estate (excluding owner-occupied housing)", "L-L68A",
  "Professional, scientific and technical",       "M",
  "Administrative and support",                   "N",
  "Public administration and defense",            "O",
  "Education",                                    "P",
  "Health and social work",                       "Q",
  "Arts and recreation",                          "R",
  "Other services",                               "S"
)

group_value <- function(d, parts) {
  v <- function(a) { x <- d$value[d$activity == a]; if (length(x)) x else 0 }
  if (grepl("-", parts)) { p <- strsplit(parts, "-")[[1]]; v(p[1]) - v(p[2]) }
  else sum(vapply(strsplit(parts, "\\+")[[1]], v, numeric(1)))
}

# Latest year both countries have every section
ind_yr <- va |>
  filter(activity %in% c("A", "B", "C", "D", "F", "G", "G47", "L", "L68A", "O", "P", "Q", "S")) |>
  count(country, year) |> filter(n == 13) |> count(year) |> filter(n == 2) |>
  pull(year) |> max()

ind_share <- va |>
  filter(year == ind_yr) |>
  group_by(country) |>
  group_modify(function(d, k) tibble(group = IND_GROUPS$group,
                                     value = vapply(IND_GROUPS$parts, function(p) group_value(d, p), numeric(1)))) |>
  mutate(share = 100 * value / sum(value)) |>
  ungroup()
stopifnot("OECD industry groups did not add up" = all(ind_share$value >= 0),
          nrow(ind_share) == 38)
# Check: the 19 groups plus owner-occupied housing cover the OECD total
chk <- va |> filter(year == ind_yr, activity %in% c("_T", "L68A")) |>
  tidyr::pivot_wider(names_from = activity, values_from = value) |>
  left_join(ind_share |> group_by(country) |> summarise(groups = sum(value)), by = "country") |>
  mutate(gap = abs((groups + L68A) / `_T` - 1))
print(chk)
if (any(chk$gap > 0.01)) warning("OECD industry groups differ from the total by more than 1%")

au_yr_lab <- sprintf("%d-%02d", ind_yr, (ind_yr + 1) %% 100)   # Australia's financial year

# Ordered by the gap between the two countries, largest gap at the top (Dec 2026)
ind_order <- ind_share |> select(country, group, share) |>
  tidyr::pivot_wider(names_from = country, values_from = share) |>
  arrange(abs(Australia - `United States`)) |> pull(group)
ind_sub <- function(y) sprintf("Share of value added, %d-%02d (Australia) and %d (U.S.)",
                               y, (y + 1) %% 100, y)
p_ind <- ind_share |>
  mutate(group = factor(group, levels = ind_order),
         country = factor(country, levels = c("United States", "Australia"))) |>
  ggplot(aes(share, group, fill = country)) +
  geom_col(position = position_dodge(width = 0.92), width = 0.9) +   # shares are in the hover pop-ups
  scale_fill_manual(values = au_us_colours, breaks = c("Australia", "United States")) +
  scale_x_continuous(labels = label_percent(scale = 1, accuracy = 1), breaks = seq(0, 30, 2),
                     expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Industry shares of the economy, Australia and the United States",
       subtitle = ind_sub(ind_yr),
       x = NULL, y = NULL,
       caption = paste0("Source: OECD National Accounts, value added by economic activity (Table 6A, ISIC Rev.4), ",
                        "from ABS and BEA data.\nIndustries are classified by activity in both countries, so ",
                        "government-run schools and hospitals are in Education and Health.\n",
                        "Owner-occupied housing (imputed rent) is excluded; the 19 groups sum to 100%. Current prices. Sorted by the gap between the two countries.\n",
                        sprintf("Australia: financial year %s; United States: calendar %d.", au_yr_lab, ind_yr))) +
  theme_csis() +
  theme_bars +
  # Shown half-width on the dashboard, so industry names, values and legend are enlarged
  theme(axis.text.y = element_text(size = rel(1.15), colour = csis_colours[["grey"]]),
        axis.text.x = element_text(size = rel(1.05), colour = csis_colours[["grey"]]),
        legend.text = element_text(size = rel(1.1)))

save_plot(p_ind, "industry_shares_au_us.png", width = 8.5, height = 8)
readr::write_csv(ind_share |> mutate(year = ind_yr, australia_year = au_yr_lab), "industry_shares_au_us.csv")


# Contributions to through-the-year growth: each group's 4-quarter change over
# the total 4 quarters earlier, so the contributions add up to total growth.
gva_groups <- gva |>
  mutate(group = case_when(
    grepl("Mining", industry)                                              ~ "Mining",
    grepl("Manufact|Construct|Agricult|Electricity", industry)             ~ "Goods-producing",
    grepl("Financ|Profession|Rental|Administrative|Information", industry) ~ "Business services",
    grepl("Health|Education|Public admin", industry)                       ~ "Public and social",
    TRUE                                                                   ~ "Other services"
  )) |>
  group_by(date, group) |>
  summarise(value = sum(value), .groups = "drop")

gva_total <- gva_groups |>
  group_by(date) |>
  summarise(total = sum(value), .groups = "drop")

contrib <- gva_groups |>
  left_join(gva_total, by = "date") |>
  arrange(group, date) |>
  group_by(group) |>
  mutate(contribution = 100 * (value - lag(value, 4)) / lag(total, 4)) |>
  ungroup() |>
  filter(!is.na(contribution)) |>
  mutate(group = factor(group, levels = c("Mining", "Goods-producing", "Business services",
                                          "Public and social", "Other services")))

contrib_total <- contrib |>
  group_by(date) |>
  summarise(total = sum(contribution), .groups = "drop")

contrib_start <- as.Date("2015-01-01")

p_contrib <- contrib |>
  filter(date >= contrib_start) |>
  ggplot(aes(date, contribution, fill = group)) +
  geom_col(width = 80) +
  geom_line(data = filter(contrib_total, date >= contrib_start),
            aes(date, total), inherit.aes = FALSE,
            colour = csis_colours[["navy"]], linewidth = 0.6) +
  geom_hline(yintercept = 0, colour = csis_colours[["grey"]], linewidth = 0.4) +
  scale_fill_csis() +
  scale_y_continuous(labels = label_percent(scale = 1, accuracy = 1)) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  labs(title = "Contributions to nominal GVA growth",
       subtitle = "Through the year",
       x = NULL, y = NULL,
       caption = paste("Source: ABS, Australian National Accounts (cat. no. 5206.0),",
                       "Table 45. Excludes ownership of dwellings. Current prices, seasonally adjusted.")) +
  theme_csis()

save_plot(p_contrib, "gva_p_contrib.png", width = 9, height = 5)


# 5. Relative size --------------------------------------------------------

# One source for Australia's GDP in all three size charts: ABS current-price
# GDP (5206.0, original, the four quarters of the calendar year), converted
# at the RBA's average A$/US$ rate for the year. The US is from BEA
# (A191RC, current dollars, annual average of the quarterly annual rates).
au_gdp_cy <- read_abs_series("A2302467A") |>
  mutate(year = year(date)) |>
  group_by(year) |>
  filter(n() == 4) |>
  summarise(aud_bn = sum(value) / 1000, .groups = "drop") |>
  mutate(usd_tn = aud_bn * fx_calendar_year(year) / 1000)
us_gdp_cy <- bea_nipa_q("A191RC") |>
  mutate(year = year(date)) |>
  group_by(year) |>
  filter(n() == 4) |>
  summarise(usd_tn = mean(value) / 1e6, .groups = "drop")
au_gdp_usd_tn <- function(yr) au_gdp_cy$usd_tn[au_gdp_cy$year == yr]
# Australia's GDP is in A$; only the US$ view converts it (at the RBA's average rate for the year)
GDP_SRC_AU <- function(cur) if (cur == "USD") "ABS (cat. no. 5206.0), converted to US$ at the RBA's average rate for the year" else "ABS (cat. no. 5206.0)"

# GDP per capita at PPP (World Bank): international dollars, no market rate
wb <- WDI(country = c("AU", "US"),
          indicator = c(pcap_ppp = "NY.GDP.PCAP.PP.CD"),   # GDP per capita, PPP
          extra = FALSE)

size_yr <- wb |>
  filter(!is.na(pcap_ppp)) |>
  count(year) |>
  filter(n == 2, year %in% au_gdp_cy$year, year %in% us_gdp_cy$year) |>
  pull(year) |>
  max()

size <- wb |> filter(year == size_yr) |>
  mutate(gdp_usd = 1e12 * if_else(country == "Australia", au_gdp_usd_tn(size_yr),
                                  us_gdp_cy$usd_tn[us_gdp_cy$year == size_yr]))
stopifnot(nrow(size) == 2)

with(size, cat(sprintf("U.S. is %.1fx Australia in aggregate, %.2fx per capita (PPP)\n",
                       gdp_usd[country == "United States"] / gdp_usd[country == "Australia"],
                       pcap_ppp[country == "United States"] / pcap_ppp[country == "Australia"])))

size_bar <- function(d, label_fmt, x_labels, subtitle) {
  d |>
    mutate(country = reorder(country, v)) |>
    ggplot(aes(v, country, fill = country)) +
    geom_col(width = 0.6, show.legend = FALSE) +   # values are in the hover pop-ups
    scale_fill_manual(values = au_us_colours) +
    scale_x_continuous(labels = x_labels, expand = expansion(mult = c(0, 0.25))) +
    labs(subtitle = subtitle, x = NULL, y = NULL) +
    theme_csis() +
    theme_bars
}

# Drawn twice. The source is in US$; the A$ version converts aggregate GDP at
# the year's average rate. GDP per capita at PPP is in international dollars,
# which have no market exchange rate, so that panel is the same in both.
make_size <- function(cur) {
  conv  <- if (cur == "AUD") 1 / fx_calendar_year(size_yr) else 1
  sym   <- cur_sym[[cur]]
  p_agg  <- size_bar(size |> mutate(v = gdp_usd * conv / 1e12), paste0(sym, "%.1ftn"),
                     label_number(prefix = sym, suffix = "tn"), paste0("Aggregate GDP, current ", sym))
  p_pcap <- size_bar(size |> mutate(v = pcap_ppp / 1e3), "$%.0fk",
                     label_number(prefix = "$", suffix = "k"), "GDP per person, PPP (international dollars)")

  (p_agg | p_pcap) +
    plot_annotation(
      title   = "Aggregate GDP and GDP per person, Australia and the United States",
      caption = paste0("Sources: Aggregate GDP, ", GDP_SRC_AU(cur), " for Australia and U.S. BEA; GDP per person, ",
                       "World Bank World Development Indicators (PPP, current international dollars). ", size_yr, " data.",
                       if (cur == "AUD") fx_note_aud_from_usd else ""),
      theme   = theme_csis()
    )
}

save_both(make_size, "au_us_size.png", save_plot, width = 10, height = 3.8)

# Australia against US states. BEA regional accounts, SAGDP2 (GDP by state,
# millions of current dollars, annual), line 1 = all industry total.
sagdp_zip <- fetch_us("https://apps.bea.gov/regional/zip/SAGDP.zip",
                      file.path(RAW_DIR, "bea_SAGDP.zip"))
sagdp_csv <- grep("^SAGDP2__ALL_AREAS_.*\\.csv$", utils::unzip(sagdp_zip, list = TRUE)$Name, value = TRUE)
stopifnot("SAGDP2 all-areas file not found in SAGDP.zip" = length(sagdp_csv) == 1)
sagdp <- utils::read.csv(unz(sagdp_zip, sagdp_csv), colClasses = "character", check.names = FALSE)

state_gdp <- sagdp |>
  filter(trimws(LineCode) == "1", GeoName %in% state.name) |>
  select(GeoName, matches("^[0-9]{4}$")) |>
  pivot_longer(-GeoName, names_to = "year", values_to = "gdp") |>
  transmute(state = GeoName, year = as.integer(year),
            gdp = suppressWarnings(as.numeric(gdp))) |>
  filter(!is.na(gdp))
stopifnot(nrow(state_gdp) > 0)
message("States retrieved: ", n_distinct(state_gdp$state), " of 50")

states_yr <- max(state_gdp$year)

au_yr  <- min(states_yr, max(au_gdp_cy$year))
au_val <- au_gdp_usd_tn(au_yr)

comb <- state_gdp |>
  filter(year == states_yr) |>
  transmute(name = state, value = gdp / 1e6, is_au = FALSE) |>   # $m -> $tn
  bind_rows(data.frame(name = "Australia", value = au_val, is_au = TRUE)) |>
  arrange(desc(value)) |>
  mutate(rank = row_number())

nearest <- comb |>
  filter(!is_au) |>
  slice_min(abs(value - au_val), n = 1) |>
  pull(name)
message(sprintf("Australia %.2f tn (%d), closest state: %s", au_val, au_yr, nearest))

states_plot <- comb |>
  filter(rank <= 15 | is_au) |>
  arrange(value) |>
  mutate(name = factor(name, levels = name))

ordinal <- function(n) {
  suffix <- if (n %% 100 %in% 11:13) "th"
  else switch(as.character(n %% 10), "1" = "st", "2" = "nd", "3" = "rd", "th")
  paste0(n, suffix)
}

# "fourth" rather than "4th", up to tenth
ordinal_word <- function(n) if (n <= 10) c("first", "second", "third", "fourth", "fifth", "sixth",
                                           "seventh", "eighth", "ninth", "tenth")[n] else ordinal(n)

# Drawn twice; the source is in US$, the A$ version uses the year's average rate.
make_states <- function(cur) {
  conv <- if (cur == "AUD") 1 / fx_calendar_year(states_yr) else 1
  sym  <- cur_sym[[cur]]
  d <- states_plot |> mutate(value = value * conv)
  # Value labels on Australia and the states either side of it (Dec 2026)
  i <- which(levels(d$name) == "Australia")
  lab <- d |> filter(name %in% levels(d$name)[intersect(c(i - 1, i, i + 1), seq_along(levels(d$name)))])
  au_rank <- sum(d$value > d$value[d$is_au]) + 1
  ggplot(d, aes(value, name, fill = is_au)) +
  geom_col(width = 0.72) +                     # other values are in the hover pop-ups (below)
  geom_text(data = lab, aes(label = paste0(sym, sprintf("%.1f", value), "tn")), hjust = -0.12,
            size = 4.2, family = "source_sans", colour = csis_colours[["grey"]]) +
  scale_fill_manual(values = c(`TRUE`  = csis_colours[["navy"]],
                               `FALSE` = csis_colours[["red"]]), guide = "none") +   # US states red, Australia navy
  scale_x_continuous(labels = label_number(prefix = sym, suffix = "tn", accuracy = 1),
                     expand = expansion(mult = c(0, 0.07))) +
  labs(title = "GDP of Australia and U.S. states",
       subtitle = paste0("GDP, current ", sym, ", ", states_yr, ". Australia would rank ", ordinal_word(au_rank),
                         " among U.S. states."),
       x = NULL, y = NULL,
       caption = paste0("Sources: U.S. BEA, GDP by state (SAGDP2); ", GDP_SRC_AU(cur), " for Australia.",
                        if (au_yr != states_yr) paste0(" Australia ", au_yr, ".") else "",
                        if (cur == "AUD") fx_note_aud_from_usd else "")) +
  theme_csis() +
  theme_bars +
  # Shown half-width on the dashboard, so state names and values are enlarged
  theme(axis.text.y = element_text(size = rel(1.15), colour = csis_colours[["grey"]]),
        axis.text.x = element_text(size = rel(1.05), colour = csis_colours[["grey"]]))
}

save_both(make_states, "au_vs_us_states.png", save_plot, width = 8, height = 6)
for (cur in c("AUD", "USD")) {
  f <- if (cur == "USD") usd_file("au_vs_us_states.png") else "au_vs_us_states.png"
  write_hover(make_states(cur), f, width = 8, height = 6, dpi = DPI,
              spots = hbar_spots(function(cat, series, v)
                sprintf("<b>%s</b><br>GDP %d: %s%.1ftn", tools::toTitleCase(tolower(cat)), states_yr, cur_sym[[cur]], v)))
}

# Australia's GDP rank among the 38 OECD members (World Bank, current US$)
oecd_members <- c(
  AU = "Australia", AT = "Austria", BE = "Belgium", CA = "Canada",
  CL = "Chile", CO = "Colombia", CR = "Costa Rica", CZ = "Czechia",
  DK = "Denmark", EE = "Estonia", FI = "Finland", FR = "France",
  DE = "Germany", GR = "Greece", HU = "Hungary", IS = "Iceland",
  IE = "Ireland", IL = "Israel", IT = "Italy", JP = "Japan",
  KR = "Korea", LV = "Latvia", LT = "Lithuania", LU = "Luxembourg",
  MX = "Mexico", NL = "Netherlands", NZ = "New Zealand", NO = "Norway",
  PL = "Poland", PT = "Portugal", SK = "Slovak Republic", SI = "Slovenia",
  ES = "Spain", SE = "Sweden", CH = "Switzerland", TR = "Türkiye",
  GB = "United Kingdom", US = "United States"
)

wb_oecd <- WDI(country = "all", indicator = c(gdp_usd = "NY.GDP.MKTP.CD"),
               start = 2020, end = year(Sys.Date()), extra = FALSE) |>
  filter(iso2c %in% names(oecd_members), !is.na(gdp_usd)) |>
  transmute(code    = iso2c,
            country = unname(oecd_members[iso2c]),
            year    = as.integer(year),
            gdp_usd = as.numeric(gdp_usd)) |>
  distinct(code, year, .keep_all = TRUE)

# latest year with data for every member
full_years <- wb_oecd |>
  count(year) |>
  filter(n == length(oecd_members)) |>
  pull(year)
if (!length(full_years)) stop("No year has GDP for all 38 OECD members; move the start year back.")
oecd_yr <- max(full_years)

# Australia from the ABS, as in the other two charts (World Bank for the rest)
au_oecd_wb <- wb_oecd$gdp_usd[wb_oecd$code == "AU" & wb_oecd$year == oecd_yr]
if (length(au_gdp_usd_tn(oecd_yr)))
  wb_oecd$gdp_usd[wb_oecd$code == "AU" & wb_oecd$year == oecd_yr] <- 1e12 * au_gdp_usd_tn(oecd_yr)
message(sprintf("Australia %d: ABS/RBA US$%.3ftn vs World Bank US$%.3ftn",
                oecd_yr, au_gdp_usd_tn(oecd_yr), au_oecd_wb / 1e12))

ranked <- wb_oecd |>
  filter(year == oecd_yr) |>
  arrange(desc(gdp_usd)) |>
  mutate(rank = row_number(), is_au = country == "Australia",
         who = case_when(is_au ~ "au", country == "United States" ~ "us", TRUE ~ "other"))

stopifnot(nrow(ranked) == length(oecd_members), sum(ranked$is_au) == 1)

au_rank <- ranked$rank[ranked$is_au]

message(sprintf("Australia is the %s-largest OECD economy in %d (US$%.2f tn)",
                ordinal(au_rank), oecd_yr, ranked$gdp_usd[ranked$is_au] / 1e12))

oecd_plot <- ranked |>
  filter(rank <= 15 | is_au) |>
  arrange(gdp_usd) |>
  mutate(country_label = factor(paste0(rank, ". ", country),
                                levels = paste0(rank, ". ", country)))

# Drawn twice; the source is in US$, the A$ version uses the year's average
# rate (one rate for every country, so the ranking is unchanged).
make_oecd_rank <- function(cur) {
  conv <- if (cur == "AUD") 1 / fx_calendar_year(oecd_yr) else 1
  sym  <- cur_sym[[cur]]
  d <- oecd_plot |> mutate(v = gdp_usd * conv / 1e12)
  ggplot(d, aes(v, country_label, fill = who)) +
  geom_col(width = 0.72) +
  geom_text(data = filter(d, who != "other"),
            aes(label = paste0(sym, number(v, accuracy = 0.1), "tn")),
            hjust = -0.15, size = 3.1, family = "source_sans",
            colour = csis_colours[["grey"]]) +
  scale_fill_manual(values = c(au = csis_colours[["navy"]], us = csis_colours[["red"]],
                               other = csis_colours[["ltgrey"]]), guide = "none") +
  scale_x_continuous(labels = label_dollar(prefix = sym, suffix = "tn", accuracy = 1),
                     expand = expansion(mult = c(0, 0.32))) +                # room for the U.S. value label
  labs(hover_accuracy = 0.1, title = "Largest OECD economies by nominal GDP",
       subtitle = paste0("Nominal GDP, current ", sym, ", ", oecd_yr,
                         ". Ranking is among all 38 OECD members."),
       x = NULL, y = NULL,
       caption = paste0("Sources: World Bank World Development Indicators (GDP, current US$); OECD membership list.",
                        "\nAustralia: ", GDP_SRC_AU(cur), ".",
                       if (cur == "AUD") fx_note_aud_from_usd else "")) +
  theme_csis() +
  theme_bars
}

save_both(make_oecd_rank, "oecd_gdp_rank_australia.png", save_plot, width = 8, height = 6.2)

# GDP per person at purchasing power parity, all 38 OECD members (World Bank,
# current international dollars). PPPs adjust for price differences, so there
# is one version for both the A$ and US$ views.
wb_pc <- WDI(country = names(oecd_members), indicator = c(pc_ppp = "NY.GDP.PCAP.PP.CD"),
             start = 2020, end = year(Sys.Date()), extra = FALSE) |>
  filter(iso2c %in% names(oecd_members), !is.na(pc_ppp)) |>
  transmute(code = iso2c, country = unname(oecd_members[iso2c]),
            year = as.integer(year), pc_ppp = as.numeric(pc_ppp)) |>
  distinct(code, year, .keep_all = TRUE)
pc_years <- wb_pc |> count(year) |> filter(n == length(oecd_members)) |> pull(year)
if (!length(pc_years)) stop("No year has GDP per person (PPP) for all 38 OECD members.")
pc_oecd_yr <- max(pc_years)

ranked_pc <- wb_pc |>
  filter(year == pc_oecd_yr) |>
  arrange(desc(pc_ppp)) |>
  mutate(rank = row_number(),
         who = case_when(country == "Australia" ~ "au", country == "United States" ~ "us", TRUE ~ "other"))
stopifnot(nrow(ranked_pc) == length(oecd_members))
message(sprintf("GDP per person (PPP) %d: Australia %s, United States %s of 38 OECD members",
                pc_oecd_yr, ordinal(ranked_pc$rank[ranked_pc$who == "au"]),
                ordinal(ranked_pc$rank[ranked_pc$who == "us"])))

p_oecd_pc <- ranked_pc |>
  filter(rank <= 15 | who != "other") |>
  arrange(pc_ppp) |>
  mutate(country_label = factor(paste0(rank, ". ", country), levels = paste0(rank, ". ", country))) |>
  ggplot(aes(pc_ppp / 1000, country_label, fill = who)) +
  geom_col(width = 0.72) +
  geom_text(data = ~ filter(.x, who != "other"),
            aes(label = paste0("$", number(pc_ppp / 1000, accuracy = 0.1), "k")),
            hjust = -0.15, size = 3.1, family = "source_sans", colour = csis_colours[["grey"]]) +
  scale_fill_manual(values = c(au = csis_colours[["navy"]], us = csis_colours[["red"]],
                               other = csis_colours[["ltgrey"]]), guide = "none") +
  scale_x_continuous(labels = label_dollar(suffix = "k", accuracy = 1),
                     expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Largest OECD economies by GDP per person",
       subtitle = paste0("Current international $ at purchasing power parity, ", pc_oecd_yr,
                         ". Ranking is among all 38 OECD members."),
       x = NULL, y = NULL,
       caption = "Source: World Bank World Development Indicators (GDP per capita, PPP, current international $).") +
  theme_csis() +
  theme_bars

save_plot(p_oecd_pc, "oecd_gdp_per_person_ppp.png", width = 8, height = 6.2)

# Both rankings in one image, for the dashboard's "OECD comparison" tab
# Dec 2026: the two rankings side by side at 9.5 x 5.5 inches (they were one
# above the other at 8 x 11, which the dashboard shrank to about a third of
# its size, so the text was much smaller than on the other charts)
make_oecd_both <- function(cur) {
  r <- make_oecd_rank(cur)
  wrap <- function(x) paste(strwrap(x, 50), collapse = "\n")
  ((r + labs(title = "Nominal GDP", subtitle = wrap(sub("^Nominal GDP, current", "Current", sub("\\. Ranking is among all 38 OECD members\\.$", "", r$labels$subtitle))),
            caption = NULL)) |
    (p_oecd_pc + labs(title = "GDP per person",
                      subtitle = wrap(sub("\\. Ranking is among all 38 OECD members\\.$", "", p_oecd_pc$labels$subtitle)),
                      caption = NULL))) +
    plot_annotation(title = "Largest OECD economies",
                    subtitle = "Ranked among the 38 OECD members",
                    caption = paste0(r$labels$caption,
                                     "\nGDP per person: World Bank WDI (GDP per capita, PPP, current international $). These are international dollars at purchasing power parity, so they do not change with the A$/US$ toggle."),
                    theme = theme_csis())
}
save_both(make_oecd_both, "oecd_comparison.png", save_plot, width = 9.5, height = 5.5)

# Earlier years of the "Economy in Latest Year" charts (Dec 2026 trial) --------
# For the dashboard's year menu: each of the four charts is drawn again for
# every earlier year from YEAR_FROM that has complete data, as
# <chart>_<year>.png (and its US$ twin, data CSV and hover map). The charts
# above stay the latest year, which the dashboard shows first. The page reads
# the list of years from Economy/year_versions.csv.
YEAR_FROM <- 2015
year_rows <- list()
with_vars <- function(f, vars) {                 # run a chart-drawing function with its year's data
  e <- list2env(vars, parent = environment(f)); environment(f) <- e; f
}

# GDP of Australia and U.S. states
for (y in sort(unique(state_gdp$year))) {
  if (y < YEAR_FROM || y >= states_yr || !length(au_gdp_usd_tn(y))) next
  av <- au_gdp_usd_tn(y)
  cb <- state_gdp |> filter(year == y) |> transmute(name = state, value = gdp / 1e6, is_au = FALSE) |>
    bind_rows(data.frame(name = "Australia", value = av, is_au = TRUE)) |>
    arrange(desc(value)) |> mutate(rank = row_number())
  sp <- cb |> filter(rank <= 15 | is_au) |> arrange(value) |> mutate(name = factor(name, levels = name))
  mk <- with_vars(make_states, list(states_yr = y, au_yr = y, states_plot = sp))
  file <- sprintf("au_vs_us_states_%d.png", y)
  save_both(mk, file, save_plot, width = 8, height = 6)
  for (cur in c("AUD", "USD")) {
    f <- if (cur == "USD") usd_file(file) else file
    write_hover(mk(cur), f, width = 8, height = 6, dpi = DPI,
                spots = hbar_spots(function(cat, series, v)
                  sprintf("<b>%s</b><br>GDP %d: %s%.1ftn", tools::toTitleCase(tolower(cat)), y, cur_sym[[cur]], v)))
  }
  year_rows[[length(year_rows) + 1]] <- data.frame(chart = "au_vs_us_states", year = y)
}

# Aggregate GDP and GDP per person
wb_all <- wb |> filter(!is.na(pcap_ppp)) |> count(year) |> filter(n == 2) |> pull(year)
for (y in wb_all) {
  if (y < YEAR_FROM || y >= size_yr || !length(au_gdp_usd_tn(y)) || !any(us_gdp_cy$year == y)) next
  sz <- wb |> filter(year == y) |>
    mutate(gdp_usd = 1e12 * if_else(country == "Australia", au_gdp_usd_tn(y), us_gdp_cy$usd_tn[us_gdp_cy$year == y]))
  if (nrow(sz) != 2) next
  mk <- with_vars(make_size, list(size_yr = y, size = sz))
  save_both(mk, sprintf("au_us_size_%d.png", y), save_plot, width = 10, height = 3.8)
  year_rows[[length(year_rows) + 1]] <- data.frame(chart = "au_us_size", year = y)
}

# Largest OECD economies (nominal GDP and GDP per person)
wb_oecd_y <- WDI(country = "all", indicator = c(gdp_usd = "NY.GDP.MKTP.CD"), start = YEAR_FROM, end = oecd_yr, extra = FALSE) |>
  filter(iso2c %in% names(oecd_members), !is.na(gdp_usd)) |>
  transmute(code = iso2c, country = unname(oecd_members[iso2c]), year = as.integer(year), gdp_usd = as.numeric(gdp_usd)) |>
  distinct(code, year, .keep_all = TRUE)
wb_pc_y <- WDI(country = names(oecd_members), indicator = c(pc_ppp = "NY.GDP.PCAP.PP.CD"), start = YEAR_FROM, end = pc_oecd_yr, extra = FALSE) |>
  filter(iso2c %in% names(oecd_members), !is.na(pc_ppp)) |>
  transmute(code = iso2c, country = unname(oecd_members[iso2c]), year = as.integer(year), pc_ppp = as.numeric(pc_ppp)) |>
  distinct(code, year, .keep_all = TRUE)
pc_plot_for <- function(rp, yr) {
  rp |>
    filter(rank <= 15 | who != "other") |> arrange(pc_ppp) |>
    mutate(country_label = factor(paste0(rank, ". ", country), levels = paste0(rank, ". ", country))) |>
    ggplot(aes(pc_ppp / 1000, country_label, fill = who)) +
    geom_col(width = 0.72) +
    geom_text(data = ~ filter(.x, who != "other"), aes(label = paste0("$", number(pc_ppp / 1000, accuracy = 0.1), "k")),
              hjust = -0.15, size = 3.1, family = "source_sans", colour = csis_colours[["grey"]]) +
    scale_fill_manual(values = c(au = csis_colours[["navy"]], us = csis_colours[["red"]], other = csis_colours[["ltgrey"]]), guide = "none") +
    scale_x_continuous(labels = label_dollar(suffix = "k", accuracy = 1), expand = expansion(mult = c(0, 0.12))) +
    labs(title = "Largest OECD economies by GDP per person",
         subtitle = paste0("Current international $ at purchasing power parity, ", yr, ". Ranking is among all 38 OECD members."),
         x = NULL, y = NULL, caption = "Source: World Bank World Development Indicators (GDP per capita, PPP, current international $).") +
    theme_csis() + theme_bars
}
for (y in YEAR_FROM:(oecd_yr - 1)) {
  g <- wb_oecd_y |> filter(year == y); p <- wb_pc_y |> filter(year == y)
  if (nrow(g) != length(oecd_members) || nrow(p) != length(oecd_members)) next
  if (length(au_gdp_usd_tn(y))) g$gdp_usd[g$code == "AU"] <- 1e12 * au_gdp_usd_tn(y)
  rk <- g |> arrange(desc(gdp_usd)) |>
    mutate(rank = row_number(), is_au = country == "Australia",
           who = case_when(is_au ~ "au", country == "United States" ~ "us", TRUE ~ "other"))
  op <- rk |> filter(rank <= 15 | is_au) |> arrange(gdp_usd) |>
    mutate(country_label = factor(paste0(rank, ". ", country), levels = paste0(rank, ". ", country)))
  rp <- p |> arrange(desc(pc_ppp)) |>
    mutate(rank = row_number(), who = case_when(country == "Australia" ~ "au", country == "United States" ~ "us", TRUE ~ "other"))
  mk_rank <- with_vars(make_oecd_rank, list(oecd_yr = y, oecd_plot = op))
  mk <- with_vars(make_oecd_both, list(make_oecd_rank = mk_rank, p_oecd_pc = pc_plot_for(rp, y)))
  save_both(mk, sprintf("oecd_comparison_%d.png", y), save_plot, width = 9.5, height = 5.5)
  year_rows[[length(year_rows) + 1]] <- data.frame(chart = "oecd_comparison", year = y)
}

# Industry shares of the economy
ind_years <- va |>
  filter(activity %in% c("A", "B", "C", "D", "F", "G", "G47", "L", "L68A", "O", "P", "Q", "S")) |>
  count(country, year) |> filter(n == 13) |> count(year) |> filter(n == 2) |> pull(year)
for (y in ind_years) {
  if (y < YEAR_FROM || y >= ind_yr) next
  sh <- va |> filter(year == y) |> group_by(country) |>
    group_modify(function(d, k) tibble(group = IND_GROUPS$group,
                                       value = vapply(IND_GROUPS$parts, function(p) group_value(d, p), numeric(1)))) |>
    mutate(share = 100 * value / sum(value)) |> ungroup()
  if (any(sh$value < 0) || nrow(sh) != 38) next
  lab <- sprintf("%d-%02d", y, (y + 1) %% 100)
  p <- p_ind %+% (sh |> mutate(group = factor(group, levels = ind_order),
                               country = factor(country, levels = c("United States", "Australia")))) +
    labs(subtitle = ind_sub(y),
         caption = sub("Australia: financial year [0-9]{4}-[0-9]{2}; United States: calendar [0-9]{4}\\.",
                       sprintf("Australia: financial year %s; United States: calendar %d.", lab, y), p_ind$labels$caption))
  save_plot(p, sprintf("industry_shares_au_us_%d.png", y), width = 8.5, height = 8)
  year_rows[[length(year_rows) + 1]] <- data.frame(chart = "industry_shares_au_us", year = y)
}

# The latest year of each, then every earlier year drawn above
yv <- rbind(data.frame(chart = c("au_vs_us_states", "au_us_size", "oecd_comparison", "industry_shares_au_us"),
                       year = c(states_yr, size_yr, max(oecd_yr, pc_oecd_yr), ind_yr), latest = TRUE),
            if (length(year_rows)) cbind(do.call(rbind, year_rows), latest = FALSE))
readr::write_csv(yv[order(yv$chart, -yv$year), ], "year_versions.csv")
message("Year versions: ", paste(sprintf("%s %d-%d", unique(yv$chart),
                                         tapply(yv$year, yv$chart, min)[unique(yv$chart)],
                                         tapply(yv$year, yv$chart, max)[unique(yv$chart)]), collapse = "; "))

# Government debt (Dec 2026) ----------------------------------------------
# General government gross debt, % of GDP, from the IMF World Economic Outlook
# (latest edition, via the IMF DataMapper API; series GGXWDG_NGDP). Years up to
# the last complete calendar year are drawn solid; the WEO's projections after
# that are dashed. Australia's figures are for financial years as the IMF
# reports them (the year ending June), the U.S. calendar years.
imf_debt_file <- fetch_us("https://www.imf.org/external/datamapper/api/v1/GGXWDG_NGDP/AUS/USA",
                          file.path(RAW_DIR, "imf_weo_gov_debt.json"))
imf_debt_raw <- jsonlite::fromJSON(imf_debt_file)$values$GGXWDG_NGDP
debt <- bind_rows(lapply(names(c(AUS = 1, USA = 1)), function(code) {
  v <- imf_debt_raw[[code]]
  data.frame(country = c(AUS = "Australia", USA = "United States")[[code]],
             year = as.integer(names(v)), value = as.numeric(unlist(v)))
})) |>
  filter(year >= 2000, !is.na(value))
stopifnot("IMF debt data missing a country" = n_distinct(debt$country) == 2)
debt_last_actual <- year(Sys.Date()) - 1
debt <- debt |> mutate(kind = if_else(year <= debt_last_actual, "Actual", "IMF projection"))
# The projection line starts at the last actual year so the two join up
debt_proj <- debt |> filter(year >= debt_last_actual)
debt_end <- debt |> filter(year == debt_last_actual)

p_debt <- ggplot(debt, aes(year, value, colour = country)) +
  geom_line(data = filter(debt, kind == "Actual"), linewidth = 1.1) +
  geom_line(data = debt_proj, linewidth = 1.1, linetype = "22", alpha = 0.8) +
  geom_point(data = debt_end, size = 2.4) +
  geom_text(data = debt_end, aes(label = sprintf("%.0f%%", value)), vjust = -1.1,
            size = 4.2, family = "source_sans", show.legend = FALSE) +
  annotate("text", x = debt_last_actual + 1, y = min(debt_proj$value[debt_proj$country == "Australia"]) - 9,
           label = "IMF projections", hjust = 0, size = 3.8, family = "source_sans", colour = csis_colours[["grey"]]) +
  scale_colour_manual(values = au_us_colours) +
  scale_y_continuous(labels = label_percent(scale = 1, accuracy = 1), limits = c(0, NA),
                     expand = expansion(mult = c(0, 0.08))) +
  scale_x_continuous(breaks = seq(2000, 2035, 5), expand = expansion(mult = c(0.01, 0.03))) +
  labs(title = "Government debt, Australia and the United States",
       subtitle = sprintf("General government gross debt, %% of GDP, 2000\u2013%d", debt_last_actual),
       x = NULL, y = NULL,
       caption = paste0("Source: IMF, World Economic Outlook (latest edition), general government gross debt (GGXWDG_NGDP). ",
                        "Note: General government includes all levels of government (federal, state and local). ",
                        "Australia's years are financial years ending in June. U.S. series starts in 2001. Dashed lines: IMF projections. A ratio to GDP, so the same in A$ and US$.")) +
  theme_csis() +
  theme(axis.text = element_text(size = rel(1.05), colour = csis_colours[["grey"]]),
        legend.text = element_text(size = rel(1.1)))
save_plot(p_debt, "gov_debt_au_us.png", width = 9, height = 5)
# "Data to" the last actual year, not the projections in the data file
writeLines(as.character(debt_last_actual), "gov_debt_au_us_period_override.txt")

# Takeaways under each chart ---------------------------------------------

local({
  ec <- function(file) file.path("Economy", file)
  # Australia vs the nearest US state, e.g. "about the size of Florida"
  near <- comb |> filter(!is_au) |> slice_min(abs(value - au_val), n = 1)
  au_r <- comb$rank[comb$is_au]
  line_states <- function(cur) {
    k <- if (cur == "AUD") 1 / fx_calendar_year(states_yr) else 1
    sprintf("Australia's economy (%s) is about the size of %s's (%s); it would rank %s among U.S. states.",
            sprintf("%s%.1ftn", cur_sym[[cur]], au_val * k), near$name,
            sprintf("%s%.1ftn", cur_sym[[cur]], near$value * k), ordinal_word(au_r))
  }
  takeaway(ec("au_vs_us_states.png"), line_states("AUD"), line_states("USD"))

  r <- with(size, c(agg = gdp_usd[country == "United States"] / gdp_usd[country == "Australia"],
                    pc  = pcap_ppp[country == "United States"] / pcap_ppp[country == "Australia"]))
  takeaway(ec("au_us_size.png"), sprintf(
    "The U.S. economy is %.0f times the size of Australia's; GDP per person is %.0f%% higher in the U.S. (%d, at purchasing power parity).",
    r[["agg"]], 100 * (r[["pc"]] - 1), size_yr))

  takeaway(ec("oecd_gdp_rank_australia.png"), sprintf(
    "Australia is the %s-largest of the 38 OECD economies (%d).", ordinal(au_rank), oecd_yr))

  g <- gdp_idx |> group_by(country) |> slice_max(date, n = 1) |> ungroup()
  takeaway(ec("gdp_au_us.png"), sprintf(
    "Since %d, real GDP has grown %.0f%% in Australia and %.0f%% in the United States.",
    gdp_base_year, g$index[g$country == "Australia"] - 100, g$index[g$country == "United States"] - 100))

  pc <- pc_idx |> group_by(country) |> slice_max(date, n = 1) |> ungroup()
  takeaway(ec("gdp_per_capita_au_us.png"), sprintf(
    "Per person, real GDP has grown %.0f%% in Australia and %.0f%% in the United States since %d.",
    pc$index[pc$country == "Australia"] - 100, pc$index[pc$country == "United States"] - 100, gdp_base_year))

  pr <- prod |> group_by(country) |> slice_max(date, n = 1) |> ungroup()
  takeaway(ec("productivity_au_us.png"), sprintf(
    "Output per hour has risen %.0f%% in the Australian market sector and %.0f%% in the U.S. business sector since %d.",
    pr$index[pr$country == "Australia"] - 100, pr$index[pr$country == "United States"] - 100, prod_base_year))

  lv <- prod_lv_latest
  takeaway(ec("productivity_level_au_us.png"), sprintf(
    "An hour of work produced about $%.0f of GDP in Australia and $%.0f in the United States in %d (constant PPP US$), a gap of %.0f%%.",
    lv$value[lv$country == "Australia"], lv$value[lv$country == "United States"], max(lv$year),
    100 * (lv$value[lv$country == "United States"] / lv$value[lv$country == "Australia"] - 1)))

  de <- debt_end
  takeaway(ec("gov_debt_au_us.png"), sprintf(
    "Government debt was %.0f%% of GDP in Australia and %.0f%% in the U.S. in %d.",
    de$value[de$country == "Australia"], de$value[de$country == "United States"], debt_last_actual))

  w <- ind_share |> select(country, group, share) |>
    tidyr::pivot_wider(names_from = country, values_from = share) |>
    mutate(gap = Australia - `United States`) |> arrange(desc(gap))
  takeaway(ec("industry_shares_au_us.png"), sprintf(
    "Mining is %.0f%% of Australia's economy (excluding housing) against %.1f%% in the U.S.; the U.S. share is larger most of all in %s (%.0f%% vs %.0f%%).",
    w$Australia[w$group == "Mining"], w$`United States`[w$group == "Mining"],
    tolower(w$group[nrow(w)]), w$`United States`[nrow(w)], w$Australia[nrow(w)]))
})
