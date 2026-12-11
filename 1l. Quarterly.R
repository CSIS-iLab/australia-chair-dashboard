rm(list = ls())
# The dashboard folder is set once, in section 1 of '1. Refresh all data.R'.
# To run this script on its own, run that section first.
if (Sys.getenv("DASHBOARD_DIR") == "")
  stop("Dashboard folder not set. Run section 1 of '1. Refresh all data.R' first.")
DASHBOARD_DIR <- Sys.getenv("DASHBOARD_DIR")
setwd(DASHBOARD_DIR)
source(file.path(DASHBOARD_DIR, "0. Exchange rates.R"))   # A$/US$ toggle

# ==============================================================================
# Quarterly charts: new information every quarter
#
# Added Nov 2026 so that each quarterly update (timed to the ABS national
# accounts release, e.g. 3 December 2026 for the September quarter) brings new
# data to the dashboard. Each chart covers about the last five years.
#
#   1. Trade/us_au_trade_quarterly.png         Australia's goods trade with the
#        U.S. and the U.S. surplus, by quarter (ABS 5368.0, monthly, summed)
#   2. Economy/gdp_growth_quarterly_au_us.png  Real GDP growth, quarter on
#        quarter, Australia and the U.S. (ABS 5206.0; BEA NIPA Table 1.1.6)
#   2b. Economy/gdp_per_capita_growth_quarterly_au_us.png and
#   2c. Economy/productivity_growth_quarterly_au_us.png  the same for real GDP
#        per person and labor productivity
#   3. Economy/terms_of_trade_quarterly.png    Australia's terms of trade
#        (ABS 5206.0)
#   5. Trade/us_au_services_quarterly.png      Australia's services trade with
#        the U.S. by quarter (BEA, Table 1.3); needs the BEA key, like 4
#   4. Investment/us_au_direct_portfolio_investment_quarterly.png and _annual.png
#        U.S.-Australia direct plus portfolio investment flows (BEA international
#        transactions, Table 1.3); the separate direct and portfolio charts go to
#        Investment/Archived charts/. Needs a free BEA API key (see section 4);
#        skipped without one.
#
# Everything is downloaded; nothing is prepared by hand.
# ==============================================================================

suppressPackageStartupMessages({
  library(readabs)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(scales)
  library(showtext)
})
source(file.path(DASHBOARD_DIR, "0. Chart data.R"))   # CSV, hover map and house style for each chart

YEARS_SHOWN <- 5                       # about five years of quarters
DPI <- 150
font_add_google("Source Sans 3", "source_sans")
showtext_auto()
showtext_opts(dpi = DPI)

RAW_DIR <- file.path(DASHBOARD_DIR, "Economy", "raw")
dir.create(RAW_DIR, showWarnings = FALSE, recursive = TRUE)

csis_colours <- c(navy = "#00205B", red = "#D2232A", teal = "#0098A8",
                  gold = "#F2A900", grey = "#565A5C", ltgrey = "#B1B3B3")
au_us_colours <- c("Australia" = "#00205B", "United States" = "#D2232A")

theme_csis <- function(base_size = 12) {
  theme_minimal(base_size = base_size, base_family = "source_sans") %+replace%
    theme(
      plot.title    = element_text(face = "bold", size = rel(1.25), hjust = 0,
                                   colour = csis_colours[["navy"]], margin = margin(b = 4)),
      plot.subtitle = element_text(hjust = 0, colour = csis_colours[["grey"]], margin = margin(b = 8)),
      plot.caption  = element_text(size = rel(0.75), hjust = 0, colour = csis_colours[["grey"]],
                                   margin = margin(t = 8)),
      plot.title.position = "plot", plot.caption.position = "plot",
      panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
      panel.grid.major.y = element_line(colour = "#E6E7E8", linewidth = 0.4),
      axis.line.x  = element_line(colour = csis_colours[["grey"]], linewidth = 0.4),
      axis.ticks.x = element_line(colour = csis_colours[["grey"]], linewidth = 0.4),
      axis.text    = element_text(colour = csis_colours[["grey"]]),
      legend.position = "top", legend.justification = "left", legend.title = element_blank(),
      complete = TRUE)
}
save_plot <- function(plot, file, width = 8, height = 4.5, dpi = DPI)
  ggsave(file, plot, width = width, height = height, dpi = dpi, bg = "white")

# Quarters are dated by their last month, as the ABS does (2026-09-01 = the
# September quarter), so the dashboard's "Data to" line reads "September 2026".
quarter_end <- function(d) {
  d <- as.Date(d)
  as.Date(sprintf("%s-%02d-01", format(d, "%Y"), ((as.integer(format(d, "%m")) - 1) %/% 3 + 1) * 3))
}
# Y axis from the data: widened to the next "nice" break at each end, so a
# labelled gridline always sits beyond the highest (and lowest) value
nice_range <- function(lim) range(pretty(c(0, lim)))
qtr_label <- function(d) paste0("Q", (as.integer(format(d, "%m")) - 1) %/% 3 + 1, " ", format(d, "%Y"))
# Axis: a label for every fourth quarter, ending on the latest one
qtr_breaks <- function(dates) { u <- sort(unique(dates)); rev(rev(u)[seq(1, length(u), by = 4)]) }
first_quarter_shown <- function(latest)
  seq(latest, by = "-3 months", length.out = 4 * YEARS_SHOWN)[4 * YEARS_SHOWN]
fmt_bn <- function(x, sym, accuracy = 1) ifelse(x < 0, paste0("-", sym, number(abs(x), accuracy = accuracy), "bn"),
                                                paste0(sym, number(x, accuracy = accuracy), "bn"))
# Axis labels in whole billions; the hover pop-ups ask for one decimal place
# (labs(hover_accuracy = 0.1), which '0. Chart data.R' passes in as accuracy)
lab_bn <- function(sym, accuracy = 1) function(x) fmt_bn(x, sym, accuracy)


# ---- 1. Quarterly goods trade with the U.S. -----------------------------------
# ABS International Trade in Goods (cat. no. 5368.0), Tables 14a (merchandise
# exports by country, FOB) and 14b (merchandise imports by country, customs
# value), monthly, $ million, original. Months are summed to quarters; only
# complete quarters are kept. ABS does not publish services trade by country
# each quarter, so this chart is goods only (the annual chart beside it on the
# dashboard has goods and services).

goods_m <- read_abs("5368.0", tables = c("14a", "14b"), path = RAW_DIR,
                    show_progress_bars = FALSE) |>
  filter(grepl("^United States of America", series)) |>
  mutate(flow = ifelse(grepl("14a", table_no) | grepl("xport", table_title), "au_exports", "us_exports")) |>
  select(date, flow, value)
stopifnot("ABS goods trade with the U.S. not found" = nrow(goods_m) > 0,
          setequal(unique(goods_m$flow), c("au_exports", "us_exports")))

goods_q <- goods_m |>
  mutate(quarter = quarter_end(date)) |>
  group_by(quarter, flow) |>
  summarise(value_bn = sum(value) / 1000, months = n(), .groups = "drop") |>
  filter(months == 3) |>
  pivot_wider(names_from = flow, values_from = value_bn) |>
  filter(!is.na(au_exports), !is.na(us_exports)) |>
  mutate(surplus = us_exports - au_exports) |>
  select(-months) |>
  arrange(quarter)
goods_q <- filter(goods_q, quarter >= first_quarter_shown(max(goods_q$quarter)))

flow_levels <- c("Australian exports to the U.S.", "Australian imports from the U.S.")
make_trade_q <- function(cur) {
  k <- if (cur == "USD") fx_quarter(goods_q$quarter) else 1
  sym <- cur_sym[[cur]]
  d <- goods_q |> mutate(au_exports = au_exports * k, us_exports = us_exports * k, surplus = surplus * k)
  flows <- bind_rows(
    d |> transmute(quarter, value = au_exports, series = flow_levels[1]),
    d |> transmute(quarter, value = us_exports, series = flow_levels[2])) |>
    mutate(series = factor(series, flow_levels))
  last <- d[nrow(d), ]
  ggplot() +
    geom_col(data = d, aes(quarter, surplus, fill = "U.S. goods trade surplus"), width = 62) +
    geom_hline(yintercept = 0, colour = csis_colours[["grey"]], linewidth = 0.5) +
    geom_line(data = flows, aes(quarter, value, colour = series), linewidth = 1) +
    geom_point(data = flows, aes(quarter, value, colour = series), size = 1.6) +
    scale_colour_manual(values = setNames(unname(csis_colours[c("navy", "red")]), flow_levels)) +
    scale_fill_manual(values = c("U.S. goods trade surplus" = "#F7D98B")) +
    scale_y_continuous(labels = lab_bn(sym), limits = nice_range, breaks = function(l) pretty(l), expand = expansion(mult = 0.02)) +
    scale_x_date(breaks = qtr_breaks(d$quarter), labels = qtr_label,
                 expand = expansion(mult = c(0.02, 0.02))) +
    guides(colour = guide_legend(order = 1), fill = guide_legend(order = 2)) +
    # Same title as the annual chart (Trade/us_au_trade_balance.png); the
    # subtitle says which trade and how often
    labs(hover_accuracy = 0.1, title = "U.S. trade balance with Australia",
         subtitle = "Goods, quarterly",
         x = NULL, y = NULL,
         caption = paste0(
           "Source: ABS, International Trade in Goods (cat. no. 5368.0), Tables 14a and 14b.\n",
           "Notes: Monthly values summed to quarters; not seasonally adjusted. Includes non-monetary gold, ",
           "which drove much of the rise in exports to the U.S. in 2025. Services by country are not published quarterly by the ABS (see the Services tab).",
           if (cur == "USD") fx_note[["USD"]] else "")) +
    theme_csis() +
    theme(legend.box = "vertical", legend.box.just = "left",
          legend.spacing.y = unit(0, "pt"), legend.margin = margin(0, 0, 0, 0))
}
save_both(make_trade_q, "Trade/us_au_trade_quarterly.png", save_plot)
write.csv(goods_q |> mutate(usd_per_aud = fx_quarter(quarter),
                            surplus_usd = surplus * usd_per_aud),
          "Trade/us_au_trade_quarterly_tidy.csv", row.names = FALSE)


# ---- 2. Real GDP growth by quarter, Australia and the U.S. ---------------------
# Australia: ABS 5206.0, GDP, chain volume measures, seasonally adjusted
# (A2304402X). U.S.: BEA NIPA Table 1.1.6, real GDP, chained dollars,
# seasonally adjusted (A191RX). Growth is the % change on the previous quarter,
# not annualized, so the two are comparable (BEA's headline figure is
# annualized, about four times as large).

fetch <- function(url, dest, max_age_days = 7) {
  if (!file.exists(dest) || difftime(Sys.time(), file.mtime(dest), units = "days") > max_age_days) {
    message("Downloading ", basename(dest))
    utils::download.file(url, dest, mode = "wb", quiet = TRUE, headers = c(`User-Agent` = "Mozilla/5.0"))
  }
  dest
}
bea_nipa_q <- function(code) {
  f <- fetch("https://apps.bea.gov/national/Release/TXT/NipaDataQ.txt", file.path(RAW_DIR, "bea_NipaDataQ.txt"))
  d <- utils::read.csv(f, colClasses = "character", check.names = FALSE)
  names(d) <- c("code", "period", "value")
  d <- d[d$code == code, ]
  stopifnot("BEA series not found in NipaDataQ.txt" = nrow(d) > 0)
  data.frame(date  = as.Date(sprintf("%s-%02d-01", substr(d$period, 1, 4), as.integer(substr(d$period, 6, 6)) * 3)),
             value = as.numeric(gsub(",", "", d$value)))
}

na5206 <- read_abs("5206.0", tables = 1, path = RAW_DIR, show_progress_bars = FALSE)

gdp_q <- bind_rows(
  na5206 |> filter(series_id == "A2304402X") |> transmute(date = quarter_end(date), value, country = "Australia"),
  bea_nipa_q("A191RX") |> mutate(country = "United States")) |>
  arrange(country, date) |>
  group_by(country) |>
  mutate(growth = 100 * (value / lag(value) - 1)) |>
  ungroup() |>
  filter(!is.na(growth))
stopifnot(n_distinct(gdp_q$country) == 2)
# Same quarters for both: from five years before the latest Australian quarter
gdp_from <- first_quarter_shown(max(gdp_q$date[gdp_q$country == "Australia"]))
gdp_q <- filter(gdp_q, date >= gdp_from)

last_au <- gdp_q |> filter(country == "Australia") |> slice_max(date)
last_us <- gdp_q |> filter(country == "United States") |> slice_max(date)
p_gdp_q <- ggplot(gdp_q, aes(date, growth, fill = country)) +
  geom_hline(yintercept = 0, colour = csis_colours[["grey"]], linewidth = 0.4) +
  geom_col(position = position_dodge(width = 70), width = 66) +
  scale_fill_manual(values = au_us_colours) +
  scale_y_continuous(labels = label_percent(scale = 1, accuracy = 0.5), limits = nice_range, breaks = function(l) pretty(l), expand = expansion(mult = 0.02)) +
  scale_x_date(breaks = qtr_breaks(gdp_q$date), labels = qtr_label, expand = expansion(mult = 0.02)) +
  labs(hover_accuracy = 0.1, title = "Quarterly real GDP growth, Australia and the United States",
       subtitle = "Quarter-over-quarter change, %",   # CSIS style, Dec 2026 (was "% change on the previous quarter")
       x = NULL, y = NULL,
       caption = paste0("Sources: ABS, Australian National Accounts (cat. no. 5206.0); U.S. BEA, NIPA Table 1.1.6.\n",
                        "Notes: Chain volume measures (Australia) and chained dollars (U.S.), seasonally adjusted. ",
                        "U.S. growth is not annualized, so it is about a quarter of BEA's headline rate.")) +
  theme_csis()
save_plot(p_gdp_q, "Economy/gdp_growth_quarterly_au_us.png")


# ---- 2b, 2c. Quarterly growth in real GDP per person and in productivity ------
# Added Nov 2026 for the Quarterly views of the GDP per Person and Productivity
# tabs, drawn like the GDP chart above (% change on the previous quarter, not
# annualized; same five years of quarters, from the latest Australian quarter).
#   GDP per person: Australia ABS 5206.0 Table 1, GDP per capita, chain volume
#     measures, seasonally adjusted; U.S. BEA real GDP (NIPA Table 1.1.6,
#     A191RX) over population (Table 2.1, B230RC), as on the annual tab.
#   Productivity: Australia ABS 5206.0 Table 1, GDP per hour worked, market
#     sector, seasonally adjusted (A3606058X); U.S. BLS Productivity and Costs,
#     business sector output per hour of all persons (PRS84006093), read from
#     FRED (OPHPBS), which republishes it unchanged. BLS's headline is
#     annualized, about four times as large.
quarterly_growth_chart <- function(levels_df, title, what, caption, file) {
  g <- levels_df |>
    arrange(country, date) |> group_by(country) |>
    mutate(growth = 100 * (value / lag(value) - 1)) |> ungroup() |>
    filter(!is.na(growth))
  stopifnot(n_distinct(g$country) == 2)
  g <- filter(g, date >= first_quarter_shown(max(g$date[g$country == "Australia"])))
  la <- g |> filter(country == "Australia") |> slice_max(date)
  lu <- g |> filter(country == "United States") |> slice_max(date)
  p <- ggplot(g, aes(date, growth, fill = country)) +
    geom_hline(yintercept = 0, colour = csis_colours[["grey"]], linewidth = 0.4) +
    geom_col(position = position_dodge(width = 70), width = 66) +
    scale_fill_manual(values = au_us_colours) +
    scale_y_continuous(labels = label_percent(scale = 1, accuracy = 0.5), limits = nice_range, breaks = function(l) pretty(l), expand = expansion(mult = 0.02)) +
    scale_x_date(breaks = qtr_breaks(g$date), labels = qtr_label, expand = expansion(mult = 0.02)) +
    labs(hover_accuracy = 0.1, title = title,
         subtitle = "Quarter-over-quarter change, %",   # CSIS style, Dec 2026 (was "% change on the previous quarter")
         x = NULL, y = NULL, caption = caption) +
    theme_csis()
  save_plot(p, file)
  invisible(g)
}

pc_q <- bind_rows(
  na5206 |> filter(series == "GDP per capita: Chain volume measures ;", series_type == "Seasonally Adjusted") |>
    transmute(date = quarter_end(date), value, country = "Australia"),
  inner_join(bea_nipa_q("A191RX"), bea_nipa_q("B230RC"), by = "date", suffix = c("_gdp", "_pop")) |>
    transmute(date, value = value_gdp / value_pop, country = "United States"))
quarterly_growth_chart(
  pc_q, "Quarterly growth in real GDP per person, Australia and the United States", "real GDP per person",
  paste0("Sources: ABS, Australian National Accounts (cat. no. 5206.0), Table 1; U.S. BEA, NIPA Tables 1.1.6 and 2.1 ",
         "(real GDP over population).\nNotes: Chain volume measures (Australia) and chained dollars (U.S.), seasonally adjusted. ",
         "Not annualized."),
  "Economy/gdp_per_capita_growth_quarterly_au_us.png")

# FRED refuses R's default HTTP/2 download with a custom header, so it is read directly (as in '1b. Economy.R')
prod_us <- utils::read.csv("https://fred.stlouisfed.org/graph/fredgraph.csv?id=OPHPBS")
prod_q <- bind_rows(
  na5206 |> filter(series_id == "A3606058X") |> transmute(date = quarter_end(date), value, country = "Australia"),
  data.frame(date = quarter_end(as.Date(prod_us[[1]])), value = suppressWarnings(as.numeric(prod_us[[2]])),
             country = "United States") |> filter(!is.na(value)))
quarterly_growth_chart(
  prod_q, "Quarterly growth in labor productivity, Australia and the United States", "output per hour worked",
  paste0("Sources: ABS, Australian National Accounts (cat. no. 5206.0), Table 1; U.S. Bureau of Labor Statistics, ",
         "Productivity and Costs (via FRED).\nNotes: Seasonally adjusted. Australia: market sector; United States: business sector. ",
         "U.S. growth is not annualized, so it is about a quarter of BLS's headline rate."),
  "Economy/productivity_growth_quarterly_au_us.png")


# ---- 3. Australia's terms of trade --------------------------------------------
# ABS 5206.0 Table 1, terms of trade index, seasonally adjusted (A2304200A):
# the price of Australia's exports relative to the price of its imports.
tot <- na5206 |> filter(series_id == "A2304200A") |>
  transmute(date = quarter_end(date), value) |> arrange(date)
stopifnot("Terms of trade series not found" = nrow(tot) > 0)
# Reference year: the financial year whose quarters average 100
fy_of <- function(d) as.integer(format(d, "%Y")) + (as.integer(format(d, "%m")) >= 7)
ref <- tot |> mutate(fy = fy_of(date)) |> group_by(fy) |> filter(n() == 4) |>
  summarise(avg = mean(value)) |> slice_min(abs(avg - 100), n = 1)
ref_lab <- if (nrow(ref) && abs(ref$avg - 100) < 0.6) sprintf("%d-%02d = 100", ref$fy - 1, ref$fy %% 100) else "reference year = 100"
tot_shown <- filter(tot, date >= first_quarter_shown(max(tot$date)))
pk <- slice_max(tot_shown, value, n = 1)
lt <- tot_shown[nrow(tot_shown), ]
p_tot <- ggplot(tot_shown, aes(date, value)) +
  geom_line(colour = csis_colours[["navy"]], linewidth = 1) +
  geom_point(colour = csis_colours[["navy"]], size = 1.6) +
  geom_text(data = pk, aes(label = sprintf("Peak: %.1f, %s", value, qtr_label(date))),
            vjust = -1, size = 3.4, colour = csis_colours[["grey"]]) +
  geom_text(data = lt, aes(label = sprintf("%.1f", value)), hjust = -0.3, size = 3.6,
            fontface = "bold", colour = csis_colours[["navy"]]) +
  scale_y_continuous(limits = function(l) range(pretty(l)), breaks = function(l) pretty(l), expand = expansion(mult = c(0.02, 0.08))) +
  scale_x_date(breaks = qtr_breaks(tot_shown$date), labels = qtr_label,
               expand = expansion(mult = c(0.02, 0.09))) +
  labs(hover_accuracy = 0.1, title = "Australia's terms of trade",
       subtitle = sprintf("Export prices relative to import prices, index (%s)", ref_lab),
       x = NULL, y = NULL,
       caption = paste0("Source: ABS, Australian National Accounts (cat. no. 5206.0), Table 1.\n",
                        "Notes: Seasonally adjusted. A rise means a unit of exports buys more imports. ",
                        "Movements mainly reflect prices of Australia's commodity exports, such as iron ore, coal and gas.")) +
  theme_csis()
save_plot(p_tot, "Economy/terms_of_trade_quarterly.png")


# ---- 4. Direct investment flows with Australia (BEA) ---------------------------
# BEA international transactions accounts, Table 1.3 (expanded detail by area
# and country), Australia, quarterly, not seasonally adjusted, US$ million:
#   U.S. direct investment in Australia = DiInvAssets (net U.S. acquisition
#     of direct investment assets in Australia, directional basis)
#   Australian direct investment in the U.S. = DiInvLiabs (net U.S. incurrence
#     of direct investment liabilities to Australia, directional basis)
# These are flows (new investment in the quarter, net of withdrawals), from
# U.S. data. They differ from the ABS positions on the Investment page, which
# are stocks (the total held at 31 December), cover all types of investment,
# and are measured by the ABS: BEA counts by immediate counterpart country,
# and the two agencies differ in timing, coverage and revisions.
#
# The BEA API needs a free key: sign up at https://apps.bea.gov/API/signup/
# and save the key (one line) in Investment/raw/bea_api_key.txt, or set the
# environment variable BEA_API_KEY. Without a key this section is skipped and
# the dashboard keeps the last chart made.

bea_key <- Sys.getenv("BEA_API_KEY")
key_file <- file.path(DASHBOARD_DIR, "Investment", "raw", "bea_api_key.txt")
if (!nzchar(bea_key) && file.exists(key_file)) bea_key <- trimws(readLines(key_file, warn = FALSE)[1])

bea_api <- function(...) {
  q <- c(list(UserID = bea_key, ResultFormat = "JSON"), list(...))
  url <- paste0("https://apps.bea.gov/api/data/?",
                paste(names(q), vapply(q, function(v) utils::URLencode(as.character(v), reserved = TRUE), ""),
                      sep = "=", collapse = "&"))
  res <- jsonlite::fromJSON(url)$BEAAPI
  if (!is.null(res$Error)) stop("BEA API: ", paste(unlist(res$Error), collapse = " "))
  if (!is.null(res$Results$Error)) stop("BEA API: ", paste(unlist(res$Results$Error), collapse = " "))
  res$Results
}

if (!nzchar(bea_key)) {
  message("No BEA API key (", key_file, "): quarterly direct investment chart skipped.")
} else {
  # Directional basis: DiInvAssets = U.S. direct investment in Australia
  # (outward), DiInvLiabs = Australian direct investment in the U.S. (inward)
  ind_assets <- "DiInvAssets"
  ind_liab   <- "DiInvLiabs"
  message("BEA indicators: ", ind_assets, ", ", ind_liab)
  di <- bind_rows(lapply(c(ind_assets, ind_liab), function(i)
    bea_api(method = "GetData", DataSetName = "ITA", Indicator = i, AreaOrCountry = "Australia",
            Frequency = "QNSA", Year = "ALL")$Data)) |>
    transmute(indicator = Indicator,
              date = as.Date(sprintf("%s-%02d-01", substr(TimePeriod, 1, 4), as.integer(substr(TimePeriod, 6, 6)) * 3)),
              value_bn = suppressWarnings(as.numeric(gsub(",", "", DataValue))) / 1000) |>
    filter(!is.na(value_bn), !is.na(date)) |>
    mutate(series = ifelse(indicator == ind_assets, "U.S. direct investment in Australia",
                           "Australian direct investment in the U.S."))
  di <- filter(di, date >= first_quarter_shown(max(di$date)))
  di_levels <- c("U.S. direct investment in Australia", "Australian direct investment in the U.S.")
  di$series <- factor(di$series, di_levels)
  make_di <- function(cur) {
    sym <- cur_sym[[cur]]
    d <- if (cur == "AUD") mutate(di, value_bn = usd_to_aud(value_bn, fx_quarter(date))) else di
    tot <- d |> group_by(series) |> filter(date > max(date) - 365) |> summarise(v = sum(value_bn))
    ggplot(d, aes(date, value_bn, fill = series)) +
      geom_hline(yintercept = 0, colour = csis_colours[["grey"]], linewidth = 0.4) +
      geom_col(position = position_dodge(width = 70), width = 66) +
      scale_fill_manual(values = setNames(unname(csis_colours[c("red", "navy")]), di_levels)) +
      scale_y_continuous(labels = lab_bn(sym), limits = nice_range, breaks = function(l) pretty(l), expand = expansion(mult = 0.02)) +
      scale_x_date(breaks = qtr_breaks(d$date), labels = qtr_label, expand = expansion(mult = 0.02)) +
      labs(hover_accuracy = 0.1, title = "Direct investment flows",
           subtitle = paste0("Quarterly, ", sym, " billion"),
           x = NULL, y = NULL,
           caption = paste0("Source: U.S. BEA, International Transactions Accounts.\n",
                            "Negative values are net withdrawals.",
                            if (cur == "AUD") fx_note_aud_from_usd else "")) +
      theme_csis()
  }
  # US$ data: the A$ version is the default file name, as for every other chart
  save_both(make_di, "Investment/Archived charts/us_au_direct_investment_quarterly.png", save_plot)
  write.csv(di, "Investment/Archived charts/us_au_direct_investment_quarterly_tidy.csv", row.names = FALSE)

  # Annual view (Dec 2026): BEA's annual series for the same two indicators,
  # every complete calendar year from 2006. The year in
  # progress is left out until BEA publishes its annual figure. A$ uses the
  # RBA's average rate for each year.
  dia <- bind_rows(lapply(c(ind_assets, ind_liab), function(i)
    bea_api(method = "GetData", DataSetName = "ITA", Indicator = i, AreaOrCountry = "Australia",
            Frequency = "A", Year = "ALL")$Data)) |>
    transmute(indicator = Indicator, year = as.integer(TimePeriod),
              value_bn = suppressWarnings(as.numeric(gsub(",", "", DataValue))) / 1000) |>
    filter(!is.na(year)) |>
    mutate(series = factor(ifelse(indicator == ind_assets, di_levels[1], di_levels[2]), di_levels))
  # Years BEA leaves blank (not published, to avoid disclosing individual
  # companies) stay in as gaps in the line rather than being joined up
  # Shown from 2006 (Dec 2026), the first year from which BEA publishes both series every year
  DIA_FROM <- 2006
  dia <- dia |> filter(year >= DIA_FROM)
  dia_gaps <- dia |> filter(is.na(value_bn))
  stopifnot("BEA annual direct investment flows not found" = n_distinct(dia$series) == 2)
  dia_from <- min(dia$year)
  make_di_annual <- function(cur) {
    sym <- cur_sym[[cur]]
    d <- if (cur == "AUD") mutate(dia, value_bn = usd_to_aud(value_bn, fx_calendar_year(year))) else dia
    last <- d |> filter(year == max(year), !is.na(value_bn))
    ggplot(d, aes(year, value_bn, colour = series)) +
      geom_hline(yintercept = 0, colour = csis_colours[["grey"]], linewidth = 0.4) +
      geom_line(linewidth = 1.1, na.rm = TRUE) +
      geom_point(data = d |> filter(!is.na(value_bn)), size = 1.4, na.rm = TRUE) +
      scale_colour_manual(values = setNames(unname(csis_colours[c("red", "navy")]), di_levels)) +
      scale_y_continuous(labels = lab_bn(sym), breaks = function(l) pretty(l), expand = expansion(mult = 0.04)) +
      scale_x_continuous(breaks = seq(2000, 2030, 5), expand = expansion(mult = 0.02)) +
      labs(hover_accuracy = 0.1, title = "Direct investment flows",
           subtitle = paste0("Annual, ", sym, " billion"),
           x = NULL, y = NULL,
           caption = paste0("Source: U.S. BEA, International Transactions Accounts.\n",
                            "Negative values are net withdrawals.",
                            if (nrow(dia_gaps)) paste0(" Gaps: not published by BEA (",
                              paste(vapply(split(dia_gaps$year, droplevels(dia_gaps$series)), function(y) paste(y, collapse = " and "), ""),
                                    c(`U.S. direct investment in Australia` = "for U.S. into Australia",
                                      `Australian direct investment in the U.S.` = "for Australia into the U.S.")[levels(droplevels(dia_gaps$series))],
                                    collapse = "; "), ").") else "",
                            if (cur == "AUD") fx_note_aud_from_usd else "")) +
      theme_csis()
  }
  save_both(make_di_annual, "Investment/Archived charts/us_au_direct_investment_annual.png", save_plot)
  write.csv(dia, "Investment/Archived charts/us_au_direct_investment_annual_tidy.csv", row.names = FALSE)

  # Dec 2026: the dashboard shows only the combined direct and portfolio chart
  # below; the separate direct and portfolio charts are drawn into
  # 'Investment/Archived charts/'.
  # Portfolio and total flows (Dec 2026): the same BEA table and design.
  # PfInvAssets = net U.S. purchases of Australian shares and bonds;
  # PfInvLiabs = net Australian purchases of U.S. shares and bonds. Total is
  # direct plus portfolio in each direction, as on the Positions charts.
  # BEA records portfolio flows by the country of the other party to each
  # trade (largely from Treasury's TIC data), so purchases made through dealers
  # or custodians in third countries are not counted under Australia.
  bea_q <- function(ind) bea_api(method = "GetData", DataSetName = "ITA", Indicator = ind, AreaOrCountry = "Australia",
                                 Frequency = "QNSA", Year = "ALL")$Data |>
    transmute(indicator = Indicator,
              date = as.Date(sprintf("%s-%02d-01", substr(TimePeriod, 1, 4), as.integer(substr(TimePeriod, 6, 6)) * 3)),
              value_bn = suppressWarnings(as.numeric(gsub(",", "", DataValue))) / 1000) |>
    filter(!is.na(value_bn), !is.na(date))
  pf_all <- bind_rows(lapply(c("PfInvAssets", "PfInvLiabs"), bea_q)) |>
    mutate(dir = ifelse(indicator == "PfInvAssets", "us_in_au", "au_in_us"))
  di_all <- bind_rows(lapply(c(ind_assets, ind_liab), bea_q)) |>
    mutate(dir = ifelse(indicator == ind_assets, "us_in_au", "au_in_us"))
  stopifnot("BEA portfolio investment flows not found" = n_distinct(pf_all$indicator) == 2)
  flow_chart <- function(d, kind, title, note) {
    lev <- c(sprintf("U.S. %s in Australia", kind), sprintf("Australian %s in the U.S.", kind))
    d <- d |> filter(date >= first_quarter_shown(max(date))) |>
      mutate(series = factor(ifelse(dir == "us_in_au", lev[1], lev[2]), lev))
    make <- function(cur) {
      sym <- cur_sym[[cur]]
      dd <- if (cur == "AUD") mutate(d, value_bn = usd_to_aud(value_bn, fx_quarter(date))) else d
      ggplot(dd, aes(date, value_bn, fill = series)) +
        geom_hline(yintercept = 0, colour = csis_colours[["grey"]], linewidth = 0.4) +
        geom_col(position = position_dodge(width = 70), width = 66) +
        scale_fill_manual(values = setNames(unname(csis_colours[c("red", "navy")]), lev)) +
        scale_y_continuous(labels = lab_bn(sym), limits = nice_range, breaks = function(l) pretty(l), expand = expansion(mult = 0.02)) +
        scale_x_date(breaks = qtr_breaks(dd$date), labels = qtr_label, expand = expansion(mult = 0.02)) +
        labs(hover_accuracy = 0.1, title = title,
             subtitle = paste0("Quarterly, ", sym, " billion"),
             x = NULL, y = NULL,
             caption = paste0("Source: U.S. BEA, International Transactions Accounts.\n", note,
                              if (cur == "AUD") fx_note_aud_from_usd else "")) +
        theme_csis()
    }
    list(make = make, data = d)
  }
  pf_note <- paste0("Notes: Net purchases of shares and bonds; negative values are net sales. ",
                    "BEA records these flows by the country of the other party to each trade, so purchases made ",
                    "through dealers or custodians in third countries, such as the United Kingdom, are not counted under Australia.")
  pfc <- flow_chart(pf_all, "portfolio investment", "Portfolio investment flows", pf_note)
  save_both(pfc$make, "Investment/Archived charts/us_au_portfolio_investment_quarterly.png", save_plot)
  write.csv(pfc$data, "Investment/Archived charts/us_au_portfolio_investment_quarterly_tidy.csv", row.names = FALSE)
  # Direct plus portfolio: only quarters with both published. Not "total":
  # other investment (loans, deposits) is left out. Drawn as one summed bar
  # per direction; stacking the two parts inside a dodged bar does not read
  # well when one part is negative.
  tot_all <- bind_rows(di_all, pf_all) |> group_by(date, dir) |>
    summarise(value_bn = sum(value_bn), n = n(), .groups = "drop") |> filter(n == 2) |> select(-n)
  totc <- flow_chart(tot_all, "direct and portfolio investment", "Direct and portfolio investment flows",
                     paste0("Notes: Direct plus portfolio investment; other investment, such as loans and deposits, is not included. ",
                            "Negative values are net withdrawals or sales. Portfolio flows are recorded by the country of the other party ",
                            "to each trade, so purchases made through dealers or custodians in third countries are not counted under Australia."))
  save_both(totc$make, "Investment/us_au_direct_portfolio_investment_quarterly.png", save_plot)
  write.csv(totc$data, "Investment/us_au_direct_portfolio_investment_quarterly_tidy.csv", row.names = FALSE)

  # Annual views (Dec 2026), drawn like the annual direct chart: complete
  # calendar years from 2006. A year BEA leaves blank for direct investment
  # stays a gap in the combined line, as it does in the direct chart.
  bea_a <- function(ind) bea_api(method = "GetData", DataSetName = "ITA", Indicator = ind, AreaOrCountry = "Australia",
                                 Frequency = "A", Year = "ALL")$Data |>
    transmute(indicator = Indicator, year = as.integer(TimePeriod),
              value_bn = suppressWarnings(as.numeric(gsub(",", "", DataValue))) / 1000) |>
    filter(!is.na(year), year >= DIA_FROM)
  pfa <- bind_rows(lapply(c("PfInvAssets", "PfInvLiabs"), bea_a)) |>
    mutate(dir = ifelse(indicator == "PfInvAssets", "us_in_au", "au_in_us"))
  dia2 <- bind_rows(lapply(c(ind_assets, ind_liab), bea_a)) |>
    mutate(dir = ifelse(indicator == ind_assets, "us_in_au", "au_in_us"))
  stopifnot("BEA annual portfolio investment flows not found" = n_distinct(pfa$indicator) == 2)
  tota <- bind_rows(dia2, pfa) |> group_by(year, dir) |>
    summarise(value_bn = if (n() == 2) sum(value_bn) else NA_real_, .groups = "drop")   # NA if either part is blank
  annual_chart <- function(d, kind, title, note) {
    lev <- c(sprintf("U.S. %s in Australia", kind), sprintf("Australian %s in the U.S.", kind))
    d <- d |> mutate(series = factor(ifelse(dir == "us_in_au", lev[1], lev[2]), lev))
    gaps <- d |> filter(is.na(value_bn))
    gap_note <- if (nrow(gaps)) paste0(" Gaps: not published by BEA (",
      paste(vapply(split(gaps$year, droplevels(gaps$series)), function(y) paste(y, collapse = " and "), ""),
            c("for U.S. into Australia", "for Australia into the U.S.")[match(levels(droplevels(gaps$series)), lev)],
            collapse = "; "), ").") else ""
    make <- function(cur) {
      sym <- cur_sym[[cur]]
      dd <- if (cur == "AUD") mutate(d, value_bn = usd_to_aud(value_bn, fx_calendar_year(year))) else d
      ggplot(dd, aes(year, value_bn, colour = series)) +
        geom_hline(yintercept = 0, colour = csis_colours[["grey"]], linewidth = 0.4) +
        geom_line(linewidth = 1.1, na.rm = TRUE) +
        geom_point(data = dd |> filter(!is.na(value_bn)), size = 1.4, na.rm = TRUE) +
        scale_colour_manual(values = setNames(unname(csis_colours[c("red", "navy")]), lev)) +
        scale_y_continuous(labels = lab_bn(sym), breaks = function(l) pretty(l), expand = expansion(mult = 0.04)) +
        scale_x_continuous(breaks = seq(2000, 2030, 5), expand = expansion(mult = 0.02)) +
        labs(hover_accuracy = 0.1, title = title,
             subtitle = paste0("Annual, ", sym, " billion"),
             x = NULL, y = NULL,
             caption = paste0("Source: U.S. BEA, International Transactions Accounts.\n", note, gap_note,
                              if (cur == "AUD") fx_note_aud_from_usd else "")) +
        theme_csis()
    }
    list(make = make, data = d)
  }
  pfa_c <- annual_chart(pfa, "portfolio investment", "Portfolio investment flows", pf_note)
  save_both(pfa_c$make, "Investment/Archived charts/us_au_portfolio_investment_annual.png", save_plot)
  write.csv(pfa_c$data, "Investment/Archived charts/us_au_portfolio_investment_annual_tidy.csv", row.names = FALSE)
  tota_c <- annual_chart(tota, "direct and portfolio investment", "Direct and portfolio investment flows",
                         paste0("Notes: Direct plus portfolio investment; other investment, such as loans and deposits, is not included. ",
                                "Negative values are net withdrawals or sales. Portfolio flows are recorded by the country of the other party ",
                                "to each trade, so purchases made through dealers or custodians in third countries are not counted under Australia."))
  save_both(tota_c$make, "Investment/us_au_direct_portfolio_investment_annual.png", save_plot)
  write.csv(tota_c$data, "Investment/us_au_direct_portfolio_investment_annual_tidy.csv", row.names = FALSE)
}

# ---- 5. Quarterly services trade with the U.S. (BEA) ----------------------------
# BEA international transactions accounts, Table 1.3, Australia, seasonally
# adjusted, US$ million. ExpServ = U.S. services exports to Australia
# (Australia's imports from the U.S.); ImpServ = U.S. services imports from
# Australia (Australia's exports to the U.S.). Shown beside the quarterly goods
# chart on Trade Overview. Same BEA key as section 4.
if (nzchar(bea_key)) {
  svc <- bind_rows(lapply(c("ExpServ", "ImpServ"), function(i)
    bea_api(method = "GetData", DataSetName = "ITA", Indicator = i, AreaOrCountry = "Australia",
            Frequency = "QSA", Year = "ALL")$Data)) |>
    transmute(ind = Indicator,
              quarter = as.Date(sprintf("%s-%02d-01", substr(TimePeriod, 1, 4), as.integer(substr(TimePeriod, 6, 6)) * 3)),
              value = suppressWarnings(as.numeric(gsub(",", "", DataValue))) / 1000) |>
    filter(!is.na(value)) |>
    pivot_wider(names_from = ind, values_from = value) |>
    filter(!is.na(ExpServ), !is.na(ImpServ)) |>
    transmute(quarter, au_exports = ImpServ, us_exports = ExpServ, surplus = ExpServ - ImpServ) |>
    arrange(quarter)
  svc <- filter(svc, quarter >= first_quarter_shown(max(svc$quarter)))
  make_svc_q <- function(cur) {
    k <- if (cur == "AUD") 1 / fx_quarter(svc$quarter) else 1      # BEA data are in US$
    sym <- cur_sym[[cur]]
    d <- svc |> mutate(au_exports = au_exports * k, us_exports = us_exports * k, surplus = surplus * k)
    flows <- bind_rows(
      d |> transmute(quarter, value = au_exports, series = flow_levels[1]),
      d |> transmute(quarter, value = us_exports, series = flow_levels[2])) |>
      mutate(series = factor(series, flow_levels))
    ggplot() +
      geom_col(data = d, aes(quarter, surplus, fill = "U.S. services trade surplus"), width = 62) +
      geom_hline(yintercept = 0, colour = csis_colours[["grey"]], linewidth = 0.5) +
      geom_line(data = flows, aes(quarter, value, colour = series), linewidth = 1) +
      geom_point(data = flows, aes(quarter, value, colour = series), size = 1.6) +
      scale_colour_manual(values = setNames(unname(csis_colours[c("navy", "red")]), flow_levels)) +
      scale_fill_manual(values = c("U.S. services trade surplus" = "#F7D98B")) +
      scale_y_continuous(labels = lab_bn(sym), limits = nice_range, breaks = function(l) pretty(l), expand = expansion(mult = 0.02)) +
      scale_x_date(breaks = qtr_breaks(d$quarter), labels = qtr_label, expand = expansion(mult = c(0.02, 0.02))) +
      guides(colour = guide_legend(order = 1), fill = guide_legend(order = 2)) +
      labs(hover_accuracy = 0.1, title = "U.S. trade balance with Australia",
           subtitle = "Services, quarterly",
           x = NULL, y = NULL,
           caption = paste0(
             "Source: U.S. BEA, International Transactions Accounts, Table 1.3 (Australia).\n",
             "Notes: U.S. data, seasonally adjusted: Australian exports to the U.S. are U.S. imports from Australia. ",
             "BEA figures differ from the ABS data in the annual chart (timing, valuation and coverage).",
             if (cur == "AUD") fx_note_aud_from_usd else "")) +
      theme_csis() +
      theme(legend.box = "vertical", legend.box.just = "left",
            legend.spacing.y = unit(0, "pt"), legend.margin = margin(0, 0, 0, 0))
  }
  save_both(make_svc_q, "Trade/us_au_services_quarterly.png", save_plot)
}

message("Quarterly charts done.")
