rm(list = ls())
# The dashboard folder is set once, in section 1 of '1. Refresh all data.R'.
# To run this script on its own, run that section first.
if (Sys.getenv("DASHBOARD_DIR") == "")
  stop("Dashboard folder not set. Run section 1 of '1. Refresh all data.R' first.")
setwd(file.path(Sys.getenv("DASHBOARD_DIR"), "Overview"))
# ============================================================
# AUSTRALIA AND THE UNITED STATES: SIZE, COASTLINE, POPULATION
# ============================================================
# Facts for the "Two countries at a glance" band and the map labels, written to
# Overview/country_facts.csv (the .qmd reads that file).
#
# Land area
#   Australia: CIA World Factbook, land area 7,682,300 sq km (includes
#     Lord Howe and Macquarie islands). The Factbook was retired on
#     4 February 2026; figures are from its final online edition.
#   United States (50 states + DC): US Census Bureau, State Area
#     Measurements (2010), land area 9,147,593 sq km. (Dec 2026: was the
#     contiguous 48 states and DC, 7,653,005 sq km.)
# Coastline: CIA World Factbook, final edition (Australia 25,760 km;
#   United States 19,924 km, all states).
# Population (refreshed each run):
#   Australia: ABS, National, state and territory population, estimated
#     resident population, latest quarter (ABS Data API, dataflow ERP_Q).
#   United States: US Census Bureau, Vintage population estimates
#     (NST-EST<year>-ALLDATA), latest 1 July estimate for the whole country.
# ------------------------------------------------------------

KM2_PER_SQMI <- 2.589988110336
KM_PER_MILE  <- 1.609344

facts_file <- "country_facts.csv"
old_facts  <- if (file.exists(facts_file)) utils::read.csv(facts_file) else NULL

# Australia: ABS estimated resident population, latest quarter
au_pop <- tryCatch({
  # ABS Data API, dataflow ERP_Q: measure 1 (ERP), persons, all ages, Australia, quarterly
  x <- utils::read.csv(url(paste0("https://data.api.abs.gov.au/rest/data/ABS,ERP_Q,1.0.0/",
                                  "1.3.TOT.AUS.Q?lastNObservations=1&format=csv")))
  q <- x$TIME_PERIOD[1]                                   # e.g. "2026-Q1"
  qend <- c(Q1 = "March", Q2 = "June", Q3 = "September", Q4 = "December")[[sub(".*-", "", q)]]
  list(value = x$OBS_VALUE[1], as_at = paste(qend, sub("-.*", "", q)))
}, error = function(e) {
  message("ABS population not available (", conditionMessage(e), "); keeping the last value.")
  NULL
})

# United States: newest Census vintage that exists
us_pop <- tryCatch({
  got <- NULL
  for (v in as.integer(format(Sys.Date(), "%Y")):(as.integer(format(Sys.Date(), "%Y")) - 3)) {
    url <- sprintf("https://www2.census.gov/programs-surveys/popest/datasets/2020-%d/state/totals/NST-EST%d-ALLDATA.csv", v, v)
    d <- tryCatch(utils::read.csv(url), error = function(e) NULL)
    if (!is.null(d)) { got <- list(d = d, v = v); break }
  }
  if (is.null(got)) stop("no Census vintage found")
  us <- got$d[got$d$NAME == "United States", ]
  list(value = us[[paste0("POPESTIMATE", got$v)]], as_at = paste("July", got$v))
}, error = function(e) {
  message("Census population not available (", conditionMessage(e), "); keeping the last value.")
  NULL
})

keep_old <- function(country, field) {
  if (is.null(old_facts)) return(NA)
  old_facts[old_facts$country == country, field]
}

facts <- data.frame(
  country        = c("Australia", "United States"),
  land_note      = c("Includes Lord Howe and Macquarie islands", "All 50 states and DC"),
  land_km2       = c(7682300, 9147593),
  coastline_km   = c(25760, 19924),
  coastline_note = c("", "All 50 states"),
  population     = c(if (!is.null(au_pop)) au_pop$value else keep_old("Australia", "population"),
                     if (!is.null(us_pop)) us_pop$value else keep_old("United States", "population")),
  population_as_at = c(if (!is.null(au_pop)) au_pop$as_at else keep_old("Australia", "population_as_at"),
                       if (!is.null(us_pop)) us_pop$as_at else keep_old("United States", "population_as_at")),
  population_note = c("Estimated resident population (ABS)", "Whole country, 50 states and DC (U.S. Census Bureau)")
)
facts$land_sqmi       <- round(facts$land_km2 / KM2_PER_SQMI)
facts$coastline_miles <- round(facts$coastline_km / KM_PER_MILE)

utils::write.csv(facts, facts_file, row.names = FALSE)
print(facts)



# ============================================================
# GEOGRAPHY MAPS (Home > Geography page)
# ============================================================
# Two maps, drawn in the dashboard's house style: navy for Australia, red for
# the United States, light grey land, Source Sans 3, a source line on each.
#   australia_over_us.png          Australia over the United States, same scale
#   US-Australia distance map.png  great-circle distances across the Pacific
# Boundaries: Natural Earth (1:50m countries, 1:50m states and provinces).
# ------------------------------------------------------------

library(sf)
library(ggplot2)
library(ggrepel)
library(rnaturalearth)
library(showtext)

font_add_google("Source Sans 3", "source_sans")
showtext_auto()
showtext_opts(dpi = 200)                     # must match the dpi in ggsave()

MAP_NAVY  <- "#00205B"   # Australia
MAP_RED   <- "#D2232A"   # United States
MAP_INK   <- "#1C2530"
MAP_MUTED <- "#5E6B78"
MAP_LAND  <- "#E9ECEF"
MAP_LINE  <- "#C9CED4"

map_theme <- function() {
  theme_void(base_family = "source_sans", base_size = 12) +
    theme(
      plot.title    = element_text(face = "bold", size = 17, colour = MAP_NAVY, margin = margin(b = 3)),
      plot.subtitle = element_text(size = 11.5, colour = MAP_MUTED, margin = margin(b = 8)),
      plot.caption  = element_text(size = 8.5, colour = MAP_MUTED, hjust = 0, lineheight = 1.1,
                                   margin = margin(t = 8)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      plot.background = element_rect(fill = "transparent", colour = NA),   # sits on the dashboard card
      plot.margin     = margin(14, 16, 10, 16)
    )
}

countries <- ne_countries(scale = 50, returnclass = "sf")
sf_use_s2(FALSE)                               # planar clipping of boxes below


# ---- Map 1: Australia over the United States, same scale ---------------------
# Each country is drawn in its own Lambert azimuthal equal-area projection,
# centred on itself, so both keep their true area and close to their true
# shape. Australia is then moved (not resized) to sit over the US.

us_box  <- st_as_sfc(st_bbox(c(xmin = -125, xmax = -66, ymin = 24, ymax = 50), crs = 4326))
au_box  <- st_as_sfc(st_bbox(c(xmin = 112, xmax = 155, ymin = -44.5, ymax = -10), crs = 4326))
US_LAEA <- "+proj=laea +lat_0=39 +lon_0=-96 +datum=WGS84 +units=m"
AU_LAEA <- "+proj=laea +lat_0=-26 +lon_0=134 +datum=WGS84 +units=m"
# Dec 2026: Alaska and Hawaii added, each in its own equal-area projection, so
# they keep their true size; they are moved (not resized) to sit beside the 48
# states, as on most U.S. maps.
AK_LAEA <- "+proj=laea +lat_0=63 +lon_0=-152 +datum=WGS84 +units=m"
HI_LAEA <- "+proj=laea +lat_0=20.5 +lon_0=-157 +datum=WGS84 +units=m"
ak_box  <- st_as_sfc(st_bbox(c(xmin = -180, xmax = -129, ymin = 50, ymax = 72), crs = 4326))
ak_box2 <- st_as_sfc(st_bbox(c(xmin = 170, xmax = 180, ymin = 50, ymax = 56), crs = 4326))   # Aleutians west of 180
hi_box  <- st_as_sfc(st_bbox(c(xmin = -161, xmax = -154, ymin = 18.5, ymax = 22.5), crs = 4326))

usa_all <- st_make_valid(countries[countries$admin == "United States of America", ])
usa48 <- suppressWarnings(st_intersection(usa_all, us_box))
alaska <- suppressWarnings(rbind(st_intersection(usa_all, ak_box), st_intersection(usa_all, ak_box2)))
hawaii <- suppressWarnings(st_intersection(usa_all, hi_box))
aus   <- suppressWarnings(st_intersection(st_make_valid(countries[countries$admin == "Australia", ]), au_box))
prov  <- st_as_sf(rnaturalearthdata::states50)   # 1:50m states and provinces (no rnaturalearthhires needed)
prov  <- prov[prov$admin %in% c("United States of America", "Australia"), ]
us_states <- suppressWarnings(st_intersection(st_make_valid(prov[prov$admin == "United States of America", ]), us_box))
au_states <- suppressWarnings(st_intersection(st_make_valid(prov[prov$admin == "Australia", ]), au_box))

# Project, then drop the CRS so Australia, Alaska and Hawaii can be moved freely in metres
to_plane <- function(x, crs) st_set_crs(st_geometry(st_transform(x, crs)), NA)
usa_p   <- to_plane(usa48, US_LAEA)
uss_p   <- to_plane(us_states, US_LAEA)
aus_p   <- to_plane(aus, AU_LAEA)
aust_p  <- to_plane(au_states, AU_LAEA)
shift   <- st_coordinates(st_centroid(st_union(usa_p))) - st_coordinates(st_centroid(st_union(aus_p)))
shift   <- as.numeric(shift) + c(150e3, -120e3)  # small nudge so the two sit evenly over each other
aus_s   <- aus_p + shift
aust_s  <- aust_p + shift

bb48 <- st_bbox(c(usa_p, aus_s))
# Alaska below and to the left of the 48 states, Hawaii to its right
place <- function(g, x_left, y_top) {
  b <- st_bbox(g); g + c(x_left - b[["xmin"]], y_top - b[["ymax"]])
}
ak_p <- to_plane(alaska, AK_LAEA)
hi_p <- to_plane(hawaii, HI_LAEA)
ak_s <- place(ak_p, bb48[["xmin"]] - 1.9e6, bb48[["ymin"]] + 0.75e6)
hi_s <- place(hi_p, st_bbox(ak_s)[["xmax"]] + 0.2e6, bb48[["ymin"]] - 0.05e6)

# Dec 2026: units follow the dashboard's currency button: kilometers in the A$
# view (<name>.png), miles in the US$ view (<name>_usd.png)
land <- function(country, unit = "km") {
  v <- if (exists("facts") && !is.null(facts)) facts$land_km2[facts$country == country] else numeric(0)
  if (!length(v) || is.na(v)) return("")
  if (unit == "mi") sprintf("%.2f million sq mi", v / KM2_PER_SQMI / 1e6) else sprintf("%.2f million km²", v / 1e6)
}
bb <- st_bbox(c(usa_p, aus_s, ak_s, hi_s))
bw <- bb[["xmax"]] - bb[["xmin"]]; bh <- bb[["ymax"]] - bb[["ymin"]]
draw_same_scale <- function(unit) {
# Labels: the U.S. on the right, Australia at the top left, Alaska and Hawaii beside their shapes
lab_us <- data.frame(x = bb[["xmax"]] + 0.03 * bw, y = bb[["ymin"]] + 0.62 * bh,
                     label = paste0("UNITED STATES\n", land("United States", unit)))
lab_au <- data.frame(x = bb48[["xmin"]] - 0.04 * bw, y = bb[["ymin"]] + 0.82 * bh,
                     label = paste0("AUSTRALIA\n", land("Australia", unit)))
akb <- st_bbox(ak_s); hib <- st_bbox(hi_s)
ak_c <- st_coordinates(st_centroid(st_union(ak_s)))
lab_parts <- data.frame(x = c(ak_c[1] + 0.02 * bw, mean(c(hib[["xmin"]], hib[["xmax"]]))),
                        y = c(ak_c[2] + 0.06 * bh, hib[["ymax"]] + 0.02 * bh),
                        vj = c(0.5, 0), label = c("Alaska", "Hawaii"))

map_same_scale <- ggplot() +
  geom_sf(data = usa_p, fill = "#F3F4F6", colour = NA) +
  geom_sf(data = uss_p, fill = NA, colour = MAP_LINE, linewidth = 0.25) +
  geom_sf(data = usa_p, fill = NA, colour = MAP_RED, linewidth = 0.55) +
  geom_sf(data = ak_s, fill = "#F3F4F6", colour = MAP_RED, linewidth = 0.45) +
  geom_sf(data = hi_s, fill = "#F3F4F6", colour = MAP_RED, linewidth = 0.45) +
  geom_sf(data = aus_s, fill = MAP_NAVY, alpha = 0.55, colour = NA) +
  geom_sf(data = aust_s, fill = NA, colour = "white", linewidth = 0.3, alpha = 0.8) +
  geom_sf(data = aus_s, fill = NA, colour = MAP_NAVY, linewidth = 0.55) +
  geom_text(data = lab_us, aes(x, y, label = label), hjust = 0, vjust = 0.5, family = "source_sans",
            fontface = "bold", size = 3.6, colour = MAP_RED, lineheight = 1.05) +
  geom_text(data = lab_au, aes(x, y, label = label), hjust = 1, vjust = 0.5, family = "source_sans",
            fontface = "bold", size = 3.6, colour = MAP_NAVY, lineheight = 1.05) +
  geom_text(data = lab_parts, aes(x, y, label = label, vjust = vj), hjust = 0.5, family = "source_sans",
            fontface = "bold", size = 3.1, colour = MAP_RED) +
  coord_sf(datum = NA, xlim = c(bb[["xmin"]] - 0.04 * bw, bb[["xmax"]] + 0.22 * bw),
           ylim = c(bb[["ymin"]] - 0.06 * bh, bb[["ymax"]] + 0.03 * bh), expand = FALSE) +
  labs(
    title    = "Australia and the United States at the Same Scale",
    subtitle = "Australia laid over the United States, with Alaska and Hawaii shown alongside",
    caption  = paste0("Sources: Natural Earth (1:50m boundaries); CIA World Factbook (Australia’s land area); U.S. Census Bureau ",
                      "(land area of the 50 states and DC).\nEach area is drawn in its own Lambert azimuthal equal-area ",
                      "projection; Australia, Alaska, and Hawaii are moved, not resized.")
  ) +
  map_theme()

ggsave(if (unit == "mi") "australia_over_us_usd.png" else "australia_over_us.png", map_same_scale,
       width = 8, height = 6.4, dpi = 200, bg = "transparent")
}
for (u in c("km", "mi")) draw_same_scale(u)


# ---- Map 2: distances across the Pacific -------------------------------------
# Equal Earth projection centred on the Pacific (180 degrees). Routes are
# great circles; each is labelled with its length in miles and kilometres.

PAC_CRS <- "+proj=eqearth +lon_0=180 +datum=WGS84 +units=m"

# Great-circle distance in statute miles (haversine)
miles_between <- function(lon1, lat1, lon2, lat2, r = 3958.8) {
  d2r  <- pi / 180
  dlat <- (lat2 - lat1) * d2r
  dlon <- (lon2 - lon1) * d2r
  a <- sin(dlat / 2)^2 + cos(lat1 * d2r) * cos(lat2 * d2r) * sin(dlon / 2)^2
  2 * r * asin(pmin(1, sqrt(a)))
}
# Points along the great-circle path (longitude kept continuous across 180)
gc_path <- function(lon1, lat1, lon2, lat2, n = 120) {
  d2r <- pi / 180
  to_xyz <- function(lon, lat) c(cos(lat * d2r) * cos(lon * d2r), cos(lat * d2r) * sin(lon * d2r), sin(lat * d2r))
  p1 <- to_xyz(lon1, lat1); p2 <- to_xyz(lon2, lat2)
  omega <- acos(pmin(1, sum(p1 * p2)))
  t <- seq(0, 1, length.out = n)
  pts <- sapply(t, function(f) (sin((1 - f) * omega) * p1 + sin(f * omega) * p2) / sin(omega))
  lon <- atan2(pts[2, ], pts[1, ]) / d2r
  lat <- atan2(pts[3, ], sqrt(pts[1, ]^2 + pts[2, ]^2)) / d2r
  data.frame(lon = ifelse(lon < 0, lon + 360, lon), lat = lat)
}
# Longitude/latitude (any longitude range) to projected x, y
pac_xy <- function(lon, lat) {
  p <- st_transform(st_as_sf(data.frame(lon = ifelse(lon > 180, lon - 360, lon), lat = lat),
                             coords = c("lon", "lat"), crs = 4326), PAC_CRS)
  st_coordinates(p)
}

cities <- data.frame(
  id   = c("perth", "adelaide", "darwin", "canberra", "sydney", "melbourne",
           "guam", "honolulu", "losangeles", "newyork", "washington"),
  name = c("Perth", "Adelaide", "Darwin", "Canberra", "Sydney", "Melbourne",
           "Guam", "Honolulu", "Los Angeles", "New York", "Washington, DC"),
  lon  = c(115.86, 138.60, 130.84, 149.13, 151.21, 144.96, 144.75, -157.86, -118.24, -74.01, -77.04),
  lat  = c(-31.95, -34.93, -12.46, -35.28, -33.87, -37.81,  13.47,   21.31,   34.05,  40.71,  38.91),
  country = c(rep("Australia", 6), rep("United States", 5))
)
cities[, c("x", "y")] <- pac_xy(cities$lon, cities$lat)

# Dec 2026: Melbourne-Los Angeles and Sydney-New York replace Perth-San Diego and Perth-Seattle
routes <- data.frame(from = c("perth", "perth",    "melbourne",  "sydney",  "canberra"),
                     to   = c("guam",  "honolulu", "losangeles", "newyork", "washington"))
route_lines <- do.call(rbind, lapply(seq_len(nrow(routes)), function(i) {
  a <- cities[cities$id == routes$from[i], ]; b <- cities[cities$id == routes$to[i], ]
  g <- gc_path(a$lon, a$lat, b$lon, b$lat)
  xy <- pac_xy(g$lon, g$lat)
  data.frame(route = i, x = xy[, 1], y = xy[, 2])
}))
routes$miles <- mapply(function(f, t) {
  a <- cities[cities$id == f, ]; b <- cities[cities$id == t, ]
  miles_between(a$lon, a$lat, b$lon, b$lat)
}, routes$from, routes$to)
print(routes)
# Each destination's distance, shown under its name
fmt_dist <- function(m, unit) {
  mi <- format(round(m, -1), big.mark = ","); km <- format(round(m * 1.609344, -1), big.mark = ",")
  if (unit == "mi") sprintf("%s mi (%s km) from %s", mi, km, "%s") else sprintf("%s km (%s mi) from %s", km, mi, "%s")
}
cities$dist <- cities$dist_mi <- ""
for (i in seq_len(nrow(routes))) {
  k <- cities$id == routes$to[i]
  cities$dist[k]    <- sprintf(fmt_dist(routes$miles[i], "km"), cities$name[cities$id == routes$from[i]])
  cities$dist_mi[k] <- sprintf(fmt_dist(routes$miles[i], "mi"), cities$name[cities$id == routes$from[i]])
}

islands <- data.frame(
  name = c("Palau", "Micronesia", "Marshall Is.", "Papua New Guinea", "Solomon Is.", "Vanuatu", "Fiji",
           "Naoero", "Kiribati", "Tuvalu", "Samoa", "Tonga", "New Caledonia (FR)", "French Polynesia (FR)",
           "Cook Is. (NZ)", "Niue (NZ)", "American Samoa (U.S.)"),
  lon  = c(134.62, 158.16, 171.38, 147.18, 159.95, 168.32, 178.44, 166.92, 172.98, 179.20, -171.77, -175.20,
           166.46, -149.57, -159.78, -169.92, -170.70),
  lat  = c(7.50, 6.92, 7.09, -9.44, -9.43, -17.73, -18.14, -0.55, 1.33, -8.52, -13.83, -21.14,
           -22.28, -17.53, -21.21, -19.06, -14.28)
)
islands[, c("x", "y")] <- pac_xy(islands$lon, islands$lat)

# Land, cut at the seam opposite 180 degrees and projected
world <- st_break_antimeridian(st_make_valid(countries), lon_0 = 180)
world <- st_transform(world, PAC_CRS)
# Area shown: 105E to 70W along the equator, 47S to 72N along 180 degrees
# (Equal Earth draws parallels as straight lines, so this is a clean box)
ex <- pac_xy(c(105, 290), c(0, 0))[, 1]
ey <- pac_xy(c(180, 180), c(-47, 72))[, 2]   # north to 72N so all of Alaska shows (Dec 2026)
view <- c(xmin = ex[1], xmax = ex[2], ymin = ey[1], ymax = ey[2])
u <- (view[["xmax"]] - view[["xmin"]]) / 100           # 1% of the map's width, for label offsets

# Label positions, set by hand so nothing collides: offset (in % of map width)
# and which side of the point the text sits on
lab_pos <- data.frame(
  id    = c("perth", "adelaide", "darwin", "canberra", "sydney", "melbourne", "guam", "honolulu", "losangeles", "newyork", "washington"),
  dx    = c(-1.0,    -1.0,       -1.0,      0.8,        0.8,       0.0,        -1.0,    1.0,       -1.0,         -0.5,       0.0),
  dy    = c( 1.2,     0.2,        0.0,     -0.9,        0.4,      -1.5,         1.6,    0.0,        1.0,          1.8,      -1.2),
  hjust = c( 1,       1,          1,        0,          0,         0.5,         1,      0,          1,            1,         0.5)
)
cities <- merge(cities, lab_pos, by = "id")
cities$lx <- cities$x + cities$dx * u
cities$ly <- cities$y + cities$dy * u
cities$vj <- ifelse(cities$dy < 0, 1, 0)   # below the point: hang down; otherwise sit above
grat  <- st_transform(st_graticule(lon = seq(90, 300, 30) |> (\(l) ifelse(l > 180, l - 360, l))(),
                                   lat = seq(-60, 60, 30)), PAC_CRS)

draw_pacific <- function(unit) {
if (unit == "mi") cities$dist <- cities$dist_mi
map_pacific <- ggplot() +
  geom_sf(data = grat, colour = "#EEF1F4", linewidth = 0.3) +
  geom_sf(data = world, fill = MAP_LAND, colour = "white", linewidth = 0.2) +
  geom_path(data = route_lines, aes(x, y, group = route), colour = MAP_MUTED, linewidth = 0.45) +
  geom_point(data = islands, aes(x, y), shape = 21, size = 1.3, fill = "white", colour = MAP_MUTED, stroke = 0.35) +
  geom_text_repel(data = islands, aes(x, y, label = name), family = "source_sans", size = 2.8,
                  colour = MAP_MUTED, fontface = "italic", segment.colour = "#B5BCC4", segment.size = 0.2,
                  box.padding = 0.25, point.padding = 0.15, min.segment.length = 0.3, seed = 3,
                  bg.colour = "white", bg.r = 0.1, max.overlaps = Inf) +
  geom_point(data = cities, aes(x, y, colour = country), size = 2.3) +
  # City name, with the distance on a second line for destinations
  geom_text(data = cities, aes(lx, ly, label = ifelse(dist == "", name, paste0(name, "\n ")), colour = country,
                               hjust = hjust, vjust = vj),
            family = "source_sans", fontface = "bold", size = 3.9, lineheight = 0.95) +
  geom_text(data = cities[cities$dist != "", ], aes(lx, ly, label = paste0(" \n", dist), hjust = hjust, vjust = vj),
            family = "source_sans", size = 3.3, colour = MAP_INK, lineheight = 0.95) +
  scale_colour_manual(values = c(Australia = MAP_NAVY, `United States` = MAP_RED), guide = "none") +
  coord_sf(crs = PAC_CRS, xlim = c(view[["xmin"]], view[["xmax"]]), ylim = c(view[["ymin"]], view[["ymax"]]),
           expand = FALSE, datum = NA) +
  labs(
    title    = "Tyranny of Distance",
    subtitle = "Distances from Australian cities to cities and territories of the United States",
    caption  = paste0("Source: Natural Earth (1:50m boundaries).\nDistances are great-circle (shortest path over the earth’s surface), ",
                      if (unit == "mi") "in statute miles and kilometers. " else "in kilometers and statute miles. ",
                      "Gray markers show Pacific island capitals. ",
                      "Equal Earth projection centered on the Pacific.")
  ) +
  map_theme()

# Image shaped to the map: panel height from its aspect ratio, plus room for the title and caption
map_h <- 11.4 * (view[["ymax"]] - view[["ymin"]]) / (view[["xmax"]] - view[["xmin"]]) + 1.55
# File name kept as "US-..." (no full stops): the dashboard reads this name
ggsave(if (unit == "mi") "US-Australia distance map_usd.png" else "US-Australia distance map.png",
       map_pacific, width = 12, height = map_h, dpi = 200, bg = "transparent")
}
for (u in c("km", "mi")) draw_pacific(u)
showtext_auto(FALSE)

# ---- Home page map (Dec 2026) ----------------------------------------------------
# The light Pacific map beside the Home page intro: Australia and the U.S. in
# navy, linked by gold great-circle arcs. Saved with ggplot2's own ggsave (no
# chart footer, data file or hover map: it is a picture, not a chart).
local({
  sf::sf_use_s2(FALSE)
  w <- sf::st_make_valid(sf::st_as_sf(maps::map("world2", plot = FALSE, fill = TRUE)))
  hi <- w[sub(":.*", "", w$ID) %in% c("Australia", "USA"), ]
  cities <- data.frame(name = c("Canberra", "Sydney", "Perth", "Washington", "San Francisco", "Honolulu"),
                       lon = c(149.13, 151.21, 115.86, -77.04, -122.42, -157.86),
                       lat = c(-35.28, -33.87, -31.95, 38.90, 37.77, 21.31))
  gc <- function(a, b, n = 160) {             # great circle between two (lon, lat) points
    la1 <- a[2] * pi / 180; lo1 <- a[1] * pi / 180; la2 <- b[2] * pi / 180; lo2 <- b[1] * pi / 180
    d <- 2 * asin(sqrt(sin((la2 - la1) / 2)^2 + cos(la1) * cos(la2) * sin((lo2 - lo1) / 2)^2))
    f <- seq(0, 1, length.out = n); A <- sin((1 - f) * d) / sin(d); B <- sin(f * d) / sin(d)
    x <- A * cos(la1) * cos(lo1) + B * cos(la2) * cos(lo2); y <- A * cos(la1) * sin(lo1) + B * cos(la2) * sin(lo2)
    z <- A * sin(la1) + B * sin(la2)
    data.frame(lon = (atan2(y, x) * 180 / pi) %% 360, lat = atan2(z, sqrt(x^2 + y^2)) * 180 / pi)
  }
  cc <- function(n) as.numeric(cities[cities$name == n, c("lon", "lat")])
  pairs <- list(c("Canberra", "Washington"), c("Sydney", "San Francisco"), c("Perth", "Honolulu"))
  arcs <- do.call(rbind, lapply(seq_along(pairs), function(k) cbind(gc(cc(pairs[[k]][1]), cc(pairs[[k]][2])), id = k)))
  cities$lon360 <- cities$lon %% 360
  p <- ggplot() +
    geom_sf(data = w, fill = "#DCE2EC", colour = "#C9D1DE", linewidth = 0.15) +
    geom_sf(data = hi, fill = "#00205B", colour = "#00205B", linewidth = 0.2) +
    geom_path(data = arcs, aes(lon, lat, group = id), colour = "#F2A900", linewidth = 1) +
    geom_point(data = cities, aes(lon360, lat), colour = "white", fill = "#F2A900", shape = 21, size = 2.3, stroke = 0.8) +
    coord_sf(xlim = c(110, 296), ylim = c(-45, 55), expand = FALSE, crs = 4326, default_crs = 4326, datum = NA) +
    theme_void() + theme(plot.background = element_rect(fill = "#F4F6FA", colour = NA), plot.margin = margin(0, 0, 0, 0))
  # Taken off Home on 10 Dec 2026; still drawn, into the archive folder
  dir.create("Archived charts", showWarnings = FALSE)
  ggplot2::ggsave(file.path("Archived charts", "home_pacific_map.png"), p, width = 9, height = 4.8, dpi = 150, bg = "#F4F6FA")
})
