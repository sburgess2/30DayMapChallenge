###############################################################################
###################
## Load libraries ##
###################

library(tidyverse)
library(ggtext)
library(glue)
library(systemfonts)
library(ragg)
library(jsonlite)
library(sf)
library(osmextract)
library(rnaturalearth)
library(terra)
library(tidyterra)
library(ggnewscale)
library(patchwork)

###############################################################################
###################
## Load data     ##
###################

points <- read_json(
  "2026/Day16/data/locations.json",
  simplifyVector = TRUE
)$locations |>
  as_tibble()

land <- ne_countries(scale = 50, country = "Japan") |>
  st_make_valid()

pbf <- "2026/Day16/data/japan-261114.osm.pbf"
elev_file <- "2026/Day16/data/elevation_route.tif"

###############################################################################
###################
## Look at data  ##
###################

str(points)
head(points)
glimpse(points)
points[!complete.cases(points), ]

###############################################################################
###################
## Wrangle data  ##
###################

japan <- points |>
  mutate(time = as_datetime(time, tz = "Asia/Tokyo")) |>
  filter(between(lon, 122, 154), between(lat, 24, 46)) |>
  arrange(time) |>
  distinct(lat, lon, .keep_all = TRUE) |>
  mutate(
    segment = cumsum(c(TRUE, time_length(diff(time), "hour") > 3)),
    day = as_date(time)
  )

legs <- japan |>
  mutate(
    lon_end = lead(lon),
    lat_end = lead(lat),
    time_end = lead(time)
  ) |>
  filter(!is.na(lon_end))

dist_km <- as.numeric(
  st_distance(
    st_as_sf(legs, coords = c("lon", "lat"), crs = 4326),
    st_as_sf(legs, coords = c("lon_end", "lat_end"), crs = 4326),
    by_element = TRUE
  )
) /
  1000

legs <- legs |>
  mutate(
    dist_km = dist_km,
    hours = time_length(interval(time, time_end), "hour")
  )

night_legs <- legs |>
  filter(hours > 8, dist_km < 5) |>
  mutate(night = row_number())

crs_plot <- 6677

find_side_trips <- function(xy, time, night, return_m, depth_m, window_h) {
  n <- nrow(xy)
  d <- as.matrix(dist(xy))
  hrs <- as.numeric(time) / 3600
  flag <- rep(FALSE, n)
  i <- 1
  while (i < n) {
    j_best <- 0
    max_d <- 0
    for (j in (i + 1):n) {
      if (hrs[j] - hrs[i] > window_h) {
        break
      }
      max_d <- max(max_d, d[i, j])
      if (d[i, j] < return_m && max_d >= depth_m) {
        if (!any(night[i:(j - 1)] & d[i, i:(j - 1)] > 3000)) {
          j_best <- j
        }
      }
    }
    if (j_best > 0) {
      flag[i:(j_best - 1)] <- TRUE
      i <- j_best
    } else {
      i <- i + 1
    }
  }
  flag
}

legs_xy <- legs |>
  st_as_sf(coords = c("lon", "lat"), crs = 4326) |>
  st_transform(crs_plot) |>
  st_coordinates()

legs <- legs |>
  mutate(
    side_trip = find_side_trips(
      legs_xy,
      time,
      hours > 8 & dist_km < 5,
      return_m = 3000,
      depth_m = 5000,
      window_h = 72
    )
  )

nakasendo_days <- ymd(c("2026-10-14", "2026-10-19"))

walk_times <- tribble(
  ~section                 , ~start             , ~end               , ~km ,
  "Karuizawa to Usui Pass" , "2026-10-14 11:49" , "2026-10-14 14:05" ,   5 ,
  "Yabuhara to Narai"      , "2026-10-15 12:20" , "2026-10-15 16:35" ,   7 ,
  "Mt Ontake"              , "2026-10-16 10:36" , "2026-10-16 13:00" ,   6 ,
  "Nenoue Pass to Nagiso"  , "2026-10-17 09:53" , "2026-10-17 14:51" ,  11 ,
  "Tsumago to Magome"      , "2026-10-18 08:52" , "2026-10-18 12:53" ,   8 ,
  "Okute to Hosokute"      , "2026-10-19 09:18" , "2026-10-19 12:24" ,   8
) |>
  mutate(
    across(c(start, end), \(x) ymd_hm(x, tz = "Asia/Tokyo")),
    num = row_number()
  )

legs <- legs |>
  left_join(
    select(walk_times, section, start, end),
    join_by(between(time, start, end, bounds = "[)"))
  ) |>
  select(-start, -end) |>
  mutate(trip = consecutive_id(side_trip)) |>
  mutate(walk_trip = side_trip & any(!is.na(section)), .by = trip)

roll5 <- function(x) {
  coalesce(lag(x, 2), 0) +
    coalesce(lag(x), 0) +
    x +
    coalesce(lead(x), 0) +
    coalesce(lead(x, 2), 0)
}

make_route <- function(legs_in) {
  legs_in |>
    filter(dist_km > 200 | hours <= 3) |>
    mutate(
      dist_c = if_else(dist_km > 200, 0, dist_km),
      hours_c = if_else(dist_km > 200, 0, hours),
      speed = roll5(dist_c) / roll5(hours_c),
      mode = case_when(
        dist_km > 200 ~ "flight",
        speed >= 7 ~ "car",
        .default = "walk"
      )
    ) |>
    mutate(
      run = cumsum(
        mode != lag(mode, default = first(mode)) |
          time != lag(time_end, default = first(time))
      )
    ) |>
    group_by(run) |>
    summarise(
      mode = first(mode),
      day = first(day),
      km = sum(dist_km),
      geometry = list(
        st_linestring(cbind(c(lon, last(lon_end)), c(lat, last(lat_end))))
      )
    ) |>
    ungroup() |>
    mutate(geometry = st_sfc(geometry, crs = 4326)) |>
    st_as_sf()
}

route <- make_route(legs)

route_loop <- make_route(filter(legs, !side_trip | walk_trip))

bb_main <- route |>
  st_bbox() |>
  st_as_sfc() |>
  st_transform(crs_plot) |>
  st_buffer(60000) |>
  st_bbox()

map_ratio <- 2.35

bb_w <- bb_main[["xmax"]] - bb_main[["xmin"]]
bb_h <- bb_main[["ymax"]] - bb_main[["ymin"]]

bb_half_w <- max(bb_w, bb_h * map_ratio) / 2
bb_half_h <- max(bb_w / map_ratio, bb_h) / 2

bb_mid_x <- (bb_main[["xmin"]] + bb_main[["xmax"]]) / 2
bb_mid_y <- (bb_main[["ymin"]] + bb_main[["ymax"]]) / 2

bb_main <- st_bbox(
  c(
    xmin = bb_mid_x - bb_half_w,
    ymin = bb_mid_y - bb_half_h,
    xmax = bb_mid_x + bb_half_w,
    ymax = bb_mid_y + bb_half_h
  ),
  crs = st_crs(crs_plot)
)

extent <- bb_main |>
  st_as_sfc() |>
  st_segmentize(5000) |>
  st_transform(4326)

land_main <- land

land_inset <- st_crop(land, c(xmin = 122, ymin = 24, xmax = 146.5, ymax = 46))

bb_wkt <- st_as_text(st_geometry(extent))

get_osm_lines <- function(where, file, wkt = bb_wkt, cols = "geometry") {
  if (file.exists(file)) {
    return(readRDS(file))
  }
  lines <- oe_read(
    pbf,
    layer = "lines",
    query = paste("SELECT", cols, "FROM lines WHERE", where),
    wkt_filter = wkt
  ) |>
    st_set_crs(4326)
  saveRDS(lines, file)
  lines
}

motorway <- get_osm_lines(
  "highway IN ('motorway')",
  "2026/Day16/data/osm_motorway_route.rds"
)

stay_names <- c(
  "Tokyo",
  "Karuizawa",
  "Tokinoyado",
  "Kiso-Fukushima",
  "Nagiso",
  "Ena",
  "Kyoto",
  "Nagoya"
)

stays <- night_legs |>
  mutate(lat_r = round(lat, 1), lon_r = round(lon, 1)) |>
  summarise(
    nights = n(),
    lon = first(lon),
    lat = first(lat),
    first_night = min(night),
    first_day = min(day),
    .by = c(lat_r, lon_r)
  ) |>
  arrange(first_night) |>
  mutate(
    num = row_number(),
    place = stay_names[num],
    label = if_else(nights > 1, paste0(place, " (", nights, " nights)"), place)
  ) |>
  st_as_sf(coords = c("lon", "lat"), crs = 4326) |>
  st_transform(crs_plot)

icons <- route |>
  st_transform(crs_plot) |>
  filter(mode == "flight") |>
  mutate(
    icon = "✈",
    geometry = st_cast(st_line_sample(geometry, sample = 0.5), "POINT")
  )

airports <- route |>
  st_transform(crs_plot) |>
  filter(mode == "flight") |>
  st_cast("POINT") |>
  mutate(label = c("Chubu Centrair Airport", "Narita Airport"))

route_proj <- st_transform(route, crs_plot)

route_walk <- legs |>
  filter(!is.na(section)) |>
  summarise(
    geometry = list(
      st_linestring(cbind(c(lon, last(lon_end)), c(lat, last(lat_end))))
    ),
    .by = section
  ) |>
  left_join(select(walk_times, section, num), by = "section") |>
  mutate(geometry = st_sfc(geometry, crs = 4326)) |>
  st_as_sf() |>
  st_transform(crs_plot)

walk_labels <- route_walk |>
  mutate(geometry = st_cast(st_line_sample(geometry, sample = 0.5), "POINT"))

route_car <- route_proj |>
  filter(
    mode == "car" |
      (mode == "walk" & between(day, nakasendo_days[1], nakasendo_days[2]))
  )

route_other <- bind_rows(route_car, filter(route_proj, mode == "flight"))

route_topo <- route_loop |>
  st_transform(crs_plot) |>
  mutate(mode = if_else(mode == "walk", "car", mode))

if (!file.exists(elev_file)) {
  elevatr::get_elev_raster(
    locations = st_sf(geometry = extent),
    z = 9,
    clip = "bbox"
  ) |>
    rast() |>
    writeRaster(elev_file)
}

elev <- rast(elev_file) |>
  project("EPSG:6677") |>
  crop(ext(
    bb_main[["xmin"]],
    bb_main[["xmax"]],
    bb_main[["ymin"]],
    bb_main[["ymax"]]
  )) |>
  clamp(lower = 0)

hill <- shade(
  terrain(elev, "slope", unit = "radians"),
  terrain(elev, "aspect", unit = "radians"),
  angle = 40,
  direction = 315
)

land_vect <- vect(st_transform(land, crs_plot))

elev <- mask(elev, land_vect)
hill <- mask(hill, land_vect)

names(elev) <- "elev"
names(hill) <- "hill"

stays_xy <- st_coordinates(stays)
airports_xy <- st_coordinates(airports)

labels_topo <- bind_rows(
  tibble(
    text = stays$place,
    x = stays_xy[, "X"] + if_else(stays$place == "Tokinoyado", -4000, 4000),
    y = stays_xy[, "Y"],
    hjust = if_else(stays$place == "Tokinoyado", 1, 0)
  ),
  tibble(
    text = airports$label,
    x = airports_xy[, "X"] + c(8000, 0),
    y = airports_xy[, "Y"] + c(-12000, 14000),
    hjust = c(0, 1)
  )
) |>
  st_as_sf(coords = c("x", "y"), crs = crs_plot)

route_drive <- route_topo |>
  filter(mode == "car") |>
  st_simplify(dTolerance = 1500)

flight <- filter(route_proj, mode == "flight")

flight_xy <- st_coordinates(flight)

flight_angle <- atan2(
  last(flight_xy[, "Y"]) - first(flight_xy[, "Y"]),
  last(flight_xy[, "X"]) - first(flight_xy[, "X"])
) *
  180 /
  pi

flight_mid <- flight |>
  mutate(geometry = st_cast(st_line_sample(geometry, sample = 0.6), "POINT"))

airports <- airports |>
  mutate(short = c("CENTRAIR", "NARITA"))

coast_rings <- map(
  c(4, 8, 13, 19, 26) * 1000,
  \(d) {
    land |>
      st_transform(crs_plot) |>
      st_union() |>
      st_buffer(d) |>
      st_boundary()
  }
) |>
  reduce(c) |>
  st_sf(geometry = _)

label_nudge <- tribble(
  ~place       , ~dx   , ~dy    , ~hjust ,
  "Kyoto"      ,     0 , -10000 , 0.5    ,
  "Ena"        ,     0 ,  -9000 , 0.5    ,
  "Tokyo"      ,     0 , -10000 , 0.5    ,
  "Karuizawa"  ,  4000 ,   9000 , 0      ,
  "Tokinoyado" , -4000 ,      0 , 1
)

stay_labels <- tibble(
  place = stays$place,
  x = stays_xy[, "X"],
  y = stays_xy[, "Y"]
) |>
  left_join(label_nudge, by = "place") |>
  mutate(
    x = x + coalesce(dx, 4000),
    y = y + coalesce(dy, 0),
    hjust = coalesce(hjust, 0)
  ) |>
  st_as_sf(coords = c("x", "y"), crs = crs_plot)

bb_town <- c(xmin = 135.70, ymin = 34.94, xmax = 135.82, ymax = 35.07) |>
  st_bbox(crs = 4326)

bb_town_plot <- bb_town |>
  st_as_sfc() |>
  st_transform(crs_plot) |>
  st_bbox()

roads_town <- get_osm_lines(
  "highway IN ('trunk', 'primary', 'secondary', 'tertiary', 'residential', 'pedestrian', 'footway', 'path')",
  "2026/Day16/data/osm_roads_kyoto.rds",
  wkt = st_as_text(st_as_sfc(bb_town)),
  cols = "highway, geometry"
)

bbox <- c()

###############################################################################
###################
## Load fonts    ##
###################

require_font("Cormorant Garamond")

register_variant(
  name = "cormorant_lab",
  family = "Cormorant Garamond",
  weight = c("semibold", "bold")
)

font <- "Cormorant Garamond"
label_font <- "cormorant_lab"
symbol_font <- "Segoe UI Symbol"

###############################################################################
###################
## Define colours ##
###################

col_marker1 <- "#c0392b"
col_number <- "white"
col_text <- "#2b2b2b"
col_text_light <- "grey40"
col_title <- "grey20"
col_page <- "#faf7f0"
col_inset_border <- "grey40"
col_cream <- "#f7f5ee"

col_land <- "#f3ead8"
col_coast <- "#D4A72C"
col_sea <- "#cdd5db"
col_road <- "#dccfb3"
col_route <- "#1f3557"

col_indigo <- "#1F3A5F"
col_route_topo <- col_indigo
col_label_text <- "#142640"
col_halo <- "#FBF6EC"
col_marker2 <- "#D4A72C"
col_walk <- "#B5762A"
col_land_beige <- "#efe6d2"
col_sea_blue <- "#cfdadd"
col_ring <- "#b9c8cc"
col_hanko <- "#c0452f"
col_flight <- "grey55"
col_sea_topo <- "#cfd9da"
col_coast_topo <- "#a9b59a"
col_land_inset_topo <- "#cfdcb9"

col_relief <- c(
  "#dde5cc", # lowlands, pale sage
  "#b9cca0", # foothills
  "#8fae78", # hills, mid green
  "#6b8a5c", # mountains, deep forest green
  "#8b8670", # high ridges, olive stone
  "#cfc8b4" # Alpine peaks, pale stone
)
col_hill_low <- "#2b3b4a"
col_hill_high <- "white"

###############################################################################
###################
## Titles        ##
###################

plot_title <- "WALKING  THE  NAKASENDO  WAY"

sep <- "<span style='font-size:22pt'>·</span>"

subtitle <- glue(
  "Barry & Christine's walking tour {sep} 12 - 24 October 2026 {sep} ",
  "926 km by road {sep} 45 km by foot"
)

caption_osm <- "Motorways: © OpenStreetMap contributors."
caption_topo <- "Elevation: Terrain Tiles on AWS (Mapzen/Tilezen)."

###############################################################################
###################
## Plot          ##
###################

timeline <- stays |>
  st_drop_geometry() |>
  mutate(
    walked = (first_day + nights) %in% as_date(walk_times$start),
    nights_lab = if_else(nights > 1, paste(nights, "NIGHTS"), "1 NIGHT")
  )

timeline_dots <- timeline |>
  filter(walked) |>
  reframe(x = seq(num + 0.12, num + 0.88, length.out = 25), .by = num)

p_timeline <- ggplot(timeline) +
  geom_segment(
    # timeline: line joining the stops
    data = filter(timeline, num < max(num)),
    aes(x = num, xend = num + 1, y = 0, yend = 0),
    colour = col_indigo,
    linewidth = 0.5
  ) +
  #geom_point(
  # timeline: walking dots between stops
  #data = timeline_dots,
  #aes(x = x, y = 0),
  #colour = col_walk,
  #size = 0.9
  #) +
  geom_point(
    # timeline: stop circles
    aes(x = num, y = 0),
    shape = 21,
    size = 4,
    stroke = 1,
    fill = col_page,
    colour = col_indigo
  ) +
  geom_text(
    # timeline: place names
    aes(x = num, y = 0.5, label = place),
    family = font,
    fontface = "bold.italic",
    size = 13 / .pt,
    colour = col_label_text
  ) +
  geom_text(
    # timeline: number of nights
    aes(x = num, y = -0.5, label = nights_lab),
    size = 7 / .pt,
    colour = col_text_light
  ) +
  scale_x_continuous(expand = expansion(add = 0.4)) +
  scale_y_continuous(limits = c(-0.8, 0.8)) +
  theme_void()

p_timeline

p_walks <- ggplot(walk_times) +
  annotate(
    # walks panel: rules either side of heading
    "segment",
    x = c(0.6, 3.95),
    xend = c(3.05, 6.4),
    y = 1,
    yend = 1,
    colour = col_walk,
    linewidth = 0.3,
    alpha = 0.5
  ) +
  annotate(
    # walks panel: heading
    "text",
    x = 3.5,
    y = 1,
    label = "THE SIX WALKS",
    colour = col_walk,
    size = 7 / .pt
  ) +
  geom_text(
    # walks panel: walk numbers
    aes(x = num - 0.4, y = -0.05, label = num),
    family = font,
    fontface = "italic",
    size = 30 / .pt,
    colour = col_walk,
    hjust = 0
  ) +
  geom_text(
    # walks panel: walk names
    aes(x = num - 0.22, y = 0.1, label = section),
    family = font,
    fontface = "bold.italic",
    size = 12 / .pt,
    colour = col_label_text,
    hjust = 0
  ) +
  geom_text(
    # walks panel: walk km
    aes(x = num - 0.22, y = -0.4, label = paste(km, "KM")),
    size = 7 / .pt,
    colour = col_text_light,
    hjust = 0
  ) +
  scale_x_continuous(limits = c(0.6, 6.4), expand = c(0, 0)) +
  scale_y_continuous(limits = c(-0.8, 1.2)) +
  theme_void()

p_walks

theme_page <- theme(
  plot.background = element_rect(fill = col_page, colour = NA)
)

inset_w <- 0.18 * (bb_main[["xmax"]] - bb_main[["xmin"]])
inset_h <- inset_w * 1.1
inset_xmin <- bb_main[["xmin"]] + 0.02 * (bb_main[["xmax"]] - bb_main[["xmin"]])
inset_ymin <- bb_main[["ymax"]] -
  inset_h -
  0.02 * (bb_main[["xmax"]] - bb_main[["xmin"]])

inset <- ggplot() +
  geom_sf(
    # inset: Japan land
    data = st_transform(land_inset, crs_plot),
    fill = col_land,
    colour = col_coast,
    linewidth = 0.1
  ) +
  geom_sf(
    # inset: box showing main map extent
    data = st_transform(extent, crs_plot),
    fill = NA,
    colour = col_marker1,
    linewidth = 0.5
  ) +
  coord_sf(expand = FALSE) +
  theme_void() +
  theme(
    plot.background = element_rect(
      fill = col_sea,
      colour = col_inset_border,
      linewidth = 0.3
    )
  )

library(camcorder)

gg_record(
  device = "png",
  width = 11.69,
  height = 8.27,
  unit = "in",
  dpi = 300
)

map_w <- bb_main[["xmax"]] - bb_main[["xmin"]]
map_h <- bb_main[["ymax"]] - bb_main[["ymin"]]

north_x <- bb_main[["xmin"]] + 0.06 * map_w
north_y <- bb_main[["ymax"]] - 0.08 * map_h

scale_x <- bb_main[["xmax"]] - 0.06 * map_w - 50000
scale_y <- bb_main[["ymin"]] + 0.08 * map_h


p <- ggplot() +
  geom_sf(
    # main: sea rings around the coast
    data = coast_rings,
    colour = col_ring,
    linewidth = 0.25
  ) +
  geom_sf(
    # main: Japan land
    data = st_transform(land_main, crs_plot),
    fill = col_land_beige,
    colour = col_coast,
    linewidth = 0.5
  ) +
  geom_sf(
    # main: motorways
    data = st_transform(motorway, crs_plot),
    colour = col_road,
    linewidth = 0.2
  ) +
  geom_sf(
    # main: flight route
    data = flight,
    colour = col_flight,
    linewidth = 0.4,
    linetype = "dashed"
  ) +
  geom_sf_text(
    # main: plane icon
    data = icons,
    aes(label = icon),
    family = symbol_font,
    size = 12 / .pt,
    angle = flight_angle,
    colour = col_flight
  ) +
  geom_sf_text(
    # main: flying home label
    data = flight_mid,
    label = "flying home",
    family = font,
    fontface = "italic",
    size = 12 / .pt,
    angle = flight_angle,
    colour = col_text_light,
    nudge_y = -9000
  ) +
  geom_sf_text(
    # main: airport labels
    data = airports,
    aes(label = short),
    size = 6.5 / .pt,
    colour = col_text_light,
    nudge_x = c(0, 9000),
    nudge_y = c(-9000, 0),
    hjust = c(0.5, 0)
  ) +
  geom_sf(
    # main: driving route
    data = route_drive,
    colour = col_indigo,
    linewidth = 0.8
  ) +
  #geom_sf(
  # main: overnight stay markers
  # data = stays,
  #shape = 21,
  #size = 3,
  #stroke = 1.1,
  #fill = "white",
  #colour = col_indigo
  #) +
  geom_sf_text(
    # main: stay names
    data = stay_labels,
    aes(label = place, hjust = hjust),
    family = font,
    fontface = "bold.italic",
    size = 15 / .pt,
    colour = col_indigo
  ) +
  geom_sf(
    # main: walk circles
    data = walk_labels,
    shape = 21,
    size = 5,
    stroke = 0.6,
    fill = col_walk,
    colour = col_halo
  ) +
  geom_sf_text(
    # main: walk numbers
    data = walk_labels,
    aes(label = num),
    colour = col_number,
    fontface = "bold",
    size = 8 / .pt
  ) +
  annotate(
    # main: north arrow
    "segment",
    x = north_x,
    xend = north_x,
    y = north_y - 40000,
    yend = north_y,
    colour = col_indigo,
    linewidth = 0.4,
    arrow = arrow(length = unit(2, "mm"), type = "closed")
  ) +
  annotate(
    # main: north arrow letter
    "text",
    x = north_x,
    y = north_y + 9000,
    label = "N",
    family = font,
    size = 13 / .pt,
    colour = col_indigo
  ) +
  annotate(
    # main: scale bar line and ticks
    "segment",
    x = c(scale_x, scale_x, scale_x + 25000, scale_x + 50000),
    xend = c(scale_x + 50000, scale_x, scale_x + 25000, scale_x + 50000),
    y = c(scale_y, scale_y - 3000, scale_y - 3000, scale_y - 3000),
    yend = c(scale_y, scale_y + 3000, scale_y + 3000, scale_y + 3000),
    colour = col_indigo,
    linewidth = 0.5
  ) +
  annotate(
    # main: scale bar label
    "text",
    x = scale_x + 25000,
    y = scale_y + 9000,
    label = "50 km",
    family = font,
    fontface = "italic",
    size = 11 / .pt,
    colour = col_indigo
  ) +
  coord_sf(
    xlim = c(bb_main[["xmin"]], bb_main[["xmax"]]),
    ylim = c(bb_main[["ymin"]], bb_main[["ymax"]]),
    expand = FALSE
  ) +
  labs(
    title = title_spaced,
    subtitle = subtitle
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = col_page, colour = NA),
    panel.background = element_rect(fill = col_sea_blue, colour = NA),
    panel.border = element_rect(
      fill = NA,
      colour = col_indigo,
      linewidth = 0.6
    ),
    plot.title.position = "plot",
    plot.margin = margin(10, 10, 10, 10),
    plot.title = element_text(
      family = font,
      face = "bold",
      colour = col_indigo,
      size = 30,
      hjust = 0,
      margin = margin(b = 4)
    ),
    plot.subtitle = element_textbox_simple(
      family = font,
      face = "bold.italic",
      colour = col_text_light,
      size = 20,
      margin = margin(b = 8)
    )
  )
p
p_full <- p /
  p_timeline /
  p_walks +
  plot_layout(heights = c(5, 0.9, 0.8)) +
  plot_annotation(
    caption = caption_osm,
    theme = theme(
      plot.caption = element_text(colour = col_text_light, size = 8)
    )
  ) &
  theme_page

p_full

record_polaroid()

inset_topo <- ggplot() +
  geom_sf(
    # topo inset: Japan land
    data = st_transform(land_inset, crs_plot),
    fill = col_land_inset_topo,
    colour = col_coast_topo,
    linewidth = 0.1
  ) +
  geom_sf(
    # topo inset: box showing main map extent
    data = st_transform(extent, crs_plot),
    fill = NA,
    colour = col_indigo,
    linewidth = 0.3
  ) +
  coord_sf(expand = FALSE) +
  theme_void() +
  theme(
    plot.background = element_rect(
      fill = col_sea_topo,
      colour = col_indigo,
      linewidth = 0.3
    )
  )

gg_record(
  device = "png",
  width = 11.69,
  height = 8.27,
  unit = "in",
  dpi = 300
)

p_topo <- ggplot() +
  # topo: elevation colours
  geom_spatraster(data = elev, aes(fill = elev), maxcell = 5e6) +
  scale_fill_gradientn(
    colours = col_relief,
    values = scales::rescale(c(0, 300, 800, 1500, 2300, 3200)),
    limits = c(0, 3200),
    na.value = NA,
    guide = "none"
  ) +
  new_scale_fill() +
  geom_spatraster(
    # topo: hillshade
    data = hill,
    aes(fill = hill),
    alpha = 0.45,
    maxcell = 5e6
  ) +
  scale_fill_gradient(
    low = col_hill_low,
    high = col_hill_high,
    na.value = NA,
    guide = "none"
  ) +
  geom_sf(
    # topo: coastline
    data = st_transform(land, crs_plot),
    fill = NA,
    colour = col_coast_topo,
    linewidth = 0.2
  ) +
  geom_sf(
    # topo: driving and flight routes
    data = route_topo,
    aes(linetype = mode),
    colour = col_route_topo,
    linewidth = 0.9
  ) +
  shadowtext::geom_shadowtext(
    # topo: stay and airport labels
    data = labels_topo,
    aes(geometry = geometry, label = text, hjust = hjust),
    stat = "sf_coordinates",
    family = label_font,
    fontface = "bold.italic",
    size = 14 / .pt,
    colour = col_label_text,
    bg.colour = col_halo,
    bg.r = 0.18
  ) +
  geom_sf_text(
    # topo: plane icon
    data = icons,
    aes(label = icon),
    family = symbol_font,
    size = 34 / .pt,
    colour = col_route_topo,
    nudge_y = -9000
  ) +
  geom_sf(
    # topo: walk circles
    data = walk_labels,
    shape = 21,
    size = 5,
    stroke = 0.6,
    fill = col_walk,
    colour = col_halo
  ) +
  geom_sf_text(
    # topo: walk numbers
    data = walk_labels,
    aes(label = num),
    colour = col_number,
    fontface = "bold",
    size = 8 / .pt
  ) +
  scale_linetype_manual(
    values = c(car = "solid", walk = "dotted", flight = "dashed"),
    guide = "none"
  ) +
  coord_sf(
    xlim = c(bb_main[["xmin"]], bb_main[["xmax"]]),
    ylim = c(bb_main[["ymin"]], bb_main[["ymax"]]),
    expand = FALSE
  ) +
  labs(
    title = plot_title,
    subtitle = subtitle
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = col_page, colour = NA),
    panel.background = element_rect(fill = col_sea_topo, colour = NA),
    plot.title.position = "plot",
    plot.margin = margin(10, 10, 10, 10),
    plot.title = element_textbox_simple(
      family = font,
      colour = col_title,
      face = "bold",
      size = 28,
      margin = margin(b = 2)
    ),
    plot.subtitle = element_textbox_simple(
      family = font,
      face = "italic",
      colour = col_text_light,
      size = 14,
      margin = margin(b = 6)
    ),
    plot.caption = element_text(
      colour = col_text_light,
      size = 8,
      margin = margin(t = 6, b = 6, r = 6)
    )
  )

p_topo_full <- p_topo /
  p_timeline /
  p_walks +
  plot_layout(heights = c(5, 0.9, 0.8)) +
  plot_annotation(
    caption = caption_topo,
    theme = theme(
      plot.caption = element_text(colour = col_text_light, size = 8)
    )
  ) &
  theme_page

p_topo_full

record_polaroid()

gg_stop_recording()

###############################################################################
###################
## Save png      ##
###################

ggsave(
  "2026/Day16/output/japan_travel_route.png",
  p_full,
  device = agg_png,
  width = 11.69,
  height = 8.27
)

ggsave(
  "2026/Day16/output/japan_travel_route_topo.png",
  p_topo_full,
  device = agg_png,
  width = 11.69,
  height = 8.27
)
