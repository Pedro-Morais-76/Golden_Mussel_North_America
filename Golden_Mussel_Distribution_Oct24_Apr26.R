# ==================================================================================
# Figure 2 — Distribution of the Golden Mussel in California (Oct. 2024– Apr. 2026)
#
# This script was used to produce Figure 2 in the article:
#
#   Morais, P. (2026). The Golden Mussel Limnoperna fortunei (Dunker, 1857)
#   Arrived in North America. Diversity, 18(5), 246.
#   https://doi.org/10.3390/d18050246
#
# Author:  Pedro Morais
#          Marine Science Institute, University of Texas at Austin
#          750 Channel View Dr., Port Aransas, TX 78373, USA
#
# Received: 13 March 2026 | Revised: 8 April 2026 |
# Accepted: 13 April 2026 | Published: 23 April 2026
#
# Description:
#   Produces a two-panel figure: a detailed map of golden mussel
#   (Limnoperna fortunei) occurrence records in California (Oct 2024 –
#   Apr 2026) overlaid on a shaded relief basemap, with State Water Project
#   and Central Valley Project canal routes; and a Robinson-projection globe
#   inset highlighting California's location.
# ==============================================================================

required_packages <- c("ggplot2", "maps", "dplyr", "readr", "sf", "scales",
                       "ggtext", "here", "maptiles", "terra", "tidyterra",
                       "rnaturalearth", "patchwork")
new_packages <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]
if (length(new_packages)) install.packages(new_packages)

library(ggplot2)
library(maps)
library(dplyr)
library(readr)
library(sf)
library(scales)
library(ggtext)
library(here)
library(maptiles)
library(terra)
library(tidyterra)
library(rnaturalearth)
library(patchwork)

here::i_am("Golden_Mussel_Distribution_Oct24_Apr26.R")

# ============================================================
# 1. CALIFORNIA MAP DATA
# ============================================================

file_path <- here("data", "Golden_Mussel_Distribution_Oct2024_Apr2026.csv")
df <- read_csv(file_path)

# Notable records: first observation, 2 Oct 2025, most southern
special_points <- df[c(1, 110, 125), ] |>
  mutate(
    date_label = c("17 Oct 2024", "29 Sep 2025", "15 Jan 2026"),
    nudge_x    = c(0.7, 0.9, 0.72),
    nudge_y    = c( 0.17, 0, 0.15)
  )

states <- map_data("state")
world  <- map_data("world")

california   <- states |> filter(region == "california")
other_states <- states |> filter(region %in% c("oregon", "nevada", "arizona", "idaho", "utah"))
mexico       <- world  |> filter(region == "Mexico")

swp_path <- here("shapefiles", "i17_StateWaterProject_Centerline.shp")
if (file.exists(swp_path)) {
  swp_sf <- st_read(swp_path)
  swp_sf <- st_transform(swp_sf, crs = 4326)
} else {
  swp_sf <- NULL
}

cvp_path <- here("shapefiles", "Refuge_Conveyance_Waterways_-_Central_Valley_Project_Improvement_Act_[ds2635].shp")
if (file.exists(cvp_path)) {
  cvp_sf <- st_read(cvp_path)
  cvp_sf <- st_transform(cvp_sf, crs = 4326)
} else {
  cvp_sf <- NULL
}

xmin <- -124.9; xmax <- -113.9
ymin <-   32.2; ymax <-   42.4

message("Fetching Esri.WorldShadedRelief tiles...")
bbox_sp     <- sf::st_as_sf(data.frame(x = c(xmin, xmax), y = c(ymin, ymax)),
                             coords = c("x", "y"), crs = 4326)
bbox_extent <- sf::st_bbox(bbox_sp)
satellite_tiles <- get_tiles(x = bbox_extent, provider = "Esri.WorldShadedRelief",
                             zoom = 8, cache = TRUE)
message("Tiles ready.")

cities_normal <- data.frame(
  city    = c("Sacramento", "Stockton"),
  lat     = c(38.575764, 37.957701),
  lng     = c(-121.478851, -121.290780),
  nudge_x = c(1.05, 0.8),
  nudge_y = c(0.0, -0.1)
)
cities_right <- data.frame(
  city    = c("Los\nAngeles", "San\nFrancisco"),
  lat     = c(34.052235, 37.774929),
  lng     = c(-118.243683, -122.419418),
  nudge_x = c(-0.3, -0.2),
  nudge_y = c(-0.3, -0.2)
)
cities_all <- data.frame(
  city = c("Sacramento", "Los Angeles", "Stockton", "San Francisco"),
  lat  = c(38.575764, 34.052235, 37.957701, 37.774929),
  lng  = c(-121.478851, -118.243683, -121.290780, -122.419418)
)
ca_label <- data.frame(x = -118.5, y = 36.5, label = "California")

# ============================================================
# 2. BUILD CALIFORNIA MAP
# ============================================================

p_ca <- ggplot() +
  annotate("rect", xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
           fill = "#E8F4F8", color = NA) +
  geom_spatraster_rgb(data = satellite_tiles, max_rgb = 255) +
  geom_polygon(data = other_states, aes(x = long, y = lat, group = group),
               fill = NA, color = "white", linewidth = 0.4) +
  geom_polygon(data = mexico, aes(x = long, y = lat, group = group),
               fill = NA, color = "white", linewidth = 0.4) +
  geom_polygon(data = california, aes(x = long, y = lat, group = group),
               fill = NA, color = "gold", linewidth = 0.8) +
  geom_vline(xintercept = c(-124, -123, -122, -121, -120, -119, -118, -117, -116, -115),
             color = "#CCCCCC", linetype = "dotted", linewidth = 0.3) +
  geom_hline(yintercept = c(33, 34, 35, 36, 37, 38, 39, 40, 41, 42),
             color = "#CCCCCC", linetype = "dotted", linewidth = 0.3) +
  {if (!is.null(cvp_sf)) {
    geom_sf(data = cvp_sf, aes(geometry = geometry),
            color = "#FF8C00", linewidth = 0.2, alpha = 1.0, inherit.aes = FALSE)
  }} +
  {if (!is.null(swp_sf)) {
    geom_sf(data = swp_sf, aes(geometry = geometry),
            color = "#0052CC", linewidth = 0.2, alpha = 1.0, inherit.aes = FALSE)
  }} +
  geom_point(data = df, aes(x = Longitude, y = Latitude),
             color = "#003262", fill = "gold", shape = 21, size = 2.0, stroke = 0.5) +
  # Notable records (same color, dates distinguish them in caption)
  geom_point(data = special_points,
             aes(x = Longitude, y = Latitude),
             color = "#003262", fill = "#E63946",
             shape = 21, size = 2.5, stroke = 0.7) +
  # Date labels next to notable points
  geom_text(data = special_points,
            aes(x = Longitude + nudge_x, y = Latitude + nudge_y, label = date_label),
            color = "#E63946", size = 2.0, fontface = "plain") +
  geom_point(data = cities_all, aes(x = lng, y = lat),
             color = "black", fill = "black", shape = 21, size = 2.0, stroke = 0) +
  geom_text(data = cities_normal,
            aes(x = lng + nudge_x, y = lat + nudge_y, label = city),
            color = "black", size = 3, fontface = "plain", hjust = 0.5, lineheight = 0.8) +
  geom_text(data = cities_right,
            aes(x = lng + nudge_x, y = lat + nudge_y, label = city),
            color = "black", size = 3, fontface = "plain", hjust = 1, lineheight = 0.8) +
  annotate("segment", x = -124.5, xend = -124.5, y = 41.0, yend = 41.4,
           arrow = arrow(length = unit(0.25, "cm"), type = "open"),
           color = "black", linewidth = 0.5) +
  annotate("text", x = -124.5, y = 41.55, label = "N",
           size = 3.5, fontface = "bold", color = "black") +
  annotate("segment", x = -124.0, xend = -122.5, y = 32.7, yend = 32.7,
           color = "black", linewidth = 0.5) +
  annotate("segment", x = -124.0, xend = -124.0, y = 32.6, yend = 32.8,
           color = "black", linewidth = 0.5) +
  annotate("segment", x = -122.5, xend = -122.5, y = 32.6, yend = 32.8,
           color = "black", linewidth = 0.5) +
  annotate("text", x = -123.25, y = 32.45, label = "200 km", size = 2.5, color = "black") +
  annotate("rect", xmin = -124.0, xmax = -121.1, ymin = 33.02, ymax = 34.3,
           fill = "white", color = "#CCCCCC", linewidth = 0.4, alpha = 0.95) +
  annotate("point", x = -123.7, y = 34.08,
           color = "#003262", fill = "gold", shape = 21, size = 2.0, stroke = 0.5) +
  annotate("text", x = -123.4, y = 34.08, label = "Golden Mussel",
           size = 2.2, family = "Calibri", color = "black", hjust = 0) +
  annotate("point", x = -123.7, y = 33.83,
           color = "#003262", fill = "#E63946", shape = 21, size = 2.0, stroke = 0.5) +
  annotate("text", x = -123.4, y = 33.83, label = "Notable Records",
           size = 2.2, family = "Calibri", color = "black", hjust = 0) +
  annotate("segment", x = -123.8, xend = -123.55, y = 33.58, yend = 33.58,
           color = "#0052CC", linewidth = 0.5) +
  annotate("text", x = -123.4, y = 33.58, label = "State Water Project",
           size = 2.2, family = "Calibri", color = "black", hjust = 0) +
  annotate("segment", x = -123.8, xend = -123.55, y = 33.33, yend = 33.33,
           color = "#FF8C00", linewidth = 0.5) +
  annotate("text", x = -123.4, y = 33.33, label = "Central Valley Project",
           size = 2.2, family = "Calibri", color = "black", hjust = 0) +
  geom_text(data = ca_label, aes(x = x, y = y, label = label),
            color = "black", size = 5, fontface = "bold") +
  coord_sf(xlim = c(xmin, xmax), ylim = c(ymin, ymax), expand = FALSE) +
  scale_x_continuous(name = "Longitude (°)",
                     breaks = c(-124, -122, -120, -118, -116),
                     labels = c("-124", "-122", "-120", "-118", "-116")) +
  scale_y_continuous(name = "Latitude (°)",
                     breaks = c(34, 36, 38, 40, 42),
                     labels = c("34", "36", "38", "40", "42")) +
  labs(title = "Distribution of Golden Mussel <i>Limnoperna fortunei</i> (Dunker, 1857)<br>
    <span style='font-size:10.8pt; font-weight:normal'>October 2024 - October 2025</span>") +
  theme(
    plot.background  = element_rect(fill = "#FAFAFA", color = NA),
    panel.background = element_rect(fill = NA, color = NA),
    plot.title = element_markdown(hjust = 0.5, size = 10.8, lineheight = 1.2,
                                  margin = margin(b = 2), color = "#333333"),
    axis.text  = element_text(size = 9, color = "#333333"),
    axis.title = element_text(size = 10, color = "#333333"),
    plot.margin = margin(t = 2, r = 5, b = 2, l = 5, unit = "mm")
  )

# ============================================================
# 3. GLOBE MAP DATA
# ============================================================

world_sf      <- ne_countries(scale = "medium", returnclass = "sf")
states_sf     <- ne_states(country = "united states of america", returnclass = "sf")
canada_sf     <- ne_countries(country = "canada", scale = "medium", returnclass = "sf")
mexico_sf     <- ne_countries(country = "mexico", scale = "medium", returnclass = "sf")
california_sf <- states_sf[states_sf$name == "California", ]

robinson_crs <- "+proj=robin +lon_0=0 +x_0=0 +y_0=0 +ellps=WGS84 +datum=WGS84 +units=m +no_defs"

world_robin      <- st_transform(world_sf,      crs = robinson_crs)
states_robin     <- st_transform(states_sf,     crs = robinson_crs)
california_robin <- st_transform(california_sf, crs = robinson_crs)
canada_robin     <- st_transform(canada_sf,     crs = robinson_crs)
mexico_robin     <- st_transform(mexico_sf,     crs = robinson_crs)

lon_seq       <- seq(-180, 180, by = 0.5)
top_edge      <- cbind(lon_seq, 89.999)
right_connect <- cbind(180,  seq( 89.999, -89.999, length.out = 50))
bottom_edge   <- cbind(rev(lon_seq), -89.999)
left_connect  <- cbind(-180, seq(-89.999,  89.999, length.out = 50))
ocean_coords  <- rbind(top_edge, right_connect, bottom_edge, left_connect, top_edge[1, , drop = FALSE])

ocean_polygon <- st_polygon(list(ocean_coords)) |>
  st_sfc(crs = 4326) |>
  st_transform(crs = robinson_crs)

ocean_bbox <- st_bbox(ocean_polygon)

graticule       <- st_graticule(lat = seq(-90, 90, 45), lon = seq(-180, 180, 45))
graticule_robin <- st_transform(graticule, crs = robinson_crs)

north_pole_line <- st_linestring(matrix(c(seq(-180, 180, 1), rep( 90, 361)), ncol = 2)) |>
  st_sfc(crs = 4326) |> st_transform(crs = robinson_crs)
south_pole_line <- st_linestring(matrix(c(seq(-180, 180, 1), rep(-90, 361)), ncol = 2)) |>
  st_sfc(crs = 4326) |> st_transform(crs = robinson_crs)
west_meridian   <- st_linestring(matrix(c(rep(-180, 181), seq(-90, 90, 1)), ncol = 2)) |>
  st_sfc(crs = 4326) |> st_transform(crs = robinson_crs)
east_meridian   <- st_linestring(matrix(c(rep( 180, 181), seq(-90, 90, 1)), ncol = 2)) |>
  st_sfc(crs = 4326) |> st_transform(crs = robinson_crs)

# ============================================================
# 4. BUILD GLOBE MAP
# ============================================================

p_globe <- ggplot() +
  geom_sf(data = ocean_polygon,          fill = "#9EBCD8", color = NA) +
  geom_sf(data = world_robin,            fill = "lightgray", color = "darkgray", linewidth = 0.1) +
  geom_sf(data = states_robin,           fill = "lightgray", color = "white",    linewidth = 0.0) +
  geom_sf(data = california_robin,       fill = "gold", color = "darkgoldenrod", linewidth = 0.1) +
  geom_sf(data = st_union(states_robin), fill = NA, color = "darkgray",          linewidth = 0.1) +
  geom_sf(data = canada_robin,           fill = NA, color = "darkgray",          linewidth = 0.1) +
  geom_sf(data = mexico_robin,           fill = NA, color = "darkgray",          linewidth = 0.1) +
  geom_sf(data = graticule_robin,        color = "white", linewidth = 0.2, linetype = "dotted") +
  geom_sf(data = north_pole_line,        color = "black", linetype = "solid", linewidth = 0.5) +
  geom_sf(data = south_pole_line,        color = "black", linetype = "solid", linewidth = 0.5) +
  geom_sf(data = west_meridian,          color = "black", linetype = "solid", linewidth = 0.5) +
  geom_sf(data = east_meridian,          color = "black", linetype = "solid", linewidth = 0.5) +
  coord_sf(xlim = c(ocean_bbox["xmin"] - 150000, ocean_bbox["xmax"] + 150000),
           ylim = c(ocean_bbox["ymin"] - 150000, ocean_bbox["ymax"] + 150000),
           expand = FALSE) +
  theme_void() +
  theme(
    panel.background = element_rect(fill = NA, color = NA),
    plot.background  = element_rect(fill = NA, color = NA),
    plot.margin = margin(1, 1, 1, 1)
  )

# ============================================================
# 5. COMBINE: GLOBE INSET IN TOP-RIGHT OF CALIFORNIA MAP
# ============================================================

combined <- p_ca +
  inset_element(
    p_globe,
    left     = 0.49,
    bottom   = 0.52,
    right    = 0.97,
    top      = 0.97,
    align_to = "panel"
  )

print(combined)

# ============================================================
# 6. SAVE
# ============================================================

ggsave(
  plot     = combined,
  filename = here("results", "Golden_Mussel_Distribution_North_America_Oct24-Apr26.tiff"),
  device   = "tiff",
  dpi      = 300,
  width    = 15,
  height   = 14,
  units    = "cm"
)
