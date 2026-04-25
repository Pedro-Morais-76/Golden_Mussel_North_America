# ==============================================================================
# Figure 4 — Ship Traffic Visualization - Ports of Origin
#
# This script was used to produce Figure 4 in the article:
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
#   Visualizes ship traffic routes from ports where the golden mussel is
#   established (Asia and South America) to the Sacramento-San Joaquin
#   River Delta, California, USA (2023-2024). Panel A shows a world map
#   with great-circle routes; panel B shows a timeline of vessel arrivals.
# ==============================================================================

# Load required libraries
library(ggplot2)
library(maps)
library(geosphere)
library(dplyr)
library(readr)
library(ggrepel)
library(patchwork)
library(lubridate)
library(cowplot)
library(here)

# ==============================================================================
# CONFIGURATION
# ==============================================================================

# Set project root by finding the script file
here::i_am("Golden_Mussel_Port_of_Origin_Map-Timeline_2023_2024.r")

# UC Berkeley brand colors
BERKELEY_BLUE <- rgb(0, 50, 98, maxColorValue = 255)
BERKELEY_GOLD <- rgb(253, 181, 21, maxColorValue = 255)

# Exact SiteName values for golden mussel ports (coordinates CSV; used for map panel A)
GOLDEN_MUSSEL_SITE_NAMES <- c(
  "Buenos Aires",
  "Hong Kong",
  "Osaka",
  "Rio Grande, Brazil",
  "San Lorenzo, Argentina",
  "Tianjin"
)

# Port call codes for golden mussel ports (column G = FromPort; used for timeline panel B)
GOLDEN_MUSSEL_PORT_CODES <- c(
  "AR CMP" = "Buenos Aires",
  "HK ***" = "Hong Kong",
  "JP OSA" = "Osaka",
  "BR RIG" = "Rio Grande",
  "AR SLO" = "San Lorenzo",
  "CN TXG" = "Tianjin"
)

# File paths
MAP_DATA_FILE     <- here("data", "Golden_Mussel_Ports_of_Origin_Coordinates.csv")
TRAFFIC_DATA_FILE <- here("data", "Golden_Mussel_Port_of_Origin_Map_Timeline_Infographic_2023_2024.csv")
OUTPUT_FILE       <- here("results", "Golden_Mussel_Port_of_Origin_Timeline_2023-2024.tiff")

# Map configuration
ORIGIN_LON  <- -121.753
ORIGIN_LAT  <-   38.018
ORIGIN_NAME <- "Delta"

# ==============================================================================
# HELPER FUNCTIONS
# ==============================================================================

# Generate great circle routes between two points
make_gc <- function(from, to_lon, to_lat, route_name, n = 100) {
  gc <- geosphere::gcIntermediate(
    c(as.numeric(from["lon"]), as.numeric(from["lat"])),
    c(as.numeric(to_lon), as.numeric(to_lat)),
    n = n, addStartEnd = TRUE, breakAtDateLine = TRUE
  )

  if (is.list(gc)) {
    gc_df <- lapply(gc, as.data.frame) |> bind_rows()
  } else {
    gc_df <- as.data.frame(gc)
  }

  colnames(gc_df) <- c("lon", "lat")
  gc_df$long2 <- ifelse(gc_df$lon < 0, gc_df$lon + 360, gc_df$lon)
  gc_df$route <- route_name
  gc_df
}

# Custom x-axis labels: month abbreviation, year for Jan 2023, 2024, and 2025
label_month_year <- function(d) {
  labs <- format(d, "%b")
  yrs  <- format(d, "%Y")
  idx_jan_2023 <- !is.na(d) & format(d, "%Y-%m") == "2023-01"
  idx_jan_2024 <- !is.na(d) & format(d, "%Y-%m") == "2024-01"
  idx_jan_2025 <- !is.na(d) & format(d, "%Y-%m") == "2025-01"
  labs[idx_jan_2023] <- paste0(labs[idx_jan_2023], "\n", yrs[idx_jan_2023])
  labs[idx_jan_2024] <- paste0(labs[idx_jan_2024], "\n", yrs[idx_jan_2024])
  labs[idx_jan_2025] <- paste0(labs[idx_jan_2025], "\n", yrs[idx_jan_2025])
  labs
}

# ==============================================================================
# DATA LOADING AND VALIDATION
# ==============================================================================

if (!file.exists(MAP_DATA_FILE)) {
  stop("Map data file not found: ", MAP_DATA_FILE)
}

destinations <- read_csv(
  MAP_DATA_FILE,
  col_types = cols(
    SiteName  = col_character(),
    Longitude = col_double(),
    Latitude  = col_double()
  ),
  show_col_types = FALSE
)

if (!file.exists(TRAFFIC_DATA_FILE)) {
  stop("Traffic data file not found: ", TRAFFIC_DATA_FILE)
}

traffic_raw <- read_csv(
  TRAFFIC_DATA_FILE,
  col_types = cols(.default = col_character()),
  show_col_types = FALSE
)

if ("ArrivalDate" %in% colnames(traffic_raw)) {
  traffic <- traffic_raw |>
    mutate(
      date_raw    = ArrivalDate,
      ArrivalDate = lubridate::mdy(ArrivalDate)
    )
} else {
  stop("ArrivalDate column not found in traffic file")
}

# ==============================================================================
# DATA PREPARATION
# ==============================================================================

origin <- data.frame(city = ORIGIN_NAME, lon = ORIGIN_LON, lat = ORIGIN_LAT)
origin$lon2 <- ifelse(origin$lon < 0, origin$lon + 360, origin$lon)

delta_label <- data.frame(
  lon2  = ORIGIN_LON + 360,
  lat   = ORIGIN_LAT,
  label = "Delta"
)

legend_label <- data.frame(
  x     = 80,
  y     = -43,
  label = "Port with golden mussel"
)

destinations <- destinations |>
  mutate(lon = Longitude, lat = Latitude, lon2 = ifelse(lon < 0, lon + 360, lon))

destinations_gm <- destinations |>
  filter(SiteName %in% GOLDEN_MUSSEL_SITE_NAMES) |>
  mutate(
    SiteName = case_when(
      SiteName == "Hong Kong"              ~ "Hong Kong\n(China)",
      SiteName == "Tianjin"               ~ "Tianjin\n(China)",
      SiteName == "Osaka"                 ~ "Osaka\n(Japan)",
      SiteName == "Buenos Aires"          ~ "Buenos Aires\n(Argentina)",
      SiteName == "San Lorenzo, Argentina" ~ "San Lorenzo\n(Argentina)",
      SiteName == "Rio Grande, Brazil"    ~ "Rio Grande\n(Brazil)",
      TRUE ~ SiteName
    )
  )

world2 <- map_data("world2")
routes_list <- lapply(seq_len(nrow(destinations)), function(i) {
  make_gc(from = origin, to_lon = destinations$lon[i], to_lat = destinations$lat[i],
          route_name = paste(origin$city, destinations$SiteName[i], sep = "-"))
})
routes_df <- bind_rows(routes_list)

routes_gm_df <- routes_df |>
  filter(route %in% paste(ORIGIN_NAME, GOLDEN_MUSSEL_SITE_NAMES, sep = "-"))

timeline_data <- traffic |>
  filter(
    FromPort %in% names(GOLDEN_MUSSEL_PORT_CODES),
    !is.na(ArrivalDate),
    ArrivalDate >= as.Date("2023-01-01"),
    ArrivalDate <= as.Date("2024-12-31")
  ) |>
  mutate(
    Label_Port = GOLDEN_MUSSEL_PORT_CODES[FromPort]
  )

# ==============================================================================
# VISUALIZATION: MAP (panel A)
# ==============================================================================

p_map <- ggplot() +
  geom_polygon(data = world2, aes(x = long, y = lat, group = group), fill = "grey85", color = "gray80") +
  geom_vline(xintercept = seq(0, 360, by = 45), linetype = "dotted", color = "white", linewidth = 0.6) +
  geom_hline(yintercept = seq(-75, 75, by = 25), linetype = "dotted", color = "white", linewidth = 0.6) +
  geom_path(data = routes_df,    aes(x = long2, y = lat, group = route), color = "white",        linewidth = 0.4) +
  geom_path(data = routes_gm_df, aes(x = long2, y = lat, group = route), color = BERKELEY_GOLD, linewidth = 0.4) +
  geom_point(data = destinations_gm, aes(x = lon2, y = lat),
             color = BERKELEY_GOLD, fill = BERKELEY_GOLD, size = 2.0, shape = 21) +
  geom_text_repel(data = destinations_gm, aes(x = lon2, y = lat, label = SiteName),
                  family = "Calibri", size = 2.5, fontface = "bold",
                  bg.colour = "white", bg.r = 0.15, lineheight = 0.8) +
  geom_point(data = origin, aes(x = lon2, y = lat),
             color = "white", fill = "white", size = 2.1, shape = 21) +
  geom_point(data = origin, aes(x = lon2, y = lat),
             color = BERKELEY_GOLD, fill = BERKELEY_GOLD, size = 3.0, shape = 21) +
  geom_text_repel(data = delta_label, aes(x = lon2, y = lat, label = label),
                  nudge_x = 1.0, nudge_y = 1.0, family = "Calibri", size = 2.5,
                  fontface = "bold", bg.colour = "white", bg.r = 0.15) +
  coord_quickmap(xlim = c(70, 315), ylim = c(-55, 72)) +
  scale_x_continuous(breaks = seq(90, 315, by = 45),
                     labels = c("90", "135", "180", "-135", "-90", "-45")) +
  scale_y_continuous(breaks = seq(-50, 50, by = 25), labels = seq(-50, 50, by = 25)) +
  theme_minimal(base_family = "Calibri") +
  theme(
    axis.title.x = element_text(family = "Calibri", size = 12),
    axis.title.y = element_text(family = "Calibri", size = 12),
    axis.text.x  = element_text(family = "Calibri", size = 10),
    axis.text.y  = element_text(family = "Calibri", size = 10),
    panel.background = element_rect(fill = "#9EBCD8", color = NA),
    plot.background  = element_rect(fill = "white",  color = NA),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    plot.margin = margin(t = 0, r = 5, b = 0, l = 5)
  ) +
  annotate("rect", xmin = 70, xmax = 139, ymin = -47, ymax = -39, fill = alpha("gray80", 0.7)) +
  annotate("point", x = 75, y = -43, color = BERKELEY_GOLD, fill = BERKELEY_GOLD, size = 2.5, shape = 21) +
  geom_text_repel(data = legend_label, aes(x = x, y = y, label = label),
                  family = "Calibri", size = 2.5, fontface = "bold",
                  bg.colour = "white", bg.r = 0.15) +
  labs(x = "Longitude (\u00B0)", y = "Latitude (\u00B0)")

p_map_with_title <- ggdraw(p_map) +
  draw_label(
    "A   Origin of ships arriving in the Sacramento-San Joaquin River Delta in 2023 and 2024",
    x = 0.465, y = 0.95,
    hjust = 0.5, vjust = 1,
    fontfamily = "Calibri",
    fontface   = "bold",
    size       = 10
  )

# ==============================================================================
# VISUALIZATION: TIMELINE (panel B)
# ==============================================================================

if (nrow(timeline_data) > 0) {
  timeline_data_segments <- timeline_data |>
    arrange(ArrivalDate) |>
    mutate(
      position_index = row_number(),
      y_end  = ifelse(position_index %% 2 == 1, 0.04, -0.04),
      y_start = 0
    )

  p_time <- ggplot(timeline_data_segments, aes(x = ArrivalDate)) +
    geom_hline(yintercept = 0, color = "grey70", linewidth = 0.5) +
    geom_segment(
      aes(x = ArrivalDate, y = 0, xend = ArrivalDate, yend = y_end),
      color = BERKELEY_GOLD, linewidth = 0.8
    ) +
    geom_point(aes(x = ArrivalDate, y = 0), color = BERKELEY_GOLD, size = 2.5) +
    geom_text_repel(
      aes(x = ArrivalDate, y = y_end, label = Label_Port),
      nudge_y   = ifelse(timeline_data_segments$y_end > 0, 0.01, -0.01),
      direction = "y",
      size      = 2.5,
      family    = "Calibri",
      fontface  = "bold",
      bg.colour = "white",
      bg.r      = 0.12
    ) +
    scale_x_date(
      limits     = as.Date(c("2023-01-01", "2025-01-01")),
      date_breaks = "1 month",
      labels     = label_month_year,
      expand     = expansion(mult = c(0.01, 0.01))
    ) +
    scale_y_continuous(limits = c(-0.08, 0.08), breaks = NULL) +
    labs(
      title = "B   Timeline of arrivals from ports where the golden mussel is present",
      x = "Arrival date",
      y = NULL
    ) +
    theme_minimal(base_family = "Calibri") +
    theme(
      plot.title       = element_text(family = "Calibri", face = "bold", size = 9,
                                      hjust = 0, margin = margin(b = 2)),
      axis.text.y      = element_blank(),
      axis.text.x      = element_text(family = "Calibri", size = 8),
      axis.title.x     = element_text(family = "Calibri", size = 12),
      panel.grid.major.y = element_blank(),
      panel.grid.minor.y = element_blank(),
      panel.grid.minor.x = element_blank(),
      panel.grid.major.x = element_line(colour = alpha("gray70", 0.5),
                                        linetype = "solid", linewidth = 0.4),
      plot.margin = margin(t = 0, r = 5, b = 5, l = 5)
    )
} else {
  p_time <- ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = "No data", family = "Calibri") +
    theme_void()
}

# ==============================================================================
# COMBINE AND SAVE
# ==============================================================================

p_combined <- p_map_with_title / p_time + plot_layout(heights = c(3, 1))

ggsave(filename = OUTPUT_FILE, plot = p_combined, device = "tiff",
       dpi = 300, width = 16.51, height = 16.0, units = "cm")
