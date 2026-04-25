# ==============================================================================
# Figure 3 — Ship Traffic Analysis: Sacramento and Stockton Ports (2023–2024)
#
# This script was used to produce Figure 3 in the article:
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
#   Produces a multi-panel infographic summarizing ship traffic to Sacramento
#   and Stockton ports in 2023-2024, including origin breakdowns by port and
#   country, and monthly traffic trends.
# ==============================================================================

library(dplyr)
library(ggplot2)
library(patchwork)
library(scales)
library(tidyr)
library(ggtext)
library(forcats)
library(cowplot)
library(here)

here::i_am("Golden_Mussel_Ship_Traffic_2023_2024.R")

# -------------------------
# Styling & size parameters (30% reduction)
# -------------------------
font_sizes <- list(
  title = 14,
  subtitle = 7,
  summary_num = 8.4,
  summary_text = 7,
  bar_numbers = 8.4,
  bar_title = 8.4,
  axes_legend = 7,
  country_title = 7,
  country_labels = 7,
  port_labels = 7
)

annotation_size <- font_sizes$bar_numbers / .pt
letter_size <- 9.8 / .pt
axis_text_gap <- 6

colors <- list(
  sac = "#a6dba0",
  stk = "#1b7837",
  bg  = "#f5f5f5"
)

# =========================================
# SECTION 2: DATA LOADING & PREPROCESSING
# =========================================

traffic_df <- read.csv(
  "data/Golden_Mussel_Port_of_Origin_Map_Timeline_Infographic_2023_2024.csv",
  stringsAsFactors = FALSE
)

# 1) Rename Port_Area -> IE ONCE
traffic_df <- traffic_df |>
  rename(IE = `Port_Area`)

# 2) Create ToPort_label
traffic_df <- traffic_df |>
  mutate(
    ToPort_label = case_when(
      ToPort == "SCK" ~ "Stockton",
      ToPort == "SAC" ~ "Sacramento",
      TRUE ~ ToPort
    )
  )

# **MODIFIED:  Apply exclusion filter to the entire traffic_df dataset**
# This ensures all panels use data that excludes Sacramento and Stockton from Local Ports
traffic_df <- traffic_df |>
  filter(!(IE == "Internal" & From_Port_Name %in% c("Sacramento", "Stockton")))

# 3) Monthly IE table – create Month_Year from ArrivalDate
monthly_ie <- traffic_df |>
  mutate(
    ArrivalDate = as.Date(ArrivalDate, format = "%d-%m-%Y"),
    Month_Year = format(ArrivalDate, "%m-%Y")
  ) |>
  filter(ToPort_label %in% c("Stockton", "Sacramento")) |>
  count(Month_Year, ToPort_label, IE, name = "n") |>
  mutate(
    IE = case_when(
      IE == "External" ~ "Other Origins",
      IE == "Internal" ~ "Local Ports",
      TRUE ~ IE
    )
  )

# -------------------------
# Port totals using base R loop (no fragile column names)
# -------------------------
port_totals_raw <- monthly_ie |>
  group_by(ToPort_label, IE) |>
  summarise(count = sum(n), .groups = "drop")

port_totals <- data.frame()
for (port in unique(port_totals_raw$ToPort_label)) {
  port_data <- port_totals_raw[port_totals_raw$ToPort_label == port, ]
  total_ships <- sum(port_data$count)
  local <- sum(port_data$count[port_data$IE %in% c("Local Ports", "Internal")])
  other_origins <- sum(port_data$count[port_data$IE %in% c("Other Origins", "External")])
  local_pct <- round(local / max(total_ships, 1) * 100, 1)
  
  port_totals <- rbind(
    port_totals,
    data.frame(
      ToPort_label = port,
      total = total_ships,
      local_count = local,
      other_origins_count = other_origins,
      local_pct = local_pct
    )
  )
}

# Sac / Stk summaries for Panel A
sac_data <- port_totals[port_totals$ToPort_label == "Sacramento", ]
stk_data <- port_totals[port_totals$ToPort_label == "Stockton", ]

sac_total <- sac_data$total
stk_total <- stk_data$total
grand_total <- sac_total + stk_total

stats_data <- data.frame(
  Metric = c("Local Ports", "Other Origins"),
  Sacramento = c(sac_data$local_count, sac_data$other_origins_count),
  Stockton   = c(stk_data$local_count, stk_data$other_origins_count)
)

# -------------------------
# stats_plot data (KEEP ORIGINAL WITH %>%)
# -------------------------
stats_pct <- stats_data %>%
  mutate(
    Sacramento_pct = Sacramento / sac_total * 100,
    Stockton_pct   = Stockton   / stk_total * 100
  ) %>%
  select(Metric, Sacramento_pct, Stockton_pct) %>%
  pivot_longer(
    cols      = c(Sacramento_pct, Stockton_pct),
    names_to  = "Port",
    values_to = "pct",
    names_pattern = "(.*)_pct"
  ) %>%
  mutate(Port = factor(Port, levels = c("Sacramento", "Stockton")))

stats_labels <- stats_data %>%
  pivot_longer(cols = c(Sacramento, Stockton),
               names_to = "Port",
               values_to = "count") %>%
  mutate(Port = factor(Port, levels = c("Sacramento", "Stockton"))) %>%
  select(Metric, Port, count)

stats_plot <- left_join(stats_pct, stats_labels, by = c("Metric", "Port"))

# -------------------------
# **PANEL B:  Quarterly data - now uses filtered traffic_df**
# -------------------------
quarterly_data_new <- traffic_df |>
  filter(ToPort_label %in% c("Sacramento", "Stockton"), 
         Year %in% c(2023, 2024), 
         IE != "Internal") |>
  mutate(
    Quarter = factor(Quarter, levels = c("Q1", "Q2", "Q3", "Q4")),
    PortYear = case_when(
      ToPort_label == "Sacramento" & Year == 2023 ~ "Sacramento 2023",
      ToPort_label == "Sacramento" & Year == 2024 ~ "Sacramento 2024",
      ToPort_label == "Stockton"   & Year == 2023 ~ "Stockton 2023",
      ToPort_label == "Stockton"   & Year == 2024 ~ "Stockton 2024",
      TRUE ~ NA_character_
    ),
    PortYear = factor(PortYear, 
                      levels = c("Sacramento 2023", "Sacramento 2024", 
                                 "Stockton 2023", "Stockton 2024"))
  ) |>
  filter(! is.na(Quarter), !is.na(PortYear)) |>
  count(PortYear, Quarter, name = "ships", .drop = FALSE) |>
  group_by(PortYear) |>
  mutate(
    total_port = sum(ships),
    pct = ifelse(total_port > 0, ships / total_port * 100, 0)
  ) |>
  ungroup()

quarterly_data_new <- quarterly_data_new |>
  arrange(PortYear, Quarter) |>
  mutate(
    fill_color = case_when(
      Quarter == "Q1" ~ "#a6dba0",
      Quarter == "Q2" ~ "#66c2a4",
      Quarter == "Q3" ~ "#41ab5d",
      Quarter == "Q4" ~ "#1b7837",
      TRUE ~ "#a6dba0"
    )
  )

# -------------------------
# **PANEL C: Habitat data - now uses filtered traffic_df**
# -------------------------
habitat_overall <- traffic_df |>
  filter(ToPort_label %in% c("Sacramento", "Stockton"), 
         Year %in% c(2023, 2024), 
         IE != "Internal",
         !is.na(Habitat), Habitat != "") |>
  count(Habitat, name = "ships") |> 
  arrange(desc(ships)) |> 
  mutate(Habitat = fct_reorder(Habitat, ships, .desc = TRUE))

# -------------------------
# **PANEL D: Country-of-origin data - now uses filtered traffic_df**
# -------------------------
country_data <- traffic_df |>
  filter(ToPort_label %in% c("Sacramento", "Stockton"),
         IE == "External") |>
  mutate(origin_country = From_Port_Country) |>
  filter(!  is.na(origin_country), origin_country != "", origin_country != "NA") |>
  count(origin_country, name = "ships") |>
  slice_max(ships, n = 5) |>
  ungroup() |>
  mutate(origin_country = fct_reorder(origin_country, ships, .desc = TRUE))

# -------------------------
# **PANEL E: Sacramento ports - now uses filtered traffic_df**
# -------------------------
sac_ports_raw <- traffic_df |>
  filter(ToPort_label == "Sacramento", IE == "External") |>
  select(From_Port_Name, From_Port_Country) |>
  count(From_Port_Name, From_Port_Country, name = "ships")

sac_ports_total <- sum(sac_ports_raw$ships)

sac_ports_data <- sac_ports_raw |>
  mutate(
    percentage = (ships / sac_ports_total) * 100,
    port_name = ifelse(percentage >= 5, From_Port_Name, "Other Ports"),
    country   = ifelse(percentage >= 5, From_Port_Country, NA)
  ) |>
  group_by(port_name) |>
  summarise(
    ships   = sum(ships),
    country = first(na.omit(country)),
    .groups = "drop"
  ) |>
  arrange(desc(ships)) |>
  mutate(
    y_position = row_number(),
    port_name  = fct_reorder(port_name, ships, .desc = TRUE)
  )

# -------------------------
# **PANEL F: Stockton ports - now uses filtered traffic_df**
# -------------------------
stk_ports_raw <- traffic_df |>
  filter(ToPort_label == "Stockton", IE == "External") |>
  select(From_Port_Name, From_Port_Country) |>
  count(From_Port_Name, From_Port_Country, name = "ships")

stk_ports_total <- sum(stk_ports_raw$ships)

stk_ports_data <- stk_ports_raw |>
  mutate(
    percentage = (ships / stk_ports_total) * 100,
    port_name  = ifelse(percentage >= 5, From_Port_Name, "Other Ports"),
    country    = ifelse(percentage >= 5, From_Port_Country, NA)
  ) |>
  group_by(port_name) |>
  summarise(
    ships   = sum(ships),
    country = first(na.omit(country)),
    .groups = "drop"
  ) |>
  arrange(desc(ships)) |>
  mutate(
    y_position = row_number(),
    port_name  = fct_reorder(port_name, ships, .desc = TRUE)
  )

# Calculate label offsets for Panels E and F (outside aes() to avoid warnings)
sac_label_offset <- -max(sac_ports_data$ships) * 0.02
stk_label_offset <- -max(stk_ports_data$ships) * 0.02

port_colors <- c(
  "Other Ports" = "#a6dba0",
  "Long Beach"  = "#1b7837",
  "Manzanillo"  = "#66c2a4",
  "Vinh"        = "#238b45",
  "Nghi Son"    = "#41ab5d",
  "Morehead"    = "#78c679",
  "Tampico"     = "#addd8e",
  "Vancouver"   = "#d9f0a3",
  "Point Mugu"  = "#006d2c",
  "Huanghua"    = "#31a354",
  "Cam Pha"     = "#74c476",
  "Qingdao"     = "#a1d99b",
  "Rizhao"      = "#c7e9c0"
)
# =========================================
# SECTION 3: PANEL CREATION
# =========================================

# --------
# PANEL A (ORIGINAL VERSION)
# --------
p_stats_base <- ggplot(stats_plot, aes(x = Port, y = pct, fill = Metric)) +
  geom_col(position = "stack", linewidth = 0.6, width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = count),
            position = position_stack(vjust = 0.5),
            size = annotation_size, fontface = "bold",
            family = "Calibri", color = "white", show.legend = FALSE) +
  scale_fill_manual(values = c("Local Ports" = colors$sac,
                               "Other Origins"   = colors$stk),
                    guide = "none") +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     limits = c(0, 100),
                     expand = expansion(mult = c(0, 0.02))) +
  labs(x = NULL, y = NULL, 
       title = "Traffic From Local Ports vs. Other Origins") +
  coord_cartesian(clip = "off") +
  theme_minimal() +
  theme(
    text = element_text(family = "Calibri", size = font_sizes$axes_legend),
    axis.text = element_text(size = font_sizes$axes_legend),
    axis.text.y = element_text(size = font_sizes$axes_legend, margin = margin(r = axis_text_gap)),
    axis.title = element_blank(),
    plot.title = element_text(
      size = font_sizes$bar_title, 
      color = "gray30",
      hjust = 0.5,
      face = "bold",
      margin = margin(b = 5)
    ),
    legend.position = "none",
    plot.background = element_rect(fill = colors$bg, color = NA),
    panel.background = element_rect(fill = colors$bg, color = NA),
    panel.grid = element_blank(),
    plot.margin = margin(15, 10, 0, 10)
  ) +
  annotate("text", x = Inf, y = Inf, label = "A",
           size = letter_size, fontface = "bold",
           family = "Calibri", color = colors$stk,
           hjust = 1.5, vjust = 2.27)

# --------
# Panel B:  USING QUARTER & YEAR COLUMNS
# --------
quarterly_data_new <- traffic_df |>
  filter(ToPort_label %in% c("Sacramento", "Stockton"), 
         Year %in% c(2023, 2024), 
         IE != "Internal") |>
  mutate(
    Quarter = factor(Quarter, levels = c("Q1", "Q2", "Q3", "Q4")),
    PortYear = case_when(
      ToPort_label == "Sacramento" & Year == 2023 ~ "Sacramento 2023",
      ToPort_label == "Sacramento" & Year == 2024 ~ "Sacramento 2024",
      ToPort_label == "Stockton"   & Year == 2023 ~ "Stockton 2023",
      ToPort_label == "Stockton"   & Year == 2024 ~ "Stockton 2024",
      TRUE ~ NA_character_
    ),
    PortYear = factor(PortYear, 
                      levels = c("Sacramento 2023", "Sacramento 2024", 
                                 "Stockton 2023", "Stockton 2024"))
  ) |>
  filter(!is.na(Quarter), !is.na(PortYear)) |>
  count(PortYear, Quarter, name = "ships", .drop = FALSE) |>
  group_by(PortYear) |>
  mutate(
    total_port = sum(ships),
    pct = ifelse(total_port > 0, ships / total_port * 100, 0)
  ) |>
  ungroup()

quarterly_data_new <- quarterly_data_new |>
  arrange(PortYear, Quarter) |>
  mutate(
    fill_color = case_when(
      Quarter == "Q1" ~ "#a6dba0",
      Quarter == "Q2" ~ "#66c2a4",
      Quarter == "Q3" ~ "#41ab5d",
      Quarter == "Q4" ~ "#1b7837",
      TRUE ~ "#a6dba0"
    )
  )

p_B_main <- ggplot(quarterly_data_new, aes(x = PortYear, y = pct, fill = fill_color)) +
  geom_col(position = "stack", linewidth = 0.6, width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = ships), position = position_stack(vjust = 0.5),
            size = annotation_size * 0.85, fontface = "bold", 
            family = "Calibri", color = "white", show.legend = FALSE) +
  scale_fill_identity() +
  scale_y_continuous(labels = function(x) paste0(x, "%"),
                     limits = c(0, 101),
                     expand = expansion(mult = c(0, 0.02))) +
  scale_x_discrete(labels = c("Sacramento\n2023", "Sacramento\n2024", 
                              "Stockton\n2023", "Stockton\n2024")) +
  labs(x = NULL, y = NULL, title = "Quarterly Ship Traffic") +
  coord_cartesian(clip = "off") +
  theme_minimal() +
  theme(
    text = element_text(family = "Calibri", size = font_sizes$axes_legend),
    axis.text = element_text(size = font_sizes$axes_legend),
    axis.text.y = element_text(size = font_sizes$axes_legend, 
                               margin = margin(r = axis_text_gap)),
    axis.title = element_blank(),
    plot.title = element_text(size = font_sizes$bar_title, color = "gray30", 
                              hjust = 0.5, face = "bold", margin = margin(b = 5)),
    legend.position = "none",
    plot.background = element_rect(fill = colors$bg, color = NA),
    panel.background = element_rect(fill = colors$bg, color = NA),
    panel.grid = element_blank(),
    plot.margin = margin(15, 10, 0, 10)
  ) +
  annotate("text", x = Inf, y = Inf, label = "B", size = letter_size, fontface = "bold",
           family = "Calibri", color = colors$stk, hjust = 1.2, vjust = 2.27)

# ------------------------------------
# PANEL A Legend
# ------------------------------------
xlim_low <- 0.5
xlim_high <- 5.2
center_x <- (xlim_low + xlim_high) / 2
legend_x_positions <- c(center_x - 2.2, center_x + 0.2)

p_stats_base_legend_df <- data.frame(
  x = legend_x_positions,
  label = c("Local Ports", "Other Origins"),
  fill = c(colors$sac, colors$stk)
)

p_stats_base_legend <- ggplot(p_stats_base_legend_df, aes(x = x, y = 1, fill = fill)) +
  geom_point(shape = 22, size = 6, stroke = 0.6, color = "white") +
  geom_text(aes(x = x + 0.25, y = 1, label = label),
            hjust = 0, family = "Calibri", 
            size = font_sizes$axes_legend / 3, color = "black") +
  scale_fill_identity() + 
  xlim(xlim_low, xlim_high) + 
  ylim(0.5, 1.5) +
  theme_void() + 
  theme(
    plot.background = element_rect(fill = colors$bg, color = NA),
    panel.background = element_rect(fill = colors$bg, color = NA),
    plot.margin = margin(15, 0, 0, 0)
  )

# ------------------------------------
# PANEL B Legend
# ------------------------------------
xlim_low_B <- 0.5
xlim_high_B <- 5.2
center_x_B <- (xlim_low_B + xlim_high_B) / 2
legend_x_positions_B <- c(center_x_B - 1.5, center_x_B - 0.3, 
                          center_x_B + 0.9, center_x_B + 2.1)

p_B_legend_df <- data.frame(
  x = legend_x_positions_B,
  label = c("Q1", "Q2", "Q3", "Q4"),
  fill = c("#a6dba0", "#66c2a4", "#41ab5d", "#1b7837")
)

p_B_empty <- ggplot(p_B_legend_df, aes(x = x, y = 1, fill = fill)) +
  geom_point(shape = 22, size = 6, stroke = 0.6, color = "white") +
  geom_text(aes(x = x + 0.25, y = 1, label = label),
            hjust = 0, family = "Calibri", 
            size = font_sizes$axes_legend / 3, color = "black") +
  scale_fill_identity() + 
  xlim(xlim_low_B, xlim_high_B) + 
  ylim(0.5, 1.5) +
  theme_void() + 
  theme(
    plot.background = element_rect(fill = colors$bg, color = NA),
    panel.background = element_rect(fill = colors$bg, color = NA),
    plot.margin = margin(15, 0, 0, 0)
  )

# -------------------------
# Panel C: USING HABITAT COLUMN
# -------------------------
habitat_overall <- traffic_df |>
  filter(ToPort_label %in% c("Sacramento", "Stockton"), 
         Year %in% c(2023, 2024), 
         IE != "Internal",
         !is.na(Habitat), Habitat != "") |>
  count(Habitat, name = "ships") |> 
  arrange(desc(ships)) |> 
  mutate(Habitat = fct_reorder(Habitat, ships, .desc = TRUE))

p_C <- ggplot(habitat_overall, aes(y = Habitat, x = ships)) +
  geom_col(linewidth = 0.6, width = 0.8, alpha = 0.9, fill = colors$stk) +
  geom_text(aes(label = ships), hjust = -0.25, size = annotation_size, 
            fontface = "bold", family = "Calibri", color = colors$stk) +
  labs(y = "", x = "", title = "Habitat-Type of the Previous Port") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  scale_y_discrete(expand = expansion(mult = c(0.1, 0.1))) +
  coord_cartesian(clip = "off") +
  theme_minimal() +
  theme(
    text = element_text(family = "Calibri", size = font_sizes$axes_legend),
    axis.title.x = element_text(size = font_sizes$bar_title, color = "gray30"),
    axis.text = element_text(size = font_sizes$axes_legend),
    axis.text.y = element_text(size = font_sizes$axes_legend, 
                               margin = margin(r = axis_text_gap)),
    axis.text.x = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "none",
    plot.title = element_text(size = font_sizes$bar_title, color = "gray30", 
                              hjust = 0.5, face = "bold", margin = margin(b = 5)),
    plot.background = element_rect(fill = colors$bg, color = NA),
    panel.background = element_rect(fill = colors$bg, color = NA),
    plot.margin = margin(30, 10, 0, 10)
  ) +
  annotate("text", x = Inf, y = Inf, label = "C", size = letter_size, 
           fontface = "bold", family = "Calibri", color = colors$stk, 
           hjust = 1.5, vjust = 2.27)

# -----------------------------
# PANEL D: Top origin countries
# -----------------------------
if (nrow(country_data) > 0) {
  p_D <- ggplot(country_data,
                aes(y = origin_country, x = ships, fill = "External")) +
    geom_col(linewidth = 0.6, width = 0.8, alpha = 0.9) +
    scale_fill_manual(values = colors$stk, name = NULL) +
    geom_text(aes(label = ships), hjust = -0.25,
              size = annotation_size, fontface = "bold",
              family = "Calibri", color = colors$stk) +
    labs(y = "", x = "", title = "Most Represented Countries") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.15)),
                       limits = c(0, max(country_data$ships) * 1.2)) +
    scale_y_discrete(limits = rev(levels(country_data$origin_country)),
                     expand = expansion(mult = c(0.1, 0.1))) +
    theme_minimal() +
    theme(
      text = element_text(family = "Calibri", size = font_sizes$axes_legend),
      axis.title.x = element_text(size = font_sizes$bar_title, color = "gray30"),
      axis.text = element_text(size = font_sizes$axes_legend),
      axis.text.y = element_text(size = font_sizes$axes_legend,
                                 margin = margin(r = axis_text_gap)),
      axis.text.x = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      legend.position = "none",
      plot.title = element_text(
        size = font_sizes$bar_title, 
        color = "gray30",
        hjust = 0.5,
        face = "bold",
        margin = margin(b = 5)),
      plot.background = element_rect(fill = colors$bg, color = NA),
      panel.background = element_rect(fill = colors$bg, color = NA),
      plot.margin = margin(30, 10, 0, 10)
    ) +
    annotate("text", x = Inf, y = Inf, label = "D",
             size = letter_size, fontface = "bold",
             family = "Calibri", color = colors$stk,
             hjust = 1.5, vjust = 2.27)
} else {
  p_D <- ggplot() + theme_void() +
    annotate("text", x = 0.5, y = 0.5,
             label = "No origin country data available",
             size = 7 / .pt, hjust = 0.5, family = "Calibri")
}

# ------------------------------------
# PANEL E: Sacramento ports of origin
# ------------------------------------
p_sac_ports <- ggplot(sac_ports_data,
                      aes(y = port_name, x = ships, fill = port_name)) +
  geom_col(linewidth = 0.6, width = 0.8, alpha = 0.9) +
  scale_fill_manual(values = port_colors, name = NULL) +
  geom_text(aes(label = ships), hjust = -0.25,
            size = annotation_size, fontface = "bold",
            family = "Calibri", color = colors$stk) +
  # Port name labels (manually positioned)
  geom_text(data = sac_ports_data,
            aes(y = port_name, label = port_name),
            x = sac_label_offset,
            hjust = 1, vjust = -0.3, size = 7 / .pt,
            family = "Calibri", color = "gray30") +
  # Country labels (positioned below port names)
  geom_text(data = dplyr::filter(sac_ports_data, port_name != "Other Ports"),
            aes(y = port_name, label = paste0("(", country, ")")),
            x = sac_label_offset,
            hjust = 1, vjust = 1.7, size = 5 / .pt,
            family = "Calibri", color = "gray30") +
  labs(title = "Most Represented Ports of Origin\n(Sacramento)", x = "", y = "") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  scale_y_discrete(expand = expansion(mult = c(0.1, 0.1))) +
  coord_cartesian(clip = "off") +
  theme_minimal() +
  theme(
    text = element_text(family = "Calibri", size = font_sizes$axes_legend),
    axis.text.x = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    plot.title = element_text(
      size = font_sizes$bar_title, 
      color = "gray30",
      hjust = 0.5,
      face = "bold",
      margin = margin(b = 5)
    ),
    legend.position = "none",
    plot.background = element_rect(fill = colors$bg, color = NA),
    panel.background = element_rect(fill = colors$bg, color = NA),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.margin = margin(30, 10, 0, 10)
  ) +
  annotate("text", x = Inf, y = Inf, label = "E",
           size = letter_size, fontface = "bold",
           family = "Calibri", color = colors$stk,
           hjust = 1.5, vjust = 2.27)

# ------------------------------------
# PANEL F: Stockton ports of origin
# ------------------------------------
p_stk_ports <- ggplot(stk_ports_data,
                      aes(y = port_name, x = ships, fill = port_name)) +
  geom_col(linewidth = 0.6, width = 0.8, alpha = 0.9) +
  scale_fill_manual(values = port_colors, name = NULL) +
  geom_text(aes(label = ships), hjust = -0.25,
            size = annotation_size, fontface = "bold",
            family = "Calibri", color = colors$stk) +
  # Port name labels (manually positioned)
  geom_text(data = stk_ports_data,
            aes(y = port_name, label = port_name),
            x = stk_label_offset,
            hjust = 1, vjust = -0.2, size = 7 / .pt,
            family = "Calibri", color = "gray30") +
  # Country labels (positioned below port names)
  geom_text(data = dplyr:: filter(stk_ports_data, port_name != "Other Ports"),
            aes(y = port_name, label = paste0("(", country, ")")),
            x = stk_label_offset,
            hjust = 1, vjust = 1.4, size = 5 / .pt,
            family = "Calibri", color = "gray30") +
  labs(title = "Most Represented Ports of Origin\n(Stockton)", y = "", x = "") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  scale_y_discrete(expand = expansion(mult = c(0.1, 0.1))) +
  coord_cartesian(clip = "off") +
  theme_minimal() +
  theme(
    text = element_text(family = "Calibri", size = font_sizes$axes_legend),
    axis.text.x = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    plot.title = element_text(
      size = font_sizes$bar_title, 
      color = "gray30",
      hjust = 0.5,
      face = "bold",
      margin = margin(b = 5)
    ),
    legend.position = "none",
    plot.background = element_rect(fill = colors$bg, color = NA),
    panel.background = element_rect(fill = colors$bg, color = NA),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.margin = margin(30, 10, 0, 45)
  ) +
  annotate("text", x = Inf, y = Inf, label = "F",
           size = letter_size, fontface = "bold",
           family = "Calibri", color = colors$stk,
           hjust = 1.5, vjust = 2.27)

# =========================================
# SECTION 4: FINAL LAYOUT & EXPORT
# =========================================

infographic <- ((p_stats_base | p_B_main) /
                  (p_stats_base_legend | p_B_empty) /
                  (p_C | p_D) /
                  (p_sac_ports | p_stk_ports)) +  
  plot_layout(heights = c(1, 0.1, 1, 1.2)) +
  plot_annotation(
    title = "**SHIP TRAFFIC ANALYSIS** <i style='color: black;'>Sacramento & Stockton Ports</i>",
    theme = theme(
      plot.title = element_markdown(size = font_sizes$title, hjust = 0.5,
                                    margin = margin(t = 0, r = 5, b = 1, l = 5),
                                    color = colors$stk, family = "Calibri"),
      plot.background = element_rect(fill = colors$bg, color = NA),
      plot.margin = margin(t = 4, r = 20, b = 10, l = 20)
    )
  ) +
  theme(plot.background = element_rect(fill = colors$bg, color = NA))

# Preview
print(infographic)

# Export
ggsave(
  filename = here("results", "Golden_Mussel_Ship_Traffic_2023_2024.tiff"),
  plot     = infographic,
  device   = "tiff",
  dpi      = 300,
  width    = 15.58,
  height   = 18.5,
  units    = "cm"
)
dev.off()
