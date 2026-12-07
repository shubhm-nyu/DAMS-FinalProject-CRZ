library(tidyverse)
library(sf)
library(scales)

# 1. Load summary dataset and CRZ boundary
df <- read_csv("od_timelapse_summary.csv", show_col_types = FALSE) |>
  mutate(date = as.Date(paste0(ym, "-01")))

crz <- st_read("crz_boundary.geojson") |>
  st_transform(2263) # NY State Plane Long Island (US Feet)

# 2. Classify stations with Borough-Aware Border Ring
# - Inside CRZ: inside 60th St polygon
# - Border Ring: <= 1.0 mi in Manhattan (60th–80th St) OR <= 2.25 mi in Brooklyn/Queens
#   (captures LIC, Astoria edge, Greenpoint, Williamsburg, DUMBO, & Downtown Brooklyn hubs)
# - Outer Boroughs: everything beyond
stations_sf <- df |>
  distinct(origin_station_complex_id, origin_station_complex_name, origin_longitude, origin_latitude, zone) |>
  st_as_sf(coords = c("origin_longitude", "origin_latitude"), crs = 4326) |>
  st_transform(2263)

dist_miles <- as.numeric(apply(st_distance(stations_sf, crz), 1, min)) / 5280

station_rings <- stations_sf |>
  st_drop_geometry() |>
  left_join(
    df |> distinct(origin_station_complex_id, origin_longitude, origin_latitude),
    by = "origin_station_complex_id"
  ) |>
  mutate(
    dist_mi = dist_miles,
    # Identify Manhattan vs. Brooklyn/Queens using East River / Harlem River longitude/latitude split
    is_manhattan = origin_longitude < -73.968 & origin_latitude > 40.755 &
      !(origin_longitude > -73.962 & origin_latitude < 40.785),
    ring = case_when(
      zone == "Inside CRZ"                         ~ "Inside CRZ (South of 60th St)",
      is_manhattan & dist_mi <= 1.0                ~ "Border Ring (Uptown & BK/QNS Edge)",
      !is_manhattan & dist_mi <= 2.25              ~ "Border Ring (Uptown & BK/QNS Edge)",
      TRUE                                         ~ "Outer Boroughs"
    ),
    ring = factor(ring, levels = c(
      "Border Ring (Uptown & BK/QNS Edge)",
      "Outer Boroughs",
      "Inside CRZ (South of 60th St)"
    ))
  )

# Print exact station counts and list of Border Ring stations to verify
print(station_rings |> count(ring))

station_rings |>
  filter(ring == "Border Ring (Uptown & BK/QNS Edge)") |>
  arrange(dist_mi) |>
  select(origin_station_complex_name, dist_mi) |>
  print(n = 80)

df_ringed <- df |>
  left_join(station_rings |> select(origin_station_complex_id, dist_mi, ring),
            by = "origin_station_complex_id")

# ==============================================================================
# CHART 1: Indexed Time-Series Trend (2024 Avg = 100) by Expanded Ring
# ==============================================================================
ring_monthly <- df_ringed |>
  group_by(date, ym, ring) |>
  summarise(crz_bound_riders = sum(crz_bound_riders, na.rm = TRUE), .groups = "drop") |>
  group_by(ring) |>
  mutate(
    baseline_2024 = mean(crz_bound_riders[year(date) == 2024], na.rm = TRUE),
    index_vs_2024 = (crz_bound_riders / baseline_2024) * 100
  ) |>
  ungroup()

p1 <- ggplot(ring_monthly, aes(x = date, y = index_vs_2024, color = ring)) +
  geom_hline(yintercept = 100, linetype = "dotted", color = "#94a3b8", linewidth = 0.7) +
  geom_vline(xintercept = as.Date("2025-01-05"), linetype = "dashed", color = "#dc2626", linewidth = 0.9) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  annotate("text", x = as.Date("2025-01-25"), y = max(ring_monthly$index_vs_2024) * 0.98,
           label = "CRZ Toll Launch\n(Jan 5, 2025)", hjust = 0, vjust = 1,
           color = "#dc2626", fontface = "bold", size = 3.5) +
  scale_color_manual(values = c(
    "Border Ring (Uptown & BK/QNS Edge)" = "#e11d48",
    "Outer Boroughs"                     = "#f59e0b",
    "Inside CRZ (South of 60th St)"      = "#0284c7"
  )) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b\n%Y") +
  labs(
    title = "Border-Station Ridership into Manhattan Surged After Congestion Pricing",
    subtitle = "Monthly mid-week peak subway entries destined for the CRZ (Indexed to 2024 Average = 100)",
    x = NULL,
    y = "Ridership Index (2024 Avg = 100)",
    color = NULL,
    caption = "Note: Border Ring includes Manhattan ≤1 mi north of 60th St and Brooklyn/Queens edge hubs ≤2.25 mi from CRZ. Source: MTA O-D Data."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14, color = "#0f172a"),
    plot.subtitle = element_text(color = "#475569", size = 10.5, margin = margin(b = 12)),
    plot.caption = element_text(color = "#64748b", size = 8.5, margin = margin(t = 10)),
    legend.position = "top",
    legend.text = element_text(face = "bold", size = 9.5),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(fill = "white", color = NA)
  )

ggsave("chart1_ring_trends.png", p1, width = 9.5, height = 5.5, dpi = 300)

# ==============================================================================
# CHART 2: Top 12 Border & Outer Stations by % Jump in CRZ-Bound Riders (2024 vs 2026)
# ==============================================================================
top_movers <- df_ringed |>
  filter(zone == "Outside CRZ", year %in% c(2024, 2026)) |>
  group_by(origin_station_complex_id, origin_station_complex_name, ring, year) |>
  summarise(avg_crz_riders = mean(crz_bound_riders, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = year, values_from = avg_crz_riders, names_prefix = "y") |>
  filter(!is.na(y2024), !is.na(y2026), y2024 >= 500) |>
  mutate(
    pct_change = ((y2026 - y2024) / y2024) * 100,
    clean_name = str_trunc(origin_station_complex_name, 34)
  ) |>
  slice_max(pct_change, n = 12)

p2 <- ggplot(top_movers, aes(x = pct_change, y = reorder(clean_name, pct_change), fill = ring)) +
  geom_col(width = 0.68) +
  geom_text(aes(label = sprintf("+%.1f%%", pct_change)),
            hjust = -0.15, fontface = "bold", size = 3.4, color = "#0f172a") +
  scale_fill_manual(values = c(
    "Border Ring (Uptown & BK/QNS Edge)" = "#e11d48",
    "Outer Boroughs"                     = "#f59e0b"
  )) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.16)), labels = function(x) paste0("+", x, "%")) +
  labs(
    title = "Top 12 Non-CRZ Stations Driving New Commutes into the Toll Zone",
    subtitle = "Percentage change in average mid-week peak trips entering the CRZ (2024 Pre-Toll vs. 2026)",
    x = "% Change in CRZ-Bound Peak Riders (2024 vs. 2026)",
    y = NULL,
    fill = NULL,
    caption = "Note: Restricted to stations outside the CRZ averaging ≥500 CRZ-bound peak riders in 2024. Source: MTA O-D Data."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 13.5, color = "#0f172a"),
    plot.subtitle = element_text(color = "#475569", size = 10, margin = margin(b = 12)),
    plot.caption = element_text(color = "#64748b", size = 8.5, margin = margin(t = 10)),
    legend.position = "top",
    legend.text = element_text(face = "bold", size = 9.5),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(fill = "white", color = NA)
  )

ggsave("chart2_top_border_stations.png", p2, width = 9.5, height = 6, dpi = 300)

# 3. Export updated station summary & JSON with 3-tier ring classification
qgis_export <- df_ringed |>
  filter(year %in% c(2024, 2026)) |>
  group_by(origin_station_complex_id, origin_station_complex_name, origin_latitude, origin_longitude, zone, ring, dist_mi, year) |>
  summarise(avg_crz_riders = round(mean(crz_bound_riders, na.rm = TRUE)), .groups = "drop") |>
  pivot_wider(names_from = year, values_from = avg_crz_riders, names_prefix = "riders_") |>
  mutate(pct_change_24_26 = round(((riders_2026 - riders_2024) / riders_2024) * 100, 1))

write_csv(qgis_export, "qgis_station_change_2024_2026.csv")
jsonlite::write_json(df_ringed |> select(-date), "od_timelapse.json", auto_unbox = TRUE)