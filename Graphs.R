# ==============================================================================
# CHART 1: Balanced Inbound Ring Trend (2026 vs. 2024 Baseline)
# ==============================================================================
ring_yoy <- df_valid |>
  filter(ring != "Inside CRZ") |>
  group_by(date, ym, year, month, ring) |>
  summarise(crz_bound_riders = sum(crz_bound_riders, na.rm = TRUE), .groups = "drop") |>
  group_by(ring, month) |>
  mutate(
    same_mo_2024 = crz_bound_riders[year == 2024][1],
    pct_vs_same_mo_2024 = ((crz_bound_riders - same_mo_2024) / same_mo_2024) * 100
  ) |>
  ungroup()

chart1_data <- ring_yoy |>
  filter(year == 2026, !is.na(pct_vs_same_mo_2024))

p_norm <- ggplot(chart1_data, aes(x = date, y = pct_vs_same_mo_2024, color = ring)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.2) +
  scale_color_manual(values = c(
    "Border Ring"    = "#e11d48",
    "Outer Boroughs" = "#f59e0b"
  )) +
  scale_x_date(
    breaks = sort(unique(chart1_data$date)),
    date_labels = "%b",
    expand = expansion(mult = c(0.04, 0.05))
  ) +
  expand_limits(y = 0) +
  scale_y_continuous(
    expand = expansion(mult = c(0.02, 0.12)),
    labels = function(x) ifelse(x == 0, "0%", paste0(ifelse(x > 0, "+", ""), round(x), "%"))
  ) +
  coord_cartesian(clip = "off") +
  labs(
    title = "2026 Subway Ridership Growth Into the Congestion Relief Zone",
    subtitle = "Same-month % change vs. 2024 baseline (excludes station-months under 300 riders)",
    x = NULL,
    y = "% Change vs. 2024",
    color = NULL,
    caption = "Source: MTA O-D Data (Wed, 5 AM–9 PM)"
  ) +
  theme_minimal(base_size = 11.5) +
  theme(
    plot.title = element_text(face = "bold", size = 13.5, color = "#0f172a"),
    plot.subtitle = element_text(color = "#475569", size = 9.5, margin = margin(b = 8)),
    plot.caption = element_text(color = "#64748b", size = 8.5, margin = margin(t = 8)),
    axis.title.y = element_text(color = "#475569", size = 9.5, margin = margin(r = 8)),
    legend.position = "top",
    legend.justification = "left",
    legend.box.margin = margin(b = -4),
    legend.text = element_text(face = "bold", size = 9.5),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(fill = "white", color = NA),
    plot.margin = margin(12, 22, 10, 12)
  )

print(p_norm)
ggsave("chart1_seasonally_normalized.png", p_norm, width = 8.5, height = 4.0, dpi = 300)
# ==============================================================================
# CHART 2: Top 15 Inbound CRZ-Bound Stations (2026 vs. 2024 Baseline)
# ==============================================================================
top_stations <- df_valid |>
  filter(
    year == 2026, # Change to `year >= 2025` to average all post-toll months
    ring != "Inside CRZ",
    !str_detect(origin_station_complex_name, regex("Canarsie.?Rockaway", ignore_case = TRUE))
  ) |>
  mutate(pct_yoy = ((crz_bound_riders - base_2024) / base_2024) * 100) |>
  group_by(origin_station_complex_id, origin_station_complex_name, ring) |>
  summarise(
    valid_months = n(),
    mean_pct_change = mean(pct_yoy, na.rm = TRUE),
    avg_riders = round(mean(crz_bound_riders, na.rm = TRUE)),
    .groups = "drop"
  ) |>
  filter(avg_riders >= 1000) |>
  slice_max(order_by = mean_pct_change, n = 15) |>
  mutate(
    label = paste0(origin_station_complex_name, " (", scales::comma(avg_riders), "/day)")
  )

# Print table to console for easy reference in your blog post
print(top_stations |> select(origin_station_complex_name, ring, avg_riders, mean_pct_change), n = 15)

p_top <- ggplot(top_stations, aes(x = reorder(label, mean_pct_change), y = mean_pct_change, fill = ring)) +
  geom_col(width = 0.72) +
  geom_text(
    aes(label = sprintf("+%.1f%%", mean_pct_change)),
    hjust = -0.15,
    size = 3.2,
    fontface = "bold",
    color = "#0f172a"
  ) +
  coord_flip(clip = "off") +
  scale_fill_manual(values = c(
    "Border Ring"    = "#e11d48",
    "Outer Boroughs" = "#f59e0b"
  )) +
  scale_y_continuous(
    labels = function(x) paste0("+", round(x), "%"),
    expand = expansion(mult = c(0, 0.16))
  ) +
  labs(
    title = "Top 15 Subway Stations Driving 2026 CRZ-Bound Growth",
    subtitle = "Mean same-month % change vs. 2024 (excludes < 300 rider months)",
    x = NULL,
    y = "Mean % Change vs. 2024",
    fill = NULL,
    caption = "Source: MTA O-D Data (Wed, 5 AM–9 PM). Stations with >= 1,000 avg daily CRZ-bound riders."
  ) +
  theme_minimal(base_size = 11.5) +
  theme(
    plot.title = element_text(face = "bold", size = 13.5, color = "#0f172a"),
    plot.subtitle = element_text(color = "#475569", size = 9.5, margin = margin(b = 8)),
    plot.caption = element_text(color = "#64748b", size = 8.5, margin = margin(t = 10)),
    axis.title.x = element_text(color = "#475569", size = 9.5, margin = margin(t = 8)),
    axis.text.y = element_text(color = "#1e293b", size = 9),
    legend.position = "top",
    legend.justification = "left",
    legend.box.margin = margin(b = -4),
    legend.text = element_text(face = "bold", size = 9.5),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(fill = "white", color = NA),
    plot.margin = margin(12, 28, 10, 12)
  )

print(p_top)
ggsave("chart2_top_crz_stations.png", p_top, width = 9.0, height = 5.5, dpi = 300)