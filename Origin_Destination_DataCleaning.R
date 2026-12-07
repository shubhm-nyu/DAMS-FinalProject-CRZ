library(tidyverse)
library(sf)
library(jsonlite)

# 1. Load the CRZ Boundary
crz <- st_read("crz_boundary.geojson") |> st_transform(4326)

# 2. Fetch station names & coordinates
station_lookup <- read_csv(
  URLencode("https://data.ny.gov/resource/jsu2-fbtj.csv?$select=origin_station_complex_id,origin_station_complex_name,origin_latitude,origin_longitude&$where=month=1 AND day_of_week='Wednesday' AND hour_of_day=8&$group=origin_station_complex_id,origin_station_complex_name,origin_latitude,origin_longitude&$limit=1000"),
  show_col_types = FALSE
) |>
  filter(!is.na(origin_latitude), !is.na(origin_longitude)) |>
  distinct(origin_station_complex_id, .keep_all = TRUE)

# 3. Spatial Join across CRZ polygons
station_sf <- station_lookup |>
  st_as_sf(coords = c("origin_longitude", "origin_latitude"), crs = 4326, remove = FALSE)

crz_station_ids <- station_sf[lengths(st_intersects(station_sf, crz)) > 0, ]$origin_station_complex_id

# 4. Download and summarize each year (All 12 months, Ridership > 5)
pull_and_summarize_year <- function(dataset_id, year_label) {
  all_pages <- list()
  offset <- 0
  page_size <- 50000
  
  repeat {
    message(sprintf("Year %d (%s): downloading rows %d to %d...", 
                    year_label, dataset_id, offset + 1, offset + page_size))
    
    query_url <- URLencode(sprintf(
      "https://data.ny.gov/resource/%s.csv?$select=month,origin_station_complex_id,destination_station_complex_id,estimated_average_ridership&$where=day_of_week='Wednesday' AND hour_of_day between 5 and 20 AND estimated_average_ridership > 5&$order=:id&$limit=%d&$offset=%d",
      dataset_id, page_size, offset
    ))
    
    chunk <- tryCatch(
      read_csv(query_url, show_col_types = FALSE),
      error = function(e) {
        message("  -> Finished or reached end of data: ", e$message)
        return(tibble())
      }
    )
    
    if (nrow(chunk) == 0) break
    
    all_pages[[length(all_pages) + 1]] <- chunk
    if (nrow(chunk) < page_size) break
    offset <- offset + page_size
  }
  
  # Aggregate before starting the next year
  bind_rows(all_pages) |>
    mutate(
      year = year_label,
      ym = sprintf("%d-%02d", year_label, as.integer(month)),
      dest_crz = destination_station_complex_id %in% crz_station_ids,
      zone = if_else(origin_station_complex_id %in% crz_station_ids, "Inside CRZ", "Outside CRZ")
    ) |>
    group_by(ym, year, month, origin_station_complex_id, zone) |>
    summarise(
      total_riders = round(sum(estimated_average_ridership, na.rm = TRUE)),
      crz_bound_riders = round(sum(estimated_average_ridership[dest_crz], na.rm = TRUE)),
      .groups = "drop"
    )
}

# Run across 2024, 2025, and 2026
station_monthly <- bind_rows(
  pull_and_summarize_year("jsu2-fbtj", 2024),
  pull_and_summarize_year("y2qv-fytt", 2025),
  pull_and_summarize_year("28vm-gjqr", 2026)
) |>
  inner_join(station_lookup, by = "origin_station_complex_id") |>
  arrange(ym, origin_station_complex_id)

# 5. Export JSON
write_json(station_monthly, "od_timelapse.json", auto_unbox = TRUE)
write_csv(station_monthly, "od_timelapse_summary.csv")

message("Done! Saved od_timelapse.json (", nrow(station_monthly), " rows across ", 
        n_distinct(station_monthly$ym), " months).")