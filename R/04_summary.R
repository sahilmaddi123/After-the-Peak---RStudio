if (!exists("RAW_DIR")) source(file.path("R", "00_setup.R"))

message("\n[4/4] Writing summary ...")
chosen        <- readRDS(file.path(PROCESSED_DIR, "chosen_dates.rds"))
trip_counts   <- readRDS(file.path(INTERIM_DIR,   "trip_counts.rds"))
route_types   <- readRDS(file.path(INTERIM_DIR,   "route_types.rds"))
sydney_hourly <- readRDS(file.path(PROCESSED_DIR, "sydney_hourly.rds"))
sa2_summary   <- readRDS(file.path(PROCESSED_DIR, "sa2_summary.rds"))
sa2_hourly    <- readRDS(file.path(PROCESSED_DIR, "sa2_hourly.rds"))
stops_app     <- readRDS(file.path(PROCESSED_DIR, "stops.rds"))
stop_hourly   <- readRDS(file.path(PROCESSED_DIR, "stop_hourly.rds"))

pct <- function(x) sprintf("%.1f%%", 100 * x)
share_at <- function(dt, h) sydney_hourly$access_share[sydney_hourly$day_type == dt & sydney_hourly$hour == h]

lines <- c(
  "AFTER THE PEAK - DATA PIPELINE SUMMARY",
  paste("Run on:", format(Sys.time(), "%Y-%m-%d %H:%M")),
  "",
  "1. Analysis dates (rail replacement trips = trackwork indicator)",
  paste0("   ", format(chosen$day_type, width = 9), format(chosen$date, "%a %d %b %Y"),
         "   replacement trips: ", chosen$replacement_trips,
         ifelse(chosen$preferred, "   (preferred date)", "   (substitute date)")),
  "",
  "2. Trips analysed (school and rail replacement buses excluded)",
  paste0("   ", format(trip_counts$day_type, width = 9), format(trip_counts$trips, big.mark = ",")),
  "",
  "3. Route types in the feed",
  paste0("   ", format(route_types$route_type, width = 5), "  ", format(route_types$mode, width = 11),
         format(route_types$routes, big.mark = ","), " routes"),
  "",
  "4. Greater Sydney coverage",
  paste0("   SA2 areas: ", nrow(sa2_summary),
         "   residents: ", format(sum(sa2_summary$pop), big.mark = ","),
         "   stops in Greater Sydney with service: ", format(sum(!is.na(stops_app$SA2_CODE21)), big.mark = ",")),
  paste0("   SA2s with SEIFA decile: ", sum(!is.na(sa2_summary$irsd_decile)), " of ", nrow(sa2_summary)),
  "",
  "5. Share of Greater Sydney residents near a frequent stop",
  paste0("   Weekday 8 am : ", pct(share_at("Weekday", 8))),
  paste0("   Weekday 9 pm : ", pct(share_at("Weekday", 21))),
  paste0("   Saturday 9 pm: ", pct(share_at("Saturday", 21))),
  paste0("   Sunday 8 am  : ", pct(share_at("Sunday", 8))),
  paste0("   Sunday 9 pm  : ", pct(share_at("Sunday", 21))),
  "",
  "6. Frequent stops by hour (count of stops with >= 4 departures)",
  {
    fs <- stop_hourly %>% filter(frequent, hour %in% c(8, 12, 18, 21, 23)) %>%
      semi_join(stops_app %>% filter(!is.na(SA2_CODE21)), by = "stop_id") %>%
      count(day_type, hour) %>%
      tidyr::complete(day_type, hour = c(8, 12, 18, 21, 23), fill = list(n = 0L)) %>%
      tidyr::pivot_wider(names_from = hour, values_from = n, names_prefix = "h")
    capture.output(print(as.data.frame(fs), row.names = FALSE))
  },
  "",
  "7. Retention at 9 pm by IRSD decile (median across SA2s; 1 = most disadvantaged)",
  {
    by_decile <- sa2_summary %>% filter(!is.na(irsd_decile)) %>%
      group_by(irsd_decile) %>%
      summarise(n_sa2 = n(),
                weekday = round(median(retention_9pm_weekday, na.rm = TRUE), 2),
                saturday = round(median(retention_9pm_saturday, na.rm = TRUE), 2),
                sunday = round(median(retention_9pm_sunday, na.rm = TRUE), 2),
                .groups = "drop")
    capture.output(print(as.data.frame(by_decile), row.names = FALSE))
  },
  "",
  "8. Share of Greater Sydney residents near a frequent stop, one mode at a time",
  {
    sa2_mode <- readRDS(file.path(PROCESSED_DIR, "sa2_mode_hourly.rds"))
    pops <- sa2_hourly %>% distinct(SA2_CODE21, pop)
    by_mode <- lapply(c(MODE_GROUPS, "All modes"), function(m) {
      key <- if (m == "All modes") mode_set_key(MODE_GROUPS) else mode_set_key(m)
      sa2_mode %>% filter(mode_key == key) %>%
        inner_join(pops, by = "SA2_CODE21") %>%
        filter((day_type == "Weekday" & hour == 8) | (day_type == "Sunday" & hour == 21)) %>%
        group_by(day_type, hour) %>%
        summarise(share = sum(access_share * pop) / sum(pop), .groups = "drop") %>%
        arrange(day_type) %>%
        { tibble(mode = m, weekday_8am = pct(.$share[1]), sunday_9pm = pct(.$share[2])) }
    }) %>% bind_rows()
    capture.output(print(as.data.frame(by_mode), row.names = FALSE))
  },
  "",
  "9. Files for the Shiny app (data/processed)",
  paste0("   ", format(basename(list.files(PROCESSED_DIR, pattern = "\\.rds$")), width = 22),
         sprintf("%8.1f KB", file.size(list.files(PROCESSED_DIR, pattern = "\\.rds$", full.names = TRUE)) / 1024))
)

writeLines(lines, file.path(PROCESSED_DIR, "pipeline_summary.txt"))
cat(paste(lines, collapse = "\n"), "\n")
message("\n[4/4] Done. Summary saved to data/processed/pipeline_summary.txt")
