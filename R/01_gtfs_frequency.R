if (!exists("RAW_DIR")) source(file.path("R", "00_setup.R"))

message("\n[1/4] Reading the GTFS timetable (this can take a few minutes) ...")
gtfs_path <- find_raw_file(c("gtfs", "\\.zip$"), "GTFS timetable zip")
message("  file: ", basename(gtfs_path))
g <- read_gtfs(gtfs_path)

check_that(all(c("stops", "routes", "trips", "stop_times") %in% names(g)),
           "the GTFS file is missing stops/routes/trips/stop_times.")
dates_services <- g$.$dates_services
check_that(!is.null(dates_services) && nrow(dates_services) > 0,
           "tidytransit did not build the service calendar (g$.$dates_services).")
dates_services <- dates_services %>%
  mutate(date = as.Date(date), service_id = as.character(service_id))

routes <- g$routes %>%
  transmute(route_id   = as.character(route_id),
            route_type = as.integer(route_type),
            mode       = mode_label(route_type))

message("  route types in the feed:")
print(routes %>% count(route_type, mode, name = "routes"), n = Inf)

trips <- g$trips %>%
  transmute(trip_id    = as.character(trip_id),
            route_id   = as.character(route_id),
            service_id = as.character(service_id)) %>%
  inner_join(routes, by = "route_id")

message("\n  Checking November dates for rail replacement buses (trackwork) ...")
nov_dates <- sort(unique(dates_services$date[format(dates_services$date, "%Y-%m") == ANALYSIS_MONTH]))
check_that(length(nov_dates) > 0, "the GTFS feed has no service dates in November 2026.")

replacement_trips_by_service <- trips %>%
  filter(route_type == REPLACEMENT_BUS) %>%
  count(service_id, name = "n")

replacement_by_date <- dates_services %>%
  filter(date %in% nov_dates) %>%
  distinct(date, service_id) %>%
  inner_join(replacement_trips_by_service, by = "service_id") %>%
  group_by(date) %>%
  summarise(replacement_trips = as.integer(sum(n)), .groups = "drop")

candidates <- tibble(date = nov_dates) %>%
  mutate(weekday_num = as.integer(format(date, "%u")),
         day_type = case_when(weekday_num %in% 2:4 ~ "Weekday",
                              weekday_num == 6     ~ "Saturday",
                              weekday_num == 7     ~ "Sunday",
                              TRUE                 ~ NA_character_)) %>%
  filter(!is.na(day_type)) %>%
  left_join(replacement_by_date, by = "date") %>%
  mutate(replacement_trips = coalesce(replacement_trips, 0L),
         preferred = date == as.Date(PREFERRED_DATES[day_type]),
         distance  = abs(as.numeric(date - as.Date(PREFERRED_DATES[day_type]))))

chosen_dates <- candidates %>%
  group_by(day_type) %>%
  arrange(replacement_trips, distance, .by_group = TRUE) %>%
  slice(1) %>%
  ungroup() %>%
  mutate(day_type = factor(day_type, levels = DAY_TYPES)) %>%
  arrange(day_type) %>%
  select(day_type, date, replacement_trips, preferred)

message("  replacement-bus trips on candidate dates:")
print(candidates %>% select(date, day_type, replacement_trips) %>% arrange(date), n = Inf)
message("\n  CHOSEN DATES:")
print(chosen_dates)
if (any(chosen_dates$replacement_trips > 0)) {
  warning("Every candidate date for at least one day type has some rail replacement buses. ",
          "The date with the fewest was chosen; mention this in the report.", call. = FALSE)
}
check_that(nrow(chosen_dates) == 3, "could not find a weekday, Saturday and Sunday in November.")

message("\n  Preparing stop times ...")
st <- g$stop_times
dep_raw <- if ("departure_time" %in% names(st)) st$departure_time else st$arrival_time
arr_raw <- if ("arrival_time"   %in% names(st)) st$arrival_time   else st$departure_time
st <- tibble(
  trip_id       = as.character(st$trip_id),
  stop_id       = as.character(st$stop_id),
  stop_sequence = as.integer(st$stop_sequence),
  dep_s         = coalesce(to_seconds(dep_raw), to_seconds(arr_raw)),
  pickup_type   = if ("pickup_type" %in% names(st)) suppressWarnings(as.integer(st$pickup_type)) else NA_integer_
)
rm(dep_raw, arr_raw)

n_before <- nrow(st)
st <- st %>%
  group_by(trip_id) %>%
  filter(stop_sequence < max(stop_sequence)) %>%
  ungroup() %>%
  filter(!is.na(dep_s)) %>%
  filter(is.na(pickup_type) | pickup_type != 1L) %>%
  mutate(hour = as.integer(dep_s %/% 3600)) %>%
  select(trip_id, stop_id, hour)
message(sprintf("  %s stop times -> %s departures", format(n_before, big.mark = ","),
                format(nrow(st), big.mark = ",")))

excluded_types <- c(SCHOOL_BUS, REPLACEMENT_BUS)
trips_kept <- trips %>% filter(!route_type %in% excluded_types)

stop_hourly <- list()
stop_mode_hourly <- list()
stop_modes  <- list()
trip_counts <- list()
for (i in seq_len(nrow(chosen_dates))) {
  dt   <- as.character(chosen_dates$day_type[i])
  day  <- chosen_dates$date[i]
  svc  <- dates_services$service_id[dates_services$date == day]
  trips_day <- trips_kept %>% filter(service_id %in% svc)
  trip_counts[[dt]] <- tibble(day_type = dt, date = day, trips = nrow(trips_day))

  st_day <- st %>% inner_join(trips_day %>% select(trip_id, mode), by = "trip_id")
  stop_modes[[dt]] <- st_day %>% distinct(stop_id, mode)

  stop_mode_hourly[[dt]] <- st_day %>%
    filter(hour %in% HOURS) %>%
    mutate(mode_group = mode_group_of(mode)) %>%
    count(stop_id, hour, mode_group, name = "departures") %>%
    mutate(day_type = dt)
  stop_hourly[[dt]] <- stop_mode_hourly[[dt]] %>%
    group_by(stop_id, hour, day_type) %>%
    summarise(departures = sum(departures), .groups = "drop")
  message(sprintf("  %-8s %s: %s trips, %s stop-hours with service", dt, format(day),
                  format(nrow(trips_day), big.mark = ","),
                  format(nrow(stop_hourly[[dt]]), big.mark = ",")))
}

stop_hourly <- bind_rows(stop_hourly) %>%
  mutate(day_type = factor(day_type, levels = DAY_TYPES),
         frequent = departures >= FREQ_THRESHOLD) %>%
  select(stop_id, day_type, hour, departures, frequent)
stop_mode_hourly <- bind_rows(stop_mode_hourly) %>%
  mutate(day_type = factor(day_type, levels = DAY_TYPES),
         hour = as.integer(hour), departures = as.integer(departures)) %>%
  select(stop_id, day_type, hour, mode_group, departures)
trip_counts <- bind_rows(trip_counts)

modes_by_stop <- bind_rows(stop_modes) %>%
  distinct(stop_id, mode) %>%
  group_by(stop_id) %>%
  summarise(modes     = paste(sort(unique(mode)), collapse = ", "),
            rail_like = any(is_rail_mode(mode)),
            .groups   = "drop") %>%
  mutate(main_mode = case_when(grepl("Metro", modes)      ~ "Metro",
                               grepl("Train", modes)      ~ "Train",
                               grepl("Light rail", modes) ~ "Light rail",
                               grepl("Ferry", modes)      ~ "Ferry",
                               grepl("Bus", modes)        ~ "Bus",
                               TRUE                       ~ "Other"))

stops <- g$stops %>%
  transmute(stop_id   = as.character(stop_id),
            stop_name = as.character(stop_name),
            stop_lat  = as.numeric(stop_lat),
            stop_lon  = as.numeric(stop_lon)) %>%
  inner_join(modes_by_stop, by = "stop_id") %>%
  filter(!is.na(stop_lat), !is.na(stop_lon))

check_that(nrow(stops) > 0, "no stops with service on the chosen dates.")
check_that(all(stop_hourly$departures > 0), "departure counts should be positive.")
check_that(sum(stop_mode_hourly$departures) == sum(stop_hourly$departures),
           "departures by mode should add up to all departures.")

save_rds(stop_hourly,  "stop_hourly",  INTERIM_DIR)
save_rds(stop_mode_hourly, "stop_mode_hourly", INTERIM_DIR)
save_rds(stops,        "stops",        INTERIM_DIR)
save_rds(chosen_dates, "chosen_dates", INTERIM_DIR)
save_rds(trip_counts,  "trip_counts",  INTERIM_DIR)
save_rds(routes %>% count(route_type, mode, name = "routes"), "route_types", INTERIM_DIR)

rm(g, st, trips, trips_kept, dates_services); invisible(gc())
message("[1/4] Done.")
