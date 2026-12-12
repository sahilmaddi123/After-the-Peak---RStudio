if (!exists("RAW_DIR")) source(file.path("R", "00_setup.R"))

message("\n[3/4] Calculating access to frequent public transport ...")
stop_hourly  <- readRDS(file.path(INTERIM_DIR, "stop_hourly.rds"))
stop_mode_hourly <- readRDS(file.path(INTERIM_DIR, "stop_mode_hourly.rds"))
stops        <- readRDS(file.path(INTERIM_DIR, "stops.rds"))
sa1_points   <- readRDS(file.path(INTERIM_DIR, "sa1_points.rds"))
sa2_polygons <- readRDS(file.path(INTERIM_DIR, "sa2_polygons.rds"))
seifa_sa2    <- readRDS(file.path(INTERIM_DIR, "seifa_sa2.rds"))

stops_sf <- stops %>%
  st_as_sf(coords = c("stop_lon", "stop_lat"), crs = 4326, remove = FALSE) %>%
  st_transform(CRS_METRES)
study_area <- st_as_sfc(st_bbox(sa2_polygons)) %>% st_buffer(1000)
stops_sf <- stops_sf[lengths(st_intersects(stops_sf, study_area)) > 0, ]
message(sprintf("  %s stops with service in and around Greater Sydney",
                format(nrow(stops_sf), big.mark = ",")))

rail_stops  <- stops_sf[stops_sf$rail_like, ]
other_stops <- stops_sf[!stops_sf$rail_like, ]

pairs_from <- function(points, stop_layer, dist) {
  if (nrow(stop_layer) == 0) return(tibble(SA1_CODE21 = character(), stop_id = character()))
  idx <- st_is_within_distance(points, stop_layer, dist = dist)
  tibble(SA1_CODE21 = rep(points$SA1_CODE21, lengths(idx)),
         stop_id    = stop_layer$stop_id[unlist(idx)])
}
catchment <- bind_rows(
  pairs_from(sa1_points, rail_stops,  RAIL_BUFFER_M),
  pairs_from(sa1_points, other_stops, OTHER_BUFFER_M)
) %>% distinct()
message(sprintf("  %s SA1-stop walking pairs", format(nrow(catchment), big.mark = ",")))

frequent_stop_hours <- stop_hourly %>%
  filter(frequent) %>%
  select(stop_id, day_type, hour)

sa1_access <- catchment %>%
  inner_join(frequent_stop_hours, by = "stop_id", relationship = "many-to-many") %>%
  distinct(SA1_CODE21, day_type, hour) %>%
  mutate(access = 1L)

sa1_info <- sa1_points %>%
  st_drop_geometry() %>%
  select(SA1_CODE21, SA2_CODE21, SA2_NAME21, pop)

sa1_grid <- expand_grid(SA1_CODE21 = sa1_info$SA1_CODE21,
                        day_type   = factor(DAY_TYPES, levels = DAY_TYPES),
                        hour       = HOURS) %>%
  left_join(sa1_access, by = c("SA1_CODE21", "day_type", "hour")) %>%
  mutate(access = coalesce(access, 0L)) %>%
  left_join(sa1_info, by = "SA1_CODE21")

sa2_hourly <- sa1_grid %>%
  filter(pop > 0) %>%
  group_by(SA2_CODE21, SA2_NAME21, day_type, hour) %>%
  summarise(pop_with_access = sum(pop * access), pop = sum(pop), .groups = "drop") %>%
  mutate(access_share = pop_with_access / pop)

baseline <- sa2_hourly %>%
  filter(day_type == "Weekday", hour == 8) %>%
  select(SA2_CODE21, base_share = access_share)

sa2_hourly <- sa2_hourly %>%
  left_join(baseline, by = "SA2_CODE21") %>%
  mutate(retention = if_else(base_share > 0, access_share / base_share, NA_real_)) %>%
  select(SA2_CODE21, SA2_NAME21, day_type, hour, pop, access_share, retention)

sydney_hourly <- sa1_grid %>%
  filter(pop > 0) %>%
  group_by(day_type, hour) %>%
  summarise(pop_with_access = sum(pop * access), pop = sum(pop), .groups = "drop") %>%
  mutate(access_share = pop_with_access / pop)

message("  Repeating the calculation for every combination of modes ...")
sa1_keep  <- sa1_info %>% filter(pop > 0)
sa1_index <- setNames(seq_len(nrow(sa1_keep)), sa1_keep$SA1_CODE21)
stop_ids  <- sort(unique(catchment$stop_id))
stop_index <- setNames(seq_along(stop_ids), stop_ids)
sa2_ids   <- sort(unique(sa1_keep$SA2_CODE21))

catch_keep <- catchment %>% filter(SA1_CODE21 %in% names(sa1_index))
catch_mat <- Matrix::sparseMatrix(i = sa1_index[catch_keep$SA1_CODE21],
                          j = stop_index[catch_keep$stop_id],
                          x = 1, dims = c(length(sa1_index), length(stop_ids)))
pop_mat <- Matrix::sparseMatrix(i = match(sa1_keep$SA2_CODE21, sa2_ids),
                          j = seq_len(nrow(sa1_keep)),
                          x = sa1_keep$pop, dims = c(length(sa2_ids), nrow(sa1_keep)))
sa2_pop <- Matrix::rowSums(pop_mat)

slots <- expand_grid(day_type = factor(DAY_TYPES, levels = DAY_TYPES), hour = HOURS) %>%
  mutate(slot = row_number())

mode_hourly_in_area <- stop_mode_hourly %>%
  filter(stop_id %in% stop_ids) %>%
  mutate(day_type = factor(as.character(day_type), levels = DAY_TYPES)) %>%
  inner_join(slots, by = c("day_type", "hour"))

sa2_mode_hourly <- lapply(seq_len(2^length(MODE_GROUPS) - 1), function(key) {
  freq <- mode_hourly_in_area %>%
    filter(mode_group %in% modes_of_key(key)) %>%
    group_by(stop_id, slot) %>%
    summarise(departures = sum(departures), .groups = "drop") %>%
    filter(departures >= FREQ_THRESHOLD)
  freq_mat <- Matrix::sparseMatrix(i = stop_index[freq$stop_id], j = freq$slot, x = 1,
                             dims = c(length(stop_ids), nrow(slots)))
  reach  <- (catch_mat %*% freq_mat) > 0
  shares <- as.matrix(pop_mat %*% (reach * 1)) / sa2_pop
  tibble(mode_key   = key,
         SA2_CODE21 = rep(sa2_ids, times = nrow(slots)),
         day_type   = rep(slots$day_type, each = length(sa2_ids)),
         hour       = rep(slots$hour, each = length(sa2_ids)),
         access_share = as.vector(shares))
}) %>% bind_rows()

all_modes_check <- sa2_mode_hourly %>%
  filter(mode_key == mode_set_key(MODE_GROUPS)) %>%
  inner_join(sa2_hourly %>% select(SA2_CODE21, day_type, hour, ref = access_share),
             by = c("SA2_CODE21", "day_type", "hour"))
check_that(nrow(all_modes_check) == nrow(sa2_hourly) &&
             max(abs(all_modes_check$access_share - all_modes_check$ref)) < 1e-9,
           "the mode-combination results for all modes should match the main results.")
sa2_mode_hourly <- sa2_mode_hourly %>%
  mutate(access_share = round(access_share, 5),
         mode_key = as.integer(mode_key), hour = as.integer(hour))
message(sprintf("  %d mode combinations x %d areas x %d day-hours",
                2^length(MODE_GROUPS) - 1, length(sa2_ids), nrow(slots)))

last_majority_hour <- sa2_hourly %>%
  filter(access_share >= MAJORITY_SHARE) %>%
  group_by(SA2_CODE21, day_type) %>%
  summarise(last_hour = max(hour), .groups = "drop") %>%
  mutate(day_type = paste0("last_majority_hour_", tolower(day_type))) %>%
  pivot_wider(names_from = day_type, values_from = last_hour)

at_9pm <- sa2_hourly %>%
  filter(hour == 21) %>%
  select(SA2_CODE21, day_type, retention) %>%
  mutate(day_type = paste0("retention_9pm_", tolower(day_type))) %>%
  pivot_wider(names_from = day_type, values_from = retention)

sa2_summary <- sa2_hourly %>%
  filter(day_type == "Weekday", hour == 8) %>%
  select(SA2_CODE21, SA2_NAME21, pop, base_share = access_share) %>%
  left_join(at_9pm, by = "SA2_CODE21") %>%
  left_join(last_majority_hour, by = "SA2_CODE21") %>%
  left_join(seifa_sa2 %>% select(SA2_CODE21, irsd_score, irsd_decile), by = "SA2_CODE21")

for (col in c(paste0("last_majority_hour_", tolower(DAY_TYPES)),
              paste0("retention_9pm_", tolower(DAY_TYPES)))) {
  if (!col %in% names(sa2_summary)) sa2_summary[[col]] <- NA_real_
}

sa2_map <- sa2_polygons %>%
  st_simplify(preserveTopology = TRUE, dTolerance = 25) %>%
  left_join(sa2_summary %>% select(SA2_CODE21, pop, base_share, irsd_decile),
            by = "SA2_CODE21") %>%
  st_transform(4326)

stops_app <- stops_sf %>%
  st_join(sa2_polygons %>% select(SA2_CODE21), join = st_within, left = TRUE) %>%
  st_drop_geometry() %>%
  distinct(stop_id, .keep_all = TRUE) %>%
  select(stop_id, stop_name, stop_lat, stop_lon, main_mode, modes, rail_like, SA2_CODE21)

stop_hourly_app <- stop_hourly %>%
  semi_join(stops_app, by = "stop_id")

stop_mode_hourly_app <- stop_mode_hourly %>%
  semi_join(stops_app %>% filter(!is.na(SA2_CODE21)), by = "stop_id")

check_that(all(sa2_hourly$access_share >= 0 & sa2_hourly$access_share <= 1),
           "access shares must be between 0 and 1.")
check_that(all(sa2_mode_hourly$access_share >= 0 & sa2_mode_hourly$access_share <= 1),
           "access shares for every mode combination must be between 0 and 1.")
check_that(all(sydney_hourly$access_share >= 0 & sydney_hourly$access_share <= 1),
           "Greater Sydney access shares must be between 0 and 1.")
check_that(nrow(sydney_hourly) == length(DAY_TYPES) * length(HOURS),
           "Greater Sydney hourly table should have one row per day type and hour.")
check_that(n_distinct(sa2_hourly$SA2_CODE21) == nrow(sa2_summary),
           "every SA2 in the hourly table should appear once in the summary.")

message("  Saving app data to data/processed/ :")
save_rds(sa2_hourly,      "sa2_hourly")
save_rds(sydney_hourly,   "sydney_hourly")
save_rds(sa2_summary,     "sa2_summary")
save_rds(sa2_map,         "sa2_map")
save_rds(stops_app,       "stops")
save_rds(stop_hourly_app, "stop_hourly")
save_rds(stop_mode_hourly_app, "stop_mode_hourly")
save_rds(sa2_mode_hourly, "sa2_mode_hourly")
save_rds(readRDS(file.path(INTERIM_DIR, "chosen_dates.rds")), "chosen_dates")
message("[3/4] Done.")
