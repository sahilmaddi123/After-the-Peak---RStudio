if (!exists("RAW_DIR")) source(file.path("R", "00_setup.R"))

message("\n[2/4] Reading ABS boundaries, population and SEIFA ...")

sa1_path <- find_raw_file(c("SA1", "\\.(zip|shp|gpkg)$"), "SA1 boundary file",
                          exclude = c("GCP", "Census", "SEIFA"))
message("  SA1 boundaries: ", basename(sa1_path))
sa1 <- read_boundaries(sa1_path)
check_that(all(c("SA1_CODE21", "SA2_CODE21", "SA2_NAME21", "GCC_CODE21") %in% names(sa1)),
           paste("the SA1 file should have SA1_CODE21, SA2_CODE21, SA2_NAME21 and GCC_CODE21.",
                 "Columns found:", paste(names(sa1), collapse = ", ")))

sa1 <- sa1[sa1$GCC_CODE21 == GSYD_CODE, ]
sa1 <- sa1[!st_is_empty(sa1), ]
sa1 <- sa1 %>%
  select(SA1_CODE21, SA2_CODE21, SA2_NAME21) %>%
  st_transform(CRS_METRES)
check_that(nrow(sa1) > getOption("atp.min_sa1", 1000), "too few Greater Sydney SA1s - is this the 2021 SA1 file?")

st_agr(sa1) <- "constant"
sa1_points <- sa1 %>%
  st_point_on_surface() %>%
  mutate(SA1_CODE21 = as.character(SA1_CODE21),
         SA2_CODE21 = as.character(SA2_CODE21))

g01_files <- list.files(RAW_DIR, pattern = "G01_NSW_SA1\\.csv$", recursive = TRUE,
                        full.names = TRUE, ignore.case = TRUE)
census_path <- if (length(g01_files) >= 1) g01_files[1] else
  find_raw_file(c("GCP", "SA1", "\\.zip$"), "2021 Census DataPack zip (General Community Profile, SA1, NSW)")
message("  Census DataPack: ", basename(census_path))

if (grepl("\\.zip$", census_path, ignore.case = TRUE)) {
  inside <- utils::unzip(census_path, list = TRUE)$Name
  g01 <- inside[grepl("G01_NSW_SA1\\.csv$", inside, ignore.case = TRUE)]
  check_that(length(g01) == 1,
             "could not find the G01 SA1 table (...G01_NSW_SA1.csv) inside the DataPack zip. Did you choose Statistical Area 1 and NSW?")
  out_dir <- file.path(INTERIM_DIR, "census_g01")
  dir.create(out_dir, showWarnings = FALSE)
  utils::unzip(census_path, files = g01, exdir = out_dir, junkpaths = TRUE)
  g01_csv <- file.path(out_dir, basename(g01))
} else {
  g01_csv <- census_path
}

g01_data <- read_csv(g01_csv, col_types = cols(.default = col_character()),
                     show_col_types = FALSE)
names(g01_data) <- trimws(names(g01_data))
code_col <- intersect(c("SA1_CODE_2021", "SA1_CODE21", "SA1_CODE"), names(g01_data))[1]
check_that(!is.na(code_col) && "Tot_P_P" %in% names(g01_data),
           paste("G01 should have SA1_CODE_2021 and Tot_P_P. Columns found:",
                 paste(head(names(g01_data), 8), collapse = ", "), "..."))
population <- g01_data %>%
  transmute(SA1_CODE21 = as.character(.data[[code_col]]),
            pop        = as.numeric(Tot_P_P))
rm(g01_data)

sa1_points <- sa1_points %>%
  left_join(population, by = "SA1_CODE21") %>%
  mutate(pop = coalesce(pop, 0))
check_that(mean(sa1_points$SA1_CODE21 %in% population$SA1_CODE21) > 0.95,
           "fewer than 95% of Greater Sydney SA1s matched a population - check the DataPack is 2021, SA1, NSW.")

sa2_path <- find_raw_file(c("SA2", "\\.(zip|shp|gpkg)$"), "SA2 boundary file",
                          exclude = c("GCP", "Census", "SEIFA", "Indexes"))
message("  SA2 boundaries: ", basename(sa2_path))
sa2 <- read_boundaries(sa2_path)
check_that(all(c("SA2_CODE21", "SA2_NAME21", "GCC_CODE21") %in% names(sa2)),
           paste("the SA2 file should have SA2_CODE21, SA2_NAME21 and GCC_CODE21.",
                 "Columns found:", paste(names(sa2), collapse = ", ")))
sa2 <- sa2[sa2$GCC_CODE21 == GSYD_CODE, ]
sa2 <- sa2[!st_is_empty(sa2), ]
sa2_polygons <- sa2 %>%
  transmute(SA2_CODE21 = as.character(SA2_CODE21),
            SA2_NAME21 = as.character(SA2_NAME21)) %>%
  st_transform(CRS_METRES)
rm(sa2)

seifa_path <- find_raw_file(c("(SEIFA|Indexes)", "\\.xlsx?$"), "SEIFA 2021 SA2 Excel file")
message("  SEIFA: ", basename(seifa_path))
sheets <- excel_sheets(seifa_path)
sheet  <- if ("Table 1" %in% sheets) "Table 1" else sheets[min(2, length(sheets))]
raw    <- read_excel(seifa_path, sheet = sheet, col_names = FALSE, .name_repair = "minimal")
names(raw) <- paste0("c", seq_along(raw))
first_data_row <- which(grepl("^[0-9]{9}$", trimws(as.character(raw$c1))))[1]
check_that(!is.na(first_data_row),
           paste0("could not find 9-digit SA2 codes in sheet '", sheet,
                  "'. Is this the 'Statistical Area Level 2' SEIFA 2021 file?"))
header_text <- vapply(raw[seq_len(first_data_row - 1), , drop = FALSE],
                      function(col) paste(na.omit(as.character(col)), collapse = " "),
                      character(1))
irsd_candidates <- which(grepl("Relative Socio-economic Disadvantage", header_text, ignore.case = TRUE) &
                         !grepl("Advantage and Disadvantage", header_text, ignore.case = TRUE))
irsd_col <- irsd_candidates[irsd_candidates >= 3][1]
check_that(!is.na(irsd_col),
           paste0("could not find the 'Index of Relative Socio-economic Disadvantage' heading in sheet '",
                  sheet, "'. Send Claude the column headings of that sheet."))
message(sprintf("  IRSD found in column %d (score) and column %d (decile)", irsd_col, irsd_col + 1))

seifa_sa2 <- raw[first_data_row:nrow(raw), c(1, 2, irsd_col, irsd_col + 1)] %>%
  setNames(c("SA2_CODE21", "SA2_NAME_SEIFA", "irsd_score", "irsd_decile")) %>%
  mutate(SA2_CODE21  = trimws(as.character(SA2_CODE21)),
         irsd_score  = suppressWarnings(as.numeric(irsd_score)),
         irsd_decile = suppressWarnings(as.integer(irsd_decile))) %>%
  filter(grepl("^[0-9]{9}$", SA2_CODE21))
ok <- !is.na(seifa_sa2$irsd_decile)
check_that(mean(ok) > 0.9 &&
           all(seifa_sa2$irsd_decile[ok] %in% 1:10) &&
           all(seifa_sa2$irsd_score[ok] > 300 & seifa_sa2$irsd_score[ok] < 1400),
           "the IRSD columns do not contain scores (300-1400) and deciles (1-10) - send Claude the first rows printed below.")
message("  first SEIFA rows (check: code, name, IRSD score, IRSD decile):")
print(head(seifa_sa2, 3))
rm(raw)

save_rds(sa1_points,   "sa1_points",   INTERIM_DIR)
save_rds(sa2_polygons, "sa2_polygons", INTERIM_DIR)
save_rds(seifa_sa2,    "seifa_sa2",    INTERIM_DIR)
message(sprintf("  Greater Sydney: %s SA1s, %s SA2s, population %s",
                format(nrow(sa1_points), big.mark = ","),
                format(nrow(sa2_polygons), big.mark = ","),
                format(sum(sa1_points$pop), big.mark = ",")))
message("[2/4] Done.")
