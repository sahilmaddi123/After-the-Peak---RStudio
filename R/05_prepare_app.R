app_data <- file.path("app", "data")
dir.create(app_data, showWarnings = FALSE, recursive = TRUE)

needed <- c("sa2_map", "sa2_hourly", "sa2_summary", "sydney_hourly",
            "stops", "stop_mode_hourly", "sa2_mode_hourly", "chosen_dates")
old_copy <- file.path(app_data, "stop_hourly.rds")
if (file.exists(old_copy)) file.remove(old_copy)
src <- file.path("data", "processed", paste0(needed, ".rds"))
missing <- src[!file.exists(src)]
if (length(missing) > 0) {
  stop("These files are missing - run run_all.R first:\n  ", paste(missing, collapse = "\n  "),
       call. = FALSE)
}
ok <- file.copy(src, app_data, overwrite = TRUE)
if (!all(ok)) stop("Could not copy all files into app/data.", call. = FALSE)
message("Copied ", length(src), " files into app/data (",
        round(sum(file.size(file.path(app_data, basename(src)))) / 1024), " KB).")
message("Now run:  shiny::runApp(\"app\")")
