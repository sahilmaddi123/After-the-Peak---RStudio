if (!requireNamespace("rsconnect", quietly = TRUE)) install.packages("rsconnect")

if (nrow(rsconnect::accounts()) == 0) {
  stop("No shinyapps.io account is connected yet. In shinyapps.io open Account > Tokens > Show > ",
       "Show Secret > Copy to clipboard, paste that rsconnect::setAccountInfo(...) line into the ",
       "Console, press Enter, then run deploy.R again (README Step 10).",
       call. = FALSE)
}

source(file.path("R", "05_prepare_app.R"))

rsconnect::deployApp(
  appDir         = "app",
  appName        = "after-the-peak",
  appTitle       = "After the Peak",
  launch.browser = TRUE,
  forceUpdate    = TRUE
)
