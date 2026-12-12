suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(leaflet)
  library(ggplot2)
  library(dplyr)
  library(sf)
  library(DT)
})

data_dir <- "data"
if (!dir.exists(data_dir)) stop("The folder app/data is missing. Run source(\"R/05_prepare_app.R\") first.", call. = FALSE)
read_data <- function(name) readRDS(file.path(data_dir, paste0(name, ".rds")))

sa2_map          <- read_data("sa2_map")
sa2_hourly       <- read_data("sa2_hourly")
sa2_summary      <- read_data("sa2_summary")
sydney_hourly    <- read_data("sydney_hourly")
stops            <- read_data("stops")
stop_mode_hourly <- read_data("stop_mode_hourly")
sa2_mode_hourly  <- read_data("sa2_mode_hourly")
chosen_dates     <- read_data("chosen_dates")

DAY_TYPES <- c("Weekday", "Saturday", "Sunday")
HOURS     <- 5:23
MODES     <- c("Train", "Metro", "Light rail", "Bus", "Ferry")

mode_key_of <- function(modes) as.integer(sum(2^(match(modes, MODES) - 1)))
ALL_KEY <- mode_key_of(MODES)

and_list <- function(x) {
  if (length(x) <= 1) return(paste(x, collapse = ""))
  paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
}

stops_gs <- stops %>%
  filter(!is.na(SA2_CODE21)) %>%
  mutate(mode_label = if_else(main_mode %in% MODES, main_mode, "Coach"))

stop_modes_list <- strsplit(stops_gs$modes, ", ", fixed = TRUE)
stop_groups <- tibble(stop_id = rep(stops_gs$stop_id, lengths(stop_modes_list)),
                      mode = unlist(stop_modes_list)) %>%
  mutate(mode_group = if_else(mode %in% MODES, mode, "Bus")) %>%
  distinct(stop_id, mode_group)

stop_mode_hourly <- stop_mode_hourly %>%
  mutate(day_type = as.character(day_type)) %>%
  inner_join(stops_gs %>% select(stop_id, SA2_CODE21), by = "stop_id")

sa2_mode_hourly <- sa2_mode_hourly %>% mutate(day_type = as.character(day_type))
mode_tables <- split(sa2_mode_hourly %>% select(SA2_CODE21, day_type, hour, access_share),
                     sa2_mode_hourly$mode_key)
median_by_key <- sa2_mode_hourly %>%
  group_by(mode_key, day_type, hour) %>%
  summarise(access_share = median(access_share), .groups = "drop")

areas        <- sa2_summary %>% arrange(SA2_NAME21)
area_choices <- setNames(areas$SA2_CODE21, areas$SA2_NAME21)
area_name    <- setNames(areas$SA2_NAME21, areas$SA2_CODE21)
decile_of    <- setNames(areas$irsd_decile, areas$SA2_CODE21)
DEFAULT_AREA <- areas$SA2_CODE21[areas$SA2_NAME21 == "Chatswood - East"]
if (length(DEFAULT_AREA) == 0) DEFAULT_AREA <- areas$SA2_CODE21[which.max(areas$pop)]

date_of <- function(dt) chosen_dates$date[chosen_dates$day_type == dt]
date_text <- paste0(format(date_of("Weekday"), "%a %e %b"), ", ",
                    format(date_of("Saturday"), "%a %e %b"), " and ",
                    format(date_of("Sunday"), "%a %e %b %Y"))
date_text <- gsub("  ", " ", date_text)

fmt_hour <- function(h) {
  h <- as.integer(h) %% 24
  ifelse(h == 0, "midnight", ifelse(h == 12, "12 pm",
         ifelse(h < 12, paste0(h, " am"), paste0(h - 12, " pm"))))
}
fmt_pct <- function(x, digits = 0) {
  ifelse(is.na(x), "\u2013", paste0(formatC(100 * x, format = "f", digits = digits), "%"))
}
file_part <- function(x) gsub("^-|-$", "", gsub("[^A-Za-z0-9]+", "-", x))

BINS       <- c(0, 0.2, 0.4, 0.6, 0.8, 1)
BIN_LABELS <- c("0\u201320%", "20\u201340%", "40\u201360%", "60\u201380%", "80\u2013100%")
BIN_COLS   <- c("#edf2fb", "#b6cde8", "#6b9fd3", "#2f6cb3", "#0b3c7a")
share_bin  <- function(x) cut(x, BINS, labels = BIN_LABELS, include.lowest = TRUE, right = FALSE)
pal_share  <- colorBin(BIN_COLS, domain = c(0, 1), bins = BINS, right = FALSE, na.color = "#d1d5db")

SEIFA_GROUPS <- c("1\u20132 (most disadvantaged)", "3\u20134", "5\u20136", "7\u20138", "9\u201310 (least disadvantaged)")
SEIFA_COLS   <- c("#e66101", "#fdb863", "#f7f7f7", "#b2abd2", "#5e3c99")
seifa_group  <- function(d) factor(SEIFA_GROUPS[ceiling(d / 2)], levels = SEIFA_GROUPS)
pal_seifa    <- colorFactor(SEIFA_COLS, levels = SEIFA_GROUPS, na.color = "#9ca3af")
COMPARE_COLS <- c("#b45309", "#be185d")

DAY_COLS <- c(Weekday = "#0072B2", Saturday = "#009E73", Sunday = "#D55E00")

add_basemap <- function(map) {
  addProviderTiles(map, providers$OpenStreetMap.Mapnik,
                   options = providerTileOptions(opacity = 0.75))
}

label_no_border <- function(...) {
  if (utils::packageVersion("ggplot2") >= "3.5.0") geom_label(..., linewidth = 0)
  else geom_label(..., label.size = 0)
}

is_narrow <- function(session, id) {
  w <- session$clientData[[paste0("output_", id, "_width")]]
  !is.null(w) && w < 600
}

theme_story <- function(base_size = 14) {
  theme_minimal(base_size = base_size) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(),
          axis.title = element_text(colour = "#374151"),
          axis.text = element_text(colour = "#4b5563"),
          plot.subtitle = element_text(colour = "#4b5563"),
          plot.caption = element_text(colour = "#4b5563"),
          plot.margin = margin(10, 20, 10, 10))
}

share_at <- function(dt, h) sydney_hourly$access_share[sydney_hourly$day_type == dt & sydney_hourly$hour == h]

wk8         <- share_at("Weekday", 8)
wk_peak_h   <- with(subset(sydney_hourly, day_type == "Weekday"), hour[which.max(access_share)])
wk_peak     <- share_at("Weekday", wk_peak_h)
wk23        <- share_at("Weekday", 23)
sun22       <- share_at("Sunday", 22)
sun_max     <- max(sydney_hourly$access_share[sydney_hourly$day_type == "Sunday"])
sat_max     <- max(sydney_hourly$access_share[sydney_hourly$day_type == "Saturday"])
n_areas     <- nrow(sa2_summary)
n_high_8am  <- sum(sa2_summary$base_share >= 0.8, na.rm = TRUE)
n_lose_sun  <- sum(sa2_summary$base_share >= 0.5 &
                   (is.na(sa2_summary$last_majority_hour_sunday) |
                    sa2_summary$last_majority_hour_sunday < 21), na.rm = TRUE)
n_base_majority <- sum(sa2_summary$base_share >= 0.5, na.rm = TRUE)

total_pop_m <- sprintf("%.1f million", sum(sa2_summary$pop) / 1e6)

scatter_data <- sa2_summary %>%
  filter(!is.na(irsd_decile), base_share >= 0.1) %>%
  mutate(jitter = ((as.integer(substr(SA2_CODE21, 6, 9)) * 7919) %% 1000) / 1000 - 0.5,
         x = irsd_decile + jitter * 0.6)

sun_by_decile <- scatter_data %>%
  filter(!is.na(retention_9pm_sunday)) %>%
  group_by(irsd_decile) %>%
  summarise(m = median(retention_9pm_sunday), .groups = "drop")
low_dec  <- sun_by_decile[which.min(sun_by_decile$m), ]
high_dec <- sun_by_decile[which.max(sun_by_decile$m), ]

SEARCH_OPTIONS <- list(
  dropdownParent = "body",
  maxOptions = 1000,
  onDropdownOpen = I(paste("function() {",
                           "  if (this.getValue()) { this._previous = this.getValue(); this.clear(true); }",
                           "  this.setTextboxValue('');",
                           "}")),
  onBlur = I(paste("function() {",
                   "  this.setTextboxValue('');",
                   "  if (!this.getValue() && this._previous) { this.setValue(this._previous, true); }",
                   "}"))
)

area_names_lower <- tolower(areas$SA2_NAME21)
matches_query <- function(q) {
  tokens <- strsplit(tolower(trimws(q)), "[[:space:]]+")[[1]]
  tokens <- tokens[nzchar(tokens)]
  if (length(tokens) == 0) return(TRUE)
  any(Reduce(`&`, lapply(tokens, function(t) grepl(t, area_names_lower, fixed = TRUE))))
}

TRIP_AREAS <- c("Chatswood - East", "Parramatta - South", "Penrith", "Mount Druitt - Whalan")
trip <- sa2_hourly %>%
  filter(day_type == "Sunday", hour == 22, SA2_NAME21 %in% TRIP_AREAS) %>%
  arrange(desc(access_share))
trip_text <- if (nrow(trip) >= 2) {
  paste0(" Where she lives matters: the share is ",
         and_list(paste0(fmt_pct(trip$access_share), " in ", trip$SA2_NAME21)), ".")
} else ""

LABELLED_AREAS <- c("Mount Druitt - Whalan" = -0.17, "Parramatta - South" = 0.17, "Chatswood - East" = 0.17)

theme_app <- bs_theme(
  version = 5,
  primary = "#1d4ed8",
  bg = "#ffffff", fg = "#1f2937",
  base_font = font_collection("system-ui", "-apple-system", "Segoe UI", "Roboto",
                              "Helvetica Neue", "Arial", "sans-serif"),
  "border-radius" = "0.6rem"
)

chapter <- function(number, title, ...) {
  card(class = "chapter-card",
       card_header(tags$span(class = "chapter-number", paste("Chapter", number)),
                   tags$h2(class = "chapter-title", title)),
       card_body(...))
}

app_footer <- function() {
  div(class = "app-footer",
      tags$span("DATA5002 Assignment 2"),
      tags$span("Data: Transport for NSW and ABS (CC BY 4.0)"),
      tags$span("Planned timetables, November 2026"))
}

story_tab <- div(
  class = "story",
  div(class = "story-hero",
      tags$h1("After the Peak"),
      tags$p(class = "lead",
             "Who loses frequent public transport when Sydney goes home?"),
      tags$p(class = "hero-note",
             paste0("Based on Transport for NSW timetables for ", date_text,
                    ", and where Greater Sydney's ", total_pop_m, " residents live. A stop counts as "),
             tags$strong("frequent"), " when it has at least four departures in an hour.")),

  chapter(1, "8 am on a weekday: most of Sydney is covered",
    tags$p(class = "chapter-text",
           tags$strong(fmt_pct(wk8)), " of Greater Sydney residents live within walking distance of a frequent stop at 8 am on a weekday (800 m of a train or metro stop, 400 m of anything else). ",
           "In ", n_high_8am, " of ", n_areas, " areas, at least 80% of residents are covered. Coverage is broadest in the inner city and along rail lines; outer suburbs are patchier."),
    leafletOutput("story_map", height = 440),
    tags$p(class = "small-note", "Hover over an area to see its name and value.")),

  chapter(2, "The fade: frequent service shrinks from 7 pm, and weekends never reach the weekday peak",
    tags$p(class = "chapter-text",
           "On weekdays coverage peaks at ", tags$strong(fmt_pct(wk_peak)), " at ", fmt_hour(wk_peak_h),
           " and falls to ", tags$strong(fmt_pct(wk23)),
           paste0(" by 11 pm. Weekends stay flatter but lower: Saturday never passes ",
                  fmt_pct(sat_max), " and Sunday never passes ", fmt_pct(sun_max), ".")),
    plotOutput("fade_plot", height = 380,
               hover = hoverOpts("fade_hover", delay = 60, delayType = "throttle")),
    uiOutput("fade_tooltip")),

  chapter(3, "Who loses most?",
    tags$p(class = "chapter-text",
           "Each dot is an area. The higher it sits, the more of its 8 am weekday coverage it keeps at 9 pm. ",
           "The typical area in IRSD decile 2 keeps the least on every day type, but the pattern is not a straight line: the less-disadvantaged deciles 7 and 8 keep the most."),
    radioButtons("scatter_day", NULL, DAY_TYPES, selected = "Sunday", inline = TRUE),
    plotOutput("scatter_plot", height = 440,
               hover = hoverOpts("scatter_hover", delay = 60, delayType = "throttle")),
    uiOutput("scatter_tooltip"),
    tags$p(class = "small-note",
           "Retention ratio = share of residents near a frequent stop at 9 pm \u00f7 share at 8 am on a weekday. ",
           "An area can keep more than 100% if it has more frequent service at 9 pm than at 8 am. ",
           "Areas where fewer than 10% of residents are covered at 8 am are left out because the ratio is unstable. ",
           "This shows an association, not a cause.")),

  chapter(4, "What it means",
    tags$p(class = "chapter-text",
           tags$strong("A 10 pm Sunday trip home. "),
           "Mai, one of our fictional personas, finishes a caf\u00e9 shift late on a Sunday and wants to know whether a bus will come soon. ",
           paste0("At 10 pm on a Sunday only ", fmt_pct(sun22), " of Greater Sydney residents live near a frequent stop.", trip_text)),
    layout_columns(
      col_widths = breakpoints(sm = 12, md = c(4, 4, 4)),
      value_box(title = "Sunday, 10 pm", value = fmt_pct(sun22),
                p(paste0("of residents are near a frequent stop, compared with ", fmt_pct(wk8), " at 8 am on a weekday.")),
                theme = "primary"),
      value_box(title = "Areas that lose it on Sunday evening", value = n_lose_sun,
                p(paste0("of the ", n_base_majority, " areas where most residents have frequent service at 8 am lose that majority by 9 pm on Sunday.")),
                theme = "secondary"),
      value_box(title = "Uneven loss", value = fmt_pct(low_dec$m),
                p(paste0("of 8 am coverage is kept at 9 pm on Sunday by the typical area in IRSD decile ",
                         low_dec$irsd_decile, ", compared with ", fmt_pct(high_dec$m), " in decile ",
                         high_dec$irsd_decile, ".")),
                theme = "light")
    ),
    layout_columns(
      col_widths = breakpoints(sm = 12, md = c(6, 6)),
      card(card_header("Key takeaways"),
           tags$ul(
             tags$li("Frequent public transport is a weekday-daytime product: from 7 pm and on weekends, coverage falls sharply."),
             tags$li(paste0("Evening loss is uneven: on Sunday at 9 pm the typical decile-", low_dec$irsd_decile,
                            " area keeps ", fmt_pct(low_dec$m), " of its morning coverage, against ",
                            fmt_pct(high_dec$m), " in decile ", high_dec$irsd_decile, ".")),
             tags$li("Workers on late or weekend shifts face longer waits than the 8 am picture suggests."))),
      card(card_header("Caveats"),
           tags$ul(
             tags$li("Planned timetables only: no delays or cancellations."),
             tags$li("Straight-line walking distances, not real walking routes."),
             tags$li("2021 Census population; newer growth areas may be under-counted."),
             tags$li("One weekday, one Saturday and one Sunday in November 2026.")))
    ),
    div(class = "explore-cta",
        actionButton("go_explore", "Explore your area \u2192", class = "btn-primary btn-lg"))),
  app_footer()
)

explore_tab <- div(
  class = "explore",
  card(class = "controls-card",
    layout_columns(
      col_widths = breakpoints(sm = 12, md = c(6, 6, 6, 6), xl = c(3, 3, 3, 3)),
      div(selectizeInput("area", "Search area", choices = area_choices, selected = DEFAULT_AREA,
                         options = c(SEARCH_OPTIONS,
                                     list(placeholder = "Type a suburb\u2026",
                                          onType = I("function(str) { Shiny.setInputValue('area_query', str, {priority: 'event'}); }")))),
          uiOutput("area_message")),
      radioButtons("day", "Day type", DAY_TYPES, selected = "Sunday", inline = TRUE),
      checkboxGroupInput("modes", "Mode", MODES, selected = MODES, inline = TRUE),
      div(selectizeInput("compare", "Compare with (up to two areas)", choices = area_choices, selected = NULL,
                         multiple = TRUE,
                         options = list(maxItems = 2, placeholder = "Type or pick an area\u2026",
                                        dropdownParent = "body", maxOptions = 1000,
                                        plugins = list("remove_button"),
                                        onDropdownOpen = I("function() { this.setTextboxValue(''); }"),
                                        onBlur = I("function() { this.setTextboxValue(''); }"),
                                        onType = I("function(str) { Shiny.setInputValue('compare_query', str, {priority: 'event'}); }"))),
          uiOutput("compare_message"))
    )
  ),
  layout_columns(
    col_widths = breakpoints(sm = 12, lg = c(7, 5)),
    card(full_screen = TRUE,
      card_header(textOutput("map_title", inline = TRUE)),
      radioButtons("map_layer", "Colour areas by",
                   c("Access to frequent stops" = "access", "Disadvantage (IRSD decile)" = "seifa"),
                   selected = "access", inline = TRUE),
      leafletOutput("map", height = 470),
      sliderInput("hour", "Hour of day (drag or press play)", min = 5, max = 23, value = 21, step = 1,
                  ticks = FALSE, width = "100%", post = ":00",
                  animate = animationOptions(interval = 1400, loop = FALSE)),
      textOutput("hour_label")
    ),
    div(
      card(class = "headline-card", card_body(uiOutput("headline"))),
      card(card_header("Service clock: share of residents near a frequent stop, by hour"),
           card_body(fillable = FALSE,
             plotOutput("clock_plot", height = "auto",
                        hover = hoverOpts("clock_hover", delay = 60, delayType = "throttle"),
                        click = "clock_click"),
             uiOutput("clock_tooltip"),
             tags$p(class = "small-note", "Same colours as the map. Click a cell to jump to that hour."),
             downloadButton("download_hourly", "Download hourly data (CSV)", class = "btn-outline-primary btn-sm"))),
      card(card_header(textOutput("table_title", inline = TRUE)),
           card_body(fillable = FALSE,
             div(class = "table-wrap", DTOutput("stop_table")),
             downloadButton("download_stops", "Download stop list (CSV)", class = "btn-outline-primary btn-sm")))
    )
  ),
  accordion(
    open = FALSE,
    accordion_panel("Method notes",
      tags$ul(
        tags$li("Timetables: Transport for NSW Timetables Complete GTFS, downloaded 31 October 2026. Analysis dates: ", date_text, ", chosen to minimise trackwork."),
        tags$li("Departures are counted per stop per clock hour (5:00\u20135:59 to 23:00\u201323:59). School buses and rail replacement buses are excluded; a trip's last stop and drop-off-only stops are not departures."),
        tags$li("A stop is frequent in an hour if it has at least 4 departures. Stops are directional, so this means at least one direction runs every 15 minutes or better on average."),
        tags$li("A resident has access if the representative point of their SA1 is within 800 m (straight line) of a frequent train or metro stop, or 400 m of any other frequent stop."),
        tags$li("Area values are population-weighted shares of residents with access (2021 Census, ABS SA1 and SA2 2021 boundaries). The Sydney median is the median across all areas."),
        tags$li("'Frequent service ends' = the end of the last hour in which at least half of an area's residents have access."),
        tags$li("The Mode filter recalculates everything on this page (map colours, headline, service clock, stop list and downloads) using only departures by the selected modes; coaches count as Bus. The Story always uses all modes."),
        tags$li("'Colour areas by: Disadvantage' shows each area's ABS SEIFA 2021 Index of Relative Socio-economic Disadvantage decile (1 = most disadvantaged), grouped in pairs. Grey areas have no SEIFA score."),
        tags$li("'Higher than X% of areas' compares this area's share with every Greater Sydney area at the same day, hour and modes."))),
    accordion_panel("Data sources and credits",
      tags$ul(
        tags$li("Transport for NSW, Timetables Complete GTFS (Open Data Hub), CC BY 4.0."),
        tags$li("Australian Bureau of Statistics: ASGS Edition 3 SA1/SA2 boundaries (2021); 2021 Census General Community Profile (G01); SEIFA 2021 Index of Relative Socio-economic Disadvantage. CC BY 4.0."),
        tags$li("Access thresholds (4+ departures an hour; 800 m to train or metro, 400 m to other stops) follow the Outer Urban Public Transport Maps for Greater Sydney (Infrastructure Australia and Transport for NSW, 2018)."),
        tags$li("Base map: \u00a9 OpenStreetMap contributors (Open Database Licence)."),
        tags$li("Built in R with shiny, bslib, leaflet, ggplot2, DT, sf, dplyr, tidytransit and Matrix."),
        tags$li("Personas (such as Mai) are fictional. Generative AI (Claude, Anthropic) assisted with code, debugging and editing; the team reviewed all output. Details and chat logs are in the report.")))
  ),
  app_footer()
)

ui <- page_navbar(
  id = "tabs",
  title = "After the Peak",
  theme = theme_app,
  fillable = FALSE,
  header = tags$head(
    tags$link(rel = "stylesheet", href = "styles.css"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$script(HTML(paste(
      "document.addEventListener('mousedown', function(e) {",
      "  var box = e.target.closest ? e.target.closest('.selectize-input') : null;",
      "  if (!box) return;",
      "  var wrap = box.closest('.shiny-input-container');",
      "  var sel = wrap ? wrap.querySelector('select') : null;",
      "  if (sel && sel.selectize && sel.selectize.$control_input.val()) {",
      "    sel.selectize.setTextboxValue('');",
      "    sel.selectize.refreshOptions(false);",
      "  }",
      "}, true);", collapse = "\n")))),
  nav_panel("The Story", value = "story", story_tab),
  nav_panel("Explore My Area", value = "explore", explore_tab)
)

server <- function(input, output, session) {

  output$story_map <- renderLeaflet({
    d <- sa2_map %>%
      left_join(sa2_hourly %>% filter(day_type == "Weekday", hour == 8) %>%
                  select(SA2_CODE21, access_share), by = "SA2_CODE21")
    leaflet(d, options = leafletOptions(scrollWheelZoom = FALSE)) %>%
      add_basemap() %>%
      setView(lng = 151.0, lat = -33.84, zoom = 10) %>%
      addPolygons(fillColor = ~pal_share(access_share), fillOpacity = 0.85,
                  color = "#ffffff", weight = 0.6,
                  label = ~paste0(SA2_NAME21, ": ", fmt_pct(access_share)),
                  highlightOptions = highlightOptions(weight = 2, color = "#111827", bringToFront = TRUE)) %>%
      addLegend("bottomright", colors = BIN_COLS, labels = BIN_LABELS, opacity = 0.9,
                title = "Residents near<br>a frequent stop")
  })

  fade_data <- sydney_hourly %>% mutate(day_type = factor(day_type, levels = DAY_TYPES))
  output$fade_plot <- renderPlot({
    narrow <- is_narrow(session, "fade_plot")
    brks <- if (narrow) c(5, 9, 13, 17, 21) else c(5, 7, 9, 12, 15, 17, 19, 21, 23)
    p <- ggplot(fade_data, aes(hour, access_share, colour = day_type)) +
      annotate("rect", xmin = 19, xmax = 23.4, ymin = -Inf, ymax = Inf, fill = "#f3f4f6") +
      geom_line(linewidth = if (narrow) 1.1 else 1.4) +
      geom_point(size = if (narrow) 1.4 else 2) +
      scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"),
                         limits = c(0, 0.85), breaks = seq(0, 0.8, 0.2)) +
      labs(x = "Hour of day", y = if (narrow) "Residents covered" else "Residents near a frequent stop",
           colour = NULL)
    if (narrow) {
      p + scale_colour_manual(values = DAY_COLS) +
        scale_x_continuous(breaks = brks, labels = fmt_hour(brks), expand = expansion(mult = c(0.02, 0.03))) +
        theme_story(12) +
        theme(legend.position = "top", legend.justification = "left",
              legend.margin = margin(0, 0, 0, 0), plot.margin = margin(4, 8, 4, 4))
    } else {
      ends <- fade_data %>% filter(hour == 23) %>% arrange(desc(access_share)) %>%
        mutate(label_y = access_share[1] + 0.05 - (row_number() - 1) * 0.055)
      p + geom_text(data = ends, aes(y = label_y, label = day_type), hjust = -0.15, size = 4.4, fontface = "bold") +
        annotate("text", x = 19.15, y = 0.83, label = "evening drop", hjust = 0, size = 4.4, colour = "#374151") +
        annotate("segment", x = 21, xend = 21, y = 0.8, yend = share_at("Weekday", 21) + 0.03,
                 colour = "#374151", arrow = arrow(length = unit(0.15, "cm"))) +
        annotate("text", x = 14, y = share_at("Sunday", 14) - 0.07,
                 label = paste0("Sunday never passes ", fmt_pct(sun_max)), size = 4.2, colour = DAY_COLS["Sunday"]) +
        scale_colour_manual(values = DAY_COLS, guide = "none") +
        scale_x_continuous(breaks = brks, labels = fmt_hour(brks), expand = expansion(mult = c(0.01, 0.13))) +
        theme_story()
    }
  }, res = 96, alt = "Line chart: share of Greater Sydney residents near a frequent stop by hour, for a weekday, Saturday and Sunday. Coverage peaks at 7 am on weekdays and falls from 7 pm; weekend lines stay lower all day.")

  output$fade_tooltip <- renderUI({
    h <- input$fade_hover
    pt <- if (!is.null(h)) nearPoints(fade_data, h, xvar = "hour", yvar = "access_share",
                                      threshold = 20, maxpoints = 1) else NULL
    if (is.null(pt) || nrow(pt) == 0) return(tags$p(class = "tooltip-line muted", "Hover over a point for the exact value."))
    tags$p(class = "tooltip-line", tags$strong(paste0(pt$day_type, ", ", fmt_hour(pt$hour), ": ")),
           paste0(fmt_pct(pt$access_share, 1), " of Greater Sydney residents near a frequent stop"))
  })

  scatter_df <- reactive({
    col <- paste0("retention_9pm_", tolower(input$scatter_day))
    scatter_data %>% mutate(retention = .data[[col]]) %>% filter(!is.na(retention))
  })

  output$scatter_plot <- renderPlot({
    narrow <- is_narrow(session, "scatter_plot")
    d <- scatter_df()
    ymax <- max(1.3, max(d$retention) + 0.08)
    med <- d %>% group_by(irsd_decile) %>% summarise(m = median(retention), .groups = "drop")
    labelled <- d %>%
      filter(SA2_NAME21 %in% names(LABELLED_AREAS)) %>%
      mutate(label_y = pmin(pmax(retention + LABELLED_AREAS[SA2_NAME21], 0.05), ymax - 0.05),
             label_x = if (narrow) pmin(pmax(x, 2.4), 8.6) else pmin(pmax(x, 1.3), 9.7))
    x_labels <- if (narrow) as.character(1:10) else c("1\nmost\ndisadvantaged", 2:9, "10\nleast\ndisadvantaged")
    ggplot(d, aes(x, retention)) +
      geom_hline(yintercept = 1, colour = "#9ca3af", linetype = "dashed") +
      geom_point(aes(size = pop), colour = DAY_COLS[input$scatter_day], alpha = 0.45) +
      geom_line(data = med, aes(irsd_decile, m), colour = "#111827", linewidth = 1) +
      geom_point(data = med, aes(irsd_decile, m), colour = "#111827", size = if (narrow) 2.2 else 3) +
      geom_segment(data = labelled, aes(x = x, xend = label_x, y = retention, yend = label_y),
                   colour = "#111827", linewidth = 0.5) +
      geom_point(data = labelled, colour = "#111827", shape = 21, size = if (narrow) 3 else 4, stroke = 1.2) +
      label_no_border(data = labelled, aes(x = label_x, y = label_y, label = SA2_NAME21),
                      size = if (narrow) 3 else 3.6, colour = "#111827", fill = "#ffffff", alpha = 0.9) +
      scale_x_continuous(breaks = 1:10, labels = x_labels, limits = c(0.5, 10.5)) +
      scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"),
                         limits = c(0, ymax), breaks = seq(0, ymax, 0.2)) +
      scale_size_area(max_size = if (narrow) 3.5 else 6, guide = "none") +
      labs(x = if (narrow) "IRSD decile (1 = most disadvantaged)" else "IRSD decile (ABS SEIFA 2021)",
           y = if (narrow) "Kept at 9 pm" else paste0("Coverage kept at 9 pm (", input$scatter_day, ")"),
           subtitle = if (narrow) "Dashed line: keeps all 8 am coverage" else
             "Dashed line = 100%: the area keeps all its 8 am coverage",
           caption = if (narrow) "Black line: decile median. Dot size: residents." else
             "Black line: median of each decile. Dot size: residents.") +
      theme_story(if (narrow) 12 else 14) +
      theme(plot.subtitle = element_text(size = if (narrow) 10 else 11),
            plot.margin = if (narrow) margin(4, 8, 4, 4) else margin(10, 20, 10, 10))
  }, res = 96, alt = "Scatter plot: share of 8 am weekday coverage each area keeps at 9 pm, by IRSD disadvantage decile, with a line through each decile median.")

  output$scatter_tooltip <- renderUI({
    h <- input$scatter_hover
    pt <- if (!is.null(h)) nearPoints(scatter_df(), h, xvar = "x", yvar = "retention",
                                      threshold = 12, maxpoints = 1) else NULL
    if (is.null(pt) || nrow(pt) == 0) return(tags$p(class = "tooltip-line muted", "Hover over a dot to see the area."))
    tags$p(class = "tooltip-line", tags$strong(pt$SA2_NAME21),
           paste0(" (IRSD decile ", pt$irsd_decile, "): keeps ", fmt_pct(pt$retention),
                  " of its 8 am coverage at 9 pm; ", fmt_pct(pt$base_share), " covered at 8 am."))
  })

  observeEvent(input$go_explore, nav_select("tabs", "explore"))

  area_msg <- reactiveVal(NULL)
  selected_area <- reactiveVal(DEFAULT_AREA)
  modes_sel <- reactiveVal(MODES)

  observeEvent(input$modes, {
    m <- input$modes
    if (length(m) == 0) {
      showNotification("Select at least one mode.", type = "warning", duration = 3)
      updateCheckboxGroupInput(session, "modes", selected = modes_sel())
    } else {
      modes_sel(MODES[MODES %in% m])
    }
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  mode_key   <- reactive(mode_key_of(modes_sel()))
  all_modes  <- reactive(mode_key() == ALL_KEY)
  modes_text <- reactive(if (all_modes()) "All modes" else and_list(modes_sel()))
  area_table <- reactive(mode_tables[[as.character(mode_key())]])
  sydney_med <- reactive(median_by_key %>% filter(mode_key == mode_key()))

  observeEvent(input$area, {
    v <- input$area
    if (!is.null(v) && v %in% areas$SA2_CODE21) {
      area_msg(NULL)
      selected_area(v)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$area_query, {
    q <- trimws(input$area_query)
    if (!nzchar(q) || matches_query(q)) {
      area_msg(NULL)
    } else {
      d <- drop(adist(tolower(q), area_names_lower, partial = TRUE))
      ok <- d <= max(1, round(0.25 * nchar(q)))
      near <- areas$SA2_NAME21[ok][order(d[ok], areas$SA2_NAME21[ok])]
      area_msg(paste0("No match for \u201c", q, "\u201d.",
                      if (length(near) > 0) paste0(" Did you mean: ", paste(head(near, 3), collapse = "; "), "?") else
                        " Try a suburb name such as Parramatta or Penrith."))
    }
  })

  compare_msg <- reactiveVal(NULL)
  observeEvent(input$compare_query, {
    q <- trimws(input$compare_query)
    compare_msg(if (!nzchar(q) || matches_query(q)) NULL else
                  paste0("No match for \u201c", q, "\u201d in Compare with."))
  })
  observeEvent(input$compare, compare_msg(NULL), ignoreNULL = FALSE, ignoreInit = TRUE)

  output$compare_message <- renderUI({
    m <- compare_msg()
    if (is.null(m)) return(NULL)
    tags$div(class = "area-message", role = "status", m)
  })

  output$area_message <- renderUI({
    m <- area_msg()
    if (is.null(m)) return(NULL)
    tags$div(class = "area-message", role = "status", m)
  })

  observeEvent(input$map_shape_click, {
    id <- input$map_shape_click$id
    if (!is.null(id) && id %in% areas$SA2_CODE21) {
      area_msg(NULL)
      updateSelectizeInput(session, "area", selected = id)
    }
  })

  observeEvent(input$clock_click, {
    h <- round(input$clock_click$x)
    if (!is.null(h) && h >= 5 && h <= 23) updateSliderInput(session, "hour", value = h)
  })

  compare_areas <- reactive({
    v <- input$compare
    unique(v[v %in% areas$SA2_CODE21 & v != selected_area()])
  })

  output$hour_label <- renderText({
    paste0("Showing ", input$day, ", ", fmt_hour(input$hour), " to ", fmt_hour(input$hour + 1),
           if (all_modes()) "" else paste0(" (", modes_text(), " only)"))
  })
  output$map_title <- renderText({
    when <- paste0(input$day, ", ", fmt_hour(input$hour), if (all_modes()) "" else paste0(" (", modes_text(), ")"))
    if (identical(input$map_layer, "seifa")) {
      paste0("Disadvantage by area (IRSD decile), with stops for ", when)
    } else {
      paste0("Residents near a frequent stop: ", when)
    }
  })

  output$map <- renderLeaflet({
    leaflet(options = leafletOptions(preferCanvas = TRUE, minZoom = 8)) %>%
      add_basemap() %>%
      setView(lng = 151.0, lat = -33.84, zoom = 10) %>%
      addMapPane("areas_pane",   zIndex = 410) %>%
      addMapPane("outline_pane", zIndex = 420) %>%
      addMapPane("stops_pane",   zIndex = 430) %>%
      addLegend("bottomright", colors = BIN_COLS, labels = BIN_LABELS, opacity = 0.9,
                title = "Residents near<br>a frequent stop", layerId = "area_legend") %>%
      addControl(html = paste0('<div class="stop-legend"><span class="dot freq"></span>frequent stop',
                               '<br><span class="dot notfreq"></span>other stop</div>'),
                 position = "topright")
  })

  map_ready <- reactiveVal(FALSE)
  observeEvent(input$map_zoom, map_ready(TRUE), once = TRUE)

  map_shares <- reactive({
    sa2_map %>%
      left_join(area_table() %>% filter(day_type == input$day, hour == input$hour) %>%
                  select(SA2_CODE21, access_share), by = "SA2_CODE21")
  })

  observe({
    req(map_ready())
    d <- map_shares()
    seifa <- identical(input$map_layer, "seifa")
    fill <- if (seifa) pal_seifa(seifa_group(d$irsd_decile)) else pal_share(d$access_share)
    lab <- paste0(d$SA2_NAME21, ": ", fmt_pct(d$access_share), " near a frequent stop \u00b7 IRSD decile ",
                  ifelse(is.na(d$irsd_decile), "n/a", d$irsd_decile))
    leafletProxy("map") %>%
      clearGroup("areas") %>%
      addPolygons(data = d, group = "areas", layerId = ~SA2_CODE21,
                  fillColor = fill, fillOpacity = if (seifa) 0.8 else 0.75,
                  color = "#ffffff", weight = 0.6,
                  options = pathOptions(pane = "areas_pane"),
                  label = lab,
                  highlightOptions = highlightOptions(weight = 2, color = "#111827"))
  })

  observeEvent(list(input$map_layer, map_ready()), {
    req(map_ready())
    p <- leafletProxy("map") %>% removeControl("area_legend")
    if (identical(input$map_layer, "seifa")) {
      addLegend(p, "bottomright", colors = c(SEIFA_COLS, "#9ca3af"), labels = c(SEIFA_GROUPS, "No score"),
                opacity = 0.9, title = "IRSD decile<br>(ABS SEIFA 2021)", layerId = "area_legend")
    } else {
      addLegend(p, "bottomright", colors = BIN_COLS, labels = BIN_LABELS, opacity = 0.9,
                title = "Residents near<br>a frequent stop", layerId = "area_legend")
    }
  })

  area_stop_ids <- reactive({
    ids <- stop_groups$stop_id[stop_groups$mode_group %in% modes_sel()]
    stops_gs %>% filter(SA2_CODE21 == selected_area(), stop_id %in% ids)
  })

  area_stops <- reactive({
    dep <- stop_mode_hourly %>%
      filter(SA2_CODE21 == selected_area(), day_type == input$day, hour == input$hour,
             mode_group %in% modes_sel()) %>%
      group_by(stop_id) %>%
      summarise(departures = sum(departures), .groups = "drop")
    area_stop_ids() %>%
      left_join(dep, by = "stop_id") %>%
      mutate(departures = coalesce(as.integer(departures), 0L), frequent = departures >= 4) %>%
      arrange(desc(departures), stop_name)
  })

  observe({
    req(map_ready())
    sel <- sa2_map %>% filter(SA2_CODE21 == selected_area())
    cmp_ids <- compare_areas()
    s <- area_stops()
    p <- leafletProxy("map") %>% clearGroup("selected") %>% clearGroup("stops")
    for (k in seq_along(cmp_ids)) {
      p <- p %>% addPolylines(data = st_cast(sa2_map %>% filter(SA2_CODE21 == cmp_ids[k]), "MULTILINESTRING"),
                              group = "selected", color = COMPARE_COLS[k], weight = 3, dashArray = "6 4",
                              options = pathOptions(pane = "outline_pane"),
                              label = paste("Compare:", area_name[cmp_ids[k]]))
    }
    p <- p %>% addPolylines(data = st_cast(sel, "MULTILINESTRING"), group = "selected",
                            color = "#111827", weight = 4, label = area_name[selected_area()],
                            options = pathOptions(pane = "outline_pane"))
    if (nrow(s) > 0) {
      p <- p %>% addCircleMarkers(data = s, lng = ~stop_lon, lat = ~stop_lat, group = "stops",
                                  radius = ~ifelse(frequent, 6, 4),
                                  color = "#111827", weight = 1.5,
                                  fillColor = ~ifelse(frequent, "#111827", "#ffffff"), fillOpacity = 1,
                                  options = pathOptions(pane = "stops_pane"),
                                  label = ~paste0(stop_name, " (", mode_label, "): ", departures,
                                                  " departure", ifelse(departures == 1, "", "s"), " this hour"))
    }
    p
  })

  observeEvent(list(selected_area(), map_ready()), {
    req(map_ready())
    bb <- st_bbox(sa2_map %>% filter(SA2_CODE21 == selected_area()))
    leafletProxy("map") %>% fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]],
                                      options = list(padding = c(30, 30), maxZoom = 15))
  })

  area_hourly <- reactive({
    area_table() %>% filter(SA2_CODE21 == selected_area())
  })

  output$headline <- renderUI({
    nm  <- area_name[selected_area()]
    d   <- area_hourly() %>% filter(day_type == input$day)
    now <- d$access_share[d$hour == input$hour]
    med <- sydney_med()
    med <- med$access_share[med$day_type == input$day & med$hour == input$hour]
    maj <- d$hour[d$access_share >= 0.5]
    day_pl <- c(Weekday = "weekdays", Saturday = "Saturdays", Sunday = "Sundays")[[input$day]]
    msg <- if (length(maj) == 0) {
      paste0("Fewer than half of residents live near a frequent stop at any hour on ", day_pl, ".")
    } else if (max(maj) == 23) {
      paste0("Most residents keep frequent service until midnight on ", day_pl, ".")
    } else {
      paste0("Frequent service for most residents ends at ", fmt_hour(max(maj) + 1), " on ", day_pl, ".")
    }
    all_now <- area_table() %>% filter(day_type == input$day, hour == input$hour) %>% pull(access_share)
    higher <- if (length(now) == 1 && !is.na(now)) mean(all_now < now) else 0
    rank_txt <- if (higher >= 0.005) paste0("; higher than ", fmt_pct(higher), " of areas") else ""
    ends <- vapply(DAY_TYPES, function(dt) {
      h <- area_hourly()$hour[area_hourly()$day_type == dt & area_hourly()$access_share >= 0.5]
      if (length(h) == 0) "never a majority" else if (max(h) == 23) "midnight" else fmt_hour(max(h) + 1)
    }, character(1))
    dec <- decile_of[[selected_area()]]
    tagList(
      tags$div(class = "headline-area", nm),
      tags$div(class = "headline-text", msg),
      tags$div(class = "headline-sub",
               paste0("At ", fmt_hour(input$hour), ": "), tags$strong(fmt_pct(now)),
               paste0(" of residents near a frequent stop (Sydney median ", fmt_pct(med), rank_txt, ").")),
      tags$div(class = "headline-meta",
               paste0("Most residents covered until: weekdays ", ends[["Weekday"]], " \u00b7 Saturdays ",
                      ends[["Saturday"]], " \u00b7 Sundays ", ends[["Sunday"]])),
      tags$div(class = "headline-meta",
               if (is.na(dec)) "No SEIFA disadvantage score for this area." else
                 paste0("Disadvantage: IRSD decile ", dec, " of 10 (1 = most disadvantaged).")),
      if (!all_modes()) tags$div(class = "headline-modes", paste0("Counting ", modes_text(), " only."))
    )
  })

  clock_data <- reactive({
    rows <- list(
      area_hourly() %>% filter(day_type == input$day) %>%
        transmute(row = paste0(area_name[selected_area()], " (this area)"), hour, access_share),
      sydney_med() %>% filter(day_type == input$day) %>%
        transmute(row = "Sydney median", hour, access_share)
    )
    for (cmp in compare_areas()) {
      rows[[length(rows) + 1]] <- area_table() %>% filter(SA2_CODE21 == cmp, day_type == input$day) %>%
        transmute(row = paste0(area_name[cmp], " (compare)"), hour, access_share)
    }
    out <- bind_rows(rows)
    out$row <- factor(out$row, levels = unique(out$row))
    out$bin <- share_bin(out$access_share)
    out
  })

  output$clock_plot <- renderPlot({
    d <- clock_data()
    ggplot(d, aes(hour, 1, fill = bin)) +
      geom_tile(colour = "#ffffff", linewidth = 1, height = 0.9) +
      annotate("rect", xmin = input$hour - 0.5, xmax = input$hour + 0.5,
               ymin = 0.5, ymax = 1.5, fill = NA, colour = "#111827", linewidth = 1) +
      facet_wrap(~row, ncol = 1) +
      scale_fill_manual(values = setNames(BIN_COLS, BIN_LABELS), drop = FALSE, guide = "none") +
      scale_x_continuous(breaks = c(5, 9, 12, 15, 18, 21), labels = fmt_hour(c(5, 9, 12, 15, 18, 21)),
                         expand = c(0.01, 0)) +
      scale_y_continuous(NULL, breaks = NULL) +
      labs(x = NULL) +
      theme_minimal(base_size = 13) +
      theme(panel.grid = element_blank(),
            strip.text = element_text(hjust = 0, face = "bold", size = 11, colour = "#111827"),
            panel.spacing = unit(4, "pt"))
  }, res = 96, height = function() 70 + 52 * (2 + length(compare_areas())),
  alt = "Service clock: hourly share of residents near a frequent stop for the selected area, the Sydney median and any comparison areas.")

  output$clock_tooltip <- renderUI({
    h <- input$clock_hover
    if (is.null(h)) return(tags$p(class = "tooltip-line muted", "Hover over a cell for the exact value."))
    d <- clock_data()
    hr <- round(h$x)
    lvl <- h$panelvar1
    if (is.null(lvl)) return(tags$p(class = "tooltip-line muted", "Hover over a cell for the exact value."))
    pt <- d %>% filter(hour == hr, as.character(row) == lvl)
    if (nrow(pt) == 0) return(tags$p(class = "tooltip-line muted", "Hover over a cell for the exact value."))
    tags$p(class = "tooltip-line", tags$strong(paste0(as.character(pt$row), ", ", fmt_hour(hr), ": ")),
           paste0(fmt_pct(pt$access_share, 1), " of residents near a frequent stop"))
  })

  output$table_title <- renderText({
    paste0("Stops in ", area_name[selected_area()], ": ", input$day, ", ", fmt_hour(input$hour))
  })

  output$stop_table <- renderDT({
    s <- area_stops()
    validate(need(nrow(s) > 0,
                  if (all_modes()) "No stops in this area."
                  else if (length(modes_sel()) == 1) paste0("No ", tolower(modes_sel()), " stops in this area.")
                  else "No stops for the selected modes in this area."))
    datatable(s %>% transmute(Stop = stop_name, Mode = mode_label, Departures = departures,
                              Frequent = if_else(frequent, "Yes", "No")),
              rownames = FALSE, selection = "none",
              options = list(pageLength = 6, dom = "tip", pagingType = "simple", order = list(list(2, "desc")),
                             autoWidth = FALSE,
                             language = list(emptyTable = "No stops", infoEmpty = "No stops",
                                             info = "Showing _START_ to _END_ of _TOTAL_ stops",
                                             infoFiltered = ""),
                             drawCallback = JS("function() { var info = this.api().page.info();",
                                               "$(this.api().table().container())",
                                               "  .find('.dataTables_paginate, .dt-paging')",
                                               "  .toggle(info.pages > 1); }")))
  })

  output$download_hourly <- downloadHandler(
    filename = function() paste0("after-the-peak_", file_part(area_name[selected_area()]), "_hourly.csv"),
    content = function(file) {
      ids <- c(selected_area(), compare_areas())
      tab <- area_table()
      out <- bind_rows(
        tab %>% filter(SA2_CODE21 %in% ids) %>% mutate(area = unname(area_name[SA2_CODE21])),
        sydney_med() %>% mutate(area = "Sydney median (across areas)")
      ) %>%
        group_by(area) %>%
        mutate(base = access_share[day_type == "Weekday" & hour == 8][1]) %>%
        ungroup() %>%
        mutate(area = factor(area, levels = c(unname(area_name[ids]), "Sydney median (across areas)")),
               day_type = factor(day_type, levels = DAY_TYPES)) %>%
        arrange(area, day_type, hour) %>%
        transmute(area, modes_counted = modes_text(), day_type,
                  hour = sprintf("%02d:00", hour),
                  pct_residents_near_frequent_stop = round(100 * access_share, 1),
                  pct_of_weekday_8am_kept = ifelse(base > 0, round(100 * access_share / base, 1), NA_real_))
      write.csv(out, file, row.names = FALSE, na = "")
    }
  )

  output$download_stops <- downloadHandler(
    filename = function() paste0("after-the-peak_", file_part(area_name[selected_area()]), "_stops_",
                                 tolower(input$day), ".csv"),
    content = function(file) {
      s <- area_stop_ids()
      dep <- stop_mode_hourly %>%
        filter(SA2_CODE21 == selected_area(), day_type == input$day, mode_group %in% modes_sel()) %>%
        group_by(stop_id, hour) %>%
        summarise(departures = sum(departures), .groups = "drop") %>%
        filter(stop_id %in% s$stop_id)
      m <- matrix(0L, nrow = nrow(s), ncol = length(HOURS), dimnames = list(NULL, sprintf("%02d:00", HOURS)))
      if (nrow(dep) > 0) m[cbind(match(dep$stop_id, s$stop_id), dep$hour - min(HOURS) + 1L)] <- dep$departures
      out <- data.frame(stop = s$stop_name, stop_id = s$stop_id, mode = s$mode_label,
                        day_type = rep(input$day, nrow(s)), modes_counted = rep(modes_text(), nrow(s)),
                        hours_frequent = rowSums(m >= 4L), m, check.names = FALSE)
      out <- out[order(-out$hours_frequent, out$stop), , drop = FALSE]
      write.csv(out, file, row.names = FALSE)
    }
  )
}

shinyApp(ui, server)
