# After the Peak: Who Loses Frequent Public Transport When Sydney Goes Home?

DATA5002 Data Visualisation, Assignment 2 (2026 T3, UNSW Sydney)

Team: Tirth Jayant Bharucha (z5735644), Sahil Vilas Maddi (z5732624), Pranit Vijay Kolekar (z5732652), Jiaqi Su (z5423381)

**Live app:** https://data5002-afterpeak.shinyapps.io/after-the-peak/

A two-tab R Shiny app. **The Story** is a four-chapter narrative showing how access to frequent public transport in Greater Sydney shrinks after the morning peak, and which areas lose it most. **Explore My Area** is a dashboard where users check any area by hour, day type and transport mode.

---

## 1. How to access and use the final product

### Option A: open it online (recommended)

Open **https://data5002-afterpeak.shinyapps.io/after-the-peak/** in any browser, on a computer or phone. Nothing to install. The app is on a free shinyapps.io plan, so the first load can take a little longer while it starts.

### Option B: run it on your own computer

Everything the app needs, including its data, is in this ZIP. You do not need to run the data pipeline first.

1. Unzip the ZIP and double-click **`after-the-peak.Rproj`** to open it in RStudio. All file paths are relative to this project folder.
2. Install the app's packages once, in the RStudio Console:
   ```r
   install.packages(c("shiny", "bslib", "leaflet", "ggplot2", "dplyr", "sf", "DT"))
   ```
   On a Mac, if `sf` fails to install, use `install.packages("sf", type = "binary")`.
3. Start the app:
   ```r
   shiny::runApp("app")
   ```
4. An internet connection is needed for the grey background map (OpenStreetMap tiles). Everything else works offline.

### Using the app

**The Story** (read top to bottom)
1. *8 am on a weekday*: a map of the share of residents near a frequent stop in each area. Hover over an area for its name and value.
2. *The fade*: hourly coverage for a weekday, Saturday and Sunday. Hover over a point for the exact value.
3. *Who loses most?*: each area's share of its morning coverage kept at 9 pm, by disadvantage decile. Switch between Weekday, Saturday and Sunday, and hover over a dot to name the area.
4. *What it means*: a 10 pm Sunday trip home, key numbers, takeaways and caveats. The button at the end opens the dashboard.

**Explore My Area**
- **Search area**: click the box and type a suburb name. A misspelt name shows suggestions. Clicking an area on the map also selects it.
- **Day type**: Weekday, Saturday or Sunday.
- **Mode**: tick or untick Train, Metro, Light rail, Bus and Ferry. The map colours, headline, service clock, stop list and downloads are all recalculated for the ticked modes. At least one mode stays ticked.
- **Compare with**: up to two other areas, shown as dashed outlines on the map and as extra rows in the service clock. Remove one with its x button.
- **Colour areas by**: residents' access to frequent stops, or disadvantage (ABS SEIFA 2021 IRSD decile).
- **Hour of day**: drag the slider, use the arrow keys, or press the play button to step through the hours automatically.
- **Headline**: when frequent service ends for most residents on each day type, how the area compares with all other areas at the selected hour, and its disadvantage decile.
- **Service clock**: hourly share for the area, the Sydney median and any comparison areas. Hover over a cell for the exact value, or click it to jump to that hour.
- **Stop table**: stops in the area with their departures in the selected hour. Sort by clicking a column heading.
- **Downloads**: *Download hourly data (CSV)* gives the hourly shares for the area, comparison areas and Sydney median. *Download stop list (CSV)* gives each stop's departures in every hour of the selected day.
- **Method notes** and **Data sources and credits** sit at the bottom of the page.

---

## 2. What is in this ZIP

```
after-the-peak/
|-- README.md                 this file
|-- after-the-peak.Rproj      RStudio project; open this first so relative paths work
|-- run_all.R                 runs the whole data pipeline (R/00 to R/04) in order
|-- deploy.R                  publishes app/ to shinyapps.io (needs the team's account; not needed to run the app)
|-- app/                      THE FINAL PRODUCT: the Shiny app
|   |-- app.R                 user interface and server logic for both tabs
|   |-- www/styles.css        colours, fonts and layout
|   `-- data/                 the 8 .rds data files the app reads (copied from data/processed)
|-- R/                        the data pipeline that builds the app's data
|   |-- 00_setup.R            packages, settings (thresholds, dates, map projection) and helper functions
|   |-- 01_gtfs_frequency.R   reads the timetable, chooses the three dates, counts departures per stop, hour and mode
|   |-- 02_abs_inputs.R       reads ABS boundaries, 2021 Census population and SEIFA 2021 disadvantage scores
|   |-- 03_access.R           works out which residents live near a frequent stop each hour, for every mode combination
|   |-- 04_summary.R          writes data/processed/pipeline_summary.txt with key results and checks
|   `-- 05_prepare_app.R      copies the processed data into app/data
|-- data/
|   |-- processed/            pipeline outputs: the app's data plus pipeline_summary.txt (see section 5)
|   `-- raw/                  input data; the three largest files are not included (see section 3)
`-- screenshots/              images of what the app should look like (see section 6)
```

---

## 3. Rebuilding everything from the original data

You only need this to reproduce the data from scratch. The processed data is already included.

### Input data

| File (put in `data/raw/`) | Size | In this ZIP? | Source |
|---|---|---|---|
| `full_greater_sydney_gtfs.zip`: Timetables Complete GTFS, downloaded 31 Oct 2026 | 298 MB | No, too large | Transport for NSW Open Data Hub (free account and API key): https://data.nsw.gov.au/data/dataset/public-transport-timetables-complete-gtfs |
| `SA1_2021_AUST_SHP_GDA2020.zip`: SA1 boundaries 2021 | 96 MB | No, too large | ABS, ASGS Edition 3 > Digital boundary files > SA1 2021, Shapefile, GDA2020 (abs.gov.au) |
| `SA2_2021_AUST_SHP_GDA2020.zip`: SA2 boundaries 2021 | 49 MB | No, too large | ABS, same page > SA2 2021, Shapefile, GDA2020 |
| `2021Census_G01_NSW_SA1.csv`: 2021 Census population by SA1 | 6 MB | **Yes** | ABS 2021 Census DataPacks > General Community Profile, SA1, NSW, short header |
| `Statistical Area Level 2, Indexes, SEIFA 2021.xlsx`: SEIFA 2021 by SA2 | 1 MB | **Yes** | ABS, Socio-Economic Indexes for Areas (SEIFA) 2021 > Data downloads |

**Important about the timetable file.** Transport for NSW publishes only the current timetable, and our analysis uses dates in November 2026 (Wed 25, Sat 21 and Sun 22). A timetable downloaded later will not cover those dates, so the exact results need our 31 October 2026 copy. The team can share it, and the two boundary files, on request.

### Steps

1. Put the three large files above into `data/raw/` without unzipping or renaming them.
2. Install the pipeline packages once:
   ```r
   install.packages(c("tidytransit", "sf", "dplyr", "tidyr", "readr", "readxl", "hms"))
   ```
   The pipeline also uses `Matrix`, which comes with R.
3. With `after-the-peak.Rproj` open, run:
   ```r
   source("run_all.R")              # about 10 to 20 minutes; prints [1/4] to [4/4], then "All done"
   source("R/05_prepare_app.R")     # copies the new data into app/data
   shiny::runApp("app")
   ```
4. The pipeline stops with a plain-language message if a file is missing, a check fails or a package is not installed. Working files are written to `data/interim/` and can be deleted afterwards.

---

## 4. Method in brief

- **Dates:** one weekday (Tue-Thu), one Saturday and one Sunday in November 2026, choosing the dates with the fewest rail replacement buses (least trackwork). Every candidate date had at least a few; we used Wed 25 (8 replacement trips), Sat 21 (18) and Sun 22 November (8).
- **Excluded:** school buses (GTFS route type 712) and rail replacement buses (714).
- **Departures:** every scheduled stop time between 5:00 and 23:59, except a trip's last stop and drop-off-only stops (`pickup_type = 1`), counted per stop, clock hour and mode. Coaches count as Bus.
- **Frequent stop:** at least 4 departures in the hour (every 15 minutes or better on average).
- **Access:** a resident has access if their SA1's representative point is within 800 m (straight line) of a frequent train or metro stop, or 400 m of any other frequent stop. These thresholds follow the Outer Urban Public Transport Maps for Greater Sydney (Infrastructure Australia and Transport for NSW, 2018).
- **Area share:** population-weighted share of each SA2's residents with access (2021 Census). Greater Sydney has 372 populated SA2 areas and 5.23 million residents.
- **Retention:** share at a given day and hour divided by share at 8 am on a weekday. Chapter 3 leaves out areas where under 10% of residents are covered at 8 am, because the ratio is unstable there.
- **Mode filter:** the access calculation is repeated for all 31 combinations of the five modes. With all modes ticked, the results are identical to the main results; the pipeline checks this.
- **Limitations:** planned timetables only (no delays or cancellations); straight-line rather than street-network distances; 2021 population; one date per day type.

---

## 5. Processed data files (`data/processed/`)

| File | One row per | Main columns |
|---|---|---|
| `sydney_hourly.rds` | day type x hour, all of Greater Sydney | `day_type`, `hour` (5-23), `access_share` (0-1), `pop` |
| `sa2_hourly.rds` | area x day type x hour | `SA2_CODE21`, `SA2_NAME21`, `day_type`, `hour`, `pop`, `access_share`, `retention` |
| `sa2_summary.rds` | area | `base_share` (weekday 8 am), `retention_9pm_*`, `last_majority_hour_*`, `irsd_score`, `irsd_decile` |
| `sa2_map.rds` | area (map polygons, WGS84) | `SA2_CODE21`, `SA2_NAME21`, `pop`, `base_share`, `irsd_decile`, `geometry` |
| `stops.rds` | stop with service | `stop_id`, `stop_name`, `stop_lat`, `stop_lon`, `main_mode`, `modes`, `SA2_CODE21` |
| `stop_hourly.rds` | stop x day type x hour | `stop_id`, `day_type`, `hour`, `departures`, `frequent` |
| `stop_mode_hourly.rds` | stop x day type x hour x mode | `stop_id`, `day_type`, `hour`, `mode_group`, `departures` |
| `sa2_mode_hourly.rds` | mode combination x area x day type x hour | `mode_key` (Train 1 + Metro 2 + Light rail 4 + Bus 8 + Ferry 16; 31 = all), `SA2_CODE21`, `day_type`, `hour`, `access_share` |
| `chosen_dates.rds` | day type | `date`, `replacement_trips`, `preferred` |
| `pipeline_summary.txt` | - | plain-text summary of dates, coverage and checks |

The app reads all of these except `stop_hourly.rds` and `pipeline_summary.txt`, from its own copy in `app/data/`.

---

## 6. Screenshots and post-processing

`screenshots/` shows what the app should look like:

| File | Shows |
|---|---|
| `01_story_chapter1_map.png` | The Story: title and Chapter 1 map (8 am weekday) |
| `02_story_chapter2_fade.png` | Chapter 2: hourly coverage by day type |
| `03_story_chapter3_disadvantage.png` | Chapter 3: share of morning coverage kept at 9 pm, by disadvantage decile |
| `04_story_chapter4.png` | Chapter 4: the 10 pm Sunday trip home, key numbers, takeaways and caveats |
| `05_explore_default.png` | Explore My Area: Chatswood - East, Sunday 9 pm |
| `06_explore_disadvantage_compare.png` | Explore My Area: Mount Druitt - Whalan coloured by disadvantage, compared with Chatswood - East |

The screenshots are unedited captures of the app, taken at double resolution from this exact copy of the code and data. They were taken on a computer without access to the OpenStreetMap tile server, so the faint grey street background that sits behind the coloured areas in the live app does not appear in them. Everything else is as the app shows it.

**No manual post-processing was done.** Every map, chart and table is drawn by R code when the app runs, and no image editing software was used.

---

## 7. Software tested

- R 4.5.3 with shiny 1.14.0, bslib 0.12.0, leaflet 2.2.3, ggplot2 4.0.3, DT 0.34.0, sf 1.1.3 and dplyr 1.2.1
- Also runs on R 4.3.3 with older package versions (shiny 1.8.0, bslib 0.6.1)

## 8. Troubleshooting

| Problem | Fix |
|---|---|
| `The folder app/data is missing` | Run `source("R/05_prepare_app.R")`, or unzip the folder again (app/data is included). |
| `there is no package called ...` | Install the package named in the message with `install.packages()`. |
| No grey street map behind the coloured areas | The computer cannot reach OpenStreetMap (for example, it is offline). The data still displays without the background map. |
| `Cannot find the folder data/raw` (pipeline only) | Open `after-the-peak.Rproj` first so R starts in the project folder. |
| `Could not find the ... in data/raw` (pipeline only) | One of the three large input files is missing (section 3). |

## 9. Credits

- Data: Transport for NSW, Timetables Complete GTFS; Australian Bureau of Statistics, ASGS Edition 3 boundaries (2021), 2021 Census General Community Profile and SEIFA 2021. All CC BY 4.0.
- Base map: (c) OpenStreetMap contributors (Open Database Licence).
- Generative AI use is described in the final report; chat logs are submitted separately.
