# Transit Access to Care

An R pipeline that measures how patients can reach care sites by public transit.

It builds a multi-agency transit network from OpenStreetMap and GTFS feeds, routes every origin to every care site for each appointment hour, and summarizes access by trip, by patient and by site. Routing is **arrival-framed**: for each appointment time it finds the latest departure that still arrives on time.

All routing runs on your own machine with [r5r](https://ipeagit.github.io/r5r/). No address or coordinate is sent to an outside service.

> **The data in this repository are synthetic.** data/origins/origins.csv holds 5,000 synthetic origins, not patients. They were drawn from a synthetic pediatric population built only from public sources. Points were placed at random along local and secondary roads within census tracts. The number in each tract reflects its child population, Medicaid coverage and child poverty (American Community Survey and Census small-area estimates), scaled to the hospital's published admissions by county, or to a modeled share where none is published. Each point's age band, payer, race, ethnicity and household language were drawn from tract-level distributions; pedsnet_weight matches the sample to PEDSnet's published demographic mix. No patient record was used. The generating script is not part of this repository.

## Two ways to use it

| Use | Scripts | Input |
|---|---|---|
| **Access study.** Route a fixed set of origins to every site across a grid of appointment hours and walking scenarios. | `01` → `03` → `04` → `05` | A CSV of origins with an ID, latitude and longitude |
| **Encounter routing.** Add transit travel time to a patient-encounter extract, one row per encounter, each with its own appointment time and site. | `01`, then `route_encounters.R` | An encounter extract with coordinates, an appointment time and a facility |

## What you need

- **R** (developed with 4.6.1) and **Java 21 (JDK)**, which r5r requires.
- **R packages:**

  ```r
  install.packages(c("here", "r5r", "rJava", "jsonlite", "dplyr", "tidyr", "tibble", "readr", "zip",
                     "sf", "ggplot2", "kableExtra", "tigris", "ggspatial", "nhdplusTools"))
  ```

  The last six are used only for the figures and the encounter tool.
- **[osmium-tool](https://osmcode.org/osmium-tool/)** on your PATH, only if you merge several street extracts or clip them to a bounding box.
- **Memory.** The Java heap is set in `R/00_config.R` (`JAVA_HEAP`, 20 GB by default). Set it below your machine's RAM; smaller regions need less.

You supply four things:

1. **Street network.** One or more OpenStreetMap `.pbf` extracts that cover every origin and every site, from [Geofabrik](https://download.geofabrik.de/) or similar. Put them in `data/osm/`.
2. **Transit feeds.** The direct `.zip` URL of the GTFS feed of every agency a patient might use. [Mobility Database](https://mobilitydatabase.org/) and [Transitland](https://www.transit.land/) list them.
3. **Origins.** A CSV with an ID, a latitude and a longitude column. Rows without coordinates are dropped.
4. **Care sites.** An ID, a name and coordinates for each.

## Set up

Everything is configured in `R/00_config.R`.

| Setting | What it is |
|---|---|
| `DATE` | The analysis date. It must fall inside every feed's service range. |
| `ARRIVALS` | Appointment hours to test (default 9:00 to 16:00). |
| `CLIP_PBF` | Bounding box used to clip the street extracts. `NULL` skips clipping. |
| `cfg$facilities` | Care sites: `site_id`, `site_name`, `lon`, `lat`. |
| `cfg$gtfs$feeds` | Named vector of feed URLs. Each name becomes that agency's prefix. |
| `cfg$origins` | The origins file and its ID, latitude and longitude column names. |
| `cfg$scenarios` | Walking speed and maximum walk per leg. One scenario is marked primary. |
| `cfg$routing` | Maximum trip duration (90 minutes), maximum rides (3), threads, batch size, resume. |
| `cfg$run_id` | Names the output folder, `outputs/<run_id>/`. |

The defaults describe a pediatric population (walking speed 3.6 km/h, at most 15 minutes per walking leg). Review them for your own.

## Run

Open `mass-transit-routing.Rproj`, or start R in the repository root, and run the scripts in order:

```r
source("R/01_network.R")          # build and check the network
source("R/03_route.R")            # route
source("R/04_aggregate.R")        # build the tables
source("R/05_figures_tables.R")   # tables, figure and maps
```

**`01_network.R`** clips and merges the street extracts, downloads each feed (unpacking feeds that ship as nested zips), and prefixes route IDs with the agency name so a trip's agencies can be counted. It then checks that every feed has service on the analysis date, reports the window of dates all feeds share, builds the network, and writes `data/network/network_manifest.json`. It stops if a feed has no service that day. The first build takes a few minutes; later runs reuse it.

**`03_route.R`** makes two passes and writes one file per routing call to `outputs/<run_id>/route/`:

- *Population pass:* all origins, at the top of each hour, for every scenario, with each trip broken into access, wait, ride, transfer and egress time.
- *Temporal pass:* a seeded sample of 1,000 origins, every 2 minutes within each hour, for the primary scenario. This measures how much the answer moves within and between hours.

It also computes a free-flow drive time from every origin to every site, for comparison. The run can be stopped and restarted: finished calls are skipped.

**`04_aggregate.R`** builds the analysis tables. It does no routing, so thresholds and definitions can change without re-routing.

**`05_figures_tables.R`** writes the summary tables, the within-day range figure and the maps to `outputs/<run_id>/manuscript/`.

There is no `02`: origins are supplied as a file.

## Outputs

Written to `outputs/<run_id>/tables/`:

| Table | One row per | Holds |
|---|---|---|
| `od_hour` | origin × site × arrival hour × scenario | Latest departure, total time and its parts, routes, rides, transfers, agencies, reachable or not, travel-time band |
| `od_pair` | origin × site × scenario | Share of hours reachable, median time, whether the band changes across the day |
| `origin_level` | origin × scenario | Sites reachable; the transit-fastest site; the nearest site by straight line and by car; whether they differ, and the minutes lost by going to the nearest |
| `site_level` | site × scenario | Origins that can reach it, median time and its parts, origins for whom it is the fastest site |
| `od_instant`, `od_instant_hour` | origin × site × arrival instant; origin × site × hour | The temporal pass: travel time at each instant, and its percentiles and spread within the hour |

Every table carries the analysis date and the service window.

## Routing a patient-encounter extract

`R/route_encounters.R` returns your extract with transit travel time appended. It uses the network `01_network.R` built and never downloads or rebuilds anything. Set these in its `CONFIG` block:

- `IN_PATH`, `OUT_PATH`
- the names of your latitude, longitude, appointment date-time, facility and ID columns
- `FACILITY_PATTERNS`: text patterns that map your facility field to a `site_id`
- `ROUND_MINUTES` (default 15): appointment times are rounded down to this grid, so encounters in the same slot share one routing call

Each encounter is mapped to the same weekday inside the service window, keeping its time of day. A result therefore means "a typical Tuesday at 14:20", not that calendar date.

Added columns include the site, the latest departure, transit minutes and their parts, the share of the trip spent off a vehicle, rides and transfers, agencies used, straight-line distance, free-flow drive time, and `route_status`:

| `route_status` | Meaning |
|---|---|
| `ok`, `ok_walk_only` | Routed; the second used no vehicle |
| `unreachable` | No trip within the maximum duration and walking limits |
| `bad_coordinates`, `unparsed_datetime`, `no_facility_match`, `unmappable_date` | The row could not be routed, and why |

Route shapes for chosen encounters can be written to a GeoPackage; this is optional and slow.

## Privacy

- Routing runs in-process against a network on your machine. No origin, address or encounter leaves it.
- The pipeline contacts the internet only for public data: the transit feeds (`01`), and county boundaries and water areas for map backgrounds (`05`). Those requests name counties, never origins.
- **The encounter tool's output contains patient coordinates.** Its default paths are inside the repository. Point `IN_PATH` and `OUT_PATH` somewhere outside the repository and outside any synced folder before you run it.
- Do not commit patient data. The only origins that belong in `data/origins/` are synthetic.

## Reading the results

- Times are **scheduled** service: no delays, bunching or crowding.
- **Unreachable** means no trip exists within the maximum trip duration and walking limits. It is a result, not missing data.
- Results are valid for the **service window** stamped on every table. Schedules change several times a year.
- The drive-time comparison is free-flow; congestion is not modeled.
- If a feed uses `frequencies.txt`, routing involves random draws and a run is not exactly repeatable. `01` warns when this applies.

## Reproducibility

`network_manifest.json` records the R and r5r versions, the Java heap, the git commit, each street extract, and each feed's version, download time and service range. Outputs are kept by `run_id`, and `run_telemetry.rds` logs the time and size of every routing call.

Developed with R 4.6.1, r5r 2.4.0 and Java 21 on Windows. On Windows, `01` downloads feeds through the system certificate store so that it works behind institutional network inspection.

## Repository layout

```
R/
  00_config.R            all settings
  01_network.R           build and check the network
  03_route.R             route the origin set
  04_aggregate.R         build the tables
  05_figures_tables.R    tables, figure and maps
  route_encounters.R     route an encounter extract
data/
  origins/origins.csv    synthetic origins
  network/               network manifest and feed validation report
  osm/                   your street extracts (not tracked)
outputs/<run_id>/        tables and figures
```

Street extracts, downloaded feeds, the built network and the per-call routing files are not tracked.

## Citation

Kampfschulte A. *Transit Access to Care: open-source public transit routing for access-to-care analysis* [software]. Version 1.0.0. Zenodo; 2026. **10.5281/zenodo.24739871**

## License

Code: **MIT**. See `LICENSE`.

Street data are © OpenStreetMap contributors, under the Open Database License. Transit feeds are subject to each agency's terms. Neither is redistributed here.

