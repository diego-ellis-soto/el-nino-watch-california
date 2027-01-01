---
title: El Niño Watch California
emoji: 🌊
colorFrom: blue
colorTo: red
sdk: docker
app_port: 7860
pinned: false
---

# El Niño Watch dashboard: California coast

Prototype for Task 2 of the OPC / California Academy of Sciences agreement (December 2026): dead, displaced and unusual marine life reported on iNaturalist, next to daily sea surface temperature, marine heatwaves, chlorophyll, upwelling, rain, toxic algae samples and beach bacteria tests. By region or local area, in English and Spanish. Every number on the first page is a button that opens the evidence behind it.

Contact: Diego Ellis Soto, dellisso@ucsc.edu

## Public source release

This is the dashboard's research-prototype source code, not a public operational warning service. The observation-level and environmental data caches are deliberately not tracked in this repository. Some contain observer identifiers, notes, and photo metadata, and not all source redistribution terms have been verified. Do not commit or upload those caches, including `data/members.rds`.

Before running, populate `data/` locally with the project's reviewed cache files. The history and update scripts below describe how the inputs are generated. In particular, `scripts/build_places.R` requires the CalCoast forecast app's source shapes and the historical SST cache. A fresh clone is not a self-contained running dashboard.

## Run it

From this folder, after preparing the local data:

```bash
R -e "shiny::runApp(port = 7860)"
```

Then open http://127.0.0.1:7860 (add `?lang=es` for Spanish).

The R packages are listed in `install.r`.

## Put it online

The container is set up like the Spaces Galapagos_ENSO_Tracker and wildlife-mortality-watch: Jupyter's Ubuntu 24.04 image, R from Carl Boettiger's installer, the packages in `install.r`, port 7860, user 1000. Only what `.dockerignore` lists goes into the image. To try it on a Mac, with Docker Desktop open:

```bash
docker build --platform linux/amd64 -t el-nino-watch .
docker run --rm --platform linux/amd64 -p 7861:7860 -e NO_REFRESH=1 el-nino-watch
```

Then open http://localhost:7861. `NO_REFRESH=1` matters here: two copies that update at the same time ask iNaturalist too much.

The container installs the newest R packages, so **try the app in it before each upload**, also when all tests pass on the Mac. Shiny 1.16, for example, makes a map a moment after its tab is opened, while Shiny 1.10 had it ready at once. The app was last checked with both.

Hugging Face builds the image itself from uploaded files and the header of this README. A public deployment requires a separate, reviewed release bundle, not a direct upload of this working directory. In particular, the app needs approved seed data, appropriate source attribution and redistribution permissions, and resolution of the public-release issues listed below. Keep observation-level caches and the membership list out of public repositories and images. A source-only checkout will not boot until the local data have been prepared.

On a server with approved seed data, a restart brings back the data that were in the image, and the app then updates itself. It needs no keys, about 2 GB of memory, and write access to `/code`. The log of each data update appears in the server's log; the many warnings there about "asJSON S3 class: formula" come from newer versions of the chart packages and are harmless.

## Data

| File in `data/` | What | Made by |
|---|---|---|
| `history_inat.rds` | Dead-animal records from 2022 to 30 Sep 2026, every species recorded before 1 Jul 2026 by region, and people recording marine life each week since 2022, by region and by local area | `scripts/build_history.R inat` (about 75 min, once) |
| `history_sst.rds` | Region outlines and monthly coastal temperature since 1985, by region and local area | `scripts/build_history.R sst` (about 1 min, once) |
| `places.rds` | Counties and marine protected areas from the CalCoast forecast app, the shoreline, and the outline of each region and local area | `scripts/build_places.R` (once) |
| `live_inat.rds` | This season's records, people per week, unusual species, and look-ups from GBIF and Pacific Mexico | `scripts/refresh.R inat` |
| `history_seen.rds` | Who saw what living marine life on which day in each local area, from July on, in the four earlier years, with or without a species name | `scripts/refresh.R seen`, three months in each run, or `scripts/build_history.R seen` for all of them at once (about 100 min) |
| `live_seen.rds` | The same for this season, and taxonomic names | `scripts/refresh.R seen` (only what changed since the last run) |
| `members.rds` | The accounts that joined the iNaturalist project. Used only to test whether a rise in deaths also holds without them. **Never upload this file** (it is in `.gitignore` and `.dockerignore`); the app downloads the list itself | `scripts/refresh.R members` |
| `daily_sst.rds` | Daily coastal temperature, anomaly maps, NOAA Niño indices | `scripts/refresh.R sst` |
| `water.rds` | Beach bacteria tests, toxic algae samples at piers, and 30 days of the bloom model | `scripts/refresh.R water` |
| `heat_normal.rds` | Normal temperature and heatwave limit for each coastal cell and day of the year, 1985–2012, from NOAA | `scripts/build_history.R heat` (about 20 min and 9 GB of downloads, once) |
| `heat.rds` | Marine heatwave category of each coastal cell and day since 2022, NOAA's durations since 13 Oct 2026, and the temperature at ten named spots | the same script, then `scripts/refresh.R heat` |
| `history_chl.rds` | Usual chlorophyll of each 4 km cell and week, and every week of 2012–2025 by place | `scripts/build_history.R chl` (about 15 min, once) |
| `chl.rds` | Weekly chlorophyll maps since June 2026 | `scripts/refresh.R chl` |
| `upwelling.rds` | CUTI and BEUTI by day and degree of latitude since 1988 | `scripts/refresh.R upwell` |
| `rain.rds` | Monthly rain in the 15 counties on the ocean since 1950, and NOAA's RONI index for the El Niño and La Niña periods | `scripts/refresh.R rain` |
| `ranges.rds` | Usual range of each unusual species (squares with records, 25th, 50th and 75th percentile of latitude), from OBIS and GBIF | `scripts/build_history.R ranges` (about 5 min for 500 species). After that, `scripts/refresh.R inat` looks up new species, 60 at a time |
| `range_edges.rds` | Northern edge of the IUCN range map of 3,823 marine species, on the open coast. Only this latitude, never the maps. Saved under the name that IUCN uses and the current one | `scripts/build_range_edges.R` (about 5 min, once; needs the packages arrow, dplyr and h3jsr) |
| `status.rds` | Time and result of the last update of each source. The page shows it when a source is down | written by every update |

The running app starts `scripts/refresh.R` in the background for each source that is out of date (after 6 hours, or 24 hours for chlorophyll, upwelling and rain), at most once an hour. While earlier months of sightings are still missing, it brings in three more every hour that the page is open, and the tab "More and less common" says so for the periods that are not ready. iNaturalist asks for fewer than 60 calls a minute and 10,000 a day (see `inat_gap` and `seen_months` in `R/config.R`). If one source is down, the others are still updated, its last good data stay on the page with their date, and the page says that the update failed. The log is `refresh.log`. Set `NO_REFRESH=1` to turn this off.

## What works, and what still waits for access

| Source | State |
|---|---|
| Marine heatwaves: NOAA Coral Reef Watch, Marine Heatwave Watch 1.0.1 | Works, no login. Category and days so far are NOAA's. Start, peak, degree-days and the share of the coast are worked out here |
| Chlorophyll: NOAA CoastWatch, VIIRS weekly composites | Works, no login. Suomi NPP (science quality) ended on 2 Nov 2026. Since then NOAA-20, which NOAA calls experimental |
| Upwelling: CUTI and BEUTI, Jacox and others 2018 | Works, no login. Two to three weeks behind. NOAA's ERDDAP is the fallback |
| Rain: NOAA nClimDiv by county, from Climate at a Glance | Works, no login. Finished months only, around the 10th of the next one. NOAA's early daily files were about a fifth too low in December 2026, so they are not used |
| Usual ranges: OBIS, GBIF, WoRMS | Works, no login |
| NASA Ocean Color | **Not connected.** Its files need a personal NASA Earthdata login. It could take the place of the experimental NOAA-20 weeks |
| IUCN range maps | Works, no login: read once from the public copy of the Boettiger Lab at UC Berkeley. IUCN allows non-commercial use with a citation, but not passing its maps on, so the app keeps only the northern edge of each |

## From a summary to its evidence

`R/nav.R` has one line for each link: the tab, the part of the page, and the filters that the result needs. Place and period always stay as they are.

| Click on | Opens |
|---|---|
| Coastal water vs normal | Ocean and rain: temperature of the chosen place, newest day marked. Below it, every month since 1985 |
| Marine heatwave | Ocean and rain: share of the coast, one spot event by event |
| Chlorophyll | Ocean and rain: weekly chlorophyll with temperature and heatwaves below it |
| Nitrate rising from the deep | Ocean and rain: rising water and nitrate |
| Rain on the coast | Ocean and rain: every month since 1950 |
| Niño 3.4 | Ocean and rain: Pacific index and earlier El Niño events |
| Dead animals recorded | Deaths: map and ranked list of clusters |
| Species found dead unusually often | Deaths: only those species, observed and expected |
| Piers with algal toxin | Water quality: highest result, station, date and source |
| Species new to a region | Range shifts: only new species, confirmed |
| Biggest rise, biggest drop | More and less common: that kind, year by year, its species and records |
| A named species | Its own page: found dead, or its sightings |
| A numbered cluster (map or list) | Details: what, where, when, earlier years, environmental context. From there: show on map, view its records |
| A sighting (map or card) | Details: photo, usual range, IUCN range map, environmental context |

## Where things are

- `R/config.R`: regions, local areas (`areas`: one box each), dates, taxa and thresholds. The taxa and places are copied from the iNaturalist project "El Niño Watch California: 2026-2027". **If the project's rules change, change them here, then run `Rscript scripts/build_history.R inat` again** so that earlier years are counted the same way. `EXTRA_TAXA` lists groups that the project leaves out but the dashboard counts (loons, grebes, leatherback turtles). `NOT_MARINE` lists freshwater and land groups that the project accepts but the dashboard leaves out. `LIFE` lists the kinds of marine life compared under "More and less common", such as loons, sea slugs or kelps; their names are the `l_` texts in `R/i18n.R`.
- `R/inat.R`: iNaturalist and GBIF queries. The mortality query (`term_id=17`, `term_value_id=19`, `verifiable=true`) is from Wildlife Mortality Watch.
- `R/sst.R`: daily NOAA Coral Reef Watch temperature from the store behind https://high-seas.nrp-nautilus.io/
- `R/signals.R`: the rules that decide what is unusual: spikes, rare species, arrivals from the south, species seen in one place only (possible vagrants, `one_place()`), living species and kinds of marine life seen more or less often, and dead animals against living ones of the same kind. No network calls; tested in `tests/`.
- `R/clusters.R`: clusters of dead animals, possible duplicates, and the number of dead animals read from observers' notes. No network calls; the thresholds are in `CLUSTER` and `REPEAT`. **Possible duplicates are only marked. They stay in every count and in the cluster search**, so that a mass die-off is never thinned out.
- `R/heat.R`: marine heatwaves. NOAA's files, the rule for an event, peak and degree-days, always for one cell at a time.
- `R/chlorophyll.R`: weekly chlorophyll from two satellites against 2012–2025, cell by cell on a log scale. Clouds are gaps.
- `R/upwelling.R`: CUTI and BEUTI, and which bands of latitude belong to each place.
- `R/rain.R`: monthly rain by county, which counties belong to each place, and the El Niño and La Niña periods.
- `R/ranges.R`: the usual range of a species from OBIS and GBIF, whether it is known from farther south, and how far a sighting lies beyond its IUCN range map.
- `R/context.R`: the sea at one place on a day and in the 7 and 30 days before it. Never later.
- `R/nav.R`, `www/nav.js`: links from a summary to its evidence, and the way back.
- `R/server_ocean.R`, `R/server_details.R`: the tab Ocean and rain, and the details of clusters, sightings, species and kinds. Both are parts of `server()` in `app.R`.
- `R/water.R`: beach tests (State Water Board, Santa Cruz County), pier samples (CalHABMAP) and the C-HARM bloom model. The state limits are at the top.
- `R/map.R`, `www/map.js`: map backgrounds, the smoothed sea colours cut at the shoreline, the symbols, and the player that runs through the days (start day, end day, speed). It also tells a chart or map its size when its tab is opened again.
- `R/i18n.R`, `www/methods_*.md`: all text, both languages.
- `www/style.css`: the look of every page. The typeface is Source Sans, served from `www/fonts/` (SIL Open Font License, see `LICENSE.txt` there), so the page asks no font service. The stripes in the header are weekly coastal water temperature against normal (`weekly_water()` in `R/sst.R`).

```bash
Rscript -e 'if (!requireNamespace("testthat", quietly = TRUE)) install.packages("testthat", repos = "https://cloud.r-project.org"); testthat::test_dir("tests/testthat")'
```

`tests/testthat/test-app.R` runs the whole app without a browser and checks that each number on the first page equals the result it opens. By itself it takes three cases. `RECONCILE=all` before `Rscript` checks all 56 places and periods, one after another (about 8 minutes). `RECONCILE=1/8` to `RECONCILE=8/8` split them into parts of about a minute that can run side by side.

## Public deployment checklist (not done yet)

- **The bloom model stays as an optional map layer** (decided 24 December 2026). It is experimental and did not match the pier samples (see Methods), so it is off by default, carries a warning, and shows the last real toxin test from a pier under its colour scale. Show the team that comparison before the site is public. To remove it, take `bloom` out of the `sea` menu and the `bl_model` line out of the Water quality tab, both in `app.R`.
- The map backgrounds are Esri's older raster maps, used with credit and without a key. Check Esri's terms before the site is public. Esri plans to retire them between March 2028 and December 2029; the list to change is `BASES` in `R/map.R`.
- Santa Cruz County's server states no licence for its beach tests. Ask the county before the site is public. San Diego County's current results have no open feed, so they are only linked.
- The project's end date on iNaturalist is 31 May 2027; the grant says November 2027.
- No formal WCAG 2.0 AA / Section 508 audit.
- Spanish text needs a native-speaker review.
- From July 2027 the comparison years must skip 2026–27, or this El Niño becomes part of its own "normal". See `EVENT_SHIFTS` in `R/signals.R`.
- Flags use fixed thresholds in `R/config.R` and `R/clusters.R`. Cal Academy and CDFW should agree on them before the site is public.
- Effort is corrected in a simple way: deaths are divided by the number of people recording each week, and living species by all sightings of the same kind of life (see Methods). That covers the yearly growth in people and in species per person. It does not cover a change in where people go, for example more diving and fewer tidepool visits. The updated DOB (Task 3) should provide the modelled version.
