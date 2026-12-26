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

Prototype for Task 2 of the OPC / California Academy of Sciences agreement (December 2026): dead, displaced and unusual marine life reported on iNaturalist, next to daily sea surface temperature, toxic algae samples and beach bacteria tests. By region or local area, in English and Spanish.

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

The running app starts `scripts/refresh.R` in the background when a live file is more than 6 hours old, at most once an hour. While earlier months of sightings are still missing, it brings in three more every hour that the page is open, and the tab "More and less common" says so for the periods that are not ready. iNaturalist asks for fewer than 60 calls a minute and 10,000 a day (see `inat_gap` and `seen_months` in `R/config.R`). If one source is down, the others are still updated. Its log is `refresh.log`. Set `NO_REFRESH=1` to turn this off.

## Where things are

- `R/config.R`: regions, local areas (`areas`: one box each), dates, taxa and thresholds. The taxa and places are copied from the iNaturalist project "El Niño Watch California: 2026-2027". **If the project's rules change, change them here, then run `Rscript scripts/build_history.R inat` again** so that earlier years are counted the same way. `EXTRA_TAXA` lists groups that the project leaves out but the dashboard counts (loons, grebes, leatherback turtles). `NOT_MARINE` lists freshwater and land groups that the project accepts but the dashboard leaves out. `LIFE` lists the kinds of marine life compared under "More and less common", such as loons, sea slugs or kelps; their names are the `l_` texts in `R/i18n.R`.
- `R/inat.R`: iNaturalist and GBIF queries. The mortality query (`term_id=17`, `term_value_id=19`, `verifiable=true`) is from Wildlife Mortality Watch.
- `R/sst.R`: daily NOAA Coral Reef Watch temperature from the store behind https://high-seas.nrp-nautilus.io/
- `R/signals.R`: the rules that decide what is unusual: spikes, rare species, arrivals from the south, species seen in one place only (possible vagrants, `one_place()`), living species and kinds of marine life seen more or less often, and dead animals against living ones of the same kind. No network calls; tested in `tests/`.
- `R/clusters.R`: clusters of dead animals, possible duplicates, and the number of dead animals read from observers' notes. No network calls; the thresholds are in `CLUSTER` and `REPEAT`. **Possible duplicates are only marked. They stay in every count and in the cluster search**, so that a mass die-off is never thinned out.
- `R/water.R`: beach tests (State Water Board, Santa Cruz County), pier samples (CalHABMAP) and the C-HARM bloom model. The state limits are at the top.
- `R/map.R`, `www/map.js`: map backgrounds, the smoothed sea colours cut at the shoreline, the symbols, and the player that runs through the days (start day, end day, speed).
- `R/i18n.R`, `www/methods_*.md`: all text, both languages.
- `www/style.css`: the look of every page. The typeface is Source Sans, served from `www/fonts/` (SIL Open Font License, see `LICENSE.txt` there), so the page asks no font service. The stripes in the header are weekly coastal water temperature against normal (`weekly_water()` in `R/sst.R`).

```bash
Rscript -e 'if (!requireNamespace("testthat", quietly = TRUE)) install.packages("testthat", repos = "https://cloud.r-project.org"); testthat::test_dir("tests/testthat")'
```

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
