# One-off build of the baselines. Run from the app folder: Rscript scripts/build_history.R [inat|sst|seen|heat|chl|ranges]
# `seen` downloads all living-species months at once (about 90 minutes). Without it, the app brings them in bit by bit.
# `heat` reads about 9 GB from NOAA for the marine heatwaves (about 20 minutes) and keeps a few MB. It needs history_sst.rds.
# `chl` reads 14 years of weekly chlorophyll from NOAA (about 200 MB, 10 to 20 minutes) and keeps 3 MB. It needs history_sst.rds and places.rds.
# `ranges` asks OBIS and GBIF where each unusual species usually lives (about 10 minutes for 500 species). Without it, each update looks up 60.
for (f in c("config", "inat", "sst", "signals", "refresh", "heat", "chlorophyll", "ranges")) source(file.path("R", paste0(f, ".R")))
CFG$inat_rests <- Inf      # a one-off build waits as long as iNaturalist asks for
what <- commandArgs(TRUE); if (!length(what)) what <- c("inat", "sst")
if ("sst" %in% what)  build_history_sst()
if ("heat" %in% what) build_history_heat(keep = Sys.getenv("KEEP", file.path(tempdir(), "heat")))      # KEEP: a folder for the parts that are done
if ("chl" %in% what)  build_history_chl()
if ("inat" %in% what) build_history_inat()
if ("ranges" %in% what) update_ranges(readRDS("data/live_inat.rds")$unusual$sci, most = Inf, jobs = 4)
if ("seen" %in% what) refresh_seen(months = Inf)
