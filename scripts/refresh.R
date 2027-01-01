# Update the live data. Run from the app folder: Rscript scripts/refresh.R [sst|heat|chl|upwell|rain|water|inat|members|seen]
for (f in c("config", "inat", "sst", "signals", "refresh", "water", "heat", "chlorophyll", "upwelling", "rain", "ranges")) source(file.path("R", paste0(f, ".R")))
what <- commandArgs(TRUE); if (!length(what)) what <- names(SOURCES)
# One source being down must not stop the others
if (!all(vapply(what, update_source, NA))) quit(status = 1)
