# One-off build of the baselines. Run from the app folder: Rscript scripts/build_history.R [inat|sst|seen]
# `seen` downloads all living-species months at once (about 90 minutes). Without it, the app brings them in bit by bit.
for (f in c("config", "inat", "sst", "signals", "refresh")) source(file.path("R", paste0(f, ".R")))
CFG$inat_rests <- Inf      # a one-off build waits as long as iNaturalist asks for
what <- commandArgs(TRUE); if (!length(what)) what <- c("inat", "sst")
if ("sst" %in% what)  build_history_sst()
if ("inat" %in% what) build_history_inat()
if ("seen" %in% what) refresh_seen(months = Inf)
