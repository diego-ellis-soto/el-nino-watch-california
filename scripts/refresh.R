# Update the live data. Run from the app folder: Rscript scripts/refresh.R [sst|water|inat|members|seen]
for (f in c("config", "inat", "sst", "signals", "refresh", "water")) source(file.path("R", paste0(f, ".R")))
what <- commandArgs(TRUE); if (!length(what)) what <- c("sst", "water", "inat", "members", "seen")
# One source being down must not stop the others
ok <- vapply(what, function(w) tryCatch({ switch(w, sst = refresh_sst(), water = refresh_water(), inat = refresh_inat(), members = refresh_members(), seen = refresh_seen()); TRUE },
  error = function(e) { message(w, " failed: ", conditionMessage(e)); FALSE }), TRUE)
if (!all(ok)) quit(status = 1)
