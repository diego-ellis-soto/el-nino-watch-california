# refresh.R - builds the data the app shows.
#   build_history_inat(), build_history_sst()  slow, run once (scripts/build_history.R)
#   refresh_sst(), refresh_inat(), refresh_water(), refresh_members(), refresh_seen()   a few minutes, run every few hours (scripts/refresh.R)
#   refresh_seen() brings in three months of sightings at a time until it has them all, then only what changed.

data_file <- function(name, dir = "data") file.path(dir, name)

save_atomic <- function(x, path) {       # never leave a half-written file for the app to read
  tmp <- paste0(path, ".tmp"); saveRDS(x, tmp); invisible(file.rename(tmp, path))
}

# Hours since the oldest of these files was made. Uploading or copying a file resets its date, so the times stored in the data (`built`) count too.
data_age <- function(files, built = NULL) max(as.numeric(difftime(Sys.time(), c(file.mtime(files[file.exists(files)]), built), units = "hours")))

# The sources of data, in the order in which they are updated: file, hours after which it is out of date, and the one-off file it needs
SOURCES <- list(sst = list(file = "daily_sst.rds", hours = 6), heat = list(file = "heat.rds", hours = 6, needs = "heat_normal.rds"), chl = list(file = "chl.rds", hours = 24, needs = "history_chl.rds"),
                upwell = list(file = "upwelling.rds", hours = 24), rain = list(file = "rain.rds", hours = 24), water = list(file = "water.rds", hours = 6), inat = list(file = "live_inat.rds", hours = 6), members = list(file = "members.rds", hours = 6), seen = list(file = "live_seen.rds", hours = 6))
due_sources <- function(built = NULL, dir = "data") names(SOURCES)[vapply(names(SOURCES), function(s) { x <- SOURCES[[s]]; f <- data_file(x$file, dir)
  (is.null(x$needs) || file.exists(data_file(x$needs, dir))) && (!file.exists(f) || data_age(f, built[[s]]) > x$hours) }, NA)]

# Update one source. When it fails, its last good file stays and the others go on. status.rds keeps the time and result of each attempt, for the page.
update_source <- function(name, dir = "data", run = function() switch(name, sst = refresh_sst(dir), heat = refresh_heat(dir), chl = refresh_chl(dir), upwell = refresh_upwell(dir), rain = refresh_rain(dir),
                          water = refresh_water(dir), inat = refresh_inat(dir), members = refresh_members(dir), seen = refresh_seen(dir), stop("there is no source called ", name))) {
  problem <- tryCatch({ run(); NULL }, error = conditionMessage); if (!is.null(problem)) message(name, " failed: ", problem)
  f <- data_file("status.rds", dir); s <- if (file.exists(f)) readRDS(f) else list(); s[[name]] <- list(tried = Sys.time(), ok = is.null(problem), problem = problem); save_atomic(s, f); is.null(problem)
}

build_history_inat <- function(dir = "data", cfg = CFG) {
  cut <- cfg$project_start - 1
  message("Dead records ", cfg$history_start, " to ", cut)
  dead <- fetch_dead(cfg$history_start, cut, cfg, verbose = TRUE)
  message("Species recorded in each region before ", cfg$event_start)
  before <- do.call(rbind, lapply(cfg$regions$key, fetch_species, d2 = cfg$event_start - 1, cfg = cfg))
  message("People recording marine life each week, back to the first year of comparison")
  first <- shift_years(cfg$event_start, max(EVENT_SHIFTS)) - 28          # the weekly chart looks back four weeks
  weeks <- seq(monday(first), monday(cfg$project_start) - 7, by = 7)
  people <- fetch_people(weeks, cfg = cfg)
  message("The same for each local area")
  people_areas <- fetch_people(weeks, cfg = cfg, keys = cfg$areas$key)
  save_atomic(list(dead = dead, before = before, people = people, people_areas = people_areas, taxa = TAXA, built = Sys.time()), data_file("history_inat.rds", dir))
}

build_history_sst <- function(dir = "data", cfg = CFG) {
  polys <- fetch_region_polygons(cfg)
  months <- crw_dates("ssta-mean", "monthly", cfg)
  ssta <- crop_many("ssta-mean", months, "monthly", cfg)
  px <- coast_pixels(polys, ssta[, ncol(ssta)], cfg)
  sst <- crop_many("sst-mean", months, "monthly", cfg)
  save_atomic(list(polys = polys, px = px, ssta = region_means(ssta, px), sst = region_means(sst, px),
                   built = Sys.time()), data_file("history_sst.rds", dir))
}

refresh_sst <- function(dir = "data", cfg = CFG) {
  h <- readRDS(data_file("history_sst.rds", dir))
  f <- data_file("daily_sst.rds", dir)
  old <- if (file.exists(f)) readRDS(f) else NULL
  if (!all(cfg$areas$key %in% old$means$region)) old$means <- NULL           # start again if a place is missing
  days <- crw_dates("ssta", "daily", cfg)
  # NOAA revises recent days, so always re-read the last 10
  have <- if (is.null(old$means)) as.Date(character()) else unique(old$means$date[old$means$product == "ssta"])
  need <- days[!days %in% have | days > max(days) - 10]
  new <- do.call(rbind, lapply(c("sst", "ssta"), function(p) {
    cbind(product = p, region_means(crop_many(p, need, "daily", cfg), h$px))
  }))
  means <- rbind(if (!is.null(old$means)) old$means[!old$means$date %in% need, ], new)
  # Daily anomaly maps, for the map view and for the temperature at each record
  map_days <- days[days >= min(cfg$event_start, max(days) - cfg$map_days)]
  keep <- if (is.null(old)) integer() else which(colnames(old$maps) %in% format(setdiff_dates(map_days, need)))
  add  <- crop_many("ssta", map_days[!format(map_days) %in% colnames(old$maps)[keep]], "daily", cfg)
  maps <- cbind(if (length(keep)) old$maps[, keep, drop = FALSE], round(add, 2))
  maps <- maps[, order(colnames(maps)), drop = FALSE]
  # Monthly history grows by a month at a time
  last <- max(h$ssta$date); months <- crw_dates("ssta-mean", "monthly", cfg)
  if (any(months > last)) {
    m <- months[months > last]
    h$ssta <- rbind(h$ssta, region_means(crop_many("ssta-mean", m, "monthly", cfg), h$px))
    h$sst  <- rbind(h$sst, region_means(crop_many("sst-mean", m, "monthly", cfg), h$px))
    save_atomic(h, data_file("history_sst.rds", dir))
  }
  save_atomic(list(means = means[order(means$product, means$region, means$date), ], maps = maps,
                   enso = fetch_enso(cfg), built = Sys.time()), f)
}

setdiff_dates <- function(a, b) a[!a %in% b]

# Anomaly at the nearest ocean pixel (within ~25 km) on the day of each record. None inside San Francisco Bay.
ssta_at <- function(lon, lat, date, maps, cfg = CFG) {
  tpl <- crop_template(cfg); xy <- terra::xyFromCell(tpl, seq_len(terra::ncell(tpl)))
  sea <- which(!is.na(maps[, ncol(maps)])); out <- rep(NA_real_, length(lon))
  col <- match(format(date), colnames(maps))
  # Records newer than the last ocean day use the latest map
  col[is.na(col) & !is.na(date) & date > as.Date(tail(colnames(maps), 1))] <- ncol(maps)
  for (i in which(!is.na(col) & !is.na(lon) & !is.na(lat) & !in_sf_bay(lat, lon))) {
    d2 <- ((xy[sea, 1] - lon[i]) * cos(lat[i] * pi / 180))^2 + (xy[sea, 2] - lat[i])^2
    j <- which.min(d2); if (d2[j] < 0.225^2) out[i] <- maps[sea[j], col[i]]
  }
  out
}

refresh_inat <- function(dir = "data", cfg = CFG) {
  h <- readRDS(data_file("history_inat.rds", dir))
  f <- data_file("live_inat.rds", dir); old <- if (file.exists(f)) readRDS(f) else NULL
  # This season and the earlier years must be counted with the same species list
  if (!setequal(h$taxa, TAXA)) stop("The species list in R/config.R has changed. Run: Rscript scripts/build_history.R inat", call. = FALSE)
  if (!setequal(old$taxa, TAXA)) old[c("people", "people_areas")] <- NULL
  # Kept look-ups count records before the event, so they are void if its start date changes
  if (!identical(old$event_start, cfg$event_start)) old[c("mexico", "north", "gbif")] <- NULL
  message("Dead records since ", cfg$project_start)
  dead   <- fetch_dead(cfg$project_start, cfg = cfg)
  message(nrow(dead), " records. People per week and species lists")
  weeks  <- seq(monday(cfg$project_start), today_ca(), by = 7)
  people <- fetch_people(weeks, old$people, cfg)
  people_areas <- fetch_people(weeks, old$people_areas, cfg, keys = cfg$areas$key)
  event  <- do.call(rbind, lapply(cfg$regions$key, fetch_species, d1 = cfg$event_start, cfg = cfg))
  unusual <- find_unusual(event[event$rank == "species" & is_visible_life(event$ancestors), ], h$before, cfg)

  # Species not better known from farther south in California may come from Mexico: check there too
  mx <- old$mexico %||% data.frame(taxon_id = integer(), n = integer())
  ask <- setdiff(unique(unusual$taxon_id[!unusual$from_south]), mx$taxon_id)
  message("Mexico look-ups: ", length(ask))
  if (length(ask)) mx <- rbind(mx, count_mexico(ask, cfg = cfg))
  unusual$from_south <- from_south(unusual, mx)
  # Records from its whole range decide where there are enough of them (R/ranges.R)
  tryCatch(update_ranges(unusual$sci, dir, cfg), error = function(e) message("Usual ranges: ", conditionMessage(e)))
  rf <- data_file("ranges.rds", dir); if (file.exists(rf)) unusual$from_south <- known_south(unusual, readRDS(rf))

  # The actual records behind each unusual species
  ids <- unique(unusual$taxon_id); message(length(ids), " unusual species")
  obs <- do.call(rbind, lapply(split(ids, ceiling(seq_along(ids) / 60)), function(k) {
    fetch_obs(c(project_query(taxa = k, cfg = cfg), list(d1 = as.character(cfg$event_start))), cfg)
  }))
  obs$species <- species_name(obs$sci, obs$rank)
  # A surge needs several people: one keen photographer can outdo all earlier records alone
  seen <- tapply(obs$user, paste(obs$species, obs$region), function(x) length(unique(x)))
  by <- seen[paste(species_name(unusual$sci, unusual$rank), unusual$region)]
  unusual <- unusual[unusual$status != "surge" | (!is.na(by) & by >= cfg$min_observers), ]
  obs <- obs[paste(obs$species, obs$region) %in% paste(species_name(unusual$sci, unusual$rank), unusual$region), ]

  # Is the northernmost record this season the furthest north on iNaturalist?
  cache <- old$north %||% data.frame(taxon_id = integer(), lat = numeric(), n = integer())
  clear <- obs[!obs$obscured & !is.na(obs$lat), ]
  top <- clear[order(-clear$lat), ]; top <- top[!duplicated(top$species), ]
  top$parent <- unusual$taxon_id[match(top$species, species_name(unusual$sci, unusual$rank))]
  # Only species scarce here but well known further south can be moving north
  top <- top[top$species %in% species_name(unusual$sci, unusual$rank)[unusual$from_south], ]
  hit <- match(paste(top$parent, round(top$lat, 3)), paste(cache$taxon_id, round(cache$lat, 3)))
  top$n <- cache$n[hit]
  message("Northern-limit look-ups: ", sum(is.na(top$n)))
  for (i in which(is.na(top$n))) top$n[i] <- count_north(top$parent[i], round(top$lat[i], 3), cfg = cfg)
  north <- data.frame(taxon_id = top$parent, lat = top$lat, n = top$n, id = top$id)

  # Earlier records from museums and surveys, for species new to a region
  gb <- old$gbif %||% data.frame(sci = character(), region = character(), n = integer())
  gb <- gb[!is.na(gb$n), ]
  need <- unusual[unusual$status %in% c("new_ca", "new_region") & !paste(unusual$sci, unusual$region) %in% paste(gb$sci, gb$region), ]
  if (nrow(need)) {
    reg <- cfg$regions[match(need$region, cfg$regions$key), ]
    message("GBIF look-ups: ", nrow(need))
    # One at a time: GBIF refuses faster requests
    n <- vapply(seq_len(nrow(need)), function(i) count_gbif(need$sci[i], reg$lat_min[i], reg$lat_max[i]), 1L)
    got <- data.frame(sci = need$sci, region = need$region, n = n)
    gb <- rbind(gb, got[!is.na(got$n), ])          # failed look-ups are retried next time
  }
  es <- old$names_es %||% data.frame(taxon_id = integer(), common_es = character())
  want <- setdiff(unique(c(dead$taxon_id, unusual$taxon_id)), es$taxon_id)
  if (length(want)) es <- rbind(es, fetch_spanish_names(want, cfg))
  save_atomic(list(dead = dead, people = people, people_areas = people_areas, unusual = unusual, unusual_obs = obs, north = north,
                   gbif = gb, mexico = mx, names_es = es, event_start = cfg$event_start, taxa = TAXA, built = Sys.time()), f)
}

refresh_members <- function(dir = "data", cfg = CFG) save_atomic(fetch_members(cfg), data_file("members.rds", dir))

# Living animals: who saw which species, at each local area. Each month is downloaded in full once: this
# season's months and the same months of the four earlier years, a few in each run, and the next month a
# week ahead. After that, only what changed this season is asked for.
one_a_day <- function(d) d[!duplicated(d[c("area", "sp", "user", "date")]), c("area", "sp", "user", "date")]

refresh_seen <- function(dir = "data", cfg = CFG, today = today_ca(), months = cfg$seen_months) {
  dead <- readRDS(data_file("history_inat.rds", dir))$dead$id
  hf <- data_file("history_seen.rds", dir); h <- if (file.exists(hf)) readRDS(hf)
  f  <- data_file("live_seen.rds", dir);    l <- if (file.exists(f))  readRDS(f)
  # A new list of taxa starts again. So do files from before 25 December 2026, which lack the records without a species name.
  if (!setequal(h$taxa, TAXA) || !identical(h$ranks, "all")) h <- list(seen = NULL, done = character(), taxa = TAXA, ranks = "all")
  if (!setequal(l$taxa, TAXA) || !identical(l$ranks, "all") || !identical(l$event_start, cfg$event_start)) l <- list(seen = NULL, done = character(), names_es = l$names_es)
  started <- Sys.time(); since <- l$since
  add  <- function(new) l$seen <<- rbind(l$seen[!l$seen$id %in% new$id, ], new)
  keep <- function() save_atomic(list(seen = l$seen, done = l$done, names = l[["names"]], names_es = l$names_es, since = started - 3600,
                                      event_start = cfg$event_start, taxa = TAXA, ranks = "all", built = started), f)
  if (length(l$done)) {
    message("Living species: changes since ", format(since))
    add(do.call(rbind, lapply(cfg$areas$key, function(a) fetch_seen(a, cfg$event_start, today, since, cfg)))); keep()
  }
  todo <- months_missing(c(cfg$event_start, today + 7), c(h$done, l$done), cfg$areas$key); todo <- utils::head(todo, months * length(cfg$areas$key))
  # These can wait. In a run of a few months, the first "slow down" from iNaturalist leaves the rest for next time.
  if (is.finite(months)) cfg$inat_rests <- 0
  refused <- FALSE
  for (i in seq_len(nrow(todo))) {
    a <- todo$area[i]; m <- todo$month[i]; d1 <- as.Date(paste0(m, "-01")); d2 <- seq(d1, by = "month", length.out = 2)[2] - 1
    new <- tryCatch(fetch_seen(a, d1, d2, cfg = cfg), error = function(e) if (is.finite(months)) conditionMessage(e) else stop(e))
    if (is.character(new)) { message("Living species: ", nrow(todo) - i + 1, " downloads left for the next run. ", new); refused <- TRUE; break }
    message("Living species: ", a, " ", m, ", ", nrow(new), " records")
    if (d1 >= cfg$event_start) { add(new); l$done <- c(l$done, paste(a, m)); keep() }
    else { h$seen <- rbind(h$seen, one_a_day(new[!new$id %in% dead, ])); h$done <- c(h$done, paste(a, m)); save_atomic(h, hf) }
  }
  l$names <- species_names(unique(c(h$seen$sp, l$seen$sp)), l[["names"]], dir, cfg, ask = !refused)      # [["names"]]: l$names would also match names_es
  # Spanish names for the species that enough people have seen to be listed
  people <- function(d, n) { k <- table(d$sp[!duplicated(d[c("sp", "user")])]); as.integer(names(k)[k >= n]) }
  have <- c(l$names_es$taxon_id, readRDS(data_file("live_inat.rds", dir))$names_es$taxon_id)
  ask <- setdiff(intersect(union(people(l$seen, cfg$min_reports), people(h$seen, 4 * cfg$min_reports)), l$names$taxon_id[l$names$named]), have)
  if (length(ask) && !refused) { message("Spanish names: ", length(ask)); l$names_es <- rbind(l$names_es, fetch_spanish_names(ask, cfg)) }
  keep()
}

# Names and ancestors of every species seen. Most are in the list made for the history file; the rest are looked up once.
# `named` is FALSE for a genus, a family and so on.
species_names <- function(ids, old = NULL, dir = "data", cfg = CFG, ask = TRUE) {
  b <- readRDS(data_file("history_inat.rds", dir))$before; b <- b[order(-b$n), c("taxon_id", "sci", "common", "ancestors")]; b$named <- rep(TRUE, nrow(b))
  if (!is.null(old) && is.null(old$named)) old$named <- TRUE      # files from before 25 December 2026 hold species only
  d <- rbind(old, b[!b$taxon_id %in% old$taxon_id, ]); d <- d[!duplicated(d$taxon_id), ]; new <- if (ask) setdiff(ids, d$taxon_id) else integer()
  for (k in split(new, ceiling(seq_along(new) / 30))) {
    r <- inat_get(paste0("taxa/", paste(k, collapse = ",")), list(), cfg)$results
    d <- rbind(d, do.call(rbind, lapply(r, function(x) data.frame(taxon_id = as.integer(x$id), sci = chr(x$name), common = chr(x$preferred_common_name), ancestors = paste(unlist(x$ancestor_ids), collapse = ","), named = x$rank_level <= 10))))
  }
  d <- d[d$taxon_id %in% ids, ]; rownames(d) <- NULL; d
}
