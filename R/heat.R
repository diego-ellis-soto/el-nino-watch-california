# heat.R - marine heatwaves along the coast: how long the heat has lasted, not only how warm the water is.
#
# NOAA Coral Reef Watch publishes these (Marine Heatwave Watch 1.0.1, 5 km cells, one file a day). They are used as they are:
#   category   0 to 5 for each cell and day. From 1 on, the water is warmer than on 9 in 10 such days of 1985-2012
#   duration   warm days so far in each cell, published since 13 October 2026. NOAA counts from the first warm day, so 1 to 4 is
#              a warm spell that is not a heatwave (yet). event_days() leaves those out
#   normal     mean and 90th percentile for each day of the year, from 1985-2012
# Worked out here, always for one cell at a time: where an event begins and ends, its peak and its degree-days.
# The rule for an event is NOAA's own, after Hobday et al. (2016, 2018): at least 5 days in a row. A break of 1 or 2 days
# does not end an event when at least 5 more days in a row follow. So one hot day is never a heatwave.

HEAT <- list(url = "https://www.star.nesdis.noaa.gov/pub/socd/mecb/crw/data/marine_heatwave/v1.0.1",
             page = "https://www.coralreefwatch.noaa.gov/product/marine_heatwave/index.php",
             min_days = 5L, max_gap = 2L,
             first = as.Date("2022-01-01"),                # the same four earlier years as for the animals
             durations = as.Date("2026-10-13"),            # NOAA's first file with durations
             # Daily temperature for days that the High Seas store does not have (it keeps 13 months): NOAA CoastWatch, the same CoralTemp 3.1
             older_sst = "https://coastwatch.noaa.gov/erddap/griddap/noaacrwsstDaily.nc?analysed_sst%%5B(%sT12:00:00Z):1:(%sT12:00:00Z)%%5D%%5B(%.3f):(%.3f)%%5D%%5B(%.3f):(%.3f)%%5D",
             # One spot in each local area for the timeline: open coast near a well-known place
             spots = read.table(header = TRUE, sep = ",", strip.white = TRUE, stringsAsFactors = FALSE, text = "
               area, name, lat, lon
               humboldt, Trinidad Head, 41.05, -124.20
               mendocino, Point Arena, 38.95, -123.80
               sonoma_marin, Bodega Bay, 38.30, -123.10
               sf_bay, Half Moon Bay, 37.43, -122.55
               monterey_bay, Monterey Bay, 36.75, -121.95
               big_sur_slo, Morro Bay, 35.35, -120.95
               santa_barbara, Santa Barbara, 34.35, -119.70
               los_angeles, Santa Monica Bay, 33.95, -118.55
               orange, Newport Beach, 33.57, -117.95
               san_diego, La Jolla, 32.87, -117.32"))
NO_HEAT_DATA <- as.raw(255)

# Download to a temporary file, in at most `times` attempts of `seconds` each. NULL when the server says there is no such file (yet)
get_file <- function(url, ext = ".nc", cfg = CFG, seconds = 120, times = 3) {
  f <- tempfile(fileext = ext)
  r <- httr::RETRY("GET", url, httr::timeout(seconds), httr::user_agent(cfg$user_agent), httr::write_disk(f, overwrite = TRUE), times = times, terminate_on = 404, quiet = TRUE)
  if (httr::status_code(r) == 404) { unlink(f); return(NULL) }
  if (httr::http_error(r)) unlink(f)
  httr::stop_for_status(r); f
}
# California out of one of NOAA's global 5 km files, in the order of crop_template(). Files from before July 2024 do not say in a way
# GDAL understands where they lie, and come out upside down. Off California that would go unnoticed, because the mirrored place
# is open ocean as well. So look at Colorado: land when the file is the right way up, the South Pacific when it is not.
crop_nc <- function(file, var, cfg = CFG) {
  r <- suppressWarnings(terra::rast(sprintf('NETCDF:"%s":%s', file, var))); stopifnot(terra::nrow(r) == 3600, terra::ncol(r) == 7200)
  if (terra::xmin(r) >= 0) terra::ext(r) <- c(-180, 180, -90, 90)
  if (!nzchar(terra::crs(r))) terra::crs(r) <- "EPSG:4326"
  land <- function(r) is.na(terra::extract(r, cbind(-105.025, c(39.975, -39.975)))[, 1])
  if (identical(land(r), c(FALSE, TRUE))) r <- terra::flip(r, "vertical")
  if (!identical(land(r), c(TRUE, FALSE))) stop("cannot tell which way up this file is: ", basename(file))
  out <- terra::crop(r, crop_template(cfg)); stopifnot(terra::ncell(out) == terra::ncell(crop_template(cfg)))
  terra::values(out)[, 1]
}

heat_url <- function(kind, day) switch(kind,
  category = sprintf("%s/category/nc/%s/noaa-crw_mhw_v1.0.1_category_%s.nc", HEAT$url, format(day, "%Y"), format(day, "%Y%m%d")),
  duration = sprintf("%s/duration/cat01/gap02d/nc/%s/noaa-crw_mhw_v1.0.1_duration-cat01-gap02d_%s.nc", HEAT$url, format(day, "%Y"), format(day, "%Y%m%d")))

# A file that cannot be read counts as a day that is not there: the next updates ask for it again
read_day <- function(kind, var, day, cfg = CFG) {
  f <- get_file(heat_url(kind, day), cfg = cfg); if (is.null(f)) return(NULL); on.exit(unlink(f))
  tryCatch(crop_nc(f, var, cfg), error = function(e) { message(kind, " of ", day, " left out: ", conditionMessage(e)); NULL })
}
# One column for every day. A day without a file holds no data: it is never filled in, and counts as a break in an event.
every_day <- function(m) { d <- as.Date(colnames(m)); d <- seq(min(d), max(d), by = 1); out <- matrix(NO_HEAT_DATA, nrow(m), length(d), dimnames = list(NULL, format(d))); out[, colnames(m)] <- m; out }
# The coastal cell of each named spot
spot_rows <- function(px) vapply(seq_len(nrow(HEAT$spots)), function(i) near_cell(HEAT$spots$lat[i], HEAT$spots$lon[i], px)$row, 1L)
# Categories of the cells `cells`, one column for each day that NOAA has. Cells without a value are 255.
fetch_categories <- function(days, cells, cfg = CFG) {
  one <- function(d) { v <- read_day("category", "heatwave_category", d, cfg)[cells]; if (is.null(v)) return(NULL); v[is.na(v) | v < 0 | v > 5] <- 255; as.raw(v) }
  m <- lapply(seq_along(days), function(i) one(days[i])); ok <- lengths(m) > 0; if (!any(ok)) return(NULL)
  m <- do.call(cbind, m[ok]); colnames(m) <- format(days[ok]); m
}
# Published durations for the whole crop, for the map, as NOAA gives them
fetch_durations <- function(days, cfg = CFG) {
  xy <- terra::xyFromCell(crop_template(cfg), seq_len(terra::ncell(crop_template(cfg)))); out <- false_warmth(xy[, 2], xy[, 1])
  one <- function(d) { v <- read_day("duration", "heatwave_duration", d, cfg); if (is.null(v)) return(NULL); v <- as.integer(v); v[out | (!is.na(v) & v < 0)] <- NA; v }
  m <- lapply(seq_along(days), function(i) one(days[i])); ok <- lengths(m) > 0; if (!any(ok)) return(NULL)
  m <- do.call(cbind, m[ok]); colnames(m) <- format(days[ok]); m
}

# ---- Events --------------------------------------------------------------------------------

event_days <- function(duration, rule = HEAT) { duration[!is.na(duration) & duration < rule$min_days] <- 0L; duration }

is_hot <- function(category) { v <- as.integer(category); v >= 1 & v <= 5 }      # 255 is "no data"

# For each cell and day, how long the event under way has lasted, as far as could be known on that day. 0: no event.
# In the days after a break nobody can tell yet whether the event goes on. Like NOAA, count it as still under way.
heat_days <- function(category, rule = HEAT) {
  hot <- matrix(is_hot(category), nrow(category)); n <- nrow(hot); run <- begin <- last <- integer(n); out <- matrix(0L, n, ncol(hot), dimnames = list(NULL, colnames(category)))
  for (t in seq_len(ncol(hot))) {
    run <- ifelse(hot[, t], run + 1L, 0L); full <- run >= rule$min_days
    new <- full & (begin == 0L | t - run - last > rule$max_gap); begin[new] <- t - run[new] + 1L; last[full] <- t
    on <- begin > 0L & t - last - run <= rule$max_gap; out[on, t] <- t - begin[on] + 1L
  }
  out
}

# Normal temperature and the heatwave limit of one cell on certain days, in degrees C. NOAA gives 365 days:
# 29 February is the mean of the days before and after.
heat_normal_at <- function(normal, cell, days) {
  d <- as.POSIXlt(days); k <- d$yday + 1L; y <- d$year + 1900L; leap <- (y %% 4 == 0 & y %% 100 != 0) | y %% 400 == 0; k <- k - (leap & k > 59L)      # 29 Feb now has the number of 28 Feb
  is29 <- d$mon == 1L & d$mday == 29L; at <- function(m) { v <- m[cell, ] / 100; ifelse(is29, (v[59] + v[60]) / 2, v[k]) }
  data.frame(mean = at(normal$mean), high = at(normal$high))
}

# The events of one cell. `warm`: degrees C above normal on each day, for the peak and the degree-days (degrees above
# normal, added up over the days of the event). An event is still under way when the newest day belongs to it, or when it is too
# early to tell (see heat_days). `open`: it was under way before the first day we have, so its true length is longer.
heat_events <- function(category, days, warm = NULL, rule = HEAT) {
  hot <- is_hot(category); n <- length(hot); r <- rle(hot); to <- cumsum(r$lengths); from <- to - r$lengths + 1L; k <- r$values & r$lengths >= rule$min_days; from <- from[k]; to <- to[k]
  none <- data.frame(from = as.Date(character()), to = as.Date(character()), days = integer(), ongoing = logical(), open = logical(), category = integer(), peak = numeric(), peak_day = as.Date(character()), degree_days = numeric(), no_temp = integer())
  if (!length(from)) return(none)
  first <- c(TRUE, from[-1] - to[-length(to)] - 1L > rule$max_gap); g <- cumsum(first); from <- from[first]; to <- as.integer(tapply(to, g, max))
  tail_run <- if (hot[n]) r$lengths[length(r$lengths)] else 0L; end <- to[length(to)]; ongoing <- c(rep(FALSE, length(to) - 1L), n - end - tail_run <= rule$max_gap)
  one <- function(i) {
    s <- from[i]:(if (ongoing[i]) n else to[i]); w <- if (is.null(warm)) rep(NA_real_, length(s)) else warm[s]; top <- if (any(!is.na(w))) which.max(w) else NA_integer_
    v <- as.integer(category[s]); data.frame(from = days[from[i]], to = days[max(s)], days = length(s), ongoing = ongoing[i], open = from[i] == 1L, category = max(v[v <= 5]), peak = w[top], peak_day = days[s][top],
               degree_days = if (mean(is.na(w)) > .1) NA_real_ else sum(w, na.rm = TRUE), no_temp = sum(is.na(w)))
  }
  do.call(rbind, lapply(seq_along(from), one))
}

# What was known on `day` at one cell: its category, and how long the event had lasted. Later days are never looked at.
heat_on <- function(heat, cell, day, back = 800L) {
  k <- which(heat$days <= day); if (!length(k)) return(NULL); k <- tail(k, back); v <- heat$category[cell, k, drop = FALSE]
  last <- as.integer(v[length(v)]); if (last == 255) return(NULL); hot <- is_hot(v)
  within <- function(n) { w <- heat$days[k] > day - n; list(hot = sum(hot[w]), days = sum(w & as.integer(v) != 255L)) }
  n <- unname(heat_days(v)[1, ncol(v)]); list(day = heat$days[max(k)], category = last, days = n, since = if (n) heat$days[max(k)] - n + 1L, week = within(7), month = within(30))
}

# The cell of the coast nearest to a point, within 25 km: its row, position and distance
near_cell <- function(lat, lon, px, most = 25) {
  if (is.na(lat) || is.na(lon) || in_sf_bay(lat, lon)) return(NULL)
  km <- 111.2 * sqrt((px$lat - lat)^2 + ((px$lon - lon) * cos(lat * pi / 180))^2); i <- which.min(km)
  if (km[i] <= most) list(row = i, lat = px$lat[i], lon = px$lon[i], km = km[i])
}

# ---- The whole coast and each area ---------------------------------------------------------

# For each place and day: cells with data, the part of the water area in an event, that part by category, and the typical and longest duration
heat_shares <- function(category, duration, px) {
  idx <- c(list(coast = seq_len(nrow(px))), split(seq_len(nrow(px)), px$region), split(seq_len(nrow(px)), px$area)); w <- cos(px$lat * pi / 180)
  one <- function(i, key) {
    v <- matrix(as.integer(category[i, , drop = FALSE]), length(i)); on <- duration[i, , drop = FALSE] > 0; good <- v != 255L; area <- colSums(good * w[i]); part <- function(x) colSums(x * w[i]) / area
    d <- duration[i, , drop = FALSE]; d[!on | !good] <- NA
    out <- data.frame(date = as.Date(colnames(category)), region = key, cells = as.integer(colSums(good)), of = length(i), hot_cells = as.integer(colSums(on & good)), share = part(on & good))
    for (k in 1:5) out[[paste0("c", k)]] <- part(on & good & v == k)
    out$c0 <- part(on & good & v == 0)      # a break of a day or two inside an event
    out$typical <- suppressWarnings(apply(d, 2, stats::median, na.rm = TRUE)); out$longest <- suppressWarnings(apply(d, 2, max, na.rm = TRUE)); out$longest[!is.finite(out$longest)] <- NA; out
  }
  out <- do.call(rbind, Map(one, idx, names(idx))); rownames(out) <- NULL; out
}

# ---- Downloads -----------------------------------------------------------------------------

# `sst` is kept for the named spots only. The rest covers every coastal cell.
# Only the days that are not there yet: NOAA leaves a day as it is once published (all files of 2026 were last changed within 4 days).
refresh_heat <- function(dir = "data", cfg = CFG, today = today_ca()) {
  f <- data_file("heat.rds", dir); old <- readRDS(f); px <- readRDS(data_file("history_sst.rds", dir))$px; stopifnot(nrow(px) == nrow(old$category))
  has <- as.Date(colnames(old$category))[colSums(old$category != NO_HEAT_DATA) > 0]; have <- has; need <- seq(min(max(have) + 1, today), today, by = 1); gaps <- setdiff_dates(seq(max(have) - 30, max(have), by = 1), have)      # days that came late
  new <- fetch_categories(sort(c(gaps, need[need > max(have)])), px$cell, cfg)
  category <- every_day(cbind(old$category[, format(has), drop = FALSE], new)); days <- as.Date(colnames(category))
  message("Heatwave categories to ", max(days), ", ", NCOL(new) * !is.null(new), " new days")

  # Temperature is needed only for peaks and degree-days, so without it the rest still goes on
  spots <- spot_rows(px); sst <- matrix(NA_integer_, length(spots), length(days), dimnames = list(HEAT$spots$name, format(days))); sst[, colnames(old$sst)] <- old$sst
  ask <- days[colSums(!is.na(sst)) == 0]
  if (length(ask)) sst <- tryCatch({ s <- ask[ask %in% crw_dates("sst", "daily", cfg)]; v <- if (length(s)) crop_many("sst", s, "daily", cfg); if (!is.null(v)) sst[, colnames(v)] <- as.integer(round(100 * v[px$cell[spots], ])); sst },
    error = function(e) { message("High Seas temperature for the heatwaves: ", conditionMessage(e)); sst })
  left <- days[colSums(!is.na(sst)) == 0]
  for (d in split(left, cumsum(c(1, diff(as.numeric(left)) > 1)))) if (length(d)) sst <- tryCatch({ v <- fetch_older_sst(min(d), max(d), px$cell[spots], cfg); k <- intersect(colnames(v), colnames(sst)); sst[, k] <- v[, k]; sst },
    error = function(e) { message("no temperature for ", min(d), " to ", max(d), ": ", conditionMessage(e)); sst })

  # The published durations are for the map. When they are late, the durations worked out from the categories are used for the shares.
  got <- as.Date(colnames(old$duration)); from <- max(HEAT$durations, max(days) - cfg$heat_map_days); want <- setdiff_dates(days[days >= from], got)
  more <- tryCatch(fetch_durations(want, cfg), error = function(e) { message("heatwave durations not updated: ", conditionMessage(e)); NULL })
  duration <- cbind(old$duration, more)
  if (!is.null(duration)) { duration <- duration[, order(colnames(duration)), drop = FALSE]; duration <- duration[, as.Date(colnames(duration)) >= from, drop = FALSE] }

  save_atomic(list(days = days, category = category, sst = sst, duration = duration, share = heat_shares(category, best_durations(category, duration, px$cell), px), past = old$past, built = Sys.time()), f)
}
# Durations at the coastal cells: NOAA's where there are any, else worked out here
best_durations <- function(category, duration, cells) {
  d <- heat_days(category); k <- intersect(colnames(d), colnames(duration)); if (length(k)) { p <- event_days(duration[cells, k, drop = FALSE]); ok <- !is.na(p); x <- d[, k, drop = FALSE]; x[ok] <- p[ok]; d[, k] <- x }
  d
}

# One-off build, in several R processes because the files are read whole: about 6 GB for the normal values, 3 GB for the categories.
# `keep`: a folder for the parts that are done, so that a second run goes on where the first one stopped.
build_history_heat <- function(dir = "data", cfg = CFG, jobs = 4, today = today_ca(), keep = file.path(tempdir(), "heat")) {
  dir.create(keep, showWarnings = FALSE, recursive = TRUE); px <- readRDS(data_file("history_sst.rds", dir))$px; root <- getwd(); cl <- parallel::makePSOCKcluster(jobs, outfile = ""); on.exit(parallel::stopCluster(cl))
  parallel::clusterCall(cl, function(root) { setwd(root); for (f in c("config", "sst", "refresh", "heat")) source(file.path("R", paste0(f, ".R"))) }, root)
  parts <- function(x, n) split(x, ceiling(seq_along(x) / n)); bind <- function(l) do.call(cbind, l[lengths(l) > 0])
  f <- data_file("heat_normal.rds", dir)
  if (!file.exists(f)) {
    message("Normal temperature and heatwave limit for each day of the year")
    n <- parallel::parLapplyLB(cl, parts(1:365, 5), function(k, cells) lapply(k, function(i) { u <- sprintf("%s/climatology/nc/noaa-crw_mhw_v1.0_climatology_%03d.nc", HEAT$url, i); g <- get_file(u, seconds = 300); on.exit(unlink(g))
      whole <- function(v) as.integer(round(100 * crop_nc(g, v)[cells])); list(mean = whole("sst_clim_mean"), high = whole("sst_clim_ninetieth_percentile_variable")) }), cells = px$cell)
    n <- unlist(n, recursive = FALSE); save_atomic(list(mean = vapply(n, `[[`, integer(nrow(px)), "mean"), high = vapply(n, `[[`, integer(nrow(px)), "high"), years = "1985-2012", built = Sys.time()), f)
  }
  once <- function(name, get) { f <- file.path(keep, paste0(name, ".rds")); if (!file.exists(f)) saveRDS(get(), f); readRDS(f) }
  categories <- function(days) bind(parallel::parLapplyLB(cl, parts(days, 20), function(d, cells, once) once(paste0("category_", d[1]), function() fetch_categories(d, cells)), cells = px$cell, once = once))
  message("Categories since ", HEAT$first); category <- every_day(categories(seq(HEAT$first, today - 1, by = 1)))
  message("The same for earlier El Ni\u00f1o events")
  past <- do.call(rbind, lapply(list(c("1996-12-01", "1998-06-30"), c("2014-12-01", "2016-06-30")), function(w) { m <- every_day(categories(seq(as.Date(w[1]), as.Date(w[2]), by = 1))); s <- heat_shares(m, heat_days(m), px); s[s$date >= as.Date(w[1]) + 31, ] }))
  message("Daily temperature before the High Seas store begins")
  spots <- spot_rows(px); days <- as.Date(colnames(category)); store <- crw_dates("sst", "daily", cfg); months <- unique(format(days[days < min(store)], "%Y-%m"))
  older <- bind(lapply(months, function(m) { d <- days[format(days, "%Y-%m") == m & days < min(store)]; once(paste0("sst_", m), function() fetch_older_sst(min(d), max(d), px$cell, cfg))[spots, , drop = FALSE] }))
  sst <- matrix(NA_integer_, length(spots), length(days), dimnames = list(HEAT$spots$name, format(days))); k <- intersect(colnames(older), colnames(sst)); sst[, k] <- older[, k]
  save_atomic(list(days = days, category = category, sst = sst, duration = NULL, share = heat_shares(category, heat_days(category), px), past = past, built = Sys.time()), data_file("heat.rds", dir))
  refresh_heat(dir, cfg, today)
}
fetch_older_sst <- function(from, to, cells, cfg = CFG) {
  b <- cfg$bbox; f <- get_file(sprintf(HEAT$older_sst, from, to, b[["ymax"]] - .025, b[["ymin"]] + .025, b[["xmin"]] + .025, b[["xmax"]] - .025), cfg = cfg, seconds = 280); on.exit(unlink(f))
  r <- terra::rast(f); stopifnot(terra::ncell(r) == terra::ncell(crop_template(cfg))); v <- terra::values(r)[cells, , drop = FALSE]
  matrix(as.integer(round(100 * v)), nrow(v), dimnames = list(NULL, format(as.Date(terra::time(r)))))
}
