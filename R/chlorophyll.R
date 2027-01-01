# chlorophyll.R - chlorophyll-a, the green pigment of the plant plankton at the base of the food web.
#
# NOAA CoastWatch, VIIRS sensors, 4 km cells, composites of 7 days (mg/m3). A composite is the geometric mean of the clear days:
#   npp   Suomi NPP, science quality, 2012 to 29 October 2026. It gives what is usual, and this season for as long as it lasted
#   n20   NOAA-20, near real time, NOAA calls it experimental. It takes over where Suomi NPP has no data
# On 127 weeks that both saw (2022-2026), NOAA-20 read 3% higher on average, and 6% lower in 2026. Single weeks can differ by 20%.
# Every comparison is made cell by cell on a log scale, because half and double are changes of the same size. A cell under cloud has
# no value: it is left out, never counted as zero. San Francisco Bay and cells that touch the shore are left out of the averages.

CHL <- list(url = "https://coastwatch.noaa.gov/erddap/griddap/%s", sets = c(npp = "noaacwNPPVIIRSSQchlaWeekly", n20 = "noaacwN20VIIRSchlaWeekly"),
            label = c(npp = 0L, n20 = 3L),        # Suomi NPP names a week by its first day, NOAA-20 by its middle day
            years = 2012:2025, first = as.Date("2026-06-01"),
            min_seen = .3,                        # a place needs 30% of its water seen, or the week is left blank
            shore_km = 2, near_km = 15)           # near_km: "around a sighting"
chl_template <- function() terra::rast(xmin = -126, xmax = -116.8875, ymin = 31.9875, ymax = 42.1125, resolution = .0375, crs = "EPSG:4326")
# The 52 weeks of a year start on day 1, 8, 15, ... The last one or two days of a year belong to none.
chl_weeks <- function(years) do.call(rbind, lapply(years, function(y) data.frame(year = y, k = 1:52, from = as.Date(paste0(y, "-01-01")) + 7 * (0:51), to = as.Date(paste0(y, "-01-01")) + 7 * (0:51) + 6)))

# Milligrams per cubic metre as thousandths of a log10, whole numbers. Values that cannot be right are gaps.
to_log <- function(v) { v[!is.finite(v) | v <= 0 | v > 100] <- NA; v <- round(1000 * log10(v)); storage.mode(v) <- "integer"; v }
from_log <- function(x) 10^(x / 1000)
read_chl <- function(file) { r <- suppressWarnings(terra::rast(file)); terra::crs(r) <- "EPSG:4326"; tpl <- chl_template(); if (terra::ncell(r) != terra::ncell(tpl)) r <- terra::crop(r, tpl); stopifnot(terra::ncell(r) == terra::ncell(tpl))
  m <- to_log(terra::values(r)); colnames(m) <- format(as.Date(format(terra::time(r), "%Y-%m-%d"))); m }
chl_query <- function(set, from, to = from) sprintf(paste0(CHL$url, ".nc?chlor_a%%5B(%sT12:00:00Z):1:(%sT12:00:00Z)%%5D%%5B(0.0)%%5D%%5B(42.1):(32.0)%%5D%%5B(-126.0):(-116.9)%%5D"), CHL$sets[[set]], from, to)
# The newest week of one satellite. The server answers this within seconds. When it does not, it is down, and the other sources should not have to wait for it.
chl_last <- function(set, cfg = CFG) { f <- get_file(paste0(sprintf(CHL$url, CHL$sets[[set]]), ".csv0?time%5B(last)%5D"), ".csv", cfg, seconds = 15, times = 2); on.exit(unlink(f)); as.Date(substr(readLines(f, 1, warn = FALSE), 1, 10)) }
# One week of one satellite. The server answers a missing week with the nearest one it has, so the date is checked.
fetch_chl <- function(set, from, cfg = CFG) {
  label <- from + CHL$label[[set]]; f <- get_file(chl_query(set, label), cfg = cfg); if (is.null(f)) return(NULL); on.exit(unlink(f)); m <- read_chl(f); if (format(label) %in% colnames(m)) m[, format(label)]
}

# ---- What is usual ---------------------------------------------------------------------------

around <- function(k) (k - 2:0) %% 52 + 1      # a week with the one before and the one after it
# Sum and number of the values of each cell in each week of the year, with the weeks beside it. `x`: [cell, 52]
three_weeks <- function(x) { ok <- !is.na(x); x[!ok] <- 0L; add <- function(m) { p <- m[, c(52, 1:51)]; n <- m[, c(2:52, 1)]; m + p + n }; list(sum = add(x + 0), n = add(ok + 0)) }
weighted <- function(d, w) { ok <- !is.na(d); d[!ok] <- 0; s <- colSums(ok * w); ifelse(s > 0, colSums(d * w) / s, NA) }

# For each place and week: concentration now and usually, on the same cells, the ratio of the two, and the part of the water that was seen.
# `usual`: matrix like x with what is normal for each cell and week
chl_places <- function(x, usual, px, min_seen = CHL$min_seen) {
  idx <- c(list(coast = seq_len(nrow(px))), split(seq_len(nrow(px)), px$region), split(seq_len(nrow(px)), px$area))
  out <- do.call(rbind, Map(function(i, key) { v <- x[px$row[i], , drop = FALSE]; u <- usual[px$row[i], , drop = FALSE]; w <- cos(px$lat[i] * pi / 180); v[is.na(u)] <- NA; u[is.na(v)] <- NA; seen <- colSums((!is.na(v)) * w) / sum(w)
    a <- weighted(v, w); b <- weighted(u, w); few <- seen < min_seen; a[few] <- NA; b[few] <- NA; data.frame(week = seq_len(ncol(x)), region = key, cells = as.integer(colSums(!is.na(v))), of = length(i), seen = seen, value = from_log(a), usual = from_log(b), change = a - b) }, idx, names(idx)))
  rownames(out) <- NULL; out
}

# One-off: 14 years of weeks, 42 files of 5 MB, about 10 minutes. `keep`: a folder for the files, so that a second run need not download them again.
build_history_chl <- function(dir = "data", cfg = CFG, keep = file.path(tempdir(), "chl"), years = CHL$years) {
  dir.create(keep, showWarnings = FALSE, recursive = TRUE); tpl <- chl_template(); weeks <- chl_weeks(years)
  part <- expand.grid(m = c(1, 5, 9), y = years); a <- as.Date(sprintf("%d-%02d-01", part$y, part$m)); b <- as.Date(ifelse(part$m == 9, sprintf("%d-12-31", part$y), sprintf("%d-%02d-%d", part$y, part$m + 3, ifelse(part$m == 1, 30, 31)))); a[a == as.Date("2012-01-01")] <- as.Date("2012-01-02")
  x <- do.call(cbind, lapply(seq_along(a), function(i) { f <- file.path(keep, sprintf("npp_%s.nc", a[i])); if (!file.exists(f)) { message(basename(f)); file.copy(get_file(chl_query("npp", a[i], b[i]), cfg = cfg, seconds = 280), f) }; read_chl(f) }))
  x <- x[, !duplicated(colnames(x))]; j <- match(format(weeks$from + CHL$label[["npp"]]), colnames(x)); message(sum(!is.na(j)), " of ", length(j), " weeks have a composite")
  xy <- terra::xyFromCell(tpl, seq_len(terra::ncell(tpl))); sea <- which(rowMeans(!is.na(x)) > .05 & !in_sf_bay(xy[, 2], xy[, 1])); L <- x[sea, j]; rm(x)      # [cell, week of all years], gaps where a week is missing
  yr <- weeks$year; each <- lapply(years, function(y) three_weeks(L[, yr == y])); S <- Reduce(`+`, lapply(each, `[[`, "sum")); N <- Reduce(`+`, lapply(each, `[[`, "n")); need <- 5
  whole <- function(m) { m <- round(m); storage.mode(m) <- "integer"; m }; mean <- whole(ifelse(N >= need, S / N, NA))
  h <- readRDS(data_file("history_sst.rds", dir)); v <- rep(NA_real_, nrow(xy)); v[sea] <- 1; px <- coast_pixels(h$polys, v, cfg, tpl); px$row <- match(px$cell, sea)
  land <- sf::st_transform(sf::st_union(sf::st_geometry(readRDS(data_file("places.rds", dir))$land)), 3310); px$km <- as.numeric(sf::st_distance(sf::st_transform(sf::st_as_sf(px, coords = c("lon", "lat"), crs = 4326), 3310), land)) / 1000; px <- px[px$km >= CHL$shore_km, ]
  # Every earlier year against the others, for the range of ordinary years
  past <- do.call(rbind, lapply(seq_along(years), function(i) { n <- N - each[[i]]$n; p <- chl_places(L[, yr == years[i]], whole(ifelse(n >= need, (S - each[[i]]$sum) / n, NA)), px); cbind(year = years[i], p[c("week", "region", "seen", "value", "change")]) }))
  q <- do.call(rbind, lapply(1:52, function(k) { d <- past[past$week %in% around(k) & !is.na(past$change), ]; r <- tapply(d$change, factor(d$region, unique(past$region)), function(z) if (length(z) < 20) c(NA, NA) else stats::quantile(z, c(.1, .9), names = FALSE)); data.frame(k = k, region = names(r), lo = vapply(r, `[`, 0, 1), hi = vapply(r, `[`, 0, 2)) }))
  save_atomic(list(cells = sea, mean = mean, px = px[c("row", "lat", "lon", "region", "area", "km")], range = q, past = past, years = range(years), built = Sys.time()), data_file("history_chl.rds", dir))
}

# ---- This season -----------------------------------------------------------------------------

# Weeks that are not there yet, from the better satellite that has them. A week that neither saw is asked for again for a month.
refresh_chl <- function(dir = "data", cfg = CFG, today = today_ca()) {
  f <- data_file("chl.rds", dir); old <- if (file.exists(f)) readRDS(f); h <- readRDS(data_file("history_chl.rds", dir)); w <- chl_weeks(format(CHL$first, "%Y"):format(today, "%Y")); w <- w[w$from >= CHL$first & w$to < today, ]; row.names(w) <- NULL
  ends <- lapply(setNames(nm = names(CHL$sets)), function(s) tryCatch(chl_last(s, cfg), error = function(e) { message(s, ": ", conditionMessage(e)); NULL })); if (all(lengths(ends) == 0)) stop("the chlorophyll server does not answer")
  coast <- h$px$row; seen <- function(v) mean(!is.na(v[coast])); got <- match(format(w$from), format(old$weeks$from)); maps <- NULL; sensor <- character(); failed <- 0L
  for (i in seq_len(nrow(w))) {
    v <- if (!is.na(got[i])) old$maps[, got[i]]; s <- if (!is.na(got[i])) old$weeks$sensor[got[i]] else NA_character_
    if (is.null(v) || (is.na(s) && w$to[i] > today - 31)) for (set in names(CHL$sets)) {
      if (is.null(ends[[set]]) || w$from[i] + CHL$label[[set]] > ends[[set]] || (!is.null(v) && seen(v) >= CHL$min_seen)) next
      n <- tryCatch(fetch_chl(set, w$from[i], cfg), error = function(e) { failed <<- failed + 1L; NULL }); if (!is.null(n) && (is.null(v) || seen(n[h$cells]) > seen(v))) { v <- n[h$cells]; s <- set }
    }
    if (is.null(v) || seen(v) == 0) { v <- rep(NA_integer_, length(h$cells)); s <- NA_character_ }; maps <- cbind(maps, v); sensor[i] <- s
  }
  if (failed && all(is.na(sensor))) stop("no week could be read"); if (failed) message(failed, " requests for chlorophyll failed; the other weeks are up to date")
  w$sensor <- sensor; last <- max(c(which(!is.na(sensor)), 0)); if (!last) stop("no composite has data"); w <- w[seq_len(last), ]; maps <- maps[, seq_len(last), drop = FALSE]; dimnames(maps) <- list(NULL, format(w$from))
  message("Chlorophyll to ", w$to[last], ", ", sum(is.na(w$sensor)), " weeks without data"); save_atomic(list(weeks = w, maps = maps, places = chl_season(maps, w, h), built = Sys.time()), f)
}
chl_season <- function(maps, w, h) { p <- chl_places(maps, h$mean[, w$k, drop = FALSE], h$px); r <- h$range[match(paste(w$k[p$week], p$region), paste(h$range$k, h$range$region)), c("lo", "hi")]; cbind(w[p$week, c("from", "to", "k", "sensor")], p[-1], r, row.names = NULL) }

# Around a point, from composites that had ended by `day`: the latest one, and the mean change over those that lie in the last 30 days.
# `key`: use the whole area instead, for records whose exact place is hidden.
chl_at <- function(chl, h, lat, lon, day, key = NULL) {
  w <- chl$weeks; k <- which(w$to <= day & w$from > day - 30); if (!length(k)) return(NULL)
  if (is.null(key)) { p <- h$px; p <- p[111.2 * sqrt((p$lat - lat)^2 + ((p$lon - lon) * cos(lat * pi / 180))^2) <= CHL$near_km, ]; if (!nrow(p)) return(NULL); p$region <- p$area <- "here" ; d <- chl_places(chl$maps[, k, drop = FALSE], h$mean[, w$k[k], drop = FALSE], p); d <- d[d$region == "coast", ] }
  else { d <- chl$places; d <- d[d$region == key & d$from %in% w$from[k], ]; d$week <- match(d$from, w$from[k]) }
  d$from <- w$from[k][d$week]; d$to <- w$to[k][d$week]; d$sensor <- w$sensor[k][d$week]; ok <- !is.na(d$change); last <- if (any(ok)) d[max(which(ok)), ]
  list(last = last, weeks = sum(ok), of = nrow(d), month = if (any(ok)) 10^(mean(d$change[ok]) / 1000), seen = d$seen, cells = d$of[1])
}
