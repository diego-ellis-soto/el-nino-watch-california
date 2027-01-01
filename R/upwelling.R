# upwelling.R - how much deep water rises along the coast, and how much nitrate it brings.
#
# Two daily indices by Jacox et al. (2018), one value for each degree of latitude, averaged from the shore to 75 km out:
#   CUTI    water that rises, m3 per second for each metre of coast (written m2/s). Below 0 the water sinks
#   BEUTI   nitrate that comes up with it, mmol per second for each metre of coast
# They are not the same: when the deep water is warm it holds little nitrate, so strong upwelling can bring almost no food.
# Read from the author's own files, updated about once a month, two to three weeks behind. NOAA's copy is the fallback.

UPWELL <- list(url = "https://mjacox.com/wp-content/uploads/%s_daily.csv", page = "https://mjacox.com/upwelling-indices/",
               copy = "https://upwell.pfeg.noaa.gov/erddap/griddap/erd%sdaily.csv0?%s%%5B(1988-01-01):1:(last)%%5D%%5B(31):1:(47)%%5D",
               bands = 32:42, years = 1988:2025, min_days = 24L)      # a 30-day mean needs 24 days
# Bands of one degree centred on whole latitudes: 37 covers 36.5 to 37.5. Those that touch each area.
UPWELL_BANDS <- list(humboldt = 40:42, mendocino = 39:40, sonoma_marin = 38, sf_bay = 37:38, monterey_bay = 37, big_sur_slo = 35:36,
                     santa_barbara = 34, los_angeles = 34, orange = 33:34, san_diego = 33)
bands_of <- function(key, cfg = CFG) sort(unique(unlist(if (key %in% names(UPWELL_BANDS)) UPWELL_BANDS[key] else if (key == "coast") UPWELL_BANDS else UPWELL_BANDS[cfg$areas$key[cfg$areas$region == key]])))

# A matrix of days and bands
read_index <- function(file) {
  d <- utils::read.csv(file, check.names = FALSE); days <- as.Date(sprintf("%d-%02d-%02d", d$year, d$month, d$day)); m <- as.matrix(d[paste0(UPWELL$bands, "N")])
  dimnames(m) <- list(format(days), UPWELL$bands); m[!is.finite(m) | abs(m) > 9000] <- NA; stopifnot(nrow(m) > 13000, !anyDuplicated(days), !is.unsorted(days)); m
}
fetch_index <- function(what, cfg = CFG) {
  own <- function() { f <- get_file(sprintf(UPWELL$url, what), ".csv", cfg); if (is.null(f)) stop("file not found"); on.exit(unlink(f)); read_index(f) }
  copy <- function(e) { message(what, ": ", conditionMessage(e), ". Trying NOAA's copy"); f <- get_file(sprintf(UPWELL$copy, what, what), ".csv", cfg, 300); if (is.null(f)) stop("file not found"); on.exit(unlink(f))
    d <- utils::read.csv(f, header = FALSE, col.names = c("day", "lat", "v"), na.strings = "NaN"); d$day <- substr(d$day, 1, 10); w <- tapply(as.numeric(d$v), list(d$day, d$lat), mean); w[, as.character(UPWELL$bands)] }
  tryCatch(own(), error = copy)
}
# The two indices are fetched together, so that they always end on the same day
refresh_upwell <- function(dir = "data", cfg = CFG) {
  m <- lapply(c(cuti = "CUTI", beuti = "BEUTI"), fetch_index, cfg = cfg); days <- intersect(rownames(m$cuti), rownames(m$beuti)); f <- data_file("upwelling.rds", dir); old <- if (file.exists(f)) readRDS(f)
  if (!is.null(old) && max(days) < max(rownames(old$cuti))) stop("the source ends earlier than the copy here")
  save_atomic(list(cuti = m$cuti[days, ], beuti = m$beuti[days, ], built = Sys.time()), f)
}

# Mean of the last `n` days for one place, up to each day
trailing <- function(m, bands, n = 30L, need = UPWELL$min_days) {
  v <- rowMeans(m[, as.character(bands), drop = FALSE], na.rm = TRUE); ok <- !is.nan(v); v[!ok] <- 0; s <- cumsum(v); k <- cumsum(ok); lag <- function(x) c(rep(0, n), head(x, -n))
  days <- k - lag(k); out <- ifelse(days >= need & seq_along(v) >= n, (s - lag(s)) / days, NA); setNames(out, rownames(m))
}
# This year against the same 30 days of the years 1988 to 2025: their median, and the range that holds 8 in 10 of them
upwell_series <- function(m, key, from, n = 30L, rule = UPWELL) {
  t <- trailing(m, bands_of(key), n); days <- as.Date(names(t)); now <- which(days >= from)
  md <- format(days, "%m-%d"); past <- as.integer(format(days, "%Y")) %in% rule$years & days < from; by <- split(t[past], md[past])
  q <- function(p) vapply(md[now], function(k) { x <- by[[if (k == "02-29") "02-28" else k]]; if (sum(!is.na(x)) < 20) NA_real_ else stats::quantile(x, p, na.rm = TRUE, names = FALSE) }, 0, USE.NAMES = FALSE)
  count <- function(f) vapply(seq_along(now), function(i) { x <- by[[if (md[now[i]] == "02-29") "02-28" else md[now[i]]]]; sum(f(x, t[now[i]]), na.rm = TRUE) }, 0L)      # years with less, and with more
  data.frame(date = days[now], now = unname(t[now]), mid = q(.5), lo = q(.1), hi = q(.9), below = count(`<`), above = count(`>`), years = length(rule$years))
}
# Low or high for the time of year: outside the range that holds 8 in 10 earlier years
level_of <- function(now, lo, hi) ifelse(is.na(now) | is.na(lo), NA, ifelse(now < lo, "low", ifelse(now > hi, "high", "usual")))

# What the water did up to one day: that day, and means of the 7 and 30 days that end on it. Nothing later is used.
upwell_at <- function(u, key, day) {
  k <- as.Date(rownames(u$cuti)); have <- k <= day; if (!any(have)) return(NULL); b <- as.character(bands_of(key)); last <- max(k[have])
  one <- function(m, n) { i <- which(k > day - n & k <= day); v <- rowMeans(m[i, b, drop = FALSE], na.rm = TRUE); v <- v[!is.nan(v)]; c(value = if (length(v)) mean(v) else NA, days = length(v)) }
  usual <- function(m) { x <- upwell_series(m, key, last); x[x$date == last, ] }
  list(last = last, bands = bands_of(key), cuti = lapply(c(1, 7, 30), one, m = u$cuti), beuti = lapply(c(1, 7, 30), one, m = u$beuti), usual = if (day - last <= 6) list(cuti = usual(u$cuti), beuti = usual(u$beuti)))
}
