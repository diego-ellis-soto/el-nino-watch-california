# rain.R - monthly rain in the counties on the ocean, and the El Niño and La Niña periods since 1950.
#
# Rain is NOAA's county record (nClimDiv), finished months only. NOAA adds a month around the 10th of the next one.
# Its daily county files are quicker, but for 1 to 27 December 2026 they were about a fifth too low when compared with the
# PRISM rain maps, and NOAA corrects them only with the final month. So they are not used.

RAIN <- list(url = "https://www.ncei.noaa.gov/access/monitoring/climate-at-a-glance/county/time-series/CA-%03d/pcp/1/0/%d-%d.csv", from = 1950L, normal = 1991:2020,
             page = "https://www.ncei.noaa.gov/access/monitoring/climate-at-a-glance/county/time-series", roni = "https://www.cpc.ncep.noaa.gov/data/indices/RONI.ascii.txt",
             index = "https://www.cpc.ncep.noaa.gov/products/analysis_monitoring/enso/roni/")
# The 15 counties on the ocean, north to south: official number (FIPS), name, and land in km2 (US Census 2020)
COUNTIES <- utils::read.csv(strip.white = TRUE, text = "
  id, name, km2
  15, Del Norte, 2606
  23, Humboldt, 9242
  45, Mendocino, 9083
  97, Sonoma, 4081
  41, Marin, 1348
  75, San Francisco, 122
  81, San Mateo, 1162
  87, Santa Cruz, 1153
  53, Monterey, 8500
  79, San Luis Obispo, 8549
  83, Santa Barbara, 7081
  111, Ventura, 4768
  37, Los Angeles, 10513
  59, Orange, 2053
  73, San Diego, 10904")
# The counties of each local area. Big Sur lies in Monterey County, which therefore counts in two areas, but only once in a region.
RAIN_COUNTIES <- list(humboldt = c(15, 23), mendocino = 45, sonoma_marin = c(97, 41), sf_bay = c(75, 81), monterey_bay = c(87, 53), big_sur_slo = c(53, 79),
                      santa_barbara = c(83, 111), los_angeles = 37, orange = 59, san_diego = 73)
counties_of <- function(key, cfg = CFG) COUNTIES$id[COUNTIES$id %in% unlist(if (key == "coast") RAIN_COUNTIES else if (key %in% names(RAIN_COUNTIES)) RAIN_COUNTIES[key] else RAIN_COUNTIES[cfg$areas$key[cfg$areas$region == key]])]

# One county: millimetres, named by month. Stops when the answer is for another county, in another unit, or has a gap.
read_rain <- function(x, id) {
  if (!any(grepl(paste(COUNTIES$name[COUNTIES$id == id], "County, California Precipitation"), x[1:3], fixed = TRUE)) || !any(grepl("Units: Inches", x[1:3], fixed = TRUE))) stop("unexpected answer for county ", id)
  d <- utils::read.csv(text = grep("^[0-9]{6},", x, value = TRUE), header = FALSE, colClasses = c("character", "numeric")); month <- as.Date(paste0(d[[1]], "01"), "%Y%m%d")
  stopifnot(length(month) > 900, identical(month, seq(as.Date(paste0(RAIN$from, "-01-01")), by = "month", length.out = length(month)))); setNames(ifelse(d[[2]] < 0, NA, round(25.4 * d[[2]], 1)), format(month))
}
# NOAA answers "not found" for a year that has no finished month yet. So at the start of a year, the year before is asked for.
fetch_rain <- function(id, cfg = CFG, today = today_ca()) {
  for (to in as.integer(format(today, "%Y")) - 0:1) if (!is.null(f <- get_file(sprintf(RAIN$url, id, RAIN$from, to), ".csv", cfg, 40, 2))) break
  if (is.null(f)) stop("no rain record for county ", id); on.exit(unlink(f)); read_rain(readLines(f, warn = FALSE), id)
}

# NOAA's index of the tropical Pacific for every three months (RONI), under the month in the middle
SEASONS <- c("DJF", "JFM", "FMA", "MAM", "AMJ", "MJJ", "JJA", "JAS", "ASO", "SON", "OND", "NDJ")
read_roni <- function(x) { p <- strsplit(trimws(x), " +"); p <- do.call(rbind, p[vapply(p, function(v) length(v) == 3 && v[1] %in% SEASONS, NA)]); stopifnot(NROW(p) > 900)
  data.frame(month = as.Date(sprintf("%s-%02d-01", p[, 2], match(p[, 1], SEASONS))), roni = as.numeric(p[, 3])) }
fetch_roni <- function(cfg = CFG) { f <- get_file(RAIN$roni, ".txt", cfg, 40, 2); if (is.null(f)) stop("file not found"); on.exit(unlink(f)); read_roni(readLines(f, warn = FALSE)) }
# El Niño (1) and La Niña (-1) as NOAA lists them: 0.5 °C or more from normal in at least five seasons in a row. NOAA rounds to one decimal first, so 0.45 counts
enso_periods <- function(d) {
  if (is.null(d)) return(data.frame(from = as.Date(character()), to = as.Date(character()), side = numeric())); r <- rle(ifelse(d$roni > .449, 1, ifelse(d$roni < -.449, -1, 0))); to <- cumsum(r$lengths); i <- r$values != 0 & r$lengths >= 5
  data.frame(from = d$month[(to - r$lengths + 1)[i]], to = d$month[to[i]], side = r$values[i])
}
enso_side <- function(month, p) vapply(month, function(m) c(p$side[p$from <= m & p$to >= m], 0)[1], 0)      # of any month, 0 when neither

# One county shows whether NOAA has added a month. Only then are all counties downloaded, from 1950 on, because NOAA also corrects earlier months.
refresh_rain <- function(dir = "data", cfg = CFG, today = today_ca()) {
  f <- data_file("rain.rds", dir); old <- if (file.exists(f)) readRDS(f); id <- COUNTIES$id; one <- fetch_rain(id[1], cfg, today); mm <- old$mm
  if (is.null(mm) || !identical(colnames(mm), as.character(id)) || max(names(one)) > max(rownames(mm))) {
    every <- c(list(one), lapply(id[-1], fetch_rain, cfg = cfg, today = today)); months <- Reduce(intersect, lapply(every, names)); mm <- vapply(every, `[`, numeric(length(months)), months); dimnames(mm) <- list(months, id)
    message("Rain to ", max(months))
  }
  roni <- tryCatch(fetch_roni(cfg), error = function(e) { message("El Niño index: ", conditionMessage(e)); old$roni })
  save_atomic(list(mm = mm, roni = roni, built = Sys.time()), f)
}

# One place, month by month: rain in mm (average of its counties, by land area), the normal for the time of year, and the difference
rain_at <- function(r, key) {
  i <- match(counties_of(key), COUNTIES$id); w <- COUNTIES$km2[i]; v <- unname((r$mm[, i, drop = FALSE] %*% w)[, 1]) / sum(w); month <- as.Date(rownames(r$mm)); k <- format(month, "%m"); n <- as.integer(format(month, "%Y")) %in% RAIN$normal
  normal <- as.numeric(tapply(v[n], k[n], mean)[k]); data.frame(month = month, value = v, normal = normal, diff = v - normal)
}
