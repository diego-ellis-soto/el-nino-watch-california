source(file.path(root, "R", "water.R")); source(file.path(root, "R", "i18n.R"))
suppressWarnings(suppressPackageStartupMessages({ library(plotly); library(leaflet) }))
source(file.path(root, "R", "charts.R")); source(file.path(root, "R", "map.R"))

# ---- Local areas
test_that("known places fall in the right local area", {
  p <- place_at(c(41.75, 39.44, 38.32, 37.70, 36.62, 35.17, 34.41, 33.99, 33.61, 32.72, 37.80),
                c(-124.2, -123.8, -123.06, -123.0, -121.9, -120.74, -119.69, -118.5, -117.93, -117.26, -122.27))
  expect_equal(p$area, c("humboldt", "mendocino", "sonoma_marin", "sonoma_marin", "monterey_bay", "big_sur_slo",
                         "santa_barbara", "los_angeles", "orange", "san_diego", "sf_bay"))
  expect_equal(p$region, CFG$areas$region[match(p$area, CFG$areas$key)])
})
test_that("places outside California, and records without a position, have no area", {
  expect_true(all(is.na(place_at(c(31.86, 43.4), c(-116.63, -124.3))$area)))
  expect_true(is.na(area_of("north", NA_real_, NA_real_)))
})
test_that("no two local areas overlap, so nothing is counted twice", {
  g <- expand.grid(lat = seq(32.45, 42.05, .05), lon = seq(-125.95, -116.05, .05)); a <- CFG$areas
  for (r in unique(a$region)) {
    b <- a[a$region == r, ]
    hits <- rowSums(vapply(seq_len(nrow(b)), function(i) g$lat >= b$lat_min[i] & g$lat < b$lat_max[i] & g$lon >= b$lon_min[i] & g$lon < b$lon_max[i], logical(nrow(g))))
    expect_lte(max(hits), 1)
  }
})
test_that("people and records of a local area are asked for with the same box", {
  q <- project_query("monterey_bay"); a <- CFG$areas[CFG$areas$key == "monterey_bay", ]
  expect_equal(q$place_id, as.character(CFG$regions$place_id[CFG$regions$key == "central"]))
  expect_equal(c(q$swlat, q$nelat, q$swlng, q$nelng), c(a$lat_min, a$lat_max, a$lon_min, a$lon_max))
  expect_null(project_query("central")$swlat)
})
test_that("a local area uses its own reports and its own people", {
  r <- as_reports(rbind(make_dead(60, region = "monterey_bay"), baseline(6, region = "monterey_bay")))
  s <- find_spikes(r, make_effort(region = "monterey_bay"), W, "monterey_bay")
  expect_true(s$flag); expect_equal(s$ratio, 10, tolerance = 0.03)
})
test_that("a place with too few people in earlier years leaves a gap in the chart, not a false range", {
  e <- make_effort(region = "mendocino"); e$n[e$date < as.Date("2026-06-01")] <- 0
  expect_silent(d <- weekly_rate(as_reports(make_dead(20, region = "mendocino")), e, "birds", as.Date("2026-07-01"), as.Date("2026-12-19"), "mendocino"))
  expect_true(all(is.na(d$lo))); expect_true(all(is.na(d$hi))); expect_false(any(is.infinite(c(d$lo, d$hi))))
})

test_that("water temperature is left out inside San Francisco Bay, and only there", {
  bay <- data.frame(lat = c(37.80, 37.87, 37.46, 37.97, 38.10, 37.62), lon = c(-122.26, -122.32, -122.00, -122.49, -122.26, -122.38))       # Oakland, Berkeley, Alviso, San Rafael, Vallejo, SFO
  sea <- data.frame(lat = c(37.76, 37.79, 37.60, 37.47, 37.90, 38.31, 36.60, 37.25), lon = c(-122.512, -122.485, -122.50, -122.447, -122.64, -123.05, -121.89, -122.41))
  expect_true(all(in_sf_bay(bay$lat, bay$lon))); expect_false(any(in_sf_bay(sea$lat, sea$lon))); expect_false(in_sf_bay(NA_real_, NA_real_))
  expect_equal(false_warmth(c(37.775, 37.775, 37.625, 37.625, 36.6, 34), c(-122.675, -122.725, -122.575, -122.625, -121.9, -119)), c(TRUE, FALSE, TRUE, FALSE, FALSE, FALSE))
  g <- crop_template(); m <- matrix(4, terra::ncell(g), 1, dimnames = list(NULL, "2026-12-01"))
  expect_true(all(is.na(ssta_at(bay$lon, bay$lat, rep(as.Date("2026-12-01"), 6), m)))); expect_equal(ssta_at(sea$lon, sea$lat, rep(as.Date("2026-12-01"), 8), m), rep(4, 8))
})

# ---- Beach tests
test_that("each state limit works on its own, and a missing count is never over", {
  expect_equal(over_limit(c(105, 104, NA, NA, NA, NA, NA), c(NA, NA, 401, 400, 101, 100, NA), c(NA, NA, NA, NA, 1001, 1001, 10001)),
               c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE, TRUE))
  expect_false(over_limit(NA, NA, NA)); expect_false(over_limit(10, NA, 9000))
})
test_that("a beach is named by its code, else by a listed station within 150 m", {
  s <- data.frame(site = c("A1", "B2"), county = "Marin", beach = c("Alpha", "Beta"), spot = c("north", "south"), lat = c(38, 38.1), lon = c(-122.9, -122.9))
  d <- data.frame(site = c("A1", "b-2", "far"), county = "Marin", lat = c(NA, 38.1005, 38.2), lon = c(NA, -122.9, -122.9))
  n <- name_sites(d, s); expect_equal(n$name, c("Alpha", "Beta", NA)); expect_equal(n$spot, c("north", "south", NA))
})

# ---- Pier samples
pier <- function(date, algae, toxin, site = "P") data.frame(site = site, name = site, date = as.Date(date), lat = 36, lon = -121, toxin = toxin, algae = algae, region = "central", area = "monterey_bay")
test_that("the latest algae count and the latest toxin result can be from different days", {
  z <- latest_samples(pier(c("2026-12-01", "2026-12-08", "2026-12-15"), c(500, NA, 20000), c(0.1, 0.7, NA)))
  expect_equal(c(z$algae, z$toxin), c(20000, 0.7)); expect_equal(z$toxin_date, as.Date("2026-12-08")); expect_true(z$over)
  z <- latest_samples(pier("2026-12-01", NA, 0.2)); expect_true(is.na(z$algae)); expect_false(z$over)
  expect_null(latest_samples(NULL)); expect_null(latest_samples(pier("2026-12-01", 1, 1)[0, ]))
})
test_that("the last toxin result stops at the day shown and takes the highest of that day", {
  k <- rbind(pier(c("2026-12-01", "2026-12-08", "2026-12-15"), 1, c(0.1, 0.7, NA), "A"), pier(c("2026-12-08", "2026-12-09"), 1, c(0, 0.2), "B"))
  at <- function(day) last_toxin(k, as.Date(day))
  expect_equal(c(at("2026-12-24")$name, at("2026-12-24")$toxin), c("B", "0.2")); expect_equal(c(at("2026-12-08")$name, at("2026-12-08")$toxin), c("A", "0.7"))
  expect_equal(at("2026-12-07")$toxin, 0.1); expect_null(at("2026-11-30")); expect_null(last_toxin(k[0, ], as.Date("2026-12-24")))
})
test_that("a sample tested only for toxin still shows in the chart", {
  L <- function(k, ...) tr(k, "en", ...); p <- plotly_build(chart_piers(pier(c("2026-12-01", "2026-12-08"), c(NA, 20000), c(0.7, NA)), L, "en"))
  expect_setequal(vapply(p$x$data, `[[`, "", "name"), c(L("bl_high"), L("bl_none_counted"), L("bl_toxin")))
})

# ---- When a source is down
test_that("a source that fails keeps its earlier copy, and the others are still updated", {
  real <- mget(c("fetch_beaches", "fetch_piers", "fetch_bloom"), envir = globalenv()); on.exit(list2env(real, globalenv()))
  assign("fetch_beaches", function(...) stop("down"), envir = globalenv())
  assign("fetch_piers", function(...) "new piers", envir = globalenv()); assign("fetch_bloom", function(...) "new bloom", envir = globalenv())
  dir <- tempfile(); dir.create(dir); saveRDS(list(beaches = "old beaches", piers = "old piers"), file.path(dir, "water.rds"))
  expect_message(refresh_water(dir), "not updated"); w <- readRDS(file.path(dir, "water.rds"))
  expect_equal(c(w$beaches, w$piers, w$bloom), c("old beaches", "new piers", "new bloom"))
})

# ---- Map
test_that("sea colours follow the scale, and land or missing cells stay clear", {
  g <- terra::rast(xmin = -126, xmax = -118, ymin = 33, ymax = 41, ncols = 40, nrows = 40, crs = "EPSG:4326")
  v <- rep(NA_real_, 1600); col <- rep(1:40, 40); v[col > 10 & col <= 18] <- 6; v[col > 18 & col <= 26] <- -6
  px <- png::readPNG(jsonlite::base64_dec(sub("^data:image/png;base64,", "", sea_picture(v, g, SSTA_RAMP, c(-6, 6)))))
  at <- function(lon) px[round(dim(px)[1] / 2), round((lon + 126) / 8 * dim(px)[2]), ]
  warm <- at(-123.2); cold <- at(-121.6)
  expect_gt(warm[1], warm[3]); expect_gt(cold[3], cold[1]); expect_equal(warm[4], 1); expect_equal(at(-119)[4], 0)
})
test_that("water samples are dark over the limit, light within it, and grey when old", {
  i <- sample_icon("drop", c(TRUE, FALSE, TRUE, FALSE), c(FALSE, FALSE, TRUE, TRUE)); f <- utils::URLdecode(i$iconUrl)
  expect_match(f[1], "#86198f' stroke='#fff"); expect_match(f[2], "#f6e3f8"); expect_match(f[3], "#c3c9ce"); expect_equal(f[3], f[4])
})
test_that("the stripes in the header are whole weeks, counted back from the newest day", {
  day <- as.Date("2026-12-24") - 0:29; sst <- rbind(data.frame(product = "ssta", date = day, region = "coast", value = rep(c(5, 3, 1, NA, 2), c(7, 7, 7, 1, 8))), data.frame(product = "sst", date = day, region = "coast", value = 17), data.frame(product = "ssta", date = day, region = "north", value = 0))
  w <- weekly_water(sst, "coast"); expect_equal(w$value, c(1, 3, 5)); expect_equal(max(w$from), as.Date("2026-12-18")); expect_equal(as.numeric(diff(w$from)), c(7, 7))      # the week with a missing day and the last two days are left out
  expect_null(weekly_water(sst, "south")); expect_equal(weekly_water(sst, "north")$value, rep(0, 4))
})
