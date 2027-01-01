# Marine heatwaves, chlorophyll, upwelling and the environmental context, on made-up data with a known answer
for (f in c("heat", "chlorophyll", "upwelling", "context")) source(file.path(root, "R", paste0(f, ".R")))
DAYS <- as.Date("2026-07-01") + 0:59
hot_on <- function(..., k = 1, n = 60) { v <- rep(0, n); for (r in list(...)) v[r] <- k; as.raw(v) }
as_cells <- function(..., days = DAYS) { m <- rbind(...); dimnames(m) <- list(NULL, format(days)); m }
two_cells <- data.frame(lat = c(36.6, 36.7), lon = -122, region = "central", area = "monterey_bay")

# ---- Marine heatwaves
test_that("a prolonged warm event is one event: its length, peak and degree-days belong to one place", {
  warm <- c(rep(.2, 20), 1:20 / 10, rep(2, 20)); e <- heat_events(hot_on(21:60), DAYS, warm)
  expect_equal(nrow(e), 1); expect_equal(e$from, DAYS[21]); expect_equal(e$days, 40); expect_true(e$ongoing); expect_false(e$open)
  expect_equal(e$peak, 2); expect_equal(e$peak_day, DAYS[40]); expect_equal(e$degree_days, sum(warm[21:60]))
  expect_equal(unname(heat_days(as_cells(hot_on(21:60)))[1, ]), c(rep(0, 24), 5:40))            # not a heatwave before its fifth day
})
test_that("an isolated hot day is never a heatwave, however hot", {
  v <- hot_on(30, k = 5); expect_equal(nrow(heat_events(v, DAYS, ifelse(as.integer(v) > 0, 9, 0))), 0); expect_true(all(heat_days(as_cells(v)) == 0))
  expect_equal(nrow(heat_events(hot_on(30:33), DAYS)), 0)                                       # nor are four days
  m <- as_cells(v, v); s <- heat_shares(m, heat_days(m), two_cells); expect_true(all(s$share == 0)); expect_true(all(s$cells == 2))
})
test_that("a break of up to two days does not end an event when five more days follow", {
  n <- function(...) heat_events(hot_on(...), DAYS)$days
  expect_equal(n(10:14, 17:21), 12); expect_equal(n(10:14, 18:22), c(5, 5)); expect_equal(n(10:14, 17:19), 5)
  e <- heat_events(hot_on(10:14, 40:60), DAYS); expect_equal(e$ongoing, c(FALSE, TRUE)); expect_true(heat_events(hot_on(1:9), DAYS)$open)
})
test_that("a day without a file is a break, never a warm day and never a cool one", {
  m <- as_cells(hot_on(1:60))[, -(20:22), drop = FALSE]; f <- every_day(m); expect_equal(ncol(f), 60); expect_true(all(f[, 20:22] == NO_HEAT_DATA))
  expect_equal(heat_events(f[1, ], DAYS)$days, c(19, 38)); s <- heat_shares(f, heat_days(f), two_cells[1, ]); s <- s[s$region == "coast", ]
  expect_equal(s$cells[19:23], c(1, 0, 0, 0, 1)); expect_true(all(is.nan(s$share[20:22]) | is.na(s$share[20:22])))
})
test_that("days are not added up over places", {
  m <- as_cells(hot_on(51:60), hot_on(51:60)); s <- tail(heat_shares(m, heat_days(m), two_cells), 1); expect_equal(c(s$typical, s$longest), c(10, 10)); expect_equal(s$share, 1)
})
test_that("what is shown for a day does not change when later days arrive", {
  m <- as_cells(hot_on(5:12, 15:30, 34:36, 38:50)); full <- heat_days(m); for (k in c(6, 13, 20, 33, 37, 45)) expect_equal(heat_days(m[, 1:k, drop = FALSE])[1, k], full[1, k])
  h <- list(days = DAYS, category = m); expect_equal(heat_on(h, 1, DAYS[20])$days, 16); expect_equal(heat_on(h, 1, DAYS[20])$week, list(hot = 6L, days = 7L)); expect_null(heat_on(h, 1, DAYS[1] - 1))
})
test_that("NOAA's count of warm days becomes a heatwave on the fifth day, and an event without temperature stays one row", {
  p <- matrix(1:8, 2); expect_equal(event_days(p), matrix(c(0, 0, 0, 0, 5, 6, 7, 8), 2)); expect_true(is.na(event_days(c(NA, 3L))[1]))
  own <- as_cells(hot_on(41:60), hot_on(59:60)); noaa <- matrix(c(20L, 2L), 2, dimnames = list(NULL, format(DAYS[60]))); expect_equal(unname(best_durations(own, noaa, 1:2)[, 60]), c(20, 0))
  e <- heat_events(hot_on(41:60), DAYS); expect_equal(nrow(e), 1); expect_true(is.na(e$peak)); expect_true(is.na(e$degree_days)); expect_equal(e$days, 20)
})
test_that("29 February takes the mean of its neighbours, and later days keep their own values", {
  n <- list(mean = matrix(1:365 * 100, 1), high = matrix(1:365 * 100 + 50, 1)); at <- function(d) heat_normal_at(n, 1, as.Date(d))$mean
  expect_equal(at(c("2023-03-01", "2024-02-28", "2024-02-29", "2024-03-01", "2024-12-31", "2026-12-31")), c(60, 59, 59.5, 60, 365, 365))
})

# ---- Chlorophyll
ten <- data.frame(row = 1:10, lat = 36.6, lon = -122, region = "central", area = "monterey_bay")
test_that("with too little water in view a week stays blank, and cloud is never zero", {
  x <- matrix(NA_integer_, 10, 3); x[1:2, 1] <- 0L; x[1:3, 2] <- 0L; usual <- matrix(as.integer(1000 * log10(2)), 10, 3)
  p <- chl_places(x, usual, ten); p <- p[p$region == "monterey_bay", ]; expect_equal(p$seen, c(.2, .3, 0)); expect_equal(p$cells, c(2L, 3L, 0L))
  expect_true(all(is.na(p$change[c(1, 3)]))); expect_true(all(is.na(p$value[c(1, 3)]))); expect_equal(p$value[2], 1); expect_equal(from_log(p$change[2]), .5, tolerance = .01)
  expect_true(all(is.na(to_log(c(0, -1, NA, NaN, 999)))))
})
test_that("each week is compared on the cells that were seen, on a log scale", {
  usual <- matrix(c(rep(1000L, 5), rep(0L, 5)), 10, 1); x <- usual; x[1:5, 1] <- NA      # the richer half is under cloud: that is not a drop
  p <- chl_places(x, usual, ten)[1, ]; expect_equal(p$change, 0); expect_equal(c(p$value, p$usual), c(1, 1))
  half <- chl_places(usual - 301L, usual, ten)[1, "change"]; twice <- chl_places(usual + 301L, usual, ten)[1, "change"]; expect_equal(half, -twice)
})
test_that("near a record only composites that had ended by that day count", {
  w <- chl_weeks(2026); w <- w[w$from >= as.Date("2026-11-01"), ][1:6, ]; w$sensor <- "n20"; maps <- matrix(rep(c(0L, 0L, 0L, 0L, 5000L, 5000L), each = 10), 10)
  h <- list(px = ten, mean = matrix(0L, 10, 52)); a <- chl_at(list(weeks = w, maps = maps), h, 36.6, -122, w$to[5] - 1); expect_equal(a$last$to, w$to[4]); expect_equal(a$month, 1); expect_true(all(w$to[1:4] <= w$to[5] - 1))
  expect_equal(from_log(chl_at(list(weeks = w, maps = maps), h, 36.6, -122, w$to[5])$last$change), 1e5); expect_null(chl_at(list(weeks = w, maps = maps), h, 40, -124, w$to[5]))
})

# ---- Upwelling
long <- as.Date("1988-01-01") + 0:14000; long <- long[long <= as.Date("2026-04-30")]
index <- function(v) matrix(v, length(long), length(UPWELL$bands), dimnames = list(format(long), UPWELL$bands))
test_that("water and nitrate stay apart, and each area takes its own latitudes", {
  expect_equal(bands_of("monterey_bay"), 37); expect_equal(bands_of("coast"), 33:42); expect_equal(bands_of("south"), 33:34); expect_setequal(names(UPWELL_BANDS), CFG$areas$key)
  u <- list(cuti = index(1), beuti = index(0)); x <- upwell_at(u, "monterey_bay", max(long)); expect_equal(x$cuti[[3]][["value"]], 1); expect_equal(x$beuti[[3]][["value"]], 0)
})
test_that("a mean of 30 days needs 24 of them, and later days are not used", {
  m <- index(1); m[length(long) - 0:6, ] <- NA; expect_true(is.na(tail(trailing(m, 37), 1))); expect_equal(tail(trailing(m, 37), 2)[[1]], 1)
  m <- index(1); m[length(long), ] <- 100; x <- upwell_at(list(cuti = m, beuti = m), "monterey_bay", max(long) - 1); expect_equal(x$last, max(long) - 1); expect_equal(x$cuti[[1]][["value"]], 1)
  late <- upwell_at(list(cuti = m, beuti = m), "monterey_bay", max(long) + 20); expect_equal(late$last, max(long)); expect_true(is.na(late$cuti[[1]][["value"]])); expect_null(late$usual)      # the index ends before the record
})
test_that("the usual range comes from the same dates of 1988 to 2025", {
  y <- as.integer(format(long, "%Y")); s <- upwell_series(index(ifelse(y == 2026, 5, y - 1987)), "monterey_bay", as.Date("2026-04-01")); z <- tail(s, 1); expect_equal(z$now, 5); expect_equal(z$mid, 19.5); expect_equal(c(z$below, z$above), c(4, 33))
})

# ---- Environmental context
test_that("the context of a record uses its own cell and nothing later", {
  days <- DAYS; px <- data.frame(cell = 1:2, two_cells); t <- matrix(rep(1:60, each = 2), 2, dimnames = list(NULL, format(days)))
  sst <- data.frame(product = "ssta", region = "monterey_bay", date = days, value = -1); d <- list(px = px, maps = t, sst = sst, heat = list(days = days, category = as_cells(hot_on(11:60), hot_on(11:60)), share = data.frame(region = "monterey_bay", date = days, share = .4, typical = 7)))
  x <- context_at(d, 36.61, -122, "monterey_bay", days[30]); expect_equal(vapply(x$temp$means, `[[`, 0, "value"), c(30, 27, 15.5)); expect_equal(x$heat$days, 20); expect_equal(x$temp$last, days[30])
  expect_equal(context_at(d, 36.61, -122, "monterey_bay", days[60] + 3)$temp$means[[2]], list(value = 58.5, days = 4L, of = 7)); expect_null(x$chl); expect_null(x$upwell)
  h <- context_at(d, 36.61, -122, "monterey_bay", days[30], hidden = TRUE); expect_null(h$cell); expect_equal(h$temp$means[[1]]$value, -1); expect_equal(h$heat$share, .4)      # a hidden place: the mean of the whole area
  expect_null(context_at(d, 30, -140, NA, days[30]))
})

# ---- A source that does not answer
test_that("when a source is down its last good data stay, the attempt is noted and the others go on", {
  dir <- tempfile("down"); dir.create(dir); on.exit(unlink(dir, recursive = TRUE)); f <- file.path(dir, "upwelling.rds"); saveRDS("good", f); before <- file.mtime(f)
  expect_message(ok <- update_source("upwell", dir, function() stop("Timeout was reached")), "upwell failed: Timeout"); expect_false(ok); expect_equal(readRDS(f), "good"); expect_equal(file.mtime(f), before)
  s <- readRDS(file.path(dir, "status.rds")); expect_false(s$upwell$ok); expect_match(s$upwell$problem, "Timeout"); expect_true(update_source("chl", dir, function() saveRDS("new", file.path(dir, "chl.rds")))); s <- readRDS(file.path(dir, "status.rds")); expect_true(s$chl$ok); expect_false(s$upwell$ok)
  expect_true(update_source("upwell", dir, function() saveRDS("better", f))); expect_true(readRDS(file.path(dir, "status.rds"))$upwell$ok)
})
test_that("a chlorophyll server that stays silent holds up the other sources for a minute at most", {
  free <- NULL; for (port in sample(20000:40000, 20)) if (is.null(free)) free <- tryCatch({ s <- serverSocket(port); port }, error = function(e) NULL)      # takes the call and never answers
  took <- system.time(expect_error(get_file(sprintf("http://127.0.0.1:%d/", free), seconds = 1, times = 2), "Timeout|timed out"))[["elapsed"]]; close(s); expect_gt(took, 2); expect_lt(took, 15)
  dir <- tempfile("silent"); dir.create(dir); real <- get("get_file", envir = globalenv()); on.exit({ assign("get_file", real, envir = globalenv()); unlink(dir, recursive = TRUE) })
  saveRDS(list(), file.path(dir, "history_chl.rds")); saveRDS("good", file.path(dir, "chl.rds")); waits <- numeric()
  assign("get_file", function(url, ext, cfg, seconds = formals(real)$seconds, times = formals(real)$times) { waits <<- c(waits, seconds * times); stop("Timeout was reached") }, envir = globalenv())
  expect_error(suppressMessages(refresh_chl(dir)), "does not answer"); expect_length(waits, length(CHL$sets)); expect_lte(sum(waits), 60); expect_equal(readRDS(file.path(dir, "chl.rds")), "good")
})
test_that("each source is updated on its own clock", {
  dir <- tempfile("due"); dir.create(dir); on.exit(unlink(dir, recursive = TRUE)); for (s in SOURCES) file.create(file.path(dir, c(s$file, s$needs))); expect_equal(due_sources(dir = dir), character())
  expect_equal(due_sources(list(heat = Sys.time() - 7 * 3600, chl = Sys.time() - 7 * 3600), dir), "heat"); unlink(file.path(dir, "upwelling.rds")); expect_equal(due_sources(dir = dir), "upwell")
  unlink(file.path(dir, c("chl.rds", "history_chl.rds"))); expect_equal(due_sources(dir = dir), "upwell")      # without its one-off file a source cannot be updated
})
test_that("the upwelling index comes from NOAA's copy when the author's site is down, and from nowhere else", {
  real <- get("get_file", envir = globalenv()); on.exit(assign("get_file", real, envir = globalenv())); asked <- character()
  copy <- function() { f <- tempfile(); d <- expand.grid(lat = 31:47, day = paste0(as.Date("1988-01-01") + 0:2, "T00:00:00Z")); write.table(data.frame(d$day, d$lat, .5), f, sep = ",", row.names = FALSE, col.names = FALSE); f }
  assign("get_file", function(url, ...) { asked <<- c(asked, url); if (grepl("mjacox", url)) stop("HTTP 503") else copy() }, envir = globalenv())
  expect_message(m <- fetch_index("CUTI"), "Trying NOAA's copy"); expect_equal(dim(m), c(3, 11)); expect_true(all(m == .5)); expect_length(asked, 2); expect_match(asked[2], "erdCUTIdaily")
  assign("get_file", function(url, ...) stop("HTTP 503"), envir = globalenv()); expect_error(suppressMessages(fetch_index("CUTI")), "503")
})
