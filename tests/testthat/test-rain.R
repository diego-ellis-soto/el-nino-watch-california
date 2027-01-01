# Rain by county, the El Niño and La Niña periods, and the charts month by month, on made-up data with a known answer
suppressWarnings(suppressMessages(library(plotly)))
for (f in c("heat", "rain", "i18n", "charts")) source(file.path(root, "R", paste0(f, ".R")))
MONTHS <- seq(as.Date("1950-01-01"), as.Date("2026-11-01"), by = "month"); m_of <- function(d) as.integer(format(d, "%m")); y_of <- function(d) as.integer(format(d, "%Y"))
# NOAA's file for one county: `inches` for each month
county_file <- function(id, inches = 1, months = MONTHS) c(sprintf("# %s County, California Precipitation", COUNTIES$name[COUNTIES$id == id]), "# Units: Inches", "# Missing: -99", "Date,Value", sprintf("%s,%.2f", format(months, "%Y%m"), inches))
with_files <- function(answer, code) { real <- get("get_file", envir = globalenv()); on.exit(assign("get_file", real, envir = globalenv()))
  assign("get_file", function(url, ...) { x <- answer(url); if (is.null(x)) return(NULL); f <- tempfile(); writeLines(x, f); f }, envir = globalenv()); force(code) }
id_of <- function(url) as.integer(sub(".*/CA-([0-9]{3})/.*", "\\1", url))
roni_file <- function(v, months = MONTHS[seq_along(v)]) c("SEAS YR ANOM", sprintf(" %s %d %.2f", SEASONS[m_of(months)], y_of(months), v))

test_that("every place has its counties, and each region counts a county once", {
  expect_setequal(names(RAIN_COUNTIES), CFG$areas$key); expect_equal(nrow(COUNTIES), 15); expect_setequal(counties_of("coast"), COUNTIES$id)
  parts <- lapply(CFG$regions$key, counties_of); expect_false(anyDuplicated(unlist(parts)) > 0); expect_setequal(unlist(parts), COUNTIES$id)
  expect_equal(counties_of("monterey_bay"), c(87, 53)); expect_equal(counties_of("big_sur_slo"), c(53, 79)); expect_setequal(counties_of("central"), c(87, 53, 79))
  expect_true(all(COUNTIES$km2 > 100 & COUNTIES$km2 < 12000)); expect_equal(sum(COUNTIES$km2), 81165)
})
test_that("a county's file is read in mm, and an answer that is not what was asked for is refused", {
  x <- read_rain(county_file(23, c(-99, 2, rep(1, length(MONTHS) - 2))), 23); expect_length(x, 923); expect_equal(unname(x[1:3]), c(NA, 50.8, 25.4)); expect_equal(names(x)[c(1, 923)], c("1950-01-01", "2026-11-01"))
  expect_error(read_rain(county_file(15), 23), "unexpected answer"); expect_error(read_rain(sub("Inches", "Degrees", county_file(23)), 23), "unexpected answer"); expect_error(read_rain(c("<html>", "not found"), 23))
  expect_error(read_rain(county_file(23)[-200], 23)); expect_error(read_rain(county_file(23)[1:500], 23))      # a month is missing, or most of them
})
test_that("in January, before NOAA has a month of the new year, the year before is asked for", {
  asked <- character(); answer <- function(url) { asked <<- c(asked, url); if (grepl("2027.csv", url)) NULL else county_file(id_of(url)) }
  with_files(answer, expect_equal(tail(names(fetch_rain(15, today = as.Date("2027-01-01"))), 1), "2026-11-01")); expect_equal(sub(".*/1950-", "", asked), c("2027.csv", "2026.csv"))
  with_files(function(url) NULL, expect_error(fetch_rain(15), "no rain record"))
})
test_that("all counties are downloaded only when NOAA has added a month, and the last good index stays", {
  dir <- tempfile("rain"); dir.create(dir); on.exit(unlink(dir, recursive = TRUE)); last <- as.Date("2026-11-01"); asked <- character(); index <- rep(1, 922)
  answer <- function(url) { asked <<- c(asked, url); if (grepl("RONI", url)) { if (is.null(index)) stop("HTTP 503"); roni_file(index) } else county_file(id_of(url), id_of(url) / 10, seq(MONTHS[1], last, by = "month")) }
  run <- function() { asked <<- character(); with_files(answer, suppressMessages(refresh_rain(dir, today = as.Date("2026-12-15")))); readRDS(file.path(dir, "rain.rds")) }
  r <- run(); expect_length(asked, 16); expect_equal(dim(r$mm), c(923, 15)); expect_equal(colnames(r$mm), as.character(COUNTIES$id)); expect_equal(unname(r$mm["2026-11-01", ]), round(2.54 * COUNTIES$id, 1)); expect_equal(nrow(r$roni), 922)
  index <- NULL; q <- run(); expect_length(asked, 2); expect_equal(q$mm, r$mm); expect_equal(q$roni, r$roni); expect_gt(as.numeric(q$built), as.numeric(r$built))      # nothing new, and the index does not answer
  last <- as.Date("2026-12-01"); index <- rep(1, 923); r <- run(); expect_length(asked, 16); expect_equal(nrow(r$mm), 924); expect_equal(nrow(r$roni), 923)
  # One county does not answer: the last good file stays
  before <- readRDS(file.path(dir, "rain.rds")); last <- as.Date("2027-01-01"); bad <- function(url) if (grepl("CA-041", url)) stop("HTTP 503") else answer(url)
  expect_message(ok <- update_source("rain", dir, function() with_files(bad, refresh_rain(dir, today = as.Date("2027-02-15")))), "rain failed: HTTP 503"); expect_false(ok); expect_equal(readRDS(file.path(dir, "rain.rds")), before)
})
test_that("El Niño and La Niña need five seasons in a row, as in NOAA's own table", {
  v <- c(.5, .5, .5, .5, 0, .46, .5, .6, .45, .5, .44, rep(-.5, 5), rep(-.5, 4), .6, rep(0, 2)); p <- enso_periods(data.frame(month = MONTHS[seq_along(v)], roni = v))
  expect_equal(p$side, c(1, -1)); expect_equal(p$from, as.Date(c("1950-06-01", "1950-12-01"))); expect_equal(p$to, as.Date(c("1950-10-01", "1951-08-01")))      # four are too few; NOAA's table shows 0.45 as 0.5
  expect_equal(enso_side(as.Date(c("1950-05-01", "1950-06-01", "1950-10-01", "1950-11-01", "1951-08-01")), p), c(0, 1, 1, 0, -1)); expect_equal(nrow(enso_periods(NULL)), 0); expect_equal(enso_side(MONTHS[1:2], enso_periods(NULL)), c(0, 0))
  x <- read_roni(roni_file(rep(c(-.3, 1.2), 461))); expect_equal(nrow(x), 922); expect_equal(x$month[c(1, 12, 13)], as.Date(c("1950-01-01", "1950-12-01", "1951-01-01"))); expect_equal(x$roni[1:2], c(-.3, 1.2)); expect_error(read_roni("<html>"))
})
# Rain that differs by month, by county and since 1991
flat <- function(f) { m <- outer(MONTHS, COUNTIES$id, f); dimnames(m) <- list(format(MONTHS), COUNTIES$id); list(mm = m) }
test_that("a place is the average of its counties by area, against the same month of 1991 to 2020", {
  r <- flat(function(d, id) id); d <- rain_at(r, "humboldt"); expect_equal(d$value[1], (15 * 2606 + 23 * 9242) / (2606 + 9242)); expect_equal(d$value, d$normal); expect_equal(rain_at(r, "orange")$value[1], 59)
  r <- flat(function(d, id) 10 * m_of(d) + 100 * (y_of(d) > 2020) + 7 * (y_of(d) < 1991)); d <- rain_at(r, "coast"); last <- tail(d, 1); expect_equal(last$month, as.Date("2026-11-01")); expect_equal(c(last$value, last$normal, last$diff), c(210, 110, 100))
  expect_equal(unique(round(d$diff[y_of(d$month) < 1991], 6)), 7); expect_true(all(abs(d$diff[y_of(d$month) %in% 1991:2020]) < 1e-9))
})
test_that("the 12-month average takes out the seasons and needs half a year on each side", {
  season <- 50 * sin(2 * pi * seq_len(60) / 12); a <- year_around(season); expect_equal(which(!is.na(a)), 7:54); expect_lt(max(abs(a), na.rm = TRUE), 1e-9); expect_equal(year_around(season + 3)[30], 3); expect_true(all(is.na(year_around(1:12))))
})
L <- function(k, ...) sprintf(TXT[[k]][1], ...); P <- data.frame(from = as.Date(c("1997-05-01", "2026-05-01")), to = as.Date(c("1998-04-01", "2026-10-01")), side = c(1, 1))
D <- data.frame(month = MONTHS, value = 60, normal = 50); D$diff <- ifelse(y_of(MONTHS) %% 2 == 0, 10, -10); D$diff[D$month == as.Date("1998-02-01")] <- 400; D$value <- D$normal + D$diff
built <- function(...) plotly_build(chart_history(D, P, L, ..., look = LOOK$rain))$x
test_that("bars go up when wetter and down when drier, and the line is worked out before the years are cut", {
  b <- built("en", form = "bars"); k <- b$data[[1]]; expect_equal(k$type, "bar"); expect_length(k$x, 923); expect_equal(as.numeric(k$y), D$diff); col <- k$marker$color; expect_true(all(col[D$diff > 0] == LOOK$rain$up)); expect_true(all(col[D$diff < 0] == LOOK$rain$down))
  expect_match(k$hovertext[D$month == as.Date("1998-02-01")], "February 1998: +400 mm</b><br>450 mm (normal 50)<br>El Niño", fixed = TRUE); expect_false(grepl("Ni\u00f1", k$hovertext[1]))
  ten <- built("en", form = "bars", years = 10); expect_length(ten$data[[1]]$x, 120); expect_equal(range(ten$data[[1]]$x), month_number(as.Date(c("2016-12-01", "2026-11-01")))); mean_of <- function(p) { i <- match(month_number(as.Date("2017-01-01")), p$data[[3]]$x); as.numeric(p$data[[3]]$y)[i] }
  expect_equal(mean_of(ten), mean_of(b)); expect_false(is.na(mean_of(ten)))      # its first months still know the year before
  note <- vapply(b$layout$annotations, function(a) a$text, ""); expect_equal(note, "<b>Nov 2026: +10 mm</b>"); expect_equal(vapply(built("es", form = "bars")$layout$annotations, function(a) a$text, ""), "<b>nov 2026: +10 mm</b>")
})
test_that("the calendar has a row for each month and a column for each year, and its colours stop at the end of the scale", {
  k <- built("en", form = "calendar")$data[[1]]; expect_equal(k$type, "heatmap"); z <- matrix(as.numeric(unlist(k$z)), nrow = 12, byrow = !is.matrix(k$z)); expect_equal(dim(z), c(12, 77)); expect_equal(as.numeric(k$x), 1950:2026)
  expect_equal(z[2, 1998 - 1949], k$zmax); expect_equal(z[1, 1998 - 1949], 10); expect_equal(z[11, 77], 10); expect_true(is.na(z[12, 77])); expect_equal(k$zmin, -k$zmax); expect_equal(k$zmax, scale_end(D$diff, LOOK$rain)); expect_equal(ncol(matrix(unlist(built("en", form = "calendar", years = 3)$data[[1]]$z), nrow = 12)), 3)
  expect_equal(scale_end(c(-9, 2), LOOK$temp), 3); expect_equal(scale_end(c(rep(140, 99), 900), LOOK$rain), 150); expect_equal(scale_end(rep(0, 20), LOOK$rain), 1)
})
test_that("strips below the plot mark El Niño and La Niña, and none are drawn without the index", {
  strips <- function(b) Filter(function(s) identical(s$type, "rect") && identical(s$yref, "paper"), b$layout$shapes); s <- strips(built("en", form = "bars")); expect_length(s, 2); expect_equal(c(s[[1]]$x0, s[[1]]$x1), month_number(P$from[1]) - .5 + c(0, 12)); expect_true(all(vapply(s, function(x) x$y1 < 0, NA)))
  expect_length(strips(built("en", form = "bars", years = 10)), 1); none <- plotly_build(chart_history(D, enso_periods(NULL), L, "en", look = LOOK$rain))$x; expect_length(strips(none), 0)
})
test_that("one month in every year: the newest year is strong, the others are paler", {
  k <- plotly_build(chart_same(D, P, 2, L, "en", look = LOOK$rain))$x; b <- k$data[[1]]; expect_equal(as.numeric(b$x), 1950:2026); expect_equal(b$marker$color[c(1, 2, 77)], c(LOOK$rain$pale, LOOK$rain$up)); expect_equal(as.numeric(b$y)[49], 400)
  expect_equal(vapply(k$layout$annotations, function(a) a$text, ""), "<b>Feb 2026: +10 mm</b>"); expect_equal(as.numeric(plotly_build(chart_same(D, P, 12, L, "en", look = LOOK$rain))$x$data[[1]]$x), 1950:2025)      # December 2026 is not there yet
  strip <- Filter(function(s) identical(s$type, "rect"), k$layout$shapes); expect_equal(vapply(strip, function(s) (s$x0 + s$x1) / 2, 0), 1998)      # of February, only 1998 lies in one of the two periods
})
test_that("water has the colours of ENSO Earth, the same in its bars and its calendar, and the edge of a pale bar stands out from white", {
  earth <- rbind(c(-5, 10, 46, 107), c(-3.5, 29, 91, 166), c(-2, 78, 149, 208), c(-1, 150, 194, 228), c(0, 234, 233, 229), c(1, 241, 178, 145), c(2, 222, 112, 74), c(3.5, 178, 44, 36), c(5, 103, 9, 26))      # its scale, which its calendar squeezes into 3 degrees
  expect_lte(max(abs(t(col2rgb(bar_look(earth[, 1] * .6, LOOK$temp)$color)) - earth[, -1])), 1); expect_equal(bar_look(c(-9, 9, NA), LOOK$temp)$color, SSTA_RAMP[c(1, 21, 11)])
  on_white <- function(col) { x <- t(col2rgb(col)) / 255; 1.05 / (as.numeric(ifelse(x <= .04045, x / 12.92, ((x + .055) / 1.055)^2.4) %*% c(.2126, .7152, .0722)) + .05) }
  b <- bar_look(c(-4:-1, -.1, .1, 1:4), LOOK$temp); expect_gte(min(on_white(b$line$color)), 3); expect_equal(b$line$color[c(1:3, 8:10)], b$color[c(1:3, 8:10)])      # dark bars need no edge of their own
  w <- D; w$diff <- w$diff / 10; draw <- function(...) plotly_build(chart_history(w, P, L, "en", ..., look = LOOK$temp))$x$data[[1]]; k <- draw(form = "calendar"); expect_equal(vapply(k$colorscale, function(q) q[[2]], ""), SSTA_RAMP); expect_equal(c(k$zmin, k$zmax), c(-3, 3))
  all <- draw(form = "bars"); expect_equal(as.character(all$marker$color), bar_look(w$diff, LOOK$temp)$color); expect_equal(unique(all$marker$line$width), 0); expect_equal(unique(draw(form = "bars", years = 10)$marker$line$width), 1)      # no edges where a bar is two pixels wide
  same <- plotly_build(chart_same(w, P, 2, L, "en", look = LOOK$temp))$x$data[[1]]; expect_equal(as.character(same$marker$color)[c(1, 2, 49)], bar_look(c(1, -1, 40), LOOK$temp)$color); expect_equal(bar_look(c(-1, 1), LOOK$rain), list(color = c(LOOK$rain$down, LOOK$rain$up), line = list(width = 0)))
})
test_that("the year labels thin out to fit the width, and small numbers have no sign", {
  for (width in c(260, 315, 700, 1190)) for (from in c(1950, 1985)) { y <- from:2026; v <- year_labels(y, (width - 64) / length(y)); expect_gte(min(diff(v)) * (width - 64) / length(y), 30); expect_gte(length(v), 2) }
  expect_equal(from_normal(c(-.04, .04, 1.26, -2, NA), LOOK$temp)[1:4], c("0", "0", "+1.3", "\u22122.0")); expect_equal(from_normal(-.4, LOOK$rain), "0")
  expect_equal(month_year("2026-11-01", "es"), "noviembre de 2026"); expect_equal(month_year("2026-11-01"), "November 2026"); expect_equal(month_year("2026-01-01", "es", FALSE), "ene 2026"); expect_equal(county_name(c("Los Angeles", "Santa Barbara", "Orange"), "es"), c("Los Ángeles", "Santa Bárbara", "Orange")); expect_equal(county_name("Los Angeles", "en"), "Los Angeles")
})
