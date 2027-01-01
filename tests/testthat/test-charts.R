# Charts: labels beside the dots must not hang over the edge
suppressWarnings(suppressMessages(library(plotly)))
source(file.path(root, "R", "charts.R"))

test_that("the axis reaches far enough for every label, on a phone and on a wide screen", {
  x <- c(-7, -1.3, 2, 7, 7.6); text <- c("0.01×", "<0.4×", "4.0×", ">131×", "193×"); left <- x < 0; names <- c("Pacific Sea Nettle", "Short-tailed Shearwater", "a", "b", "c")
  for (width in c(260, 307, 560, 900, 1158)) {
    r <- label_room(x, text, c(-7, 7.6), names, width, left); plot <- width - if (width < NARROW) 35 else 60 + 7 * 23
    at <- (x - r[1]) / diff(r) * plot; px <- 7.5 * nchar(text) + 14                   # where each dot is drawn, in pixels
    expect_true(all(at[!left] + px[!left] <= plot + .1)); expect_true(all(at[left] - px[left] >= -.1))
  }
})
test_that("the longest label counts, wherever it stands", {
  r <- label_room(c(3, 331), c("", "331 (716)"), c(0, 344), c("a", "b"), 308); expect_lte((331 - r[1]) / diff(r) * 273 + 7.5 * 9 + 14, 273.1)
})
test_that("kinds of life are drawn in one order, with a number only where they stand out", {
  d <- data.frame(life = c("a", "b", "c"), label = c("Loons", "Crabs", "Kelps"), people = c(50, 20, 5), expected = c(20, 20, 20), before = 80, low = 15, top = 25, y1 = c(20, 0, 25), times = c(2.5, 1, .25), tag = c("2.5\u00d7", "1.0\u00d7", "0.2\u00d7"), short = "x", change = c("more", "same", "less"))
  b <- plotly_build(chart_life(d, function(k, ...) k, 900))$x; seen <- vapply(b$data, function(t) paste(t$name), ""); expect_true(all(c("band", "year_ago", "ch_more", "ch_less", "ch_same") %in% seen))
  expect_equal(unlist(b$layout$yaxis$categoryarray), c("Kelps", "Crabs", "Loons")); text <- vapply(b$layout$annotations, function(a) a$text, ""); expect_setequal(text[nzchar(text)], c("2.5\u00d7", "0.2\u00d7"))
  expect_true(all(is.finite(unlist(b$layout$xaxis$range))))
  d[1, c("expected", "before", "low", "top", "y1")] <- 0; expect_silent(plotly_build(chart_life(d, function(k, ...) k, 308))); expect_silent(plotly_build(chart_life(d[1, ], function(k, ...) k, 900)))      # a kind without earlier years
})
test_that("the same drawing takes other names, and extra lines in the box shown on hover", {
  d <- data.frame(life = "a", label = "Loons", people = 50, expected = 20, before = 80, low = 15, top = 25, y1 = 20, times = 2.5, tag = "2.5\u00d7", short = "x", change = "more", note = "<br>Seen alive: 7")
  b <- plotly_build(chart_life(d, function(k, ...) k, 900, "dl_", "dl_dead"))$x; expect_true("dl_more" %in% vapply(b$data, function(t) paste(t$name), "")); tips <- unlist(lapply(b$data, function(t) t$text)); expect_true(any(grepl("dl_dead: 50", tips) & grepl("Seen alive: 7", tips)))
})
test_that("axis labels keep their distance", {
  ticks <- function(x, plot) { a <- times_axis(x, function(k) k, plot = plot); list(v = a$tickvals, px = plot * min(c(99, diff(a$tickvals))) / diff(a$range)) }
  for (x in list(c(-4.2, 2.4), c(-6, 6), c(-1, 1), c(-.2, 7))) for (plot in c(203, 273, 500, 900)) { t <- ticks(x, plot); expect_gte(t$px, 38); expect_true(0 %in% t$v); expect_gte(length(t$v), 3) }
  expect_equal(ticks(c(-4.2, 2.4), 900)$v, -4:2)
})
test_that("a narrow chart keeps at least a fifth of its width for the data", {
  r <- label_room(c(-5, 5), c("a very long label", "another very long label"), c(-5, 5), "x", 200, c(TRUE, FALSE)); expect_gt(10 / diff(r), .19)
})
test_that("charts without labels keep their range", {
  expect_equal(label_room(c(1, 2), c("", ""), c(0, 100), "x", 900), c(0, 100))
})
test_that("the chart of the years names the expected value above the bars, and this season is a whole number", {
  y <- data.frame(year = 2026:2022, now = c(TRUE, rep(FALSE, 4)), value = c(18, 0, 0, 0, 0)); p <- plotly_build(chart_years(y, 0, function(k, ...) k))$x
  named <- Filter(function(d) isTRUE(d$showlegend), p$data); expect_length(named, 1); expect_equal(named[[1]]$name, "expected: 0.0"); expect_true(p$layout$showlegend); expect_length(p$layout$annotations, 0)
  bars <- Filter(function(d) d$type == "bar", p$data)[[1]]; expect_equal(as.character(bars$text), c("0.0", "0.0", "0.0", "0.0", "18"))
})
test_that("the range chart shows a dot for each species, and a diamond only where there is an IUCN map", {
  d <- data.frame(label = c("Slug", "Fish", "Shark"), q25 = c(10, 5, 20), q50 = c(18, 15, 28), q75 = c(24, 22, 33), top = c(33, 34.4, 36.6), map_north = c(NA, 24.9, 38), tag = c("1,670 km north", "2,160 km north", "960 km north"))
  for (width in c(340, 1100)) for (some in list(1:3, 1, 2)) {      # with and without a map, and all together
    x <- d[some, ]; p <- plotly_build(chart_ranges(x, function(k, ...) k, width))$x$data; at <- function(name) { k <- Filter(function(i) identical(i$name, name) && identical(i$mode, "markers"), p); if (length(k)) { o <- order(as.character(k[[1]]$y)); list(x = as.numeric(k[[1]]$x)[o], y = sort(as.character(k[[1]]$y)), text = as.character(k[[1]]$text)[o]) } }
    o <- order(x$label); expect_equal(at("rr_dot")$x, x$top[o]); expect_equal(at("rr_dot")$y, x$label[o]); expect_true(all(mapply(grepl, x$label[o], at("rr_dot")$text)))
    m <- x[!is.na(x$map_north), ]; m <- m[order(m$label), ]; expect_equal(at("rr_edge")$x %||% numeric(), m$map_north); expect_equal(at("rr_edge")$y %||% character(), m$label); if (nrow(m)) expect_true(all(mapply(grepl, m$label, at("rr_edge")$text)))
  }
})
