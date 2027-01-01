# charts.R - plotly charts. Colours: validated default palette (see README).

FONT <- "Source Sans Pro, -apple-system, Segoe UI, Roboto, Arial, sans-serif"
INK <- "#17212b"; INK2 <- "#4e5a66"; GRID <- "#e6e9ed"
NOW_COL <- "#d9480f"; BAND <- "#dcdcdc"
REGION_COL <- c(north = "#257de0", central = "#f47230", south = "#00b894")
# Temperature against normal, on the maps and in the charts: the colours of ENSO Earth. That app has eleven at uneven distances (`at`), here they are
# read off at 21 even ones, because plotly and CSS space the colours of a ramp evenly
SSTA_RAMP <- local({ at <- c(-5, -3.5, -2, -1, -.35, 0, .35, 1, 2, 3.5, 5); col <- c("#0a2e6b", "#1d5ba6", "#4e95d0", "#96c2e4", "#d0dee9", "#eae9e5", "#f1dccf", "#f1b291", "#de704a", "#b22c24", "#67091a")
  rgb(apply(col2rgb(col), 1, function(v) approx(at, v, seq(-5, 5, .5))$y), maxColorValue = 255) })

axis <- function(title = "", ...) modifyList(list(title = list(text = title, font = list(size = 14, color = INK2)),
  tickfont = list(size = 14, color = INK2), gridcolor = GRID, zeroline = FALSE, linecolor = GRID, fixedrange = TRUE, tickangle = 0), list(...))

# Labels get their colour from here. Naming it again in add_annotations(font = ) would draw a lone label twice: plotly counts the settings of a font as labels
finish <- function(p, lang, ..., margin = list(l = 50, r = 20, t = 10, b = 40)) {
  p |> layout(..., margin = margin, font = list(family = FONT, color = INK),
              paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)", hoverlabel = list(bgcolor = "#fff", bordercolor = "#bbb", font = list(color = INK, size = 14)),
              legend = list(orientation = "h", x = 0, y = 1.02, yanchor = "bottom", font = list(size = 14))) |>
    config(displayModeBar = FALSE, responsive = TRUE)
}

# Month labels, spaced so that they fit the width of the chart in pixels
date_ticks <- function(from, to, lang, width = 900) {
  months <- as.numeric(as.Date(to) - as.Date(from)) / 30.4; room <- min(9, max(2, floor((width - 110) / 42)))
  by <- c(1, 2, 3, 4, 6, 12, 24, 60); by <- by[match(TRUE, months / by <= room, nomatch = length(by))]
  v <- seq(as.Date(format(as.Date(from), "%Y-%m-01")), as.Date(to), by = paste(by, "months")); v <- v[v >= from]
  m <- as.POSIXlt(v)$mon + 1
  list(tickmode = "array", tickvals = v, ticktext = paste0(if (lang == "es") MONTHS_ES[m] else month.abb[m],
    ifelse(m == 1 | v == v[1], paste0("<br>", format(v, "%Y")), "")))
}

# Charts with one named row for each species or pier. On a phone the names go above the rows,
# so the data keep the full width. The height follows the number of rows.
NARROW <- 600
name_rows <- function(p, y, width, ...) {
  narrow <- width < NARROW; n <- length(y); size <- min(14, (width - 14) / (.48 * max(nchar(y))))      # smaller letters when the longest name would not fit
  if (narrow) p <- add_annotations(p, x = 0, xref = "paper", xanchor = "left", y = y, text = htmltools::htmlEscape(y), yshift = 16, showarrow = FALSE, font = list(size = size, color = INK2))
  finish(p, ..., yaxis = axis("", automargin = TRUE, ticksuffix = "  ", categoryorder = "array", categoryarray = y, showgrid = narrow,
                              showticklabels = !narrow, range = c(-0.6, n - if (narrow) 0.2 else 0.4)),
         margin = list(l = 10, r = if (narrow) 25 else 40, t = 10, b = 45)) |>
    config(responsive = FALSE)           # the server draws it again when the width changes
}

# How far an axis must reach so that the labels beside the dots are not cut off. `text`: the labels, `left`: which
# ones stand to the left of their dot, `r`: the range without labels, `names`: the row names, `width`: of the chart in pixels
data_width <- function(names, width) width - if (width < NARROW) 35 else 60 + 7 * max(nchar(names))      # pixels left for the data
label_room <- function(x, text, r, names, width, left = FALSE) {
  plot <- data_width(names, width)
  left <- rep_len(left, length(x)); px <- 7.5 * nchar(text) + 14; before <- max(0, px[left]); after <- max(0, px[!left]); px <- px * min(1, .8 * plot / max(1, before + after))
  per <- diff(r) / plot                                                           # axis units for each pixel
  for (i in 1:60) { to <- c(min(r[1], x - ifelse(left, px, 0) * per), max(r[2], x + ifelse(left, 0, px) * per)); per <- diff(to) / plot }
  to
}

chart_rate <- function(d, L, lang, width = 900) {
  d$lab <- fmt_date(d$date, lang, TRUE); f1 <- function(x) formatC(x, format = "f", digits = 1)
  last <- tail(d[!is.na(d$now), ], 1)
  plot_ly(d, x = ~date) |>
    add_ribbons(ymin = ~lo, ymax = ~hi, name = L("band"), fillcolor = BAND, line = list(width = 0), hoverinfo = "skip") |>
    add_lines(y = ~mid, name = L("band_mid"), line = list(color = "#7a7a7a", width = 2), text = ~f1(mid), hovertemplate = paste0("%{text} ", "<extra>", L("band_mid"), "</extra>")) |>
    add_lines(y = ~now, name = L("this_season"), line = list(color = NOW_COL, width = 3), text = ~f1(now), hovertemplate = paste0("<b>%{text}</b> <extra>", L("this_season"), "</extra>")) |>
    add_markers(data = last, x = ~date, y = ~now, showlegend = FALSE, hoverinfo = "skip", marker = list(size = 9, color = NOW_COL, line = list(color = "#fff", width = 2))) |>
    add_annotations(data = last, x = ~date, y = ~now, text = f1(last$now), showarrow = FALSE, xanchor = "left", xshift = 8, font = list(size = 15)) |>
    finish(lang, hovermode = "x unified", margin = list(l = 50, r = 45, t = 10, b = 45),
           xaxis = do.call(axis, c(list("", showgrid = FALSE, hoverformat = "%Y-%m-%d"), date_ticks(min(d$date), max(d$date), lang, width))),
           yaxis = axis("", rangemode = "tozero"))
}

# Expected (hollow grey) to reported (filled) for each species
chart_species <- function(s, L, width = 900) {
  s <- s[rev(seq_len(nrow(s))), ]; s$y <- factor(s$label, levels = unique(s$label)); f1 <- function(x) formatC(x, format = "f", digits = 1)
  tip <- paste0("<b>", htmltools::htmlEscape(s$label), "</b><br>", L("reported"), ": ", s$reports, "<br>", L("expected"), ": ", f1(s$expected), "<br>", L("c_observers"), ": ", s$observers, "<br>", L("c_dead"), ": ", s$dead)
  s$tag <- ifelse(!s$flag, "", ifelse(s$dead > s$reports, paste0(s$reports, " (", s$dead, ")"), s$reports)); s$end <- pmax(s$reports, s$expected)
  plot_ly(s, y = ~y, height = if (width < NARROW) 115 + 42 * nrow(s) else 80 + 30 * nrow(s)) |>
    add_segments(x = ~expected, xend = ~reports, yend = ~y, line = list(color = "#c4c4c4", width = 2), showlegend = FALSE, hoverinfo = "skip") |>
    add_markers(x = ~expected, name = L("expected"), cliponaxis = FALSE, marker = list(size = 10, color = "#fff", line = list(color = "#6b6b6b", width = 2)), text = tip, hoverinfo = "text") |>
    add_markers(x = ~reports, name = L("reported"), cliponaxis = FALSE, marker = list(size = 12, color = NOW_COL, line = list(color = "#fff", width = 2)), text = tip, hoverinfo = "text") |>
    add_annotations(data = s[s$flag, ], x = ~end, y = ~y, text = ~tag, showarrow = FALSE, xanchor = "left", xshift = 10, font = list(size = 14)) |>
    name_rows(levels(s$y), width, "en", xaxis = axis("", range = label_room(s$end, s$tag, c(0, 1.04 * max(s$end)), levels(s$y), width)))
}

# The same dates in five years: this season in colour, the earlier years in grey. The line is what the earlier years make us expect.
chart_years <- function(y, expected, L, width = 900, what = "") {
  y <- y[rev(seq_len(nrow(y))), ]; y$x <- factor(y$year, levels = y$year); f <- function(x) formatC(x, format = "f", digits = if (max(y$value, na.rm = TRUE) < 20) 1 else 0, big.mark = ","); y$text <- ifelse(y$now, formatC(y$value, format = "f", digits = 0, big.mark = ","), f(y$value))      # this season is a count, earlier years are scaled
  tip <- paste0("<b>", y$year, "</b><br>", what, ": ", if (is.null(y$n)) y$text else formatC(y$n, format = "d", big.mark = ","), if (!is.null(y$n)) paste0("<br>", L("c_scaled"), ": ", y$text))
  plot_ly(y) |>
    add_bars(x = ~x, y = ~value, text = ~text, textposition = "outside", cliponaxis = FALSE, hovertext = tip, hoverinfo = "text", width = .5, marker = list(color = ifelse(y$now, NOW_COL, "#b5bcc3")), textfont = list(size = 14, color = INK), showlegend = FALSE) |>
    add_lines(x = y$x[1], y = expected, name = paste0(L("expected"), ": ", f(expected)), line = list(color = INK2, width = 1.5, dash = "6px,4px"), hoverinfo = "skip", inherit = FALSE, showlegend = TRUE) |>      # only for the legend
    finish("en", showlegend = TRUE, margin = list(l = 45, r = 20, t = 40, b = 35), xaxis = axis("", showgrid = FALSE, type = "category"), yaxis = axis("", rangemode = "tozero", range = c(0, 1.12 * max(1, y$value, expected, na.rm = TRUE))),
           shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = expected, y1 = expected, layer = "below", line = list(color = INK2, width = 1.5, dash = "6px,4px"))))
}

# Times normal, on a scale that doubles at each step: 0 is normal, 1 is twice, -1 is half
LESS_COL <- "#1b64be"
times_axis <- function(x, L, room = .5, to = r + c(-room, room), plot = 500) {      # `plot`: length of the axis in pixels. Each label needs about 38.
  r <- range(c(-1, 1, x)); v <- seq(ceiling(to[1] + .2), floor(to[2] - .2)); v <- v[v %% ceiling(38 * diff(to) / plot) == 0]
  axis("", tickmode = "array", tickvals = v, ticktext = ifelse(v == 0, L("at_normal"), ifelse(v < 0, paste0("1/", 2^-v), paste0(2^v, "\u00d7"))), range = to)
}
normal_line <- list(list(type = "line", xref = "x", yref = "paper", x0 = 0, x1 = 0, y0 = 0, y1 = 1, layer = "below", line = list(color = "#8a8a8a", width = 1.5)))

# Species seen more often than normal (to the right) and less often (to the left)
chart_changes <- function(d, L, width = 900) {
  d <- d[rev(seq_len(nrow(d))), ]; d$y <- factor(d$label, levels = d$label); d$x <- log2(d$times); f1 <- function(x) formatC(x, format = "f", digits = 1)
  d$tip <- paste0("<b>", htmltools::htmlEscape(d$label), "</b><br>", L("ch_people"), ": ", d$people, "<br>", L("expected"), ": ", f1(d$expected), "<br>", L("c_ratio"), ": ", d$tag)
  if (width < NARROW) d$tag <- d$short
  to <- label_room(d$x, d$tag, range(c(-1, 1, d$x)) + c(-.3, .3), levels(d$y), width, left = d$change == "less"); d$tag <- htmltools::htmlEscape(d$tag)
  p <- plot_ly(d, y = ~y, height = if (width < NARROW) 115 + 42 * nrow(d) else 80 + 28 * nrow(d)) |>
    add_segments(x = 0, xend = ~x, yend = ~y, line = list(color = "#c4c4c4", width = 2), showlegend = FALSE, hoverinfo = "skip")
  for (k in c("less", "more")) if (any(d$change == k)) p <- p |>
    add_markers(data = d[d$change == k, ], x = ~x, name = L(paste0("ch_", k)), cliponaxis = FALSE, text = ~tip, hoverinfo = "text",
                marker = list(size = 12, color = if (k == "more") NOW_COL else LESS_COL, line = list(color = "#fff", width = 2))) |>
    add_annotations(data = d[d$change == k, ], x = ~x, y = ~y, text = ~tag, showarrow = FALSE, xanchor = if (k == "more") "left" else "right", xshift = if (k == "more") 10 else -10, font = list(size = 14))
  name_rows(p, levels(d$y), width, "en", xaxis = times_axis(d$x, L, to = to, plot = data_width(levels(d$y), width)), shapes = normal_line)
}

# Kinds of marine life, such as loons or kelps: this season (dot), a year earlier (ring) and the range of the four earlier
# years (grey bar). Only kinds that stand out get a colour and a number.
LIFE_COL <- c(more = NOW_COL, less = LESS_COL, same = "#8a8a8a")
# `key` starts the names of the three results in R/i18n.R, `seen` is what was counted, and d$note adds lines to the box shown on hover.
chart_life <- function(d, L, width = 900, key = "ch_", seen = "bs_seen") {
  if (is.null(d$note)) d$note <- rep("", nrow(d))
  d <- d[rev(seq_len(nrow(d))), ]; d$y <- factor(d$label, levels = d$label); f0 <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")
  z <- function(r) pmax(log2(r), -6); past <- function(v) ifelse(d$expected > 0, z(pmax(v, .25) / d$expected), NA); d$x <- z(d$times); d$x0 <- past(d$low); d$x1 <- past(d$top); d$ago <- past(d$y1)
  d$tip <- paste0("<b>", d$label, "</b><br>", L(seen), ": ", f0(d$people), "<br>", L("expected"), ": ", f0(d$expected), " (", f0(d$low), "\u2013", f0(d$top), ")<br>", L("year_ago"), ": ", f0(d$y1), "<br>", L("c_ratio"), ": ", d$tag, d$note)
  d$tag <- ifelse(d$change == "same", "", if (width < NARROW) d$short else d$tag); left <- d$change == "less"; every <- range(-1, 1, d$x, d$x0, d$x1, na.rm = TRUE)
  p <- plot_ly(d, y = ~y, height = if (width < NARROW) 130 + 42 * nrow(d) else 85 + 27 * nrow(d)); old <- d[d$expected > 0, ]      # in a small place, a kind can be new
  if (nrow(old)) p <- p |>
    add_segments(data = old, x = ~x0, xend = ~x1, yend = ~y, name = L("band"), line = list(color = BAND, width = 11), hoverinfo = "skip") |>
    add_markers(data = old, x = ~ago, name = L("year_ago"), text = ~tip, hoverinfo = "text", marker = list(size = 9, color = "#fff", line = list(color = INK2, width = 1.5)))
  for (k in c("more", "less", "same")) if (any(d$change == k)) p <- p |>
    add_markers(data = d[d$change == k, ], x = ~x, name = L(paste0(key, k)), cliponaxis = FALSE, text = ~tip, hoverinfo = "text", marker = list(size = 14, color = LIFE_COL[[k]], line = list(color = "#fff", width = 2))) |>
    add_annotations(data = d[d$change == k, ], x = ~x, y = ~y, text = ~htmltools::htmlEscape(tag), showarrow = FALSE, xanchor = if (k == "less") "right" else "left", xshift = if (k == "less") -10 else 10, font = list(size = 14))
  name_rows(p, levels(d$y), width, "en", xaxis = times_axis(every, L, to = label_room(d$x, d$tag, every + c(-.3, .3), levels(d$y), width, left), plot = data_width(levels(d$y), width)), shapes = normal_line)
}

# One group of species at each site, north to south: this season (dot) and the range of the earlier years (grey bar).
# `also` is the other group, so that both charts get the same scale.
chart_sites <- function(d, L, col, width = 500, yard = d[0, ], also = d[0, ]) {      # `yard`: species of the whole coast; `also`: the chart next to it, for one scale
  d <- d[rev(seq_len(nrow(d))), ]; d$y <- factor(d$label, levels = d$label); f1 <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")
  z <- function(v, e = d) log2(pmax(v, .25) / e$expected); d$x <- z(d$now); d$x0 <- z(d$lo); d$x1 <- z(d$hi); yard$x <- z(yard$now, yard); all_x <- c(d$x, d$x0, d$x1, yard$x, unlist(lapply(also[c("now", "lo", "hi")], z, e = also)))
  t <- yard[match(d$site, yard$site), ]; d$right <- pmax(d$x, d$x1, t$x, na.rm = TRUE); t$y <- d$y; t <- t[!is.na(t$x), ]; d$tag <- times_text(d$now / d$expected)
  tip <- paste0("<b>", htmltools::htmlEscape(d$label), "</b><br>", L("bs_seen"), ": ", f1(d$now), "<br>", L("expected"), ": ", f1(d$expected), " (", f1(d$lo), "\u2013", f1(d$hi), ")")
  p <- plot_ly(d, y = ~y, height = if (width < NARROW) 95 + 42 * nrow(d) else 80 + 34 * nrow(d)) |>
    add_segments(x = ~x0, xend = ~x1, yend = ~y, name = L("band"), line = list(color = BAND, width = 12), hoverinfo = "skip")
  if (nrow(t)) p <- p |>      # some groups have no species of the whole coast
    add_markers(data = t, x = ~x, y = ~y, name = L("cf_both"), text = paste0(L("cf_both"), ": ", times_text(t$now / t$expected)), hoverinfo = "text", marker = list(symbol = "line-ns", size = 14, line = list(color = INK, width = 3)))
  p |>
    add_markers(data = d, x = ~x, name = L("this_season"), cliponaxis = FALSE, text = tip, hoverinfo = "text", marker = list(size = 12, color = col, line = list(color = "#fff", width = 2))) |>
    add_annotations(x = ~right, y = ~y, text = ~tag, showarrow = FALSE, xanchor = "left", xshift = 10, font = list(size = 14)) |>
    name_rows(levels(d$y), width, "en", xaxis = times_axis(all_x, L, plot = data_width(levels(d$y), width)), shapes = normal_line)
}
times_text <- function(r) { if (!length(r)) return(character()); f <- function(d) formatC(r, format = "f", digits = d, big.mark = ","); paste0(ifelse(r >= 9.95, f(0), ifelse(r >= .095, f(1), f(2))), "\u00d7") }

# The same group month by month: this season (dots), the earlier years (grey bars) and species of the whole coast (black ticks).
# Each dot sits in the middle of its month, so the dotted line at the start of the project falls between two dots.
chart_months <- function(d, L, lang, col, width = 500, yard = d[0, ], also = d[0, ], start = CFG$project_start) {
  z <- function(v, k = d) log2(pmax(k[[v]], .25) / k$expected); f0 <- function(x) formatC(x, format = "f", digits = 0, big.mark = ","); at <- d$month + 14; n <- nrow(d)
  bar <- max(5, min(14, (width - 110) / as.numeric(max(d$month) - min(d$month) + 31) * 15))      # half a month wide, once there are many months
  name <- function(m) { i <- as.POSIXlt(m)$mon + 1; paste(if (lang == "es") MONTHS_ES[i] else month.abb[i], format(m, "%Y")) }
  tip <- paste0("<b>", name(d$month), "</b>: ", times_text(d$now / d$expected), "<br>", L("bs_seen"), ": ", f0(d$now), "<br>", L("expected"), ": ", f0(d$expected), " (", f0(d$lo), "\u2013", f0(d$hi), ")")
  every <- c(unlist(lapply(c("now", "lo", "hi"), function(v) c(z(v), z(v, also)))), z("now", yard)); ticks <- date_ticks(min(d$month), max(d$month), lang, width); ticks$tickvals <- ticks$tickvals + 14
  lines <- list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 0, y1 = 0, layer = "below", line = list(color = "#8a8a8a", width = 1.5)),
                if (min(d$month) < start) list(type = "line", yref = "paper", x0 = start, x1 = start, y0 = 0, y1 = 1, layer = "below", line = list(color = INK2, width = 1.5, dash = "dot")))
  p <- plot_ly(height = 300) |>
    add_segments(x = at, xend = at, y = z("lo"), yend = z("hi"), name = L("band"), line = list(color = BAND, width = bar), hoverinfo = "skip")
  if (nrow(yard)) p <- p |>
    add_markers(x = yard$month + 14, y = z("now", yard), name = L("cf_both"), text = paste0(L("cf_both"), ": ", times_text(yard$now / yard$expected)), hoverinfo = "text", marker = list(symbol = "line-ew", size = bar - 1, line = list(color = INK, width = 3)))
  p |>
    add_trace(type = "scatter", mode = "lines+markers", x = at, y = z("now"), name = L("this_season"), cliponaxis = FALSE, text = tip, hoverinfo = "text", line = list(color = col, width = 2), marker = list(size = max(7, bar - 2), color = col, line = list(color = "#fff", width = if (bar < 12) 1 else 2))) |>
    add_annotations(x = at[n], y = z("now")[n], text = times_text(d$now[n] / d$expected[n]), showarrow = FALSE, xanchor = "left", xshift = 10, font = list(size = 14)) |>
    finish(lang, margin = list(l = 60, r = 45, t = 10, b = 45), shapes = Filter(Negate(is.null), lines), yaxis = times_axis(every, L),
           xaxis = do.call(axis, c(list("", showgrid = FALSE, range = c(min(d$month) - 2, max(d$month) + 32)), ticks)))
}

# Where each species usually lives (grey bar: middle half, black tick: centre), where its IUCN range map ends in the north (diamond) and its northernmost
# sighting now (dot). Blue: the latitudes of the chosen place.
chart_ranges <- function(d, L, width = 900, band = c(32.53, 42)) {
  d <- d[rev(seq_len(nrow(d))), ]; d$y <- factor(d$label, levels = d$label); r <- c(min(d$q25, d$top, d$map_north, 20, na.rm = TRUE) - 2, max(42, d$q75, d$top, d$map_north, na.rm = TRUE)); m <- d[!is.na(d$map_north), ]; deg <- function(x) paste0(formatC(abs(x), format = "f", digits = 1), "\u00b0 ", ifelse(x < 0, "S", "N"))
  tip <- paste0("<b>", htmltools::htmlEscape(d$label), "</b><br>", L("rr_bar"), ": ", deg(d$q25), " \u2013 ", deg(d$q75), "<br>", L("rr_centre"), ": ", deg(d$q50), "<br>", L("rr_dot"), ": ", deg(d$top), " (", d$tag, ")", ifelse(is.na(d$map_north), "", paste0("<br>", L("rr_edge"), ": ", deg(d$map_north)))); m$tip <- tip[!is.na(d$map_north)]
  if (width < NARROW) d$tag <- sub(" km.*", " km", d$tag)
  to <- label_room(d$top, d$tag, r, levels(d$y), width); at <- pretty(to, max(2, min(7, data_width(levels(d$y), width) %/% 60))); at <- at[at >= to[1] & at <= to[2]]
  p <- plot_ly(d, y = ~y, height = if (width < NARROW) 130 + 42 * nrow(d) else 85 + 28 * nrow(d)) |>
    add_segments(x = ~q50, xend = ~top, yend = ~y, line = list(color = "#c4c4c4", width = 2), showlegend = FALSE, hoverinfo = "skip") |>
    add_segments(x = ~q25, xend = ~q75, yend = ~y, name = L("rr_bar"), line = list(color = "#c3c9cf", width = 11), hoverinfo = "skip") |>
    add_markers(x = ~q50, name = L("rr_centre"), text = tip, hoverinfo = "text", marker = list(symbol = "line-ns", size = 14, line = list(color = INK, width = 3)))
  if (nrow(m)) p <- add_markers(p, data = m, x = ~map_north, y = ~y, name = L("rr_edge"), text = ~tip, hoverinfo = "text", marker = list(symbol = "diamond", size = 11, color = "#fff", line = list(color = INK, width = 2)))      # only species with an IUCN map
  p |> add_markers(data = d, x = ~top, y = ~y, name = L("rr_dot"), cliponaxis = FALSE, text = tip, hoverinfo = "text", marker = list(size = 12, color = NOW_COL, line = list(color = "#fff", width = 2))) |>
    add_annotations(x = ~top, y = ~y, text = ~tag, showarrow = FALSE, xanchor = "left", xshift = 10, font = list(size = 14)) |>
    name_rows(levels(d$y), width, "en", xaxis = axis("", tickmode = "array", tickvals = at, ticktext = ifelse(at == 0, "0\u00b0", paste0(abs(at), "\u00b0 ", ifelse(at < 0, "S", "N"))), range = to),
      shapes = list(list(type = "rect", xref = "x", yref = "paper", x0 = band[1], x1 = band[2], y0 = 0, y1 = 1, layer = "below", line = list(width = 0), fillcolor = "#dceafa")))
}

# Months counted from January of each event's first year
EVENTS <- c("1997–98" = 1997, "2015–16" = 2015, "2023–24" = 2023, "2026–27" = 2026)
event_table <- function(monthly, region) {
  m <- monthly[monthly$region == region, ]
  do.call(rbind, lapply(names(EVENTS), function(e) {
    k <- (as.integer(format(m$date, "%Y")) - EVENTS[[e]]) * 12 + as.integer(format(m$date, "%m"))
    i <- k >= 1 & k <= 18; data.frame(event = e, k = k[i], value = m$value[i])
  }))
}
month_label <- function(k, lang) paste0((if (lang == "es") MONTHS_ES else month.abb)[(k - 1) %% 12 + 1], ifelse(k > 12, " +1", ""))

# Daily values on the same axis: the first day of month k lies just after k - 1, so a mean over a month belongs at k
daily_events <- function(d, what) do.call(rbind, lapply(names(EVENTS), function(e) {
  m <- as.POSIXlt(d$date); n <- as.integer(format(as.Date(format(d$date, "%Y-%m-01")) + 31, "%d")); n <- 32L - n      # days in the month
  k <- (m$year + 1900 - EVENTS[[e]]) * 12 + m$mon + m$mday / n; i <- k > 0 & k <= 18; data.frame(event = rep(e, sum(i)), k = k[i], value = d[[what]][i])
}))

# `unit`: "%" for parts of the whole, from 0 to 100
chart_events <- function(e, L, lang, width = 900, unit = "°C", digits = 1) {
  part <- unit == "%"; say <- function(v) if (part) paste0(formatC(v, format = "f", digits = digits), "%") else paste(signed(v, digits), unit)
  cols <- c("1997–98" = "#767676", "2015–16" = "#404040", "2023–24" = "#8a8a8a", "2026–27" = NOW_COL)
  dash <- c("1997–98" = "dash", "2015–16" = "solid", "2023–24" = "dot", "2026–27" = "solid")
  p <- plot_ly()
  for (n in names(EVENTS)) { d <- e[e$event == n, ]; d <- d[order(d$k), ]
    p <- add_lines(p, data = d, x = ~k, y = ~value, name = n, line = list(color = cols[[n]], width = if (n == "2026–27") 3.5 else 2, dash = dash[[n]]),
                   text = say(d$value), hovertemplate = "%{text}<extra>%{fullData.name}</extra>") }
  top <- tail(e[e$event == "2026–27", ], 1); k <- seq(1, 18, if (width < NARROW) 4 else if (width < 850) 2 else 1)
  p |> add_markers(data = top, x = ~k, y = ~value, showlegend = FALSE, hoverinfo = "skip", marker = list(size = 10, color = NOW_COL, line = list(color = "#fff", width = 2))) |>
    add_annotations(x = top$k, y = top$value, text = say(top$value), showarrow = FALSE, xanchor = "left", xshift = 10, font = list(size = 15)) |>
    finish(lang, hovermode = if (part) "closest" else "x unified", xaxis = axis("", showgrid = FALSE, tickmode = "array", tickvals = k, ticktext = month_label(k, lang)),
           yaxis = if (part) axis("", range = c(0, 104), ticksuffix = "%", dtick = 25) else axis(L("y_degc"), zeroline = TRUE, zerolinecolor = "#8a8a8a"))
}

# `mark`: the day the summary on the first page speaks of
chart_ssta <- function(s, L, lang, width = 900, mark = max(s$date)) {
  p <- plot_ly(); main <- if ("coast" %in% s$region) "coast" else s$region[1]
  for (r in intersect(c(names(REGION_COL), CFG$areas$key, "coast"), s$region)) { d <- s[s$region == r, ]; d <- d[order(d$date), ]
    col <- if (r == "coast") INK else REGION_COL[[if (r %in% names(REGION_COL)) r else CFG$areas$region[CFG$areas$key == r]]]      # a local area takes its region's colour
    p <- add_lines(p, data = d, x = ~date, y = ~value, name = L(r), line = list(color = col, width = if (r == main) 2.5 else 1.5),
                   text = signed(d$value), hovertemplate = "%{text} °C<extra>%{fullData.name}</extra>") }
  top <- s[s$region == main & s$date == mark, ]
  add_markers(p, x = top$date, y = top$value, showlegend = FALSE, hoverinfo = "skip", marker = list(size = 11, color = NOW_COL, line = list(color = "#fff", width = 2))) |>
    add_annotations(x = top$date, y = top$value, text = paste0("<b>", signed(top$value), " °C</b><br>", fmt_date(mark, lang)), align = "left", showarrow = FALSE, xanchor = "left", xshift = 9, font = list(size = 14)) |>
  finish(lang, hovermode = "x unified", showlegend = TRUE, margin = list(l = 50, r = 70, t = 10, b = 40), shapes = list(day_line(mark)),
         xaxis = do.call(axis, c(list("", showgrid = FALSE, hoverformat = "%Y-%m-%d"), date_ticks(min(s$date), max(s$date), lang, width))),
         yaxis = axis(L("y_degc"), zeroline = TRUE, zerolinecolor = "#8a8a8a"))
}

day_line <- function(day) list(type = "line", yref = "paper", x0 = day, x1 = day, y0 = 0, y1 = 1, layer = "below", line = list(color = NOW_COL, width = 1.5, dash = "dot"))

# ---- Marine heatwaves
# Categories 1 to 5: one colour, darker as the heat gets stronger. In grey, breaks of a day or two inside an event.
HEAT_COL <- c("#fcd0b4", "#f59a6c", "#de5f26", "#a3370b", "#571a02"); BREAK_COL <- "#97a1ab"
chart_heat_share <- function(s, L, lang, width = 900) {
  p <- plot_ly(s, x = ~date); f <- function(v) paste0(formatC(100 * v, format = "f", digits = 0), "%")
  for (k in 5:0) p <- add_trace(p, y = 100 * s[[paste0("c", k)]], type = "scatter", mode = "lines", stackgroup = "one", name = L(paste0("cat", k)), text = f(s[[paste0("c", k)]]), hovertemplate = "%{text}<extra>%{fullData.name}</extra>",
                                fillcolor = if (k) HEAT_COL[k] else BREAK_COL, line = list(color = "#fff", width = .5))
  finish(p, lang, hovermode = "x unified", margin = list(l = 50, r = 20, t = 10, b = 45), xaxis = do.call(axis, c(list("", showgrid = FALSE, hoverformat = "%Y-%m-%d"), date_ticks(min(s$date), max(s$date), lang, width))),
         yaxis = axis("", range = c(0, 101), ticksuffix = "%", dtick = 25))
}
# One spot: its temperature, the normal and the heatwave limit for the day of the year. Events are shaded.
chart_heat_line <- function(d, e, L, lang, width = 900) {
  f1 <- function(x) ifelse(is.na(x), "\u2013", paste(formatC(x, format = "f", digits = 1), "°C")); from <- pmax(e$from, min(d$date)); last <- tail(d[!is.na(d$temp), ], 1)
  plot_ly(d, x = ~date) |>
    add_lines(y = ~mean, name = L("ht_normal"), line = list(color = "#7a7a7a", width = 1.5), text = f1(d$mean), hovertemplate = "%{text}<extra>%{fullData.name}</extra>") |>
    add_lines(y = ~high, name = L("ht_limit"), line = list(color = INK2, width = 1.5, dash = "dash"), text = f1(d$high), hovertemplate = "%{text}<extra>%{fullData.name}</extra>") |>
    add_lines(y = ~temp, name = L("ht_water"), line = list(color = NOW_COL, width = 2.5), text = f1(d$temp), hovertemplate = "<b>%{text}</b><extra>%{fullData.name}</extra>") |>
    add_annotations(x = last$date, y = last$temp, text = f1(last$temp), showarrow = FALSE, xanchor = "left", xshift = 8, font = list(size = 15)) |>
    finish(lang, hovermode = "x unified", margin = list(l = 50, r = 70, t = 10, b = 45),
           shapes = lapply(seq_len(nrow(e)), function(i) list(type = "rect", yref = "paper", x0 = from[i], x1 = e$to[i] + 1, y0 = 0, y1 = 1, layer = "below", line = list(width = 0), fillcolor = "rgba(245,154,108,.24)")),
           xaxis = do.call(axis, c(list("", showgrid = FALSE, hoverformat = "%Y-%m-%d"), date_ticks(min(d$date), max(d$date), lang, width))), yaxis = axis("°C"))
}

# ---- Upwelling: 30-day means, and where 8 in 10 of the years 1988 to 2025 lay on the same dates
chart_upwell <- function(d, L, lang, width = 900, digits = 1) {
  f <- function(x) ifelse(is.na(x), "\u2013", sub("-", "\u2212", formatC(round(x, digits) + 0, format = "f", digits = digits), fixed = TRUE)); last <- tail(d[!is.na(d$now), ], 1)      # + 0: no "-0.0"
  plot_ly(d, x = ~date) |>
    add_ribbons(ymin = ~lo, ymax = ~hi, name = L("up_range"), fillcolor = BAND, line = list(width = 0), hoverinfo = "skip") |>
    add_lines(y = ~mid, name = L("up_mid"), line = list(color = "#7a7a7a", width = 2), text = f(d$mid), hovertemplate = "%{text}<extra>%{fullData.name}</extra>") |>
    add_lines(y = ~now, name = L("up_now"), line = list(color = NOW_COL, width = 3), text = f(d$now), hovertemplate = "<b>%{text}</b><extra>%{fullData.name}</extra>") |>
    add_markers(x = last$date, y = last$now, showlegend = FALSE, hoverinfo = "skip", marker = list(size = 9, color = NOW_COL, line = list(color = "#fff", width = 2))) |>
    add_annotations(x = last$date, y = last$now, text = f(last$now), showarrow = FALSE, xanchor = "left", xshift = 8, font = list(size = 15)) |>
    finish(lang, hovermode = "x unified", margin = list(l = 50, r = 55, t = 10, b = 45), xaxis = do.call(axis, c(list("", showgrid = FALSE, hoverformat = "%Y-%m-%d"), date_ticks(min(d$date), max(d$date), lang, width))),
           yaxis = axis("", zeroline = TRUE, zerolinecolor = "#8a8a8a"))
}

# ---- Chlorophyll above, temperature and heatwaves below it on the same dates. Three charts, each with its own scale.
# `d`: one row for each week: change and range as log10 x 1000, `then` for the same week of 2015, `seen` the part of the water without cloud
CHL_COL <- "#00897b"
chart_chl <- function(d, s, h, L, lang, width = 900) {
  z <- function(x) x / (1000 * log10(2)); mid <- d$from + 3; f <- function(x) ifelse(is.na(x), "\u2013", times_text(from_log(x))); to <- max(d$to, s$date); every <- range(-1, 1, z(c(d$change, d$lo, d$hi, d$then)), na.rm = TRUE)
  tip <- paste0("<b>", fmt_date(d$from, lang), " \u2013 ", fmt_date(d$to, lang, TRUE), "</b><br>", ifelse(is.na(d$change), L("cp_few"), paste0(f(d$change), " ", L("t_usual"), "<br>", formatC(d$value, format = "f", digits = 2), " mg/m\u00b3")), "<br>", L("c_seen"), ": ", formatC(100 * d$seen, format = "f", digits = 0), "%<br>2015: ", f(d$then))
  gap <- is.na(d$change); tall <- if (width < NARROW) 26 else 0
  a <- plot_ly(x = mid) |>
    add_ribbons(ymin = z(d$lo), ymax = z(d$hi), name = L("cp_range"), fillcolor = BAND, line = list(width = 0), hoverinfo = "skip") |>
    add_lines(y = z(d$then), name = L("cp_2015"), line = list(color = "#404040", width = 1.5, dash = "dash"), hoverinfo = "skip", connectgaps = FALSE) |>
    add_trace(type = "scatter", mode = "lines+markers", y = z(d$change), name = L("this_season"), text = tip, hoverinfo = "text", connectgaps = FALSE, line = list(color = CHL_COL, width = 2.5), marker = list(size = 8, color = CHL_COL, line = list(color = "#fff", width = 1.5)))
  if (any(gap)) a <- add_markers(a, x = mid[gap], y = rep(every[1] - .35, sum(gap)), name = L("cp_gap"), text = tip[gap], hoverinfo = "text", marker = list(symbol = "x-thin", size = 9, line = list(color = INK2, width = 2)))
  v <- seq(ceiling(every[1] - .4), floor(every[2] + .4)); a <- layout(a, yaxis = axis("", tickmode = "array", tickvals = v, ticktext = ifelse(v == 0, L("at_normal"), ifelse(v < 0, paste0("1/", 2^-v), paste0(2^v, "\u00d7"))), range = every + c(-.6, .3), zeroline = TRUE, zerolinecolor = "#8a8a8a"))
  b <- plot_ly(s, x = ~date) |> add_lines(y = ~value, line = list(color = NOW_COL, width = 2), text = signed(s$value), hovertemplate = "%{text} °C<extra></extra>", showlegend = FALSE) |> layout(yaxis = axis("", ticksuffix = "°", zeroline = TRUE, zerolinecolor = "#8a8a8a"))
  parts <- list(a, b); heads <- c(L("cp_part1"), L("cp_part2"))
  if (NROW(h)) { parts[[3]] <- plot_ly(h, x = ~date) |> add_trace(y = 100 * h$share, type = "scatter", mode = "lines", fill = "tozeroy", fillcolor = "rgba(222,95,38,.35)", line = list(color = HEAT_COL[3], width = 1.5), text = paste0(formatC(100 * h$share, format = "f", digits = 0), "%"), hovertemplate = "%{text}<extra></extra>", showlegend = FALSE) |>
    layout(yaxis = axis("", range = c(0, 104), ticksuffix = "%", dtick = 50)); heads <- c(heads, L("cp_part3")) }
  n <- length(parts); share <- if (n == 3) c(.46, .27, .27) else c(.6, .4); top <- 1 - c(0, cumsum(share))[seq_len(n)]
  p <- subplot(parts, nrows = n, shareX = TRUE, titleY = TRUE, heights = share, margin = c(0, 0, .055, .055))
  finish(p, lang, hovermode = "closest", height = 560, margin = list(l = 58, r = 20, t = 60 + tall, b = 45),
         xaxis = do.call(axis, c(list("", showgrid = FALSE, hoverformat = "%Y-%m-%d", range = c(min(d$from) - 3, to + 3)), date_ticks(min(d$from), to, lang, width))),
         annotations = lapply(seq_len(n), function(i) list(xref = "paper", yref = "paper", x = 0, xanchor = "left", y = top[i] - if (i > 1) .055 else 0, yanchor = "bottom", yshift = 3, showarrow = FALSE, text = paste0("<b>", heads[i], "</b>"), font = list(size = 14, color = INK)))) |>
    layout(legend = list(orientation = "h", x = 0, y = 1.055, yanchor = "bottom", font = list(size = 14)))
}

chart_nino <- function(n, L, lang, width = 900) {
  last <- tail(n, 1)
  plot_ly(n, x = ~date) |>
    add_lines(y = ~nino34, name = "Niño 3.4", line = list(color = "#257de0", width = 2), text = signed(n$nino34), hovertemplate = "%{text} °C<extra></extra>", showlegend = FALSE) |>
    add_annotations(x = last$date, y = last$nino34, text = signed(last$nino34), showarrow = FALSE, xanchor = "left", xshift = 6, font = list(size = 15)) |>
    finish(lang, hovermode = "x unified", margin = list(l = 50, r = 45, t = 10, b = 45),
           shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = .5, y1 = .5, layer = "below", line = list(color = INK2, width = 1.5, dash = "6px,4px"))),
           xaxis = do.call(axis, c(list("", showgrid = FALSE, hoverformat = "%Y-%m-%d"), date_ticks(min(n$date), max(n$date), lang, width))),
           yaxis = axis(L("y_degc"), zeroline = TRUE, zerolinecolor = "#8a8a8a"))
}

# One row per pier, north to south; one square per sample, darker with more algae
chart_piers <- function(k, L, lang, width = 900) {
  k$y <- factor(k$name, levels = rev(unique(k$name))); n <- nlevels(k$y); narrow <- width < NARROW
  size <- max(5, min(13, floor((width - if (narrow) 40 else 240) / (as.numeric(diff(range(k$date))) / 7 + 1)) - 1))
  lev <- c("bl_low", "bl_mid", "bl_high", "bl_none_counted")
  k$level <- as.character(cut(k$algae, c(-Inf, 1000, WATER$algae, Inf), lev[1:3])); k$level[is.na(k$level)] <- lev[4]
  v <- function(x, d) ifelse(is.na(x), "\u2013", formatC(x, format = "f", digits = d, big.mark = ","))
  k$tip <- paste0("<b>", k$name, "</b><br>", fmt_date(k$date, lang, TRUE), "<br>", v(k$algae, 0), L("u_cells"), "<br>", v(k$toxin, 2), L("u_toxin"))
  cols <- c(bl_low = "#f3e3f5", bl_mid = "#c58fcf", bl_high = "#86198f", bl_none_counted = "#767676")
  p <- plot_ly(height = if (narrow) 175 + 42 * n else 95 + 32 * n)
  for (g in lev) { d <- k[k$level %in% g, ]
    if (nrow(d)) p <- add_markers(p, data = d, x = ~date, y = ~y, name = L(g), text = ~tip, hoverinfo = "text",
      marker = list(symbol = if (g == lev[4]) "square-x-open" else "square", size = size, color = cols[[g]], line = list(color = "#7a3b82", width = 1))) }
  d <- k[!is.na(k$toxin) & k$toxin > WATER$toxin, ]
  if (nrow(d)) p <- add_markers(p, data = d, x = ~date, y = ~y, name = L("bl_toxin"), text = ~tip, hoverinfo = "text",
    marker = list(symbol = "circle-open", size = size + 8, color = NOW_COL, line = list(color = NOW_COL, width = 3)))
  name_rows(p, levels(k$y), width, lang, showlegend = TRUE,
            xaxis = do.call(axis, c(list("", showgrid = TRUE, hoverformat = "%Y-%m-%d"), date_ticks(min(k$date), max(k$date), lang, if (narrow) width + 80 else width - 200))))
}

# ---- Month by month over decades, drawn alike for the water and for rain: bars from zero or a calendar of years and months, with
# strips below for El Niño and La Niña. `d`: month, value, normal and diff (see rain_at()). `p`: the periods (see enso_periods()).
# Rain is green (`up`) or brown (`down`). `pale`: these two for the other years of chart_same(), as light as they can be and still stand out
# from white (3:1). Water has the colours of the calendar in its bars too. `edge`: from this many degrees on, they stand out from white
LOOK <- list(temp = list(unit = "°C", digits = 1, ramp = SSTA_RAMP, end = 3, edge = 1.2),
             rain = list(unit = "mm", digits = 0, up = "#007d66", down = "#9a5b12", pale = c("#49a292", "#b78a56"), ramp = c("#8c510a", "#d8b365", "#f6e8c3", "#f5f5f5", "#c7eae5", "#5ab4ac", "#01665e")))
NINO_COL <- NOW_COL; NINA_COL <- LESS_COL
HISTORY <- list(all = 286, same = 216, top = 28, foot = 34, left = 52, right = 12)      # heights and margins in pixels
month_number <- function(m) { p <- as.POSIXlt(m); (p$year + 1900) * 12 + p$mon }        # January is 12 times its year
from_normal <- function(v, look) { v <- round(v, look$digits); ifelse(!is.na(v) & v == 0, "0", signed(v, look$digits)) }
# Where the colours end: the round number nearest to what 98 in 100 months stay within. Water has the same scale everywhere
scale_end <- function(v, look) { if (!is.null(look$end)) return(look$end); q <- max(1, stats::quantile(abs(v), .98, na.rm = TRUE, names = FALSE)); s <- c(1, 1.5, 2, 3, 4, 5, 6, 8, 10) * 10^floor(log10(q)); s[which.min(abs(s - q))] }
# The colours of bars. Where they are wide enough, pale ones get an edge in the first colour of their side that stands out from white
bar_look <- function(v, look, wide = TRUE) {
  if (!is.null(look$up)) return(list(color = ifelse(v >= 0, look$up, look$down), line = list(width = 0)))
  shade <- function(v) rgb(grDevices::colorRamp(look$ramp)((pmax(-look$end, pmin(look$end, v)) / look$end + 1) / 2), maxColorValue = 255); v[is.na(v)] <- 0
  list(color = shade(v), line = list(color = shade(sign(v) * pmax(abs(v), look$edge)), width = if (wide) 1 else 0))
}
# Mean of the 12 months around each month. Of 13 months the first and the last count half, so that the seasons cancel out
year_around <- function(v) if (length(v) < 13) rep(NA_real_, length(v)) else as.numeric(stats::filter(v, c(.5, rep(1, 11), .5) / 12))
history_tip <- function(d, p, L, lang, look) {
  f <- function(v) formatC(v, format = "f", digits = look$digits, big.mark = ",")
  paste0("<b>", month_year(d$month, lang), ": ", from_normal(d$diff, look), " ", look$unit, "</b><br>", f(d$value), " ", look$unit, " (", L("hs_normal"), " ", f(d$normal), ")", c("<br>La Niña", "", "<br>El Niño")[enso_side(d$month, p) + 2])
}
# What these charts share. `x`: range of the x axis, `at`: its labels. `strip`: where each period begins and ends on it. `label`: names the newest month, top right
history_frame <- function(plot, lang, height, x, at, yaxis, strip, label, shapes = list(), hover = "closest") {
  tall <- height - HISTORY$top - HISTORY$foot; strip$a <- pmax(strip$a, x[1]); strip$b <- pmin(strip$b, x[2]); strip <- strip[strip$a < strip$b, ]
  bar <- lapply(seq_len(nrow(strip)), function(i) list(type = "rect", yref = "paper", x0 = strip$a[i], x1 = strip$b[i], y0 = -11 / tall, y1 = -5 / tall, line = list(width = 0), fillcolor = if (strip$side[i] > 0) NINO_COL else NINA_COL))
  finish(plot, lang, hovermode = hover, showlegend = FALSE, bargap = 0, margin = list(l = HISTORY$left, r = HISTORY$right, t = HISTORY$top, b = HISTORY$foot), shapes = c(shapes, bar), yaxis = yaxis,
         xaxis = axis("", automargin = FALSE, showgrid = FALSE, range = x, tickmode = "array", tickvals = at$v, ticktext = at$t, ticks = "outside", ticklen = 13, tickcolor = "rgba(0,0,0,0)"),
         annotations = list(list(x = x[2], y = 1, yref = "paper", text = paste0("<b>", label, "</b>"), showarrow = FALSE, xanchor = "right", yanchor = "bottom", yshift = 3, font = list(size = 14, color = INK))))
}
year_labels <- function(years, px) { by <- c(1, 2, 5, 10, 20); by <- by[match(TRUE, by * px >= 44, nomatch = 5)]; years[years %% by == 0] }      # every 1, 2, 5 years, as the room allows
bar_axis <- function(v, look) { r <- range(0, v, na.rm = TRUE); r <- r + c(-.06, .06) * max(diff(r), 10^-look$digits); t <- pretty(r, 4); t <- t[t >= r[1] & t <= r[2]]; axis("", range = r, tickmode = "array", tickvals = t, ticktext = from_normal(t, list(digits = if (all(t == round(t))) 0 else 1)), zeroline = TRUE, zerolinecolor = "#8a8a8a") }
newest_label <- function(d, look, lang) paste0(month_year(d$month, lang, long = FALSE), ": ", from_normal(d$diff, look), " ", look$unit)
stem <- function(x, y, top) list(type = "line", x0 = x, x1 = x, y0 = y, y1 = top, line = list(color = INK, width = 1.5))

# `years`: how many to show, 0 for all
chart_history <- function(d, p, L, lang, width = 900, look = LOOK$temp, form = "bars", years = 0) {
  d$k <- month_number(d$month); d$mean <- year_around(d$diff); d$tip <- history_tip(d, p, L, lang, look); last <- tail(d[!is.na(d$diff), ], 1); end <- scale_end(d$diff, look); room <- width - HISTORY$left - HISTORY$right; h <- HISTORY$all
  if (form == "calendar") {
    d$y <- d$k %/% 12; if (years > 0) d <- d[d$y > max(d$y) - years, ]; y <- min(d$y):max(d$y); px <- room / length(y); z <- tip <- matrix(NA, 12, length(y)); at <- cbind(d$k %% 12 + 1, match(d$y, y)); z[at] <- pmax(-end, pmin(end, d$diff)); tip[at] <- d$tip
    m <- c(1, 4, 7, 10); n <- length(look$ramp); g <- last$k %/% 12; r <- last$k %% 12 + 1; v <- year_labels(y, px)
    return(plot_ly(height = h) |> add_heatmap(x = y, y = 1:12, z = z, zmin = -end, zmax = end, colorscale = lapply(seq_len(n), function(i) list((i - 1) / (n - 1), look$ramp[i])), showscale = FALSE, text = tip, hoverinfo = "text", hoverongaps = FALSE, xgap = if (px > 6) 1 else 0, ygap = 1) |>
      history_frame(lang, h, range(y) + c(-.5, .5), list(v = v, t = v), axis("", range = c(12.5, .5), showgrid = FALSE, ticks = "", tickmode = "array", tickvals = m, ticktext = if (lang == "es") MONTHS_ES[m] else month.abb[m]),
                    data.frame(a = month_number(p$from) / 12 - .5, b = (month_number(p$to) + 1) / 12 - .5, side = p$side), newest_label(last, look, lang), list(list(type = "rect", x0 = g - .5, x1 = g + .5, y0 = r - .5, y1 = r + .5, line = list(color = INK, width = 2.5)))))
  }
  if (years > 0) d <- d[d$k > last$k - 12 * years, ]
  x <- range(d$k) + c(-.7, .7); px <- 12 * room / diff(x); v <- year_labels(seq(ceiling(x[1] / 12), floor(x[2] / 12)), px); at <- list(v = 12 * v, t = v); y <- bar_axis(d$diff, look)
  if (px > 150) { k <- d$k[d$k %% 12 %in% c(3, 6, 9)]; at <- list(v = c(at$v, k), t = c(at$t, (if (lang == "es") MONTHS_ES else month.abb)[k %% 12 + 1])) }
  plot_ly(d, x = ~k, height = h) |>
    add_bars(y = ~diff, width = if (px < 30) 1 else .84, marker = bar_look(d$diff, look, px > 72), hovertext = ~tip, textposition = "none", hoverinfo = "text") |>
    add_lines(y = ~mean, line = list(color = "#fff", width = 5), hoverinfo = "skip", connectgaps = FALSE) |> add_lines(y = ~mean, line = list(color = INK, width = 2), hoverinfo = "skip", connectgaps = FALSE) |>
    add_markers(x = last$k, y = last$diff, hoverinfo = "skip", cliponaxis = FALSE, marker = list(size = 9, color = INK, line = list(color = "#fff", width = 1.5))) |>
    history_frame(lang, h, x, at, y, data.frame(a = month_number(p$from) - .5, b = month_number(p$to) + .5, side = p$side), newest_label(last, look, lang), list(stem(last$k, last$diff, y$range[2])), "x")
}
# The same month in every year, such as every November. Of rain, the newest one is strong and the others are paler
chart_same <- function(d, p, month, L, lang, width = 900, look = LOOK$temp) {
  d <- d[as.POSIXlt(d$month)$mon + 1 == month & !is.na(d$diff), ]; d$tip <- history_tip(d, p, L, lang, look); d$y <- month_number(d$month) %/% 12; last <- tail(d, 1); x <- range(d$y) + c(-.6, .6); v <- year_labels(min(d$y):max(d$y), (width - HISTORY$left - HISTORY$right) / diff(x)); y <- bar_axis(d$diff, look)
  side <- enso_side(d$month, p); i <- side != 0; bar <- bar_look(d$diff, look); if (!is.null(look$pale)) bar$color <- ifelse(d$y == last$y, bar$color, ifelse(d$diff >= 0, look$pale[1], look$pale[2]))
  plot_ly(d, x = ~y, height = HISTORY$same) |>
    add_bars(y = ~diff, width = .8, marker = bar, hovertext = ~tip, textposition = "none", hoverinfo = "text") |>
    history_frame(lang, HISTORY$same, x, list(v = v, t = v), y, data.frame(a = d$y[i] - .4, b = d$y[i] + .4, side = side[i]), newest_label(last, look, lang), list(stem(last$y, max(0, last$diff), y$range[2])), "x")
}
