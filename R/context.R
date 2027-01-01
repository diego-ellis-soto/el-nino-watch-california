# context.R - what the sea was like at one place on a given day, and in the 7 and 30 days that end on that day.
# Later days are never used: what came after a record cannot explain it. These are conditions at the time, not causes.
# iNaturalist hides the exact place of some species. For those (`hidden`), means of the whole local area are used instead.

# Mean of the last 1, 7 and 30 days up to `day`, from named daily values: value and number of days with data
last_means <- function(v, day, n = c(1, 7, 30)) {
  k <- as.Date(names(v)); lapply(n, function(j) { x <- v[k > day - j & k <= day]; x <- x[!is.na(x)]; list(value = if (length(x)) mean(x) else NA_real_, days = length(x), of = j) })
}

context_at <- function(data, lat, lon, area, day, hidden = FALSE) {
  key <- if (is.na(area)) NULL else area; px <- data$px; cell <- if (!hidden) near_cell(lat, lon, px); if (is.null(cell) && is.null(key)) return(NULL)
  newest <- function(v) { k <- as.Date(names(v)); k <- k[k <= day & !is.na(v)]; if (length(k)) max(k) }
  # Water temperature against normal
  t <- if (!is.null(cell)) data$maps[px$cell[cell$row], ] else { s <- data$sst; s <- s[s$product == "ssta" & s$region == key, ]; setNames(s$value, format(s$date)) }
  temp <- if (!is.null(newest(t))) list(last = newest(t), means = last_means(t, day))
  # Marine heatwave: in the cell, or the part of the area that is in one
  h <- data$heat; heat <- if (is.null(h)) NULL else if (!is.null(cell)) heat_on(h, cell$row, day) else { s <- h$share; s <- s[s$region == key & s$date <= day, ]; if (nrow(s)) { x <- s[which.max(as.numeric(s$date)), ]; list(day = x$date, share = x$share, days = x$typical) } }
  chl <- if (!is.null(data$chl)) chl_at(data$chl, data$chl_history, lat, lon, day, if (is.null(cell)) key)
  list(day = day, cell = cell, temp = temp, heat = heat, chl = chl, upwell = if (!is.null(data$upwell) && !is.null(key)) upwell_at(data$upwell, key, day))
}
