# clusters.R - dead animals along the coast: where are there more than usual, which records may show
# the same animal, and which notes tell of many more? No network calls in this file.

# ---- What a note says -----------------------------------------------------------------------

# How many dead animals does the observer's note mention? "At least 50 dead birds on this beach" is one
# record but a mass die-off. Gives the lowest number the note allows (20 for "20-25", 24 for "dozens"),
# NA when it gives none. Only numbers of dead animals: not lengths, dates or distances. English and Spanish.
WORDS <- c(two = 2, three = 3, four = 4, five = 5, six = 6, seven = 7, eight = 8, nine = 9, ten = 10, eleven = 11, twelve = 12, fifteen = 15, twenty = 20, thirty = 30, forty = 40, fifty = 50,
           dos = 2, tres = 3, cuatro = 4, cinco = 5, seis = 6, siete = 7, ocho = 8, nueve = 9, diez = 10, once = 11, doce = 12, quince = 15, veinte = 20, treinta = 30, cuarenta = 40, cincuenta = 50)
# Long notes are mostly species accounts, so only the beginning is read
plain_note <- function(note) substr(tolower(gsub("https?://\\S+", " ", ifelse(is.na(note), "", note))), 1, 400)
told_dead <- function(note) {
  x <- plain_note(note); x <- gsub("\\b(19|20)\\d\\d\\b", " ", x)                                          # years are not counts
  x <- gsub("half a dozen|half dozen|media docena", "6", x); x <- gsub("(a couple|several|couple) dozens?", "24", x)
  x <- gsub("\\ba dozen|\\bone dozen|\\buna docena", "12", x); x <- gsub("\\bdozens( and dozens)?|\\bdocenas|\\bdecenas", "24", x); x <- gsub("\\bdozen\\b", "12", x)
  x <- gsub("\\bhundreds|\\bcientos|\\bcentenares", "200", x); x <- gsub("\\bthousands|\\bmiles de", "2000 ", x)
  for (w in names(WORDS)) x <- gsub(paste0("\\b", w, "\\b"), WORDS[[w]], x)
  x <- gsub("(\\d),(\\d{3})\\b", "\\1\\2", x); x <- gsub("(\\d+)\\s*(-|\u2013|to|or|a|o)\\s*\\d+\\b", "\\1", x, perl = TRUE)      # "20-25" -> 20
  dead <- "(?:dead|deceased|carcass(?:es)?|carcase?s|corpses?|bodies|muert[oa]s?|cad[a\u00e1]veres)"
  life <- "(?:birds?|seabirds?|murres?|cormorants?|shearwaters?|grebes?|loons?|pelicans?|gulls?|fulmars?|auklets?|sea ?lions?|seals?|fish(?:es)?|chitons?|crabs?|urchins?|sea ?stars?|squids?|jell(?:y|ies)\\w*|aves|peces|lobos)"
  n <- "(?<![\\w./#'\u2019])(\\d{1,4})(?![\\d./:('\u2019\"\u201d%]|\\s*(?:ft|feet|foot|in|inch(?:es)?|cm|mm|m|km|mi|miles?|yards?|yds?|meters?|metros?|lbs?|pounds?|years?|months?|weeks?|days?|hours?|hrs?|min(?:utes)?|am|pm|a\u00f1os|d\u00edas|st|nd|rd|th)\\b)\\+?\\)?"
  gap <- "\\s+(?:[^\\s.;!?\\d]+\\s+){0,3}?"
  find <- function(p, x) { m <- gregexpr(p, x, perl = TRUE); vapply(seq_along(x), function(i) { s <- attr(m[[i]], "capture.start"); if (m[[i]][1] < 0) return(NA_real_)
    max(as.numeric(substring(x[i], s, s + attr(m[[i]], "capture.length") - 1)), na.rm = TRUE) }, 1) }
  hits <- cbind(find(paste0(n, gap, dead), x), find(paste0(dead, "\\s+(?:[^\\s.;!?\\d]+\\s+){0,3}?\\(", n), x),
                find(paste0("(?:counted|one of|total of|contamos|cont\u00e9|uno de)\\s+(?:[^\\s.;!?\\d]+\\s+){0,2}?", n), x), ifelse(grepl(dead, x, perl = TRUE), find(paste0(n, gap, life), x), NA))
  out <- suppressWarnings(apply(hits, 1, max, na.rm = TRUE)); out[!is.finite(out) | out < 5 | out > 5000] <- NA; as.integer(out)
}

# Notes that speak of many dead animals without giving a number
told_many <- function(note) {
  x <- plain_note(note)
  many <- "(?:so many|very many|too many|many|lots|a lot|numerous|tons|loads|countless|scores|large numbers?|high numbers?|muchos|muchas|numerosos|numerosas)"
  dead <- "(?:dead|deceased|carcass(?:es)?|carcase?s|corpses|muert[oa]s|cad[a\u00e1]veres|dying|die[- ]?ing)"
  near <- "(?:\\s+[^\\s.;!?]+){0,5}?\\s+"
  grepl(paste0("\\b", many, near, dead, "\\b|\\b", dead, near, many, "\\b|die[- ]?offs?\\b|mass (?:mortality|stranding|death)|mortandad"), x, perl = TRUE) &
    !grepl(paste0("\\bnot ", many, "|\\bno other"), x, perl = TRUE)
}

# ---- Records that may show the same animal ----------------------------------------------------

# A flag only. Every record still counts everywhere, because animals that die together also lie
# together: in a check of 71 photo pairs by the same person, only 2 clearly showed the same animal.
#   same person:    same species, within 25 m and 5 minutes of an earlier record of theirs
#   another person: same species, within 100 m and 3 days of an earlier record. For large animals
#                   this is often one carcass that several people photographed.
REPEAT <- list(self_m = 25, self_min = 5, other_m = 100, other_days = 3)
metres <- function(lat, lon, lat2, lon2) 111195 * sqrt((lat - lat2)^2 + ((lon - lon2) * cos(lat * pi / 180))^2)

# Adds, for each record: the earlier record it may repeat (`rep_of`), how far apart (`rep_m`, `rep_min`), and `rep_self`
flag_repeats <- function(d, r = REPEAT) {
  n <- nrow(d); of <- m_ <- min_ <- rep(NA_real_, n); self_ <- rep(NA, n)
  t <- as.numeric(as.POSIXct(substr(d$time, 1, 19), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")) / 60
  day <- as.numeric(d$date); lat <- d$lat; lon <- d$lon; user <- d$user; id <- d$id; ok <- which(!d$obscured & !is.na(lat))
  for (k in split(ok, d$taxon_id[ok])) {
    if (length(k) < 2) next
    k <- k[order(day[k], t[k], id[k])]; first <- findInterval(day[k] - r$other_days - .5, day[k]) + 1
    for (j in seq_along(k)[-1]) {
      if (first[j] >= j) next
      i <- k[j]; b <- k[first[j]:(j - 1)]; m <- metres(lat[i], lon[i], lat[b], lon[b]); near <- m <= r$other_m; if (!any(near)) next
      b <- b[near]; m <- m[near]; self <- user[b] == user[i]; dt <- t[i] - t[b]
      h <- which(!self | (day[b] == day[i] & m <= r$self_m & (is.na(dt) | dt <= r$self_min))); if (!length(h)) next
      h <- h[order(!self[h], m[h])][1]
      of[i] <- id[b[h]]; m_[i] <- m[h]; self_[i] <- self[h]; min_[i] <- if (self[h]) dt[h] else 1440 * (day[i] - day[b[h]])
    }
  }
  d$rep_of <- of; d$rep_m <- m_; d$rep_min <- min_; d$rep_self <- self_; d
}

# ---- Clusters ---------------------------------------------------------------------------------

# A spatial scan (Kulldorff 1997), scored against an expected number (Neill 2009). A circle of 2, 5,
# 10 or 20 km is laid around every spot with a dead animal. Expected = dead animals in that circle on
# the same dates of the four earlier years, each year scaled to this season's number of people
# recording there. The strongest circles are kept, as long as they share no record.
# Birds, mammals, fish and turtles are searched as groups. Shells and other invertebrates are searched
# one species at a time, because a person picking up shells logs many species in one visit.
CLUSTER <- list(radius = c(2, 5, 10, 20), min_n = 6, min_ratio = 2.5, min_score = 10, holds = 2, holds_n = 3)
WHOLE_GROUPS <- c("birds", "mammals", "fishes", "turtles")

find_clusters <- function(d, people, window, now = 1, years = seq_along(windows(window)), cfg = CFG, p = CLUSTER) {
  w <- windows(window); d$yr <- NA_integer_; for (i in years) d$yr[in_window(d$date, w[[i]])] <- i
  a <- match(d$area, cfg$areas$key); keep <- !is.na(d$yr) & !d$obscured & !is.na(d$lat) & !is.na(a) & d$group != "other"; d <- d[keep, ]; a <- a[keep]
  E <- vapply(cfg$areas$key, function(k) vapply(w, function(v) effort_in(people, v, k), 1), numeric(length(w)))        # [year, area]
  d$s <- E[cbind(rep(now, nrow(d)), a)] / E[cbind(d$yr, a)]; past <- setdiff(years, now); out <- NULL
  unit <- ifelse(d$group %in% WHOLE_GROUPS, d$group, d$sci); size <- table(unit[d$yr == now])
  for (u in names(size)[size >= p$min_n]) {
    x <- d[unit == u, ]; is_now <- x$yr == now
    cen <- unique(data.frame(lat = round(x$lat[is_now], 2), lon = round(x$lon[is_now], 2)))
    D <- 111.195 * sqrt(outer(cen$lat, x$lat, "-")^2 + (outer(cen$lon, x$lon, "-") * cos(cen$lat * pi / 180))^2)          # km, [centre, record]
    Y <- vapply(c(now, past), function(k) ifelse(x$yr == k, x$s, 0), numeric(nrow(x)))                                       # [record, year]
    z <- do.call(rbind, lapply(p$radius, function(r) { y <- ((D <= r) + 0) %*% Y; e <- y[, -1, drop = FALSE]
      data.frame(i = seq_len(nrow(cen)), cen, km = r, n = y[, 1], expected = (rowSums(e) + 1) / length(past), top = do.call(pmax, as.data.frame(e))) }))      # + 1: one animal in all earlier years, so that "never before" is not zero
    z$ratio <- z$n / z$expected; z$score <- z$n * log(z$ratio) - (z$n - z$expected)
    z <- z[z$n >= p$min_n & z$ratio >= p$min_ratio & z$n > z$top & z$score >= p$min_score, ]; z <- z[order(-z$score, z$km), ]; used <- rep(FALSE, nrow(x))
    for (j in seq_len(nrow(z))) {
      hit <- which(is_now & D[z$i[j], ] <= z$km[j]); if (any(used[hit])) next
      used[hit] <- TRUE; out <- rbind(out, cbind(unit = u, z[j, c("lat", "lon", "km", "n", "expected", "top", "ratio", "score")], describe(x[hit, ], z$expected[j], p)))
    }
  }
  if (is.null(out)) return(NULL)
  out <- out[order(-out$score), ]; rownames(out) <- NULL; out
}

# Dead animals inside the circle of one cluster `z`, on the same dates of every year. `value` is what find_clusters() compares:
# scaled to this season's number of people in each local area.
cluster_years <- function(d, people, window, z, cfg = CFG) {
  w <- windows(window); d <- d[!d$obscured & !is.na(d$lat) & !is.na(d$area) & d$group != "other" & (if (z$unit %in% WHOLE_GROUPS) d$group else d$sci) == z$unit, ]
  d <- d[111.195 * sqrt((d$lat - z$lat)^2 + ((d$lon - z$lon) * cos(z$lat * pi / 180))^2) <= z$km, ]; a <- match(d$area, cfg$areas$key)
  E <- vapply(cfg$areas$key, function(k) vapply(w, function(v) effort_in(people, v, k), 1), numeric(length(w)))
  data.frame(year = year_names(window), n = vapply(w, function(v) sum(in_window(d$date, v)), 0L), value = vapply(seq_along(w), function(i) { k <- in_window(d$date, w[[i]]); sum(E[1, a[k]] / E[i, a[k]]) }, 0))
}

# What a cluster is made of, and two warnings: does it rest on one person (it would not stand without
# its busiest observer), and may it be one or a few animals that many people photographed (half of the
# records may repeat someone else's)? Pairs by the same person do not count for the second warning,
# because they mostly show different animals. `main` is the most common species, with its subspecies.
describe <- function(h, expected, p = CLUSTER) {
  by <- sort(table(h$user), decreasing = TRUE); sp <- sort(table(if (is.null(h$species)) h$sci else ifelse(is.na(h$species), h$sci, h$species)), decreasing = TRUE); rep <- sum(!is.na(h$rep_of)); shared <- sum(h$rep_self %in% FALSE)
  busy <- as.integer(by[1]); left <- nrow(h) - busy; told <- if (is.null(h$told)) NA else suppressWarnings(max(h$told, na.rm = TRUE))
  d <- data.frame(group = names(sort(-table(h$group)))[1], area = names(sort(-table(h$area)))[1], people = length(by), days = length(unique(h$date)), from = min(h$date), to = max(h$date),
             busiest = busy, repeats = rep, told = if (is.finite(told)) told else NA, many = any(h$many), main = names(sp)[1], main_n = as.integer(sp[1]), kinds = length(sp),
             one_person = left < p$holds_n || left / expected < p$holds, maybe_same = shared >= nrow(h) / 2)
  d$ids <- list(h$id); d
}
