# signals.R - turns records into "is this unusual?" No network calls in this file.
#
# Two problems with crowd-sourced dead-animal records, and what is done about each:
#  1. More people are looking this winter. So counts are never compared directly: they are
#     divided by the number of people recording marine life in the same region each week.
#     Not by photos: one diver can add 200 photos of live fish in a day.
#  2. One person can log 80 carcasses on one beach walk. So the unit is a REPORT:
#     one observer, one species, one day, one region - however many photos they added.

EVENT_SHIFTS <- 1:4   # compare with the same calendar dates 1, 2, 3 and 4 years earlier

species_name <- function(sci, rank) {
  ok <- rank %in% c("species", "subspecies", "variety", "form")
  out <- rep(NA_character_, length(sci))
  out[ok] <- vapply(strsplit(sci[ok], " "), function(w) paste(head(w, 2), collapse = " "), "")
  out
}

shift_years <- function(d, k) { lt <- as.POSIXlt(d); lt$year <- lt$year - k; as.Date(lt) }

as_reports <- function(dead) {
  dead <- dead[!is.na(dead$date) & !is.na(dead$region), ]
  dead$species <- species_name(dead$sci, dead$rank)
  key <- ifelse(is.na(dead$species), dead$sci, dead$species)
  dead[!duplicated(paste(dead$user, dead$date, dead$region, key)), ]
}

in_window <- function(d, w) !is.na(d) & d >= w[1] & d <= w[2]

monday <- function(d) d - (as.POSIXlt(d)$wday + 6) %% 7

# Effort is a number of people per week (weeks start on Monday). A window that covers part
# of a week gets that share of its people. `days` is 7, or fewer for the current week.
effort_in <- function(effort, w, region = NULL) {
  e <- if (is.null(region)) effort else effort[effort$region == region, ]
  from <- as.numeric(e$date)
  days <- pmin(from + e$days - 1, as.numeric(w[2])) - pmax(from, as.numeric(w[1])) + 1
  sum(e$n * pmax(days, 0) / e$days)
}

# The window itself, then the same dates in each earlier year
windows <- function(w) c(list(w), lapply(EVENT_SHIFTS, function(k) shift_years(w, k)))

# What to call each of them: "2026", or "2026\u201327" for a period that runs into the next year
year_names <- function(window) vapply(windows(window), function(w) { y <- unique(format(w, "%Y")); if (length(y) == 1) y else paste0(y[1], "\u2013", substr(y[2], 3, 4)) }, "")

# x1 reports out of e1 records now, x0 out of e0 in the baseline
rate_ratio <- function(x1, e1, x0, e0) {
  if (e1 <= 0 || e0 <= 0 || (x1 + x0) == 0) return(c(ratio = NA, lo = NA, hi = NA))
  ci <- stats::poisson.test(c(x1, x0), c(e1, e0))$conf.int
  c(ratio = if (x0 > 0) (x1 / e1) / (x0 / e0) else NA, lo = ci[1], hi = ci[2])
}

# One row per species with its reports now, the same dates in earlier years, and a flag.
# Flagged only if ALL hold: enough reports, enough different observers, at least
# min_ratio times normal with a 95% interval above 1, and a higher rate than in
# EVERY one of the four earlier years (this guards against ordinary bad years).
find_spikes <- function(reports, effort, window, region = NULL, cfg = CFG) {
  r <- reports[!is.na(reports$species) & (if (is.null(region)) TRUE else reports$region == region), ]
  now <- r[in_window(r$date, window), ]
  if (!nrow(now)) return(NULL)
  w <- windows(window); e <- vapply(w, function(x) effort_in(effort, x, region), 0)
  e1 <- e[1]; e0 <- e[-1]
  rows <- lapply(split(now, now$species), function(s) {
    old <- r$date[r$species == s$species[1]]
    x0 <- vapply(w[-1], function(x) sum(in_window(old, x)), 0L)
    rr <- rate_ratio(nrow(s), e1, sum(x0), sum(e0))
    data.frame(species = s$species[1], common = s$common[order(s$rank != "species")][1], group = s$group[1],
               taxon_id = s$taxon_id[order(s$rank != "species")][1],
               reports = nrow(s), observers = length(unique(s$user)), expected = sum(x0) / sum(e0) * e1,
               ratio = rr[["ratio"]], lo = rr[["lo"]], hi = rr[["hi"]],
               beats_all = nrow(s) / e1 > max(ifelse(e0 > 0, x0 / e0, 0)),
               last_date = max(s$date), row.names = NULL)
  })
  d <- do.call(rbind, rows)
  d$flag <- d$reports >= cfg$min_reports & d$observers >= cfg$min_observers & d$beats_all &
    !is.na(d$lo) & d$lo > 1 & (is.na(d$ratio) | d$ratio >= cfg$min_ratio)
  d[order(-d$flag, -d$lo, -d$reports), ]
}

# One species on the same dates of every year, this season first. `value`: its reports, scaled to this season's number of people
species_years <- function(reports, effort, window, species, region = NULL) {
  w <- windows(window); e <- vapply(w, function(x) effort_in(effort, x, region), 0); r <- reports[reports$species %in% species & (if (is.null(region)) TRUE else reports$region %in% region), ]
  n <- vapply(w, function(x) sum(in_window(r$date, x)), 0L)
  data.frame(year = year_names(window), n = n, people = vapply(w, function(x) length(unique(r$user[in_window(r$date, x)])), 0L), value = ifelse(e > 0, n * e[1] / e, NA), now = seq_along(w) == 1)
}

# Reports by animal group: this season, the same dates in earlier years, and the rate
# per 1,000 people
group_rates <- function(reports, effort, window, region = NULL) {
  w <- windows(window); e <- vapply(w, function(x) effort_in(effort, x, region), 0)
  do.call(rbind, lapply(names(GROUPS), function(g) {
    d <- reports$date[reports$group == g & (if (is.null(region)) TRUE else reports$region == region)]
    x <- vapply(w, function(k) sum(in_window(d, k)), 0L)
    rr <- rate_ratio(x[1], e[1], sum(x[-1]), sum(e[-1]))
    if (sum(x) < 5) rr[] <- NA                        # too few reports to compare
    data.frame(group = g, reports = x[1], min0 = min(x[-1]), max0 = max(x[-1]),
               now = 1000 * x[1] / e[1], normal = 1000 * sum(x[-1]) / sum(e[-1]),
               ratio = rr[["ratio"]], lo = rr[["lo"]], hi = rr[["hi"]])
  }))
}

# Weekly series: dead reports per 1,000 people over a 4-week trailing window, with the
# range of the same weeks in the four earlier years. The last point is always `to`.
weekly_rate <- function(reports, effort, group, from, to, region = NULL, span = 28) {
  ends <- rev(seq(to, from, by = "-7 days"))
  d <- reports$date[(if (group == "all") reports$group != "other" else reports$group == group) &
                      (if (is.null(region)) TRUE else reports$region == region)]
  rate <- function(end) {
    w <- c(end - span + 1, end); e <- effort_in(effort, w, region)
    if (e < 50) NA else 1000 * sum(in_window(d, w)) / e
  }
  all <- vapply(c(0, EVENT_SHIFTS), function(k) vapply(seq_along(ends), function(i) rate(shift_years(ends[i], k)), 0),
                numeric(length(ends)))
  all <- matrix(all, nrow = length(ends)); past <- all[, -1, drop = FALSE]
  over <- function(f) apply(past, 1, function(x) if (all(is.na(x))) NA_real_ else f(x[!is.na(x)]))     # too few people in every earlier year
  data.frame(date = ends, now = all[, 1], lo = over(min), hi = over(max), mid = over(mean))
}

# Species seen since the event began that were new, scarce, or are suddenly common here.
#   new_ca     - no earlier iNaturalist record anywhere on the California coast
#   new_region - none in this region, though recorded elsewhere on the coast
#   rare       - at most cfg$rare_max earlier records in this region
#   surge      - more records this season than in all earlier years together
find_unusual <- function(event_species, before_species, cfg = CFG) {
  prior <- tapply(before_species$n, list(as.character(before_species$taxon_id),
                                         factor(before_species$region, cfg$regions$key)), sum, default = 0)
  id <- as.character(event_species$taxon_id)
  known <- id %in% rownames(prior)
  for (k in cfg$regions$key) {
    event_species[[paste0("prior_", k)]] <- 0L
    event_species[[paste0("prior_", k)]][known] <- as.integer(prior[id[known], k])
  }
  p <- as.matrix(event_species[paste0("prior_", cfg$regions$key)])
  here <- p[cbind(seq_len(nrow(p)), match(event_species$region, cfg$regions$key))]
  event_species$prior_here <- here; event_species$prior_all <- rowSums(p)
  event_species$status <- ifelse(event_species$prior_all == 0, "new_ca",
                          ifelse(here == 0, "new_region", ifelse(here <= cfg$rare_max, "rare",
                          ifelse(event_species$n > here, "surge", NA))))
  u <- event_species[!is.na(event_species$status), ]
  # Better known from farther south: the California regions to the south have more than a few
  # earlier records, and more than the rest of the coast. cfg$regions runs north to south.
  p <- as.matrix(u[paste0("prior_", cfg$regions$key)])
  south <- rowSums(p * outer(match(u$region, cfg$regions$key), seq_along(cfg$regions$key), "<"))
  u$from_south <- south > cfg$rare_max & south > u$prior_all - south
  u
}

# ... or better known from Pacific Mexico than from the whole California coast. Few people
# record in Baja, so even one or two records there count for a species never seen here.
from_south <- function(u, mexico) {
  n <- mexico$n[match(u$taxon_id, mexico$taxon_id)]
  u$from_south | (!is.na(n) & n > u$prior_all)
}

# ---- One place, or several? ----------------------------------------------------------------
# A species new to a region can be one animal that strayed (a vagrant) or the first of many. The records
# cannot tell which, but they do show whether all of them come from one place: within CFG$one_place_km of
# each other. iNaturalist hides some positions and shows a random point in the same square of a fixed
# 0.2-degree grid instead, so a hidden record can be anywhere in its square. Two places need certainty:
# the shortest distance that the squares allow must be longer than the limit.
one_place <- function(lat, lon, hidden, km = CFG$one_place_km) {
  k <- !is.na(lat) & !is.na(lon); lat <- lat[k]; lon <- lon[k]; hidden <- rep_len(hidden, length(k))[k] %in% TRUE
  if (length(lat) < 2) return(TRUE)
  apart <- function(x) { lo <- ifelse(hidden, floor(x / .2 + 1e-9) * .2, x); g <- outer(lo, ifelse(hidden, lo + .2, x), "-"); pmax(g, t(g), 0) }
  max(111.195 * sqrt(apart(lat)^2 + (apart(lon) * cos(mean(lat) * pi / 180))^2)) <= km
}
# For each unusual species and region, from every record of the season, so that the answer does not change with the
# period or the local area someone picks. Confirmed records decide; the others only where none is confirmed yet.
#   one   - seen in one place only
#   stray - ... and it may be a vagrant: an animal that is new or rare in the region, and known from farther south or
#           never recorded so far north. Seaweeds, and species already known in the region, are not called vagrants.
seen_where <- function(u, obs, north) {
  key <- paste(species_name(u$sci, u$rank), u$region); at <- paste(obs$species, obs$region); sure <- obs$grade == "research"
  each <- function(k) vapply(split(which(k), at[k]), function(i) one_place(obs$lat[i], obs$lon[i], obs$obscured[i]), NA)
  one <- unname(each(sure)[key]); u$one <- ifelse(is.na(one), unname(each(rep(TRUE, nrow(obs)))[key]), one)
  far <- at[obs$id %in% north$id[!is.na(north$n) & north$n == 0]]
  u$stray <- u$one & group_of(u$ancestors) != "other" & u$status != "surge" & (u$from_south | key %in% far)      # "other" is seaweed here
  u
}

# ---- Living animals: how many people saw each species ------------------------------------
# One count = one observer, one species, one site, however many photos they added or days they
# went. Photos will not do: ten people can make a third of a site's records, and people add more
# photos each year. In a test on Monterey Bay, photos gave the wrong answer for 3 species in 10.
#
# Recording grows every year in two ways: more people take part, and each of them records more. North of
# Point Conception, people listed 6.3 sea-life species each in autumn 2026 and 4.7 in autumn 2022. Dividing
# by people corrects only the first, and makes sea life seem to rise by 6 to 11% a year. So a species is
# compared with all sightings of the same kind of life: birds with birds; fish, invertebrates and seaweeds
# with each other. Then the four earlier years stay close to normal. Mammals and turtles are divided by the
# number of people who recorded anything, because anyone will photograph a whale. That shows no such drift.
# Newcomers, seen by fewer than 10 people in the earlier years, are left out of the total. In autumn 2026
# tropical fish and sea slugs were 13% of the sea life listed in the south. Counting them as effort would
# make every other species look 13% rarer. They are picked once, from all months since July: picking them
# from a few days would leave out species that only happened to be missed then, and make the rest look too common.
PEERS <- c(birds = "birds", fishes = "sea life", molluscs = "sea life", crustaceans = "sea life", echinoderms = "sea life", jellies = "sea life", other = "sea life", mammals = "all", turtles = "all")
SEA_LIFE <- names(PEERS)[PEERS == "sea life"]

# `seen` has one row for each observer, species, site and day. `peers` gives each species (by name)
# the kind of life it is compared with; species without one are compared with everyone. `new` lists the newcomers.
# Gives x, the number of observers of each species [site, species, year], and n, the number of observers of
# each kind of life [site, year, kind]. Year 1 is this season, then the same dates 1, 2, 3 and 4 years earlier.
seen_by_site <- function(seen, window, sites = CFG$areas$key, peers = NULL, new = NULL) {
  sp <- sort(unique(seen$sp)); A <- length(sites); S <- length(sp); w <- windows(window)
  a <- match(seen$area, sites); s <- match(seen$sp, sp); u <- match(seen$user, unique(seen$user))
  p <- if (is.null(peers)) rep("all", S) else unname(peers[as.character(sp)]); p[is.na(p)] <- "all"; kinds <- union("all", p)
  x <- array(0, c(A, S, length(w)), list(sites, sp, NULL)); n <- array(0, c(A, length(w), length(kinds)), list(sites, NULL, kinds))
  for (i in seq_along(w)) {
    k <- which(in_window(seen$date, w[[i]]))
    x[, , i] <- tabulate((unique(a[k] + A * (s[k] - 1) + A * S * (u[k] - 1)) - 1) %% (A * S) + 1, A * S)
    for (q in kinds) { j <- if (q == "all") k else k[p[s[k]] == q]; n[, i, q] <- tabulate((unique(a[j] + A * (u[j] - 1)) - 1) %% A + 1, A) }
  }
  list(x = x, n = n, peer = match(p, kinds), known = !sp %in% new)
}

# The months a period covers, this season and the four earlier years, at every site. `done` lists the ones
# already downloaded as "site month", such as "humboldt 2025-10". Gives the missing ones. The latest month
# comes first, for all five years, then the month before it: so the shorter periods are ready first.
months_missing <- function(window, done, sites = CFG$areas$key) {
  m <- do.call(rbind, lapply(windows(window), function(v) rev(format(seq(as.Date(format(v[1], "%Y-%m-01")), v[2], by = "month"), "%Y-%m"))))
  d <- expand.grid(area = sites, month = unique(as.vector(m)), stringsAsFactors = FALSE); d[!paste(d$area, d$month) %in% done, ]
}
# With a month missing, everything would look more or less common than it is
months_in <- function(...) nrow(months_missing(...)) == 0
# The calendar months of a period, as windows of their own. The last one ends with the period.
month_windows <- function(window) lapply(seq(as.Date(format(window[1], "%Y-%m-01")), window[2], by = "month"), function(d) c(max(window[1], d), min(window[2], seq(d, by = "month", length.out = 2)[2] - 1)))

# What the counts are divided by [site, year, kind]: all sightings of the same kind of life, one for each person
# and species, without the newcomers. For "all" it is the number of observers.
effort_by_site <- function(b) {
  e <- b$n; if (isTRUE(b$ready)) return(e)      # dead_and_living() gives its own
  for (q in seq_len(dim(e)[3])[-1]) e[, , q] <- apply(b$x[, b$peer == q & b$known, , drop = FALSE], c(1, 3), sum)
  e
}

# Each earlier count, scaled at its own site to this season's effort for the same kind of life.
# So more observers in the south this year do not make southern species look more common.
# `now` and `expected` are [site, species]; `year` is [site, species, earlier year].
scale_to_now <- function(b, sites = rownames(b$n)) {
  A <- length(sites); past <- 2:dim(b$n)[2]; n <- effort_by_site(b)[sites, , , drop = FALSE]; x <- b$x[sites, , , drop = FALSE]
  per <- function(then) { r <- ifelse(then > 0, matrix(n[, 1, ], A) / then, 0); r[, b$peer, drop = FALSE] }        # effort now for each unit of effort then
  sum_of <- function(v) matrix(apply(v, c(1, 3), sum), A)
  year <- array(vapply(past, function(y) x[, , y] * per(matrix(n[, y, ], A)), numeric(prod(dim(x)[1:2]))), c(dim(x)[1:2], length(past)))
  old <- matrix(apply(x[, , past, drop = FALSE], 1:2, sum), A); all_now <- colSums(matrix(n[, 1, ], A)); all_then <- colSums(sum_of(aperm(n[, past, , drop = FALSE], c(1, 2, 3))))
  list(now = matrix(x[, , 1], A), before = old, expected = old * per(sum_of(n[, past, , drop = FALSE])), year = year, overall = (all_now / all_then)[b$peer])
}

# This season against the same dates in the four earlier years, for the chosen sites together. With `of`, the kind of
# life of each species (by id), the species of a kind are added up: all loons, all kelps. Then `people` counts each
# person once for every species. y1 to y4 are the earlier years, scaled to this season's effort, the latest first.
find_changes <- function(b, sites = rownames(b$n), of = NULL, cfg = CFG) {
  z <- scale_to_now(b, sites); id <- dimnames(b$x)[[2]]; kind <- if (is.null(of)) id else unname(of[id]); k <- !is.na(kind); u <- unique(kind[k])
  add <- function(m) as.vector(rowsum(colSums(m)[k], match(kind[k], u)))
  now <- add(z$now); before <- add(z$before); expected <- add(z$expected); year <- matrix(vapply(seq_len(dim(z$year)[3]), function(i) add(matrix(z$year[, , i], length(sites))), now), length(u))
  k  <- ifelse(before > 0, expected / before, z$overall[match(u, kind)])
  lo <- stats::qbeta(.025, now, before + 1); hi <- stats::qbeta(.975, now + 1, before)      # exact interval, as in poisson.test()
  d <- data.frame(taxon_id = if (is.null(of)) as.integer(u) else u, people = now, before = before, expected = expected,
                  ratio = ifelse(before > 0, now / expected, NA), lo = lo / (1 - lo) / k, hi = hi / (1 - hi) / k,
                  top = apply(year, 1, max), low = apply(year, 1, min), y = year)
  names(d) <- sub("^y[.]", "y", names(d)); if (!is.null(of)) names(d)[1] <- "life"
  d <- d[d$people + d$before > 0, ]
  # The same rule as for deaths, in both directions
  d$change <- ifelse(d$people >= cfg$min_reports & d$lo > 1 & (is.na(d$ratio) | d$ratio >= cfg$min_ratio) & d$people > d$top, "more",
              ifelse(d$expected >= cfg$min_reports & d$hi < 1 & d$ratio <= 1 / cfg$min_ratio & d$people < d$low, "less", "same"))
  d
}

# The same rule on each earlier year, against the other earlier years: how many species, or kinds of life, it
# picks out in a normal year. Gives a table [more or less, year]. Each has one year fewer to be compared with,
# so chance picks out a few more.
usual_changes <- function(b, sites = rownames(b$n), ids = NULL, of = NULL, cfg = CFG) {
  vapply(2:dim(b$n)[2], function(k) { d <- find_changes(as_if(b, k), sites, of, cfg); count_changes(if (is.null(ids)) d else d[d$taxon_id %in% ids, ]) }, c(more = 0, less = 0))
}
# The one that rose most and the one that fell most, among those that stand out. `times` is the change to sort by. No row where there is none.
biggest <- function(d) { most <- function(k, sign) { x <- d[d$change == k, ]; head(x[order(sign * x$times), ], 1) }; list(up = most("more", -1), down = most("less", 1)) }
as_if <- function(b, k) { o <- c(k, setdiff(2:dim(b$n)[2], k)); b$x <- b$x[, , o, drop = FALSE]; b$n <- b$n[, o, , drop = FALSE]; b }      # earlier year k in the place of this season
count_changes <- function(d) c(more = sum(d$change == "more"), less = sum(d$change == "less"))

# ---- Dead animals against living ones of the same kind -------------------------------------
# More loons along the coast also means more dead loons. So the dead of each kind are divided by its living sightings,
# which proxy shared recording effort, but cannot control for differing detection or reporting. Both are counted in the same
# way, one per person, species and site, and scaled site by site as above.
# `b` is what seen_by_site() gives, `of` the kind of life of each species (by id). `dead` has user, date, region (the
# site), species or sci, and life. The result goes into find_changes() like the counts of living animals.
dead_and_living <- function(b, dead, of, window) {
  sites <- rownames(b$n); w <- windows(window); k <- unname(of[dimnames(b$x)[[2]]]); kinds <- sort(unique(k[!is.na(k)])); A <- length(sites); K <- length(kinds)
  dead$key <- ifelse(is.na(dead$species), dead$sci, dead$species)
  x <- vapply(w, function(v) { d <- dead[in_window(dead$date, v), ]; d <- d[!duplicated(d[c("user", "region", "key")]), ]; as.numeric(table(factor(d$region, sites), factor(d$life, kinds))) }, numeric(A * K))
  n <- vapply(kinds, function(q) as.numeric(apply(b$x[, k %in% q, , drop = FALSE], c(1, 3), sum)), numeric(A * length(w)))
  list(x = array(x, c(A, K, length(w)), list(sites, kinds, NULL)), n = array(n, c(A, length(w), K), list(sites, NULL, kinds)), peer = seq_len(K), known = rep(TRUE, K), ready = TRUE)
}

# The rule for living animals, on the dead for each living one. `without` holds the same counts without some people, here the
# members of the iNaturalist project: they look for dead animals on purpose. A kind stands out only if it does so in both.
dead_changes <- function(b, without = NULL, sites = rownames(b$n), cfg = CFG) {
  find <- function(z) { q <- dimnames(z$x)[[2]]; d <- find_changes(z, sites, setNames(q, q), cfg); n <- apply(z$n[sites, , , drop = FALSE], 2:3, sum)
    d$alive <- n[1, d$life]; d[pmin(d$alive, colSums(n[-1, d$life, drop = FALSE])) >= cfg$min_alive, ] }      # too few living ones say nothing
  d <- find(b); if (is.null(without)) return(d)
  w <- find(without); w <- w[match(d$life, w$life), ]; d$without <- w$ratio; d$change[!w$change %in% c("more", "less") | w$change != d$change] <- "same"; d
}
usual_dead_changes <- function(b, without = NULL, sites = rownames(b$n), cfg = CFG)
  vapply(2:dim(b$n)[2], function(k) count_changes(dead_changes(as_if(b, k), if (!is.null(without)) as_if(without, k), sites, cfg)), c(more = 0, less = 0))

# Southern and northern species: in the earlier years, observers on one side of Point Conception
# were at least three times as likely to see them as observers on the other side.
species_range <- function(b, cfg = CFG, times = 3, min_people = 10) {
  south <- cfg$areas$region[match(rownames(b$n), cfg$areas$key)] == "south"; past <- 2:dim(b$n)[2]
  rate <- function(rows) apply(b$x[rows, , past, drop = FALSE], 2, sum) / apply(b$n[rows, past, , drop = FALSE], 3, sum)[b$peer]
  s <- rate(south); n <- rate(!south); enough <- apply(b$x[, , past, drop = FALSE], 2, sum) >= min_people
  data.frame(taxon_id = as.integer(dimnames(b$x)[[2]]), range = ifelse(!enough, NA, ifelse(s >= times * n, "southern", ifelse(n >= times * s, "northern", "both"))))
}

# One group of species at each site: sightings now (one per person and species), the number expected
# from the earlier years, and the lowest and highest of those years, scaled to this season's effort
group_by_site <- function(b, taxon_ids) {
  k <- dimnames(b$x)[[2]] %in% taxon_ids; z <- scale_to_now(b); total <- function(m) rowSums(m[, k, drop = FALSE]); y <- vapply(seq_len(dim(z$year)[3]), function(i) total(matrix(z$year[, , i], nrow(b$n))), numeric(nrow(b$n)))
  data.frame(site = rownames(b$n), observers = b$n[, 1, "all"], now = total(z$now), expected = total(z$expected), lo = apply(y, 1, min), hi = apply(y, 1, max), row.names = NULL)
}

# The same for the chosen sites together, by animal group. `kinds` has taxon_id, group and range.
range_by_group <- function(b, kinds, range, sites = rownames(b$n), groups = as.list(setNames(nm = names(PEERS)))) {
  z <- scale_to_now(b, sites); k <- match(dimnames(b$x)[[2]], kinds$taxon_id); in_range <- kinds$range[k] %in% range
  do.call(rbind, lapply(names(groups), function(g) { j <- in_range & kinds$group[k] %in% groups[[g]]; y <- apply(z$year[, j, , drop = FALSE], 3, sum)
    data.frame(group = g, now = sum(z$now[, j]), expected = sum(z$expected[, j]), lo = min(y), hi = max(y)) }))
}
