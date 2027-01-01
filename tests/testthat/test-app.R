# The whole app without a browser: every number on the first page must be the number of the result it opens, for the same place and period.
# Needs the data files, so it is skipped without them. RECONCILE=all checks all 56 places and periods, RECONCILE=3/8 the third of eight parts of
# them (about a minute each, to run side by side). Without it: Monterey Bay in 30 days, the whole coast, and a place with no clusters.
library(shiny, quietly = TRUE, warn.conflicts = FALSE)
has_data <- all(file.exists(file.path(root, "data", c("live_inat.rds", "daily_sst.rds", "live_seen.rds", "heat.rds", "chl.rds", "upwelling.rds", "rain.rds"))))
CASES <- if (nzchar(Sys.getenv("RECONCILE"))) expand.grid(place = c("all", CFG$regions$key, CFG$areas$key), period = PERIODS, stringsAsFactors = FALSE) else data.frame(place = c("monterey_bay", "all", "mendocino"), period = c("30", "start", "30"))
if (grepl("/", Sys.getenv("RECONCILE"))) { part <- as.integer(strsplit(Sys.getenv("RECONCILE"), "/")[[1]]); CASES <- CASES[seq_len(nrow(CASES)) %% part[2] == part[1] %% part[2], ] }

BOX <- list(north = 42, east = -117, south = 32.5, west = -124.6)      # what a map reports once it is in the page
plain <- function(html) trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", paste(html, collapse = " "))))
first_number <- function(x) as.numeric(gsub(",", "", regmatches(x, regexpr("[0-9][0-9,]*[.]?[0-9]*", x))))
# The summaries as they appear: where each leads, its argument, its value and its note
read_tiles <- function(html) { b <- regmatches(html, gregexpr('(?s)<button[^>]*class="tile".*?</button>', html, perl = TRUE))[[1]]; one <- function(x, re) { m <- regmatches(x, regexec(re, x, perl = TRUE)); vapply(m, function(v) if (length(v) > 1) v[2] else NA_character_, "") }
  data.frame(go = one(b, 'data-go="([a-z]+)"'), arg = one(b, 'data-arg="([^"]+)"'), val = vapply(one(b, '(?s)class="val">(.*?)</span>\\s*<span class="note"'), plain, ""), note = vapply(one(b, '(?s)class="note">(.*?)</span>'), plain, ""), row.names = NULL) }

test_that("each summary equals the result it opens", {
  skip_if_not(has_data, "no data files"); Sys.setenv(NO_REFRESH = "1"); suppressWarnings(suppressMessages(testServer(root, {
    session$setInputs(region = "all", period = "start", tab = "now", sp_show = "all", rg_show = "south", rg_conf = TRUE, rg_one = "all", ch_group = "all", bs_group = "sea", group = "all", one_dead = "", one_kind = "", heat_spot = "Monterey Bay", map_bounds = BOX, dead_map_bounds = BOX, show = LAYERS)
    DATA <- get("DATA", envir = environment(num))
    for (i in seq_len(nrow(CASES))) {
      w <- CASES[i, ]; at <- function(what) paste0(w$place, ", ", w$period, ": ", what); session$setInputs(region = w$place, period = w$period, sp_show = "all", rg_show = "south", rg_one = "all")
      session$setInputs(tab = "dead"); session$setInputs(tab = "now"); expect_false(session$isClosed(), label = at("an error while drawing the maps"))
      t <- read_tiles(output$tiles$html); expect_equal(sort(unique(t$go)), sort(c("water", "heat", "chl", "upwell", "rain", "nino", "deaths", "often", "toxin", "arrivals", "kind")), label = at("links")); v <- function(go) t$val[t$go == go]
      # Dead animals: the text above the list, the records table, and the clusters
      n <- first_number(v("deaths")); expect_equal(first_number(plain(output$dead_count$html)), n, label = at("dead animals")); expect_equal(nrow(listed()), n, label = at("records of dead animals")); z <- clusters()
      expect_equal(length(gregexpr('data-open="cluster-', output$clusters$html, fixed = TRUE)[[1]]) * !is.null(z), NROW(z), label = at("clusters in the list"))
      if (!is.null(z)) { x <- DATA()$dead; x <- x[match(unlist(z$ids), x$id), ]; of <- rep(seq_len(nrow(z)), lengths(z$ids)); expect_equal(lengths(z$ids), z$n, label = at("records in each cluster"))
        # A cluster may cross the border of an area. It belongs to the area with most of its animals, and the period holds for all of them.
        expect_true(all(in_window(x$date, window())), label = at("clusters hold only animals of this period")); expect_true(all(vapply(split(x$area, of), function(a) names(sort(-table(a)))[1], "") == z$area), label = at("clusters are listed under the area with most of their animals"))
        expect_false(anyDuplicated(unlist(z$ids)) > 0, label = at("clusters share no animal"))
        expect_equal(lengths(strsplit(sub("^.*&id=", "", vapply(z$ids, function(i) on_inat(head(i, IN_A_LINK)), "")), ",")), pmin(z$n, IN_A_LINK), label = at("records in the link to iNaturalist"))
        for (j in seq_len(nrow(z))) { show_records(paste0("cluster-", j)); expect_equal(sort(listed()$id), sort(z$ids[[j]]), label = at(paste("records shown for cluster", j))) }; only(NULL) }
      # Found dead unusually often: the comparison shows just these species
      session$setInputs(sp_show = "often"); expect_equal(NROW(often()), first_number(v("often")), label = at("often dead")); if (NROW(often())) { s <- often()[1, ]; x <- animals(); x <- x[x$species %in% s$species, ]
        expect_equal(nrow(as_reports(x)), s$reports, label = at(paste("reports of", s$species))); show_records(paste0("taxon-", s$taxon_id)); expect_equal(nrow(listed()), nrow(x), label = at(paste("records of", s$species))); only(NULL) }
      # New species: the filters of the link give the same number
      session$setInputs(rg_show = "new", rg_conf = TRUE, rg_one = "all"); expect_equal(NROW(unusual()), first_number(v("arrivals")), label = at("new species"))
      # Farther north than known, by iNaturalist or by the IUCN map: counted once more from the records themselves
      session$setInputs(rg_show = "north"); b <- unusual(); n <- DATA()$north; x <- in_region(DATA()$uobs); x <- x[in_window(x$date, window()) & x$grade == "research", ]; km <- (x$lat - DATA()$edges$north[match(species_name(x$sci, x$rank), DATA()$edges$sci)]) * 111.2
      hit <- x$id %in% n$id[!is.na(n$n) & n$n == 0] | (!is.na(km) & km >= 100); a <- paste(species_name(x$sci, x$rank), x$region)
      expect_equal(if (is.null(b)) 0 else sum(b$n), sum(a %in% a[hit]), label = at("records of species farther north than known")); expect_equal(NROW(b), length(unique(a[hit])), label = at("species farther north than known"))
      # The kinds that rose or fell most: the sightings, and the records behind them counted once per person, species and site
      for (k in which(t$go == "kind" & !is.na(t$arg))) { session$setInputs(one_kind = t$arg[k]); r <- kind_rows(); r <- r[!duplicated(r[c("user", "sp", "area")]), ]; note <- sub("^.*: ", "", t$note[k])
        expect_equal(one_kind()$people, first_number(note), label = at(paste("sightings of", t$arg[k]))); expect_equal(nrow(r), first_number(note), label = at(paste("people, species and sites in the records of", t$arg[k]))) }
      # The sea: the same value in the panel that opens
      panel <- list(water = output$ssta_text$html, heat = output$heat_text$html, chl = output$chl_text$html, upwell = output$upwell_text$html, rain = output$rain_text$html, nino = output$nino_text$html, toxin = output$piers_text$html)
      for (k in names(panel)) if (v(k) != "\u2013") expect_true(grepl(sub(" (normal|mmol/m/s|\u00b0C)$", "", v(k)), plain(panel[[k]]), fixed = TRUE), label = at(paste(k, v(k), "in", plain(panel[[k]]))))
    }
  })))
})
test_that("farthest north on iNaturalist counts with or without an IUCN range map", {
  skip_if_not(has_data, "no data files"); Sys.setenv(NO_REFRESH = "1"); suppressWarnings(suppressMessages(testServer(root, {
    session$setInputs(region = "all", period = "event", tab = "range", rg_show = "north", rg_conf = TRUE, rg_one = "all"); x <- under_show(data.frame(species = c("a", "a", "b", "c", "d"), region = "south", is_north = c(TRUE, FALSE, TRUE, FALSE, FALSE), beyond = c(FALSE, FALSE, TRUE, TRUE, FALSE)), "north")
    expect_equal(x$species, c("a", "a", "b", "c")); u <- unusual(); session$setInputs(rg_show = "all"); every <- unusual(); expect_equal(u$n, every$n[match(paste(u$species, u$region), paste(every$species, every$region))]); session$setInputs(rg_show = "north")
    expect_gt(sum(u$map == "none" & u$any_north), 0); expect_gt(sum(u$any_north & u$any_beyond), 0); expect_true(all(u$any_north | u$any_beyond)); expect_false(any(u$any_beyond & u$map != "edge"))
    b <- u[u$map == "none", ][1, ]; expect_match(plain(sighting_detail(num2id(b$id))), "No IUCN range map", fixed = TRUE); expect_match(plain(output$cards$html), "No IUCN range map", fixed = TRUE)
    expect_false(any(u$map == "none" & under(u$ancestors, 3)))      # birds have maps that are not used here
  })))
})
test_that("every text, table, chart and map can be drawn", {
  # The other tests check numbers. This one asks for each output once. Outputs that wait for a choice, or say that there are no records, are fine
  skip_if_not(has_data, "no data files"); Sys.setenv(NO_REFRESH = "1"); s <- unlist(lapply(c(file.path(root, "app.R"), list.files(file.path(root, "R"), "^server_", full.names = TRUE)), readLines, encoding = "UTF-8"))
  ids <- unique(sub("^output\\$", "", unlist(regmatches(s, gregexpr("output\\$[A-Za-z_]+(?= <- render)", s, perl = TRUE))))); expect_gt(length(ids), 80)
  suppressWarnings(suppressMessages(testServer(root, {
    for (k in list(list(region = "all", rg_show = "north"), list(region = "san_diego", rg_show = "new"))) {
      do.call(session$setInputs, c(k, list(period = "start", tab = "now", show = LAYERS, base = "natgeo", sea = "temp", sp_show = "all", rg_conf = TRUE, rg_one = "all", ch_group = "all", bs_group = "sea", group = "all", one_dead = "", one_kind = "", heat_spot = "Monterey Bay", map_bounds = BOX, dead_map_bounds = BOX,
        temp_form = if (k$region == "all") "calendar" else "bars", temp_years = "0", temp_month = "11", rain_form = if (k$region == "all") "bars" else "calendar", rain_years = "3", rain_month = "2")))
      if (k$region == "all") { t <- read_tiles(output$tiles$html); session$setInputs(one_dead = as.character(spikes()$taxon_id[1]), one_kind = na.omit(t$arg[t$go == "kind"])[1]) }      # also with one species and one kind chosen
      for (id in ids) { e <- tryCatch({ output[[id]]; NULL }, error = function(e) e); if (!inherits(e, "shiny.silent.error")) expect_null(e, label = paste(id, "for", k$region)) }
    }
  })))
})
test_that("nothing is drawn on a map before it is in the page", {
  # Newer versions of Shiny make a map a moment after its tab is opened. What is sent before that is lost.
  skip_if_not(has_data, "no data files"); Sys.setenv(NO_REFRESH = "1"); suppressWarnings(suppressMessages(testServer(root, {
    session$setInputs(region = "monterey_bay", period = "30", tab = "dead", show = LAYERS); waits <- function(id) inherits(try(on_map(id), silent = TRUE), "try-error")
    # "Show on map" waits for the map too, and is then done once
    show_on_map("cluster-1"); session$flushReact(); expect_true(waits("dead_map")); expect_null(fitted$dead_map); expect_named(zoom_to$dead_map, c("lat", "lon", "km"))
    session$setInputs(dead_map_bounds = BOX); expect_false(waits("dead_map")); expect_equal(fitted$dead_map, "monterey_bay"); expect_null(zoom_to$dead_map)
    session$setInputs(tab = "now"); expect_true(waits("map")); expect_null(fitted$map); session$setInputs(map_bounds = BOX); expect_false(waits("map")); expect_equal(fitted$map, "monterey_bay"); expect_false(session$isClosed())
  })))
})
test_that("without the ocean files the rest goes on, and missing data are not shown as zero", {
  skip_if_not(has_data, "no data files"); d <- tempfile("app"); dir.create(d); on.exit(unlink(d, recursive = TRUE)); for (x in setdiff(list.files(root), c("data", "tests", "refresh.log"))) file.symlink(file.path(root, x), file.path(d, x))
  dir.create(file.path(d, "data")); for (x in setdiff(list.files(file.path(root, "data")), c("heat.rds", "chl.rds", "upwelling.rds", "rain.rds", "water.rds", "ranges.rds", "range_edges.rds", "status.rds"))) file.symlink(file.path(root, "data", x), file.path(d, "data", x))
  saveRDS(list(heat = list(tried = as.POSIXct("2026-12-30 21:00:00", tz = "America/Los_Angeles"), ok = FALSE, problem = "no answer")), file.path(d, "data", "status.rds")); Sys.setenv(NO_REFRESH = "1")
  suppressWarnings(suppressMessages(testServer(d, { session$setInputs(region = "monterey_bay", period = "30", tab = "now", sp_show = "all", rg_show = "all", rg_conf = TRUE, rg_one = "all", ch_group = "all", bs_group = "sea", group = "all", one_dead = "", one_kind = "", heat_spot = "Monterey Bay", temp_form = "bars", temp_years = "0", temp_month = "11")
    t <- read_tiles(output$tiles$html); expect_equal(t$val[match(c("heat", "chl", "upwell", "rain", "toxin"), t$go)], rep("\u2013", 5)); expect_match(plain(output$rain_text$html), "not available right now"); expect_match(plain(output$temp_text$html), "compared with normal"); expect_gt(nchar(output$temp_all), 1000); expect_gt(first_number(t$val[t$go == "deaths"]), 0); expect_match(t$val[t$go == "water"], "\u00b0C")
    expect_match(plain(output$heat_text$html), "2026-12-30 21:00"); expect_gt(NROW(unusual()), 0); session$setInputs(region = "all", rg_show = "north"); expect_gt(sum(unusual()$any_north), 0); expect_false(any(unusual()$any_beyond)); expect_false(grepl("IUCN", plain(output$cards$html)))      # iNaturalist alone still works, and nothing is said about maps
    session$setInputs(region = "monterey_bay"); z <- clusters(); open_detail("cluster-1"); session$flushReact(); expect_match(plain(output$detail_body$html), z$name[1], fixed = TRUE) })))
})
