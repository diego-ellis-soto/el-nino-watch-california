# inat.R - iNaturalist queries.
#
# The mortality query is the one used by Wildlife Mortality Watch
# (https://huggingface.co/spaces/diegoellissoto/wildlife-mortality-watch, BSD-2):
#   term_id = 17 ("Alive or Dead"), term_value_id = 19 ("Dead"), verifiable = true
# paged by id as in its fetch_dead_data_paged(). Two changes: the project's marine
# taxon rules are applied, and API v2 is used so only the needed fields are sent.

DEAD <- list(term_id = 17, term_value_id = 19)

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

# `region` is the key of a region or of a local area, or NULL for the whole coast
project_query <- function(region = NULL, taxa = TAXA, cfg = CFG) {
  r <- cfg$regions; a <- cfg$areas[cfg$areas$key %in% region, ]
  key <- if (nrow(a)) a$region else region
  c(list(place_id = paste(if (is.null(key)) r$place_id else r$place_id[r$key == key], collapse = ","),
         taxon_id = paste(taxa, collapse = ","),
         without_taxon_id = paste(PROJECT_WITHOUT, collapse = ","),
         verifiable = "true"),
    if (nrow(a)) list(swlat = a$lat_min, nelat = a$lat_max, swlng = a$lon_min, nelng = a$lon_max))
}

# Calls start at least cfg$inat_gap seconds apart, however quickly iNaturalist answers
LAST_CALL <- new.env()
wait_turn <- function(gap) {
  now <- as.numeric(Sys.time()); due <- (LAST_CALL$at %||% 0) + gap
  if (now < due) Sys.sleep(due - now)
  LAST_CALL$at <- as.numeric(Sys.time())
}

inat_get <- function(path, query, cfg = CFG, tries = 4, version = "v1") {
  url <- sprintf("https://api.inaturalist.org/%s/%s", version, path)
  for (i in seq_len(tries)) {
    wait_turn(cfg$inat_gap)
    r <- tryCatch(httr::GET(url, query = query, httr::timeout(60), httr::user_agent(cfg$user_agent)),
                  error = identity)
    if (inherits(r, "response") && !httr::http_error(r)) {
      return(jsonlite::fromJSON(httr::content(r, "text", encoding = "UTF-8"), simplifyVector = FALSE))
    }
    code <- if (inherits(r, "response")) httr::status_code(r) else 0
    if (code %in% c(400, 401, 403, 404, 422)) break
    if (code == 429) {
      LAST_CALL$rests <- (LAST_CALL$rests %||% 0) + 1
      if (LAST_CALL$rests > cfg$inat_rests) break
      message("iNaturalist asks us to slow down. Waiting ", cfg$inat_rest, " s"); Sys.sleep(cfg$inat_rest)
    } else if (i < tries) Sys.sleep(4 * i)
  }
  stop("iNaturalist request failed: ", path, " (",
       if (inherits(r, "response")) httr::status_code(r) else conditionMessage(r), ")", call. = FALSE)
}

OBS_FIELDS <- paste0("(id:!t,uri:!t,observed_on:!t,created_at:!t,location:!t,obscured:!t,quality_grade:!t,",
  "time_observed_at:!t,description:!t,place_guess:!t,",
  "place_ids:!t,user:(login:!t),taxon:(id:!t,name:!t,rank:!t,preferred_common_name:!t,ancestor_ids:!t),",
  "photos:(url:!t,attribution:!t,license_code:!t))")

chr <- function(x) as.character(x %||% NA_character_)

flatten_obs <- function(o, cfg = CFG) {
  t <- o$taxon %||% list()
  ph <- if (length(o$photos)) o$photos[[1]] else list()
  xy <- suppressWarnings(as.numeric(strsplit(o$location %||% "NA,NA", ",")[[1]]))
  reg <- cfg$regions$key[cfg$regions$place_id %in% unlist(o$place_ids)]
  list(id = as.numeric(o$id), uri = chr(o$uri), date = chr(o$observed_on),
       created = substr(chr(o$created_at), 1, 10), region = chr(reg[1]),
       taxon_id = as.integer(t$id %||% NA), sci = chr(t$name), rank = chr(t$rank),
       common = chr(t$preferred_common_name), ancestors = paste(unlist(t$ancestor_ids), collapse = ","),
       lat = xy[1], lon = xy[2], obscured = isTRUE(o$obscured), user = chr(o$user$login),
       grade = chr(o$quality_grade), photo = sub("/square\\.", "/medium.", chr(ph$url)),
       photo_by = chr(ph$attribution), photo_license = chr(ph$license_code),
       time = chr(o$time_observed_at), note = chr(o$description), town = town_of(chr(o$place_guess)))
}

# "Jetty Rd, Moss Landing, CA 95039, USA" -> "Moss Landing". NA when it names only a road, a county or the sea.
# These are counties, or cities of that name far from the ocean
COUNTY_NAMES <- c("San Mateo", "San Luis Obispo", "Marin", "Sonoma", "Humboldt", "Orange", "Del Norte", "Contra Costa", "Solano", "Napa")
town_of <- function(guess) {
  part <- function(g) {
    p <- trimws(strsplit(g %||% "", ",")[[1]]); p <- p[!grepl("^(US|USA|United States|U\\.S\\.A?\\.?|CA|California|US-CA|\\d{5}(-\\d{4})?|(CA|California)[ ,-]*\\d{5}(-\\d{4})?|\\d{5} (CA|USA?))$", p, ignore.case = TRUE)]
    p <- p[nzchar(p) & !grepl("\\d|^(north )?pacific$|\\b(county|ocean|coast|trail|trails|rd|road|dr|drive|st|street|ave|avenue|blvd|way|hwy|highway|ln|lane|ct|pl|pkwy|parking|unnamed|north america|condado)\\b|&|/", p, ignore.case = TRUE)]
    if (length(p) && !p[length(p)] %in% COUNTY_NAMES) p[length(p)] else NA_character_
  }
  vapply(guess, part, "", USE.NAMES = FALSE)
}

EMPTY_OBS <- suppressWarnings(as.data.frame(flatten_obs(list(id = NA)))[0, ])

fetch_obs <- function(query, cfg = CFG, per_page = 200, verbose = FALSE) {
  out <- list(); id_above <- 0
  repeat {
    p <- inat_get("observations", c(query, list(order = "asc", order_by = "id", per_page = per_page,
                                                id_above = id_above, fields = OBS_FIELDS)), cfg, version = "v2")
    if (!length(p$results)) break
    out <- c(out, lapply(p$results, flatten_obs, cfg = cfg))
    id_above <- p$results[[length(p$results)]]$id
    if (verbose) message(length(out), " / ", p$total_results)
    if (length(p$results) < per_page) break
  }
  if (!length(out)) return(EMPTY_OBS)
  d <- as.data.frame(data.table::rbindlist(out))
  d$date <- as.Date(d$date); d$created <- as.Date(d$created)
  d[!under(d$ancestors, NOT_MARINE), ]
}

fetch_dead <- function(d1, d2 = Sys.Date(), cfg = CFG, verbose = FALSE) {
  d <- fetch_obs(c(project_query(cfg = cfg), DEAD, list(d1 = as.character(d1), d2 = as.character(d2))),
                 cfg, verbose = verbose)
  d$group <- group_of(d$ancestors)
  d
}

# Effort: how many different people recorded any marine life, by region (or local area) and week.
# People, not photos. In an El Niño divers add many photos of live fish, and dividing by
# photos then makes dead fish and molluscs look rarer than they are. All marine life, not
# one group, so the number does not depend on which animals happen to be around.
# iNaturalist answers one week at a time. Weeks already counted are kept, except the last
# six, which are counted again because people upload late.
fetch_people <- function(weeks, old = NULL, cfg = CFG, today = today_ca(), keys = cfg$regions$key) {
  if (!is.null(old)) old <- old[old$date %in% weeks & old$date <= today - 42, ]
  todo <- expand.grid(region = keys, date = weeks, stringsAsFactors = FALSE)
  todo <- todo[!paste(todo$region, todo$date) %in% paste(old$region, old$date), ]
  end <- pmin(todo$date + 6, today)
  todo$days <- as.integer(end - todo$date) + 1L            # the current week is not over yet
  todo$n <- vapply(seq_len(nrow(todo)), function(i) {
    as.integer(inat_get("observations/observers", c(project_query(todo$region[i], cfg = cfg),
      list(d1 = as.character(todo$date[i]), d2 = as.character(end[i]), per_page = 0)), cfg)$total_results)
  }, 1L)
  rbind(old, todo)
}

fetch_species <- function(region, d1 = NULL, d2 = NULL, cfg = CFG) {
  out <- list(); page <- 1
  repeat {
    q <- c(project_query(region, cfg = cfg), list(hrank = "species", per_page = 500, page = page))
    if (!is.null(d1)) q$d1 <- as.character(d1)
    if (!is.null(d2)) q$d2 <- as.character(d2)
    p <- inat_get("observations/species_counts", q, cfg)
    out <- c(out, lapply(p$results, function(x) list(
      taxon_id = x$taxon$id, sci = x$taxon$name, common = chr(x$taxon$preferred_common_name),
      rank = x$taxon$rank, n = x$count, ancestors = paste(unlist(x$taxon$ancestor_ids), collapse = ","))))
    if (page * 500 >= p$total_results) break
    page <- page + 1
  }
  d <- cbind(region = region, as.data.frame(data.table::rbindlist(out)))
  d[!under(d$ancestors, NOT_MARINE), ]
}

# Who saw what, at one local area. A record without a species name has the id of its genus, family and so on.
# `since` asks only for records added or changed after that time.
SEEN_FIELDS <- "(id:!t,observed_on:!t,user:(id:!t),taxon:(id:!t,min_species_taxon_id:!t))"
fetch_seen <- function(area, d1, d2, since = NULL, cfg = CFG) {
  q <- c(project_query(area, cfg = cfg), list(d1 = as.character(d1), d2 = as.character(d2), order = "asc", order_by = "id", per_page = 200, fields = SEEN_FIELDS),
         if (!is.null(since)) list(updated_since = format(since, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")))
  out <- list(); above <- 0
  repeat {
    r <- inat_get("observations", c(q, id_above = above), cfg, version = "v2")$results
    if (!length(r)) break
    out[[length(out) + 1]] <- data.frame(id = vapply(r, function(o) as.numeric(o$id), 1), user = vapply(r, function(o) as.integer(o$user$id %||% NA), 1L),
      sp = vapply(r, function(o) as.integer(o$taxon$min_species_taxon_id %||% o$taxon$id %||% NA), 1L), date = as.Date(vapply(r, function(o) chr(o$observed_on), "")))
    above <- r[[length(r)]]$id; if (length(r) < 200) break
  }
  d <- if (length(out)) do.call(rbind, out) else data.frame(id = numeric(), user = integer(), sp = integer(), date = as.Date(character()))
  d$area <- factor(rep(area, nrow(d)), cfg$areas$key)
  d[stats::complete.cases(d), ]
}

# How many earlier records lie north of `lat` along the west coast of North America?
count_north <- function(taxon_id, lat, before = CFG$event_start, cfg = CFG) {
  inat_get("observations", list(taxon_id = taxon_id, verifiable = "true", d2 = as.character(before - 1),
    swlat = lat, nelat = 72, swlng = -180, nelng = -117, per_page = 0), cfg)$total_results
}

# Earlier records in Pacific Mexico south of the border: Baja, the Gulf of California
# and the coast to Jalisco. The box stops short of the Gulf of Mexico and Caribbean.
count_mexico <- function(taxon_ids, before = CFG$event_start, cfg = CFG) {
  out <- setNames(integer(length(taxon_ids)), taxon_ids)
  for (k in split(taxon_ids, ceiling(seq_along(taxon_ids) / 100))) {
    r <- inat_get("observations/species_counts", list(taxon_id = paste(k, collapse = ","), verifiable = "true",
      d2 = as.character(before - 1), swlat = 18, nelat = 32.5, swlng = -120, nelng = -104, per_page = 500), cfg)$results
    for (x in r) {                                   # a subspecies counts towards its species
      hit <- intersect(as.character(unlist(x$taxon$ancestor_ids)), as.character(k))
      out[hit] <- out[hit] + as.integer(x$count)
    }
  }
  data.frame(taxon_id = as.integer(taxon_ids), n = unname(out))
}

# Earlier records from sources other than iNaturalist (museums, surveys) in GBIF
# GBIF also stores surveys that looked for a species and did not find it. Most are marked ABSENT.
# PISCO's kelp forest survey marks every row present, and leaves the amount blank when nothing was seen.
GBIF_INAT  <- "50c9509d-22c7-4a22-a47d-8c48425ef4a7"
GBIF_PISCO <- "f84538b9-5488-48af-a668-a45cdd0fc558"

# n: named counts by dataset. Leaves out iNaturalist, and PISCO rows with no amount.
gbif_found <- function(n, pisco_with_amount = 0) {
  as.integer(sum(n[!names(n) %in% c(GBIF_INAT, GBIF_PISCO)]) + pisco_with_amount)
}

count_gbif <- function(sci, lat_min, lat_max, before = CFG$event_start) {
  q <- list(scientificName = sci, decimalLatitude = sprintf("%.3f,%.3f", lat_min, lat_max),
            decimalLongitude = "-126,-117", eventDate = sprintf("1800-01-01,%s", before - 1),
            occurrenceStatus = "PRESENT", limit = 0)
  ask <- function(extra) {
    r <- httr::RETRY("GET", "https://api.gbif.org/v1/occurrence/search", query = c(q, extra),
                     httr::timeout(30), times = 5, pause_base = 2, quiet = TRUE)   # waits when GBIF says "too many requests"
    httr::stop_for_status(r)
    httr::content(r, "parsed")
  }
  tryCatch({
    d <- unlist(lapply(ask(list(facet = "datasetKey", facetLimit = 300))$facets, `[[`, "counts"), recursive = FALSE)
    n <- vapply(d, function(x) as.numeric(x$count), 1); names(n) <- vapply(d, function(x) x$name, "")
    gbif_found(n, if (GBIF_PISCO %in% names(n)) ask(list(datasetKey = GBIF_PISCO, organismQuantity = "0.000001,*"))$count else 0)
  }, error = function(e) NA_integer_)
}

fetch_spanish_names <- function(ids, cfg = CFG) {
  ids <- unique(ids[!is.na(ids)]); out <- list()
  for (k in split(ids, ceiling(seq_along(ids) / 30))) {
    r <- inat_get(paste0("taxa/", paste(k, collapse = ",")), list(locale = "es"), cfg)$results
    out <- c(out, lapply(r, function(x) list(taxon_id = x$id, common_es = chr(x$preferred_common_name))))
  }
  as.data.frame(data.table::rbindlist(out))
}

# People who joined the iNaturalist project. Living sightings are kept by the number of the account, dead animals by its name.
fetch_members <- function(cfg = CFG) {
  d <- NULL; page <- 1
  repeat {
    r <- inat_get(paste0("projects/", cfg$project_id, "/members"), list(per_page = 100, page = page), cfg)
    d <- rbind(d, do.call(rbind, lapply(r$results, function(x) data.frame(id = as.integer(x$user$id), login = chr(x$user$login)))))
    if (!length(r$results) || NROW(d) >= r$total_results) break
    page <- page + 1
  }
  if (is.null(d)) stop("The project has no members", call. = FALSE)
  unique(d)
}
