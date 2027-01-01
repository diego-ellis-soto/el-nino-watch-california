# ranges.R - the latitudes where a species usually lives, to tell southern species and how far north a sighting is.
#
# All occurrence records up to 2025 in OBIS and GBIF, in the eastern Pacific from 10° S to 62° N. Later records are left out,
# because El Niño itself moves animals. The records are reduced to squares of half a degree in which the species was found, so that
# places with many surveys do not dominate. The 25th, 50th and 75th percentiles of the latitudes of these squares give the
# middle half of the range (q25 to q75) and its centre (q50). A species with fewer than 10 squares has no usable range.

RANGE <- list(until = 2025L, size = .5, min_cells = 10L, west = -140,
  # The southern end of each region: Pigeon Point, Point Conception and the Mexican border
  edge = c(north = 37.18, central = 34.45, south = 32.53),
  # The continental divide, which keeps the Caribbean and the Gulf of Mexico out: for each latitude the eastern border
  divide = data.frame(lat = c(-10, -5, 0, 4, 7, 9.05, 9.06, 10, 11, 12, 13, 14, 14.5, 15, 16, 16.7, 17.2, 18, 19, 20, 21, 23, 25, 28, 31, 33, 36, 40, 48, 52, 56, 59, 62),
                      lon = c(-75.5, -78.6, -78.6, -76.5, -76.7, -77.9, -83, -84.2, -85.5, -86.2, -86.7, -87.6, -90, -91.2, -92.6, -94.6, -96.5, -99, -101.5, -103.5, -104, -105, -106.8, -108, -110, -112, -117.5, -121, -121.5, -124, -130, -134, -140)),
  obis = "https://api.obis.org/v3/occurrence/grid/4", gbif = "https://api.gbif.org/v1/species/match", tiles = "https://api.gbif.org/v2/map/occurrence/density/1/%d/%d.mvt", worms = "https://www.marinespecies.org/rest/")

in_east_pacific <- function(lat, lon) { east <- stats::approx(RANGE$divide$lat, RANGE$divide$lon, lat)$y; !is.na(east) & lon >= RANGE$west & lon <= east }

# Where a species was recorded, as the middles of small cells (0.2 to 0.35 degrees): one request to OBIS and five to GBIF. Both sum up
# their records in cells, so nothing has to be downloaded record by record. Stops when one of them does not answer.
range_points <- function(sci, cfg = CFG) {
  ask <- function(url, query, ...) { r <- httr::RETRY("GET", url, query = query, httr::user_agent(cfg$user_agent), httr::timeout(60), times = 4, quiet = TRUE, ...); httr::stop_for_status(r); r }
  read <- function(...) { r <- ask(...); if (httr::status_code(r) != 204) httr::content(r, "parsed", "application/json") }      # 204: nothing under this name
  box <- sprintf("POLYGON((%1$g -10,-70 -10,-70 62,%1$g 62,%1$g -10))", RANGE$west)
  obis <- function(s) do.call(rbind, lapply(read(RANGE$obis, list(scientificname = s, geometry = box, enddate = paste0(RANGE$until, "-12-31")))$features, function(x) { k <- x$geometry$coordinates[[1]]; data.frame(lat = (k[[1]][[2]] + k[[3]][[2]]) / 2, lon = (k[[1]][[1]] + k[[3]][[1]]) / 2) }))
  gbif <- function(key) { out <- NULL; for (x in 0:1) for (y in 0:1) {      # four map tiles of 90 degrees and 512 cells a side cover the western half of the world
    f <- tempfile(fileext = ".mvt"); ask(sprintf(RANGE$tiles, x, y), list(srs = "EPSG:4326", taxonKey = key, year = paste0("1800,", RANGE$until)), httr::write_disk(f, overwrite = TRUE))
    if (file.size(f) > 0) { p <- sf::st_coordinates(suppressMessages(sf::st_read(f, quiet = TRUE))); out <- rbind(out, data.frame(lat = 90 - 90 * y - (512 - p[, 2] - .5) * 90 / 512, lon = -180 + 90 * x + (p[, 1] + .5) * 90 / 512)) }; unlink(f) }; out }
  key_of <- function(s) { m <- read(RANGE$gbif, list(name = s)); if (identical(m$matchType, "EXACT")) if (is.null(m$acceptedUsageKey)) m$usageKey else m$acceptedUsageKey }
  key <- key_of(sci); if (!is.null(key)) return(rbind(obis(sci), gbif(key)))
  # A name too new for GBIF: also ask for the older names of the species, from the World Register of Marine Species
  id <- read(paste0(RANGE$worms, "AphiaRecordsByName/", utils::URLencode(sci)), list(like = "false", marine_only = "false")); id <- if (length(id)) id[[1]]$valid_AphiaID
  old <- if (length(id)) vapply(read(paste0(RANGE$worms, "AphiaSynonymsByAphiaID/", id), list()), function(x) x$scientificname, "")
  do.call(rbind, c(list(obis(sci)), lapply(utils::head(unique(old), 6), function(s) { k <- key_of(s); rbind(obis(s), if (!is.null(k)) gbif(k)) })))
}
range_of <- function(p) {
  if (is.null(p)) p <- data.frame(lat = numeric(), lon = numeric()); p <- p[in_east_pacific(p$lat, p$lon), ]; cell <- unique(data.frame(lat = floor(p$lat / RANGE$size), lon = floor(p$lon / RANGE$size))); n <- NROW(cell)
  q <- if (n >= RANGE$min_cells) stats::quantile((cell$lat + .5) * RANGE$size, c(.25, .5, .75), names = FALSE) else rep(NA_real_, 3); data.frame(cells = n, q25 = q[1], q50 = q[2], q75 = q[3])
}

# The ranges of these species, looked up once each. `most`: how many to ask for in one run. Those that fail are asked for again next time.
update_ranges <- function(sci, dir = "data", cfg = CFG, most = 60, jobs = 1) {
  f <- data_file("ranges.rds", dir); old <- if (file.exists(f)) readRDS(f); ask <- utils::head(setdiff(unique(sci[!is.na(sci)]), old$sci), most); if (!length(ask)) return(invisible(old)); message("Usual ranges: ", length(ask))
  one <- function(s) tryCatch(cbind(sci = s, range_of(range_points(s, cfg))), error = function(e) NULL)
  new <- if (jobs == 1) {      # three failures in a row: one of the two services is down, so leave the rest for the next run
    got <- list(); failed <- 0; for (s in ask) { x <- one(s); got[[s]] <- x; failed <- if (is.null(x)) failed + 1 else 0; if (failed == 3) break }; got
  } else { cl <- parallel::makePSOCKcluster(jobs); on.exit(parallel::stopCluster(cl)); parallel::clusterExport(cl, c("RANGE", "CFG", "in_east_pacific", "range_points", "range_of")); parallel::parLapplyLB(cl, ask, one) }
  new <- do.call(rbind, new); if (NROW(new) < length(ask)) message(length(ask) - NROW(new), " ranges left for the next run"); if (is.null(new)) return(invisible(old)); out <- rbind(old, new); rownames(out) <- NULL; save_atomic(out, f); invisible(out)
}

# Known from farther south: the centre of its usual range lies south of the region where it was seen. Where the range is not known, `from_south`
# stays as it is. The first-sightings reports ask for three quarters of the range south of the marine ecoregion. For this label that is too strict:
# fishes of the Gulf of California, which reaches 31° N, would not count as southern in San Diego.
known_south <- function(u, ranges, edge = RANGE$edge) { q <- ranges$q50[match(u$sci, ranges$sci)]; if (is.null(q)) u$from_south else ifelse(is.na(q), u$from_south, unname(q < edge[u$region])) }
km_north <- function(lat, centre) (lat - centre) * 111.2

# ---- The northern edge of the IUCN range map (scripts/build_range_edges.R)
# On the open coast: in the Gulf of California many maps reach 31.8° N, but a fish of the Gulf has to swim around the tip of the peninsula at 22.9° N
# to come here. A species that lives only in the Gulf gets that latitude. The line follows the ridge of the peninsula.
in_gulf <- function(lat, lon) { ridge <- stats::approx(c(22.9, 24:33), c(-109.95, -110.9, -111.5, -111.9, -112.6, -113.2, -113.9, -114.8, -115.4, -115.8, -116.2), lat)$y; !is.na(ridge) & lon > ridge }
north_edge <- function(lat, lon) { k <- in_east_pacific(lat, lon); g <- k & in_gulf(lat, lon); if (any(k & !g)) max(lat[k & !g]) else if (any(g)) 22.9 else NA_real_ }
# How far north of the map a sighting lies. The maps are drawn roughly and often end at a border, so less than 100 km does not count as beyond.
BEYOND <- 100
beyond_map <- function(km) !is.na(km) & km >= BEYOND
