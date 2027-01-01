# water.R - beach bacteria tests and harmful algal blooms, California only.
#
# Three open sources, none of them needs a key:
#   beaches  California State Water Resources Control Board (data.ca.gov). It is the only statewide
#            source, and runs weeks to months behind. Santa Cruz County's own server is days behind,
#            so that county is read from there.
#   piers    Weekly water samples at piers: toxin-forming algae and their toxin (CalHABMAP, SCCOOS).
#   bloom    C-HARM v4, a daily model of toxin risk (NOAA CoastWatch). Experimental: see methods_en.md
#            for how it compares with the pier samples.

WATER <- list(
  # State limits for a single sample, per 100 mL (California Code of Regulations, title 17, section 7958)
  enterococcus = 104, fecal = 400, total = 10000, total_mixed = 1000, mixed_ratio = 0.1,
  # Levels the bloom model is built around: algae cells per litre, toxin in ng/mL (500 ng/L)
  algae = 10000, toxin = 0.5,
  old_days = 30,              # an older test says little about the water now
  bloom_days = 30)            # days of the model kept for the map

# Region and local area of any point on the coast; NA outside California
place_at <- function(lat, lon, cfg = CFG) {
  r <- cfg$regions; k <- findInterval(lat, sort(r$lat_min)); k[k == 0 | lat > max(r$lat_max)] <- NA
  region <- r$key[order(r$lat_min)][k]; region[!is.na(lat) & lat < 32.5] <- NA
  data.frame(region = region, area = area_of(region, lat, lon, cfg))
}

# Is a single test over the state limits? Labs measure faecal coliforms or E. coli, not both;
# E. coli is held to the faecal coliform limit, as state studies do.
over_limit <- function(enterococcus, fecal, total, w = WATER) {
  yes <- function(x) !is.na(x) & x
  yes(enterococcus > w$enterococcus) | yes(fecal > w$fecal) | yes(total > w$total) |
    yes(total > w$total_mixed & fecal / total > w$mixed_ratio)
}

get_json <- function(url, query = NULL, cfg = CFG, seconds = 60) {
  r <- httr::RETRY("GET", url, query = query, httr::timeout(seconds), httr::user_agent(cfg$user_agent), times = 3, quiet = TRUE)
  httr::stop_for_status(r)
  jsonlite::fromJSON(httr::content(r, "text", encoding = "UTF-8"))
}

ckan <- function(sql, cfg = CFG) get_json("https://data.ca.gov/api/3/action/datastore_search_sql", list(sql = sql), cfg)$result$records
CKAN_TESTS <- "15a63495-8d9f-4a49-b43a-3092ef3106b9"; CKAN_SITES <- "98e628ff-d012-4982-ad32-b9f9ad8ab524"

# One row per site and day: the highest count of each kind of bacteria. The limits are for lab cultures,
# so other units, such as San Diego County's DNA tests, must never be compared with them.
fetch_beaches_state <- function(from, cfg = CFG) {
  top <- function(kinds, as) sprintf("MAX(CASE WHEN \"Analyte\" IN (%s) THEN \"Result\" END) AS %s", paste0("'", kinds, "'", collapse = ","), as)
  part <- function(a, b) ckan(paste0("SELECT \"ParentProject\" AS county, \"StationCode\" AS site, \"SampleDate\" AS date, ",
    "MAX(\"TargetLatitude\") AS lat, MAX(\"TargetLongitude\") AS lon, ", top("Enterococcus", "enterococcus"), ", ",
    top(c("Coliform, Fecal", "E. coli"), "fecal"), ", ", top("Coliform, Total", "total"), " FROM \"", CKAN_TESTS, "\" WHERE \"Program\"='BeachWatch' ",
    "AND \"Unit\" IN ('CFU/100 mL','MPN/100 mL') ",
    "AND \"SampleDate\">='", a, "' AND \"SampleDate\"<'", b, "' GROUP BY 1,2,3"), cfg)
  cuts <- unique(c(seq(from, today_ca(), by = 60), today_ca() + 1))          # the server returns up to 32,000 rows at once
  d <- as.data.frame(data.table::rbindlist(Map(part, head(cuts, -1), tail(cuts, -1)), fill = TRUE))
  d$county <- gsub("^BeachWatch[_ -]*| County$", "", d$county)
  s <- ckan(paste0("SELECT \"Station_Name\" AS site, \"County\" AS county, \"Beach_Name\" AS beach, \"Station_Description\" AS spot, ",
    "\"Station_UpperLat\" AS lat, \"Station_UpperLon\" AS lon FROM \"", CKAN_SITES, "\""), cfg)
  name_sites(d, s)
}

# Beach names from the state's list of stations: by code, or by position where the two files spell a code differently
name_sites <- function(d, s) {
  k <- match(paste(d$county, d$site), paste(s$county, s$site))
  la <- as.numeric(s$lat); lo <- as.numeric(s$lon); at <- !duplicated(paste(d$county, d$site)) & is.na(k)
  for (i in which(at)) {
    m <- 1000 * 111.2 * sqrt((la - as.numeric(d$lat[i]))^2 + ((lo - as.numeric(d$lon[i])) * cos(as.numeric(d$lat[i]) * pi / 180))^2)
    if (isTRUE(min(m, na.rm = TRUE) < 150)) k[d$county == d$county[i] & d$site == d$site[i]] <- which.min(m)
  }
  d$name <- s$beach[k]; d$spot <- s$spot[k]; d$county <- ifelse(is.na(k), d$county, s$county[k])
  d
}

fetch_beaches_santa_cruz <- function(from, cfg = CFG) {
  a <- get_json("https://sccgis.santacruzcountyca.gov/server/rest/services/waterquality/MapServer/0/query",
    list(where = sprintf("CollectDateTime >= timestamp '%s 00:00:00' AND StaNumTypeDescription='Ocean'", from), returnGeometry = "false", f = "json",
         outFields = "StaNumID,LocationDescription,CollectDateTimeString,Latitude,Longitude,Enterococcus,E__Coli,Fecal_Coliform,Total_Coliforms"), cfg)$features$attributes
  d <- data.frame(county = "Santa Cruz", site = as.character(a$StaNumID), date = substr(a$CollectDateTimeString, 1, 10), lat = a$Latitude, lon = a$Longitude,
    enterococcus = a$Enterococcus, fecal = ifelse(is.na(a$Fecal_Coliform), a$E__Coli, a$Fecal_Coliform), total = a$Total_Coliforms, name = trimws(a$LocationDescription), spot = NA)
  d <- d[order(d$site, d$date, -ifelse(is.na(d$enterococcus), 0, d$enterococcus)), ]; d[!duplicated(d[c("site", "date")]), ]
}

fetch_beaches <- function(from, cfg = CFG) {
  a <- fetch_beaches_state(from, cfg); a$source <- "state"
  b <- tryCatch(fetch_beaches_santa_cruz(from, cfg), error = function(e) NULL)
  if (!is.null(b) && nrow(b)) { b$source <- "county"; a <- rbind(a[a$county != "Santa Cruz", ], b[names(a)]) }
  for (n in c("lat", "lon", "enterococcus", "fecal", "total")) a[[n]] <- as.numeric(a[[n]])
  a$date <- as.Date(substr(a$date, 1, 10)); clean <- function(x) trimws(gsub("\\s+", " ", gsub("\\", "", x, fixed = TRUE)))
  a$name <- ifelse(is.na(a$name) | !nzchar(a$name), a$site, clean(a$name)); a$spot <- clean(a$spot)
  a <- cbind(a, place_at(a$lat, a$lon, cfg)); a$over <- over_limit(a$enterococcus, a$fecal, a$total)
  a <- a[!is.na(a$area) & !(is.na(a$enterococcus) & is.na(a$fecal) & is.na(a$total)), ]
  a[order(a$county, a$site, a$date), ]
}

# ---- Algae and toxin measured at piers -------------------------------------------------------

PIERS <- c(TrinidadPier = "Trinidad Pier", Humboldt = "Humboldt Bay", HumboldtSouthBay = "Humboldt Bay, south", BodegaMarineLab = "Bodega Marine Lab",
  TomalesBayMouth = "Tomales Bay, mouth", "TomalesBayMid-ChannelBuoy" = "Tomales Bay, middle", InnerTomalesBay = "Tomales Bay, inner",
  SantaCruzWharf = "Santa Cruz Wharf", MontereyWharf = "Monterey Wharf", MorroBayFrontBay = "Morro Bay, front", MorroBayBackBay = "Morro Bay, back",
  CalPolyPier = "Cal Poly Pier, Avila Beach", StearnsWharf = "Stearns Wharf, Santa Barbara", SantaMonicaPier = "Santa Monica Pier",
  NewportBeachPier = "Newport Beach Pier", ScrippsPier = "Scripps Pier, La Jolla")

fetch_piers <- function(from, cfg = CFG) {
  q <- utils::URLencode(sprintf("time,latitude,longitude,pDA,Pseudo_nitzschia_delicatissima_group,Pseudo_nitzschia_seriata_group&time>=%s", from))
  one <- function(id) {
    r <- httr::RETRY("GET", sprintf("https://erddap.sccoos.org/erddap/tabledap/HABs-%s.csv0?%s", id, gsub(">", "%3E", q, fixed = TRUE)),
                     httr::timeout(40), httr::user_agent(cfg$user_agent), times = 3, terminate_on = 404, quiet = TRUE)
    if (httr::status_code(r) == 404) return(NULL)                                # no samples since `from`
    httr::stop_for_status(r)
    d <- utils::read.csv(text = httr::content(r, "text", encoding = "UTF-8"), header = FALSE, na.strings = c("NaN", ""),
                         col.names = c("time", "lat", "lon", "toxin", "small", "large"))
    data.frame(site = id, name = PIERS[[id]], date = as.Date(substr(d$time, 1, 10)), lat = d$lat, lon = d$lon, toxin = as.numeric(d$toxin),
               # two size groups of the same algae, Pseudo-nitzschia
               algae = ifelse(is.na(d$small) & is.na(d$large), NA, rowSums(cbind(as.numeric(d$small), as.numeric(d$large)), na.rm = TRUE)))
  }
  d <- do.call(rbind, lapply(names(PIERS), one)); d <- d[!(is.na(d$toxin) & is.na(d$algae)), ]
  d <- cbind(d, place_at(d$lat, d$lon, cfg)); d[order(-d$lat, d$date), ]
}

sample_over <- function(k, w = WATER) (!is.na(k$algae) & k$algae > w$algae) | (!is.na(k$toxin) & k$toxin > w$toxin)

# The newest algae count and the newest toxin result at each pier. Toxin takes the lab longer.
latest_samples <- function(k) {
  if (!NROW(k)) return(NULL)
  last <- function(d, v) { d <- d[!is.na(d[[v]]), ]; if (nrow(d)) d[which.max(as.numeric(d$date)), c("date", v)] else data.frame(date = as.Date(NA), v = NA_real_) }
  out <- do.call(rbind, lapply(split(k, factor(k$site, unique(k$site))), function(s) {
    a <- last(s, "algae"); t <- last(s, "toxin")
    data.frame(site = s$site[1], name = s$name[1], lat = s$lat[1], lon = s$lon[1], area = s$area[1], region = s$region[1],
               algae = a[[2]], algae_date = a[[1]], toxin = t[[2]], toxin_date = t[[1]], date = max(s$date))
  }))
  out$over <- sample_over(out); rownames(out) <- NULL; out
}

# The last toxin result up to a day. When several piers were sampled that day, the highest one.
last_toxin <- function(k, day) {
  k <- k[!is.na(k$toxin) & k$date <= day, ]; if (!NROW(k)) return(NULL)
  k[order(k$date, k$toxin, decreasing = TRUE)[1], c("name", "date", "toxin")]
}

# ---- Daily bloom model -----------------------------------------------------------------------

CHARM <- "https://coastwatch.pfeg.noaa.gov/erddap/griddap/wvcharmV4_%dday"
charm_get <- function(url, cfg, ...) {
  r <- httr::RETRY("GET", url, httr::timeout(60), httr::user_agent(cfg$user_agent), times = 3, quiet = TRUE, ...); httr::stop_for_status(r); r
}

# For each day, how far ahead it was predicted: 0 is the model's estimate for that same day.
# The shortest look-ahead wins, so a forecast is replaced as soon as that day has been run.
charm_days <- function(from, cfg = CFG) {
  d <- lapply(0:3, function(k) {
    r <- charm_get(paste0(sprintf(CHARM, k), ".csv0?time%5B(", from, "T12:00:00Z):1:(last)%5D"), cfg)
    data.frame(date = as.Date(substr(strsplit(httr::content(r, "text", encoding = "UTF-8"), "\n")[[1]], 1, 10)), ahead = k)
  })
  d <- do.call(rbind, d); d <- d[!is.na(d$date) & d$date >= from, ]; d <- d[order(d$date, d$ahead), ]; d[!duplicated(d$date), ]
}

# Percent chance of domoic acid above 500 ng/L, one column per day
fetch_bloom <- function(old = NULL, cfg = CFG) {
  d <- charm_days(today_ca() - WATER$bloom_days, cfg); box <- NULL
  one <- function(day, ahead) {
    k <- match(paste(day, ahead), paste(old$days$date, old$days$ahead)); if (!is.na(k)) return(old$maps[, k])
    f <- tempfile(fileext = ".nc"); on.exit(unlink(f))
    charm_get(sprintf("%s.nc?particulate_domoic%%5B(%sT12:00:00Z)%%5D%%5B(32):(42.09)%%5D%%5B(234):(243)%%5D", sprintf(CHARM, ahead), day), cfg, httr::write_disk(f, overwrite = TRUE))
    r <- suppressWarnings(terra::rast(f)); e <- as.vector(terra::ext(r)); box <<- list(ext = unname(e - c(360, 360, 0, 0)), ncol = terra::ncol(r), nrow = terra::nrow(r))
    as.integer(round(100 * terra::values(r)[, 1]))
  }
  maps <- vapply(seq_len(nrow(d)), function(i) one(format(d$date[i]), d$ahead[i]), integer(if (is.null(old)) 338L * 301L else nrow(old$maps)))
  colnames(maps) <- format(d$date)
  list(days = d, maps = maps, box = box %||% old$box)
}
charm_template <- function(box) terra::rast(xmin = box$ext[1], xmax = box$ext[2], ymin = box$ext[3], ymax = box$ext[4], ncols = box$ncol, nrows = box$nrow, crs = "EPSG:4326")

# If one source is down, its earlier copy is kept and the others are still updated
refresh_water <- function(dir = "data", cfg = CFG) {
  f <- file.path(dir, "water.rds"); old <- if (file.exists(f)) readRDS(f) else NULL
  keep <- function(what, get) tryCatch(get(), error = function(e) { message(what, " not updated: ", conditionMessage(e)); old[[what]] })
  save_atomic(list(beaches = keep("beaches", function() fetch_beaches(cfg$event_start, cfg)),
                   piers   = keep("piers", function() fetch_piers(cfg$event_start, cfg)),
                   bloom   = keep("bloom", function() fetch_bloom(old$bloom, cfg)), built = Sys.time()), f)
}
