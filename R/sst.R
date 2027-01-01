# sst.R - daily sea surface temperature along the California coast.
#
# Source: the NOAA Coral Reef Watch 5 km dataset behind the High Seas Explorer
# (https://high-seas.nrp-nautilus.io/). Each day is a Cloud-Optimized GeoTIFF, so a
# crop to California needs a few small reads. (The same store has H3 tables, but
# they are partitioned by very large cells and are slow for one stretch of coast.)
#
# The anomaly is against NOAA's 1985-1990 + 1993 daily climatology.

crw_path <- function(product, date, tier = "daily", cfg = CFG) {
  sprintf("/vsicurl/%s/crw-5km-%s/%s/cog/%s-%s.tif", cfg$crw_url, tier, product, product,
          format(date, if (tier == "daily") "%Y%m%d" else "%Y%m"))
}

crw_dates <- function(product = "ssta", tier = "daily", cfg = CFG) {
  j <- jsonlite::fromJSON(sprintf("%s/crw-5km-%s/%s/cog/frames.json", cfg$crw_url, tier, product),
                          simplifyVector = FALSE)
  fr <- j$frames %||% j
  sort(as.Date(vapply(fr, function(x) as.character(x$date %||% x$time %||% x$label %||% x[[1]]), "")))
}

crop_one <- function(path, cfg = CFG) {
  Sys.setenv(GDAL_DISABLE_READDIR_ON_OPEN = "EMPTY_DIR", CPL_VSIL_CURL_ALLOWED_EXTENSIONS = ".tif",
             GDAL_HTTP_MAX_RETRY = "3", GDAL_HTTP_RETRY_DELAY = "1")
  e <- terra::ext(cfg$bbox[["xmin"]], cfg$bbox[["xmax"]], cfg$bbox[["ymin"]], cfg$bbox[["ymax"]])
  tryCatch(terra::values(terra::crop(terra::rast(path), e))[, 1], error = function(e) NULL)
}

crop_template <- function(cfg = CFG) {
  terra::rast(xmin = cfg$bbox[["xmin"]], xmax = cfg$bbox[["xmax"]], ymin = cfg$bbox[["ymin"]],
              ymax = cfg$bbox[["ymax"]], resolution = 0.05, crs = "EPSG:4326")
}

# Matrix of pixels x dates, read with a few parallel connections
crop_many <- function(product, dates, tier = "daily", cfg = CFG, cores = 6) {
  v <- parallel::mclapply(crw_path(product, dates, tier, cfg), crop_one, cfg = cfg, mc.cores = cores)
  ok <- vapply(v, is.numeric, logical(1))
  if (!all(ok)) warning(sum(!ok), " of ", length(ok), " ", product, " files could not be read")
  m <- do.call(cbind, v[ok])
  if (is.null(m)) return(NULL)
  colnames(m) <- format(dates[ok])
  xy <- terra::xyFromCell(crop_template(cfg), seq_len(nrow(m))); m[false_warmth(xy[, 2], xy[, 1]), ] <- NA
  m
}

fetch_region_polygons <- function(cfg = CFG) {
  r <- inat_get(paste0("places/", paste(cfg$regions$place_id, collapse = ",")), list(), cfg)$results
  p <- do.call(rbind, lapply(r, function(x) {
    g <- jsonlite::toJSON(x$geometry_geojson, auto_unbox = TRUE, digits = NA)
    g <- sf::st_geometry(sf::st_read(g, quiet = TRUE))
    sf::st_sf(region = cfg$regions$key[cfg$regions$place_id == x$id], geometry = sf::st_union(sf::st_make_valid(g)))
  }))
  p[match(cfg$regions$key, p$region), ]
}

# Ocean pixels within `coast_km` of a region polygon, assigned by latitude band
coast_pixels <- function(polys, sample_values, cfg = CFG, tpl = crop_template(cfg)) {
  xy  <- terra::xyFromCell(tpl, seq_along(sample_values))
  sea <- which(!is.na(sample_values))
  pts <- sf::st_as_sf(data.frame(x = xy[sea, 1], y = xy[sea, 2]), coords = c("x", "y"), crs = 4326)
  near <- lengths(sf::st_is_within_distance(pts, sf::st_union(polys), cfg$coast_km * 1000)) > 0
  px <- data.frame(cell = sea[near], lon = xy[sea[near], 1], lat = xy[sea[near], 2])
  r <- cfg$regions
  px$region <- r$key[vapply(px$lat, function(y) which(y >= r$lat_min & y < r$lat_max)[1], 1L)]
  px <- px[!is.na(px$region), ]; px$area <- area_of(px$region, px$lat, px$lon, cfg)
  # The bay itself is left out (see false_warmth), so this area is the ocean south of the Golden Gate
  outer <- px$area %in% c("sonoma_marin", "sf_bay"); px$area[outer] <- ifelse(px$lat[outer] < 37.82, "sf_bay", "sonoma_marin")
  px
}

# Area-weighted mean for the coast, each region and each local area (pixel area shrinks with latitude)
region_means <- function(m, px) {
  one <- function(i, key) {
    w <- cos(px$lat[i] * pi / 180); v <- m[px$cell[i], , drop = FALSE]
    data.frame(date = as.Date(colnames(m)), region = key,
               value = colSums(v * w, na.rm = TRUE) / colSums((!is.na(v)) * w), row.names = NULL)
  }
  idx <- c(list(coast = seq_len(nrow(px))), split(seq_len(nrow(px)), px$region), if (!is.null(px$area)) split(seq_len(nrow(px)), px$area))
  do.call(rbind, Map(one, idx, names(idx)))
}

# NOAA CPC weekly Niño-region SST and anomalies (OISST, 1991-2020 baseline)
parse_cpc_weekly <- function(lines) {
  lines <- grep("^\\s*[0-9]{2}[A-Z]{3}[0-9]{4}", lines, value = TRUE)
  date  <- sub("^\\s*([0-9]{2}[A-Z]{3}[0-9]{4}).*$", "\\1", lines)
  rest  <- sub("^\\s*[0-9]{2}[A-Z]{3}[0-9]{4}", "", lines)
  num   <- regmatches(rest, gregexpr("-?[0-9]+\\.[0-9]", rest))
  stopifnot(all(lengths(num) == 8))
  m <- matrix(as.numeric(unlist(num)), ncol = 8, byrow = TRUE)
  data.frame(date = as.Date(sprintf("%s-%02d-%s", substr(date, 6, 9),
                                    match(substr(date, 3, 5), toupper(month.abb)), substr(date, 1, 2))),
             nino12 = m[, 2], nino3 = m[, 4], nino34 = m[, 6], nino4 = m[, 8])
}

fetch_enso <- function(cfg = CFG) {
  r <- httr::GET(cfg$cpc_weekly, httr::timeout(30), httr::user_agent(cfg$user_agent))
  httr::stop_for_status(r)
  parse_cpc_weekly(strsplit(httr::content(r, "text", encoding = "UTF-8"), "\n")[[1]])
}

# Weekly means of the water against normal, counted back from the newest day, for the stripes in the header
weekly_water <- function(sst, key) {
  d <- sst[sst$region == key & sst$product == "ssta" & !is.na(sst$value), ]; if (!nrow(d)) return(NULL)
  k <- as.integer(max(d$date) - d$date) %/% 7L; whole <- names(which(table(k) == 7)); d <- d[k %in% whole, ]; k <- k[k %in% whole]
  w <- data.frame(from = as.Date(tapply(as.numeric(d$date), k, min), origin = "1970-01-01"), value = as.numeric(tapply(d$value, k, mean)))
  w <- w[order(w$from), ]; rownames(w) <- NULL; w
}
