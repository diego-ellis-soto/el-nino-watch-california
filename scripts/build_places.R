# Outlines for the map: counties and Marine Protected Areas from the existing CalCoast apps, the
# shoreline, and the strip of coast searched on iNaturalist in each region and local area.
# Run once from the app folder, after build_history.R sst:
#   Rscript scripts/build_places.R <path to calcoast-biodiversity-forecasts>
suppressMessages({library(sf); library(sp)})
src <- file.path(commandArgs(TRUE)[1], "data", "shapefiles")
tidy <- function(x, name) {
  x <- st_as_sf(x); st_crs(x) <- 4326
  x <- st_make_valid(x[name]); names(x)[1] <- "name"
  x <- st_make_valid(st_simplify(x, dTolerance = 100, preserveTopology = TRUE))
  # Keep only polygons: the repair can leave stray lines, which leaflet cannot draw
  g <- lapply(seq_len(nrow(x)), function(i) {
    p <- st_geometry(x)[i]
    if (inherits(p[[1]], "GEOMETRYCOLLECTION")) p <- st_union(st_collection_extract(p, "POLYGON"))
    st_cast(p, "MULTIPOLYGON")[[1]]
  })
  st_sf(name = x$name, geometry = st_sfc(g, crs = 4326))
}

# Shoreline: US Census Bureau outlines at 1:500,000 (2025). Natural Earth for the short stretch in Mexico.
build_land <- function() {
  old <- sf_use_s2(FALSE); on.exit(sf_use_s2(old))
  q <- list(where = "STATE='06' OR STATE='41'", outFields = "STUSAB", outSR = 4326, geometryPrecision = 5, f = "geojson")
  r <- httr::GET("https://tigerweb.geo.census.gov/arcgis/rest/services/Generalized_ACS2025/State_County/MapServer/7/query", query = q)
  usa <- st_geometry(st_read(httr::content(r, "text", encoding = "UTF-8"), quiet = TRUE))
  mex <- st_as_sf(rnaturalearthhires::countries10); mex <- st_geometry(mex[mex$ADMIN == "Mexico", ])
  box <- st_as_sfc(st_bbox(c(xmin = -127, ymin = 31.8, xmax = -116, ymax = 42.6), crs = 4326))
  g <- st_cast(st_intersection(st_union(st_make_valid(c(st_transform(usa, 4326), st_transform(mex, 4326)))), box), "POLYGON")
  g <- st_transform(g, 3310); g <- g[as.numeric(st_area(g)) > 5e4]                  # drops rocks under 5 hectares
  st_transform(st_simplify(g, dTolerance = 100, preserveTopology = TRUE), 4326)
}

# The strip searched on iNaturalist, whole for each region and cut into local areas
build_strips <- function(polys, cfg = CFG) {
  old <- sf_use_s2(FALSE); on.exit(sf_use_s2(old))
  one <- function(a) {
    # The San Diego box also clips the empty edges of the strips around Catalina and San Clemente islands: not drawn
    if (a$key == "san_diego") a$lon_min <- -118.02
    box <- st_as_sfc(st_bbox(c(xmin = a$lon_min, ymin = a$lat_min, xmax = a$lon_max, ymax = a$lat_max), crs = 4326))
    st_intersection(st_geometry(polys)[polys$region == a$region], box)
  }
  g <- c(st_geometry(polys), do.call(c, lapply(split(cfg$areas, seq_len(nrow(cfg$areas))), one)))
  g <- st_transform(st_simplify(st_transform(g, 3310), dTolerance = 150, preserveTopology = TRUE), 4326)
  s <- suppressWarnings(st_cast(st_sf(key = c(polys$region, cfg$areas$key), geometry = st_cast(st_collection_extract(st_make_valid(g), "POLYGON"), "MULTIPOLYGON")), "POLYGON"))
  s <- s[as.numeric(st_area(st_transform(s, 3310))) > 1e7, ]                 # leave out scraps under 10 square km
  s <- aggregate(s["geometry"], list(key = factor(s$key, unique(s$key))), identity, do_union = FALSE)
  s$key <- as.character(s$key); s
}

source("R/config.R")
suppressMessages(suppressWarnings(saveRDS(list(
  mpa    = tidy(readRDS(file.path(src, "MPA_polys.rds")), "NAME"),
  county = tidy(readRDS(file.path(src, "coastal_counties_polygon.rds")), "area"),
  land   = build_land(), strips = build_strips(readRDS("data/history_sst.rds")$polys)), "data/places.rds")))
