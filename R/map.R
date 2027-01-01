# map.R - backgrounds, sea colours and symbols for the coast map.

ESRI <- "https://services.arcgisonline.com/ArcGIS/rest/services/%s/MapServer/tile/{z}/{y}/{x}"
# tiles: background, then labels drawn above the sea colours. zoom: how far the tiles go along this coast.
BASES <- list(
  natgeo    = list(tiles = "NatGeo_World_Map", zoom = 12,
                   credit = "National Geographic, Esri, Garmin, HERE, UNEP-WCMC, USGS, NASA, ESA, METI, NRCAN, GEBCO, NOAA, increment P Corp."),
  ocean     = list(tiles = c("Ocean/World_Ocean_Base", "Ocean/World_Ocean_Reference"), zoom = 13,
                   credit = "Esri, Garmin, GEBCO, NOAA NGDC, and other contributors"),
  satellite = list(tiles = c("World_Imagery", "Reference/World_Boundaries_and_Places"), zoom = 16,
                   credit = "Esri, Vantor, Earthstar Geographics, and the GIS User Community"),
  light     = list(tiles = c("Canvas/World_Light_Gray_Base", "Canvas/World_Light_Gray_Reference"), zoom = 16,
                   credit = "Esri, HERE, Garmin, OpenStreetMap"))

add_base <- function(m, key) {
  b <- BASES[[key]]; m <- clearGroup(m, "base")
  for (i in seq_along(b$tiles)) m <- addTiles(m, sprintf(ESRI, b$tiles[i]), group = "base", attribution = if (i == 1) b$credit,
    options = tileOptions(pane = if (i == 1) "tilePane" else "labels", maxNativeZoom = b$zoom, maxZoom = 16))
  m
}

# A picture of one day of sea values, for www/map.js. The grids have 3 to 5 km cells, which look
# like steps along the shore. So values are first carried five cells towards land; the browser then
# blends between cells and cuts the picture off at the shoreline. San Francisco Bay stays clear. Where the data end at sea, the
# colours fade out over the last degree or so.
# `sea`: cells known to be sea. A gap there is cloud, not land, and stays a gap.
sea_picture <- function(values, template, ramp, limits, sea = integer()) {
  r <- template; terra::values(r) <- pmax(pmin(values, limits[2]), limits[1]); gap <- sea[is.na(values[sea])]
  for (i in 1:5) r <- terra::focal(r, 3, "mean", na.policy = "only", na.rm = TRUE)
  r[gap] <- NA
  xy <- terra::xyFromCell(r, seq_len(terra::ncell(r))); r[in_sf_bay(xy[, 2], xy[, 1])] <- NA
  r <- terra::project(r, sea_frame(template), method = "bilinear")
  v <- terra::values(r)[, 1]; a <- !is.na(v)
  px <- matrix(0, length(v), 4)
  px[a, 1:3] <- grDevices::colorRamp(ramp, space = "Lab")(pmin(1, pmax(0, (v[a] - limits[1]) / diff(limits)))) / 255      # rounding can put a clipped value just outside
  b <- as.vector(terra::ext(template)); col <- terra::colFromCell(r, which(a)); row <- terra::rowFromCell(r, which(a))
  west <- (col - 1) / terra::ncol(r) * (b[2] - b[1]) / 1.2; ends <- pmin(row - 1, terra::nrow(r) - row) / terra::nrow(r) * (b[4] - b[3]) / 0.35
  px[a, 4] <- pmin(1, west, ends)
  dim(px) <- c(terra::ncol(r), terra::nrow(r), 4)
  paste0("data:image/png;base64,", jsonlite::base64_enc(png::writePNG(aperm(px, c(2, 1, 3)))))
}
# The same grid in the map's own projection, where rows are evenly spaced
sea_frame <- function(template) {
  terra::rast(terra::ext(terra::project(terra::ext(template), terra::crs(template), "EPSG:3857")),
              ncols = terra::ncol(template), nrows = round(1.25 * terra::nrow(template)), crs = "EPSG:3857")
}

# Outlines as plain lists of points, for the browser
rings <- function(shape) {
  xy <- sf::st_coordinates(sf::st_cast(shape, "POLYGON"))
  unname(lapply(split(seq_len(nrow(xy)), paste(xy[, "L2"], xy[, "L1"])), function(i) round(unname(xy[i, 1:2]), 4)))
}

# ---- Sea colours, one picture per layer and day, kept until the data change
SEA_KEYS <- list(temp = list(ramp = SSTA_RAMP, limits = c(-6, 6), ticks = c("\u22126", "\u22123", "0", "+3", "+6")),
                 heat = list(ramp = c("#eceff1", "#fcd0b4", "#f59a6c", "#de5f26", "#a3370b", "#571a02"), limits = c(0, 180), ticks = c("0", "60", "120", "180+")),
                 chl  = list(ramp = c("#8c510a", "#d8b365", "#f5f5f5", "#5ab4ac", "#01665e"), limits = 1000 * log10(c(1 / 4, 4)), ticks = c("1/4", "1/2", "at_normal", "2\u00d7", "4\u00d7")),
                 bloom = list(ramp = c("#f7f1fa", "#cbb2dd", "#9467b8", "#5b2a86", "#2f0c4f"), limits = c(0, 100), ticks = c("0", "25", "50", "75", "100%")))
SEA <- new.env()
# The satellites also see chlorophyll in lakes. Sea is what lies within about 10 km of a cell that NOAA's temperature maps know as sea.
by_the_sea <- function(xy, maps) { r <- crop_template(); terra::values(r) <- as.numeric(!is.na(maps[, ncol(maps)])); terra::extract(terra::focal(r, 5, "max", na.rm = TRUE), xy)[, 1] %in% 1 }
sea_day <- function(kind, day, data) {
  stamp <- paste(data$sst_time, data$water$built, data$heat$built, data$chl$built); if (!identical(SEA$stamp, stamp)) { rm(list = ls(SEA), envir = SEA); SEA$stamp <- stamp }
  key <- paste(kind, day)
  if (is.null(SEA[[key]])) {
    grid <- switch(kind, bloom = charm_template(data$water$bloom$box), chl = chl_template(), crop_template()); sea <- integer()
    v <- switch(kind, temp = data$maps[, format(day)], heat = event_days(data$heat$duration[, format(day)]), bloom = data$water$bloom$maps[, format(day)],
      chl = { h <- data$chl_history; i <- match(day - 3, data$chl$weeks$from); x <- rep(NA_real_, terra::ncell(grid)); x[h$cells] <- data$chl$maps[, i] - h$mean[, data$chl$weeks$k[i]]
        if (is.null(SEA$lakes)) SEA$lakes <- h$cells[!by_the_sea(terra::xyFromCell(grid, h$cells), data$maps)]; x[SEA$lakes] <- NA; sea <- setdiff(h$cells, SEA$lakes); x })
    if (all(is.na(v))) return(list(src = ""))      # a week that no satellite saw
    b <- as.vector(terra::ext(grid))
    SEA[[key]] <- list(src = sea_picture(v, grid, SEA_KEYS[[kind]]$ramp, SEA_KEYS[[kind]]$limits, sea),
                       west = b[[1]], east = b[[2]], south = b[[3]], north = b[[4]])
  }
  SEA[[key]]
}

# ---- Symbols
LAYERS <- c("cluster", "spike", "dead", "unusual", "beach", "pier", "mpa")
SHAPES <- list(drop = list(w = 14, h = 18, d = "M7 1C7 1 1.2 7.8 1.2 11.6a5.8 5.4 0 0 0 11.6 0C12.8 7.8 7 1 7 1z"),
               diamond = list(w = 18, h = 18, d = "M9 1.2L16.8 9L9 16.8L1.2 9z"))
# Dark plum: over the limit. Light: within it. Grey: the latest result is old, whatever it was.
shape_svg <- function(shape, over, old = FALSE) {
  s <- SHAPES[[shape]]; col <- if (old) c("#c3c9ce", "#4f5a63") else if (over) c("#86198f", "#fff") else c("#f6e3f8", "#86198f")
  sprintf("<svg aria-hidden='true' xmlns='http://www.w3.org/2000/svg' width='%d' height='%d' viewBox='0 0 %d %d'><path d='%s' fill='%s' stroke='%s' stroke-width='1.4'/></svg>",
          s$w, s$h, s$w, s$h, s$d, col[1], col[2])
}
sample_icon <- function(shape, over, old) {
  key <- paste(over, old); u <- unique(data.frame(key, over, old)); s <- SHAPES[[shape]]
  uri <- vapply(seq_len(nrow(u)), function(i) paste0("data:image/svg+xml,", utils::URLencode(shape_svg(shape, u$over[i], u$old[i]), reserved = TRUE)), "")
  leaflet::icons(iconUrl = uri[match(key, u$key)], iconWidth = s$w, iconHeight = s$h, iconAnchorX = s$w / 2, iconAnchorY = if (shape == "drop") s$h else s$h / 2)
}
# A number for each cluster, the same as in the lists. Large enough to tap.
number_icon <- function(i) {
  svg <- sprintf("<svg xmlns='http://www.w3.org/2000/svg' width='28' height='28'><circle cx='14' cy='14' r='11.5' fill='#7f1d1d' stroke='#fff' stroke-width='2'/><text x='14' y='18.5' text-anchor='middle' font-family='Arial, sans-serif' font-size='%d' font-weight='700' fill='#fff'>%d</text></svg>", ifelse(i > 99, 10L, 13L), as.integer(i))
  leaflet::icons(iconUrl = paste0("data:image/svg+xml,", vapply(svg, utils::URLencode, "", reserved = TRUE, USE.NAMES = FALSE)), iconWidth = 28, iconHeight = 28, iconAnchorX = 14, iconAnchorY = 14)
}
symbol <- function(k) switch(k, beach = htmltools::HTML(shape_svg("drop", TRUE)), pier = htmltools::HTML(shape_svg("diamond", TRUE)),
                             htmltools::span(class = paste("dot", k)))
