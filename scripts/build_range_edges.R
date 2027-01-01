# build_range_edges.R - where the IUCN range map of each marine species ends in the north. Run once, and again when IUCN publishes new maps:
#   Rscript scripts/build_range_edges.R      (about 5 minutes; needs the packages arrow, dplyr and h3jsr, which the app itself does not need)
#
# The maps are read straight from the public copy that the Boettiger Lab at UC Berkeley keeps, and only the parts with marine species of the
# eastern Pacific. One number per species is kept, never the map: IUCN does not allow its maps to be passed on, and all use must be non-commercial.
suppressMessages({ library(arrow); library(dplyr) }); for (f in c("config", "sst", "signals", "refresh", "ranges")) source(file.path("R", paste0(f, ".R")))
at <- function(path) S3FileSystem$create(anonymous = TRUE, endpoint_override = "s3-west.nrp-nautilus.io", region = "us-east-1", request_timeout = 60, connect_timeout = 20)$path(paste0("public-iucn/", path))
hex <- function(x) sprintf("%x%06x%06x", as.integer(x %/% 2^48), as.integer((x %/% 2^24) %% 2^24), as.integer(x %% 2^24))      # the number of an H3 cell as its usual address

# Marine species without the birds, whose maps also hold places that they only cross on migration
sp <- read_parquet(at("taxonomy/iucn-taxonomy.parquet"), col_select = c("sis_taxon_id", "scientific_name", "class", "systems"))
sp <- sp[grepl("Marine", sp$systems) & !sp$class %in% "AVES", ]      # the class is blank for some fishes

# The maps are stored in 122 large pieces. These are the ones that touch the eastern Pacific, and the species in each
g <- expand.grid(lat = seq(-10, 62, 1), lon = seq(-140, -70, 1)); g <- g[in_east_pacific(g$lat, g$lon), ]; near <- unique(h3jsr::point_to_cell(sf::st_as_sf(g, coords = c("lon", "lat"), crs = 4326), res = 0))
ix <- read_parquet(at("iucn-ranges-2025/species-h0-index.parquet")); ix$h0 <- bit64::as.integer64(ix$h0); ix <- ix[ix$id_no %in% sp$sis_taxon_id & hex(ix$h0) %in% near, ]
message(length(unique(ix$id_no)), " marine species in ", length(unique(ix$h0)), " pieces")

# The northern edge within one piece. Counted are places where the species lives or probably lives (presence 1 and 2) and is native or was brought back (origin 1 and 2)
edge_in <- function(h, ids) {
  suppressMessages({ library(arrow); library(dplyr) }); x <- NULL
  for (k in 1:4) { x <- tryCatch(open_dataset(at(paste0("iucn-ranges-2025/hex/h0=", h, "/"))) |> filter(id_no %in% ids, presence %in% 1:2, origin %in% 1:2) |> mutate(h5 = cast(h5, int64())) |> distinct(id_no, h5) |> collect(), error = function(e) NULL); if (!is.null(x)) break }
  if (is.null(x)) stop("No answer for piece ", h); if (!nrow(x)) return(NULL); cell <- unique(x$h5); p <- sf::st_coordinates(h3jsr::cell_to_point(hex(cell))); j <- match(x$h5, cell)
  data.frame(id = x$id_no, lat = p[j, 2], lon = p[j, 1]) |> group_by(id) |> summarise(north = north_edge(lat, lon), .groups = "drop") |> filter(!is.na(north))
}
todo <- split(ix$id_no, as.character(ix$h0)); todo <- todo[order(-lengths(todo))]; cl <- parallel::makePSOCKcluster(4); parallel::clusterExport(cl, c("at", "hex", "RANGE", "in_east_pacific", "in_gulf", "north_edge"))
e <- parallel::clusterMap(cl, edge_in, names(todo), lapply(todo, unique), .scheduling = "dynamic"); parallel::stopCluster(cl)
e <- bind_rows(e) |> group_by(id) |> summarise(north = round(max(north), 2), .groups = "drop")
out <- data.frame(sci = sp$scientific_name[match(e$id, sp$sis_taxon_id)], north = e$north); message(nrow(out), " species with a map on this coast")

# IUCN keeps some older names. The World Register of Marine Species has the current ones, which iNaturalist uses too, so the edge is saved under both
current <- function(s) {
  r <- httr::RETRY("GET", paste0(RANGE$worms, "AphiaRecordsByNames?like=false&marine_only=false&", paste0("scientificnames%5B%5D=", vapply(s, utils::URLencode, "", reserved = TRUE), collapse = "&")), httr::user_agent(CFG$user_agent), httr::timeout(120), times = 4, quiet = TRUE)
  httr::stop_for_status(r); if (httr::status_code(r) == 204) return(NULL); x <- unlist(httr::content(r, "parsed", "application/json"), recursive = FALSE)
  data.frame(old = vapply(x, function(i) i$scientificname, ""), now = vapply(x, function(i) if (is.null(i$valid_name)) NA_character_ else i$valid_name, ""))
}
cl <- parallel::makePSOCKcluster(4); parallel::clusterExport(cl, c("RANGE", "CFG")); w <- bind_rows(parallel::parLapplyLB(cl, split(out$sci, ceiling(seq_along(out$sci) / 50)), current)); parallel::stopCluster(cl)
w <- w[!is.na(w$now) & !w$old %in% w$old[w$now %in% w$old & w$now == w$old] & !w$now %in% out$sci, ]; w$north <- out$north[match(w$old, out$sci)]
also <- c("Euprepocaranx dorsalis" = "Carangoides otrynter", "Vinciguerria lucetius" = "Vinciguerria lucetia")      # current on iNaturalist, but not in the register
w <- rbind(w[c("now", "north")], data.frame(now = names(also), north = out$north[match(also, out$sci)])); w <- w[!is.na(w$north) & !w$now %in% out$sci, ]
new <- w |> group_by(sci = now) |> summarise(north = max(north), .groups = "drop"); save_atomic(rbind(out, as.data.frame(new)), "data/range_edges.rds"); message(nrow(new), " current names added")
