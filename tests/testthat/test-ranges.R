# The usual range of a species, and what counts as known from farther south
at <- function(lat, lon = -110, n = 1) data.frame(lat = rep(lat, n), lon = rep(lon, n))
test_that("a range counts places, not records, and needs ten of them", {
  few <- do.call(rbind, lapply(0:8, function(i) at(10.25 + i))); expect_equal(range_of(few)$cells, 9); expect_true(is.na(range_of(few)$q50))
  ten <- rbind(few, at(19.25)); r <- range_of(ten); expect_equal(r$cells, 10); expect_equal(r$q50, 14.75); expect_equal(c(r$q25, r$q75), c(12.5, 17))
  expect_equal(range_of(rbind(ten, at(19.25, n = 5000))), r)                                    # one place with a very busy survey
  expect_equal(range_of(NULL)$cells, 0); expect_true(is.na(range_of(at(45, -150))$q50))
})
test_that("the Caribbean, the Gulf of Mexico and Hawaii are left out, the Gulf of California is not", {
  expect_equal(in_east_pacific(c(9.4, 25, 18, 21), c(-79.9, -97, -87, -157)), rep(FALSE, 4))      # Colon, Texas coast, Belize, Honolulu
  expect_equal(in_east_pacific(c(8.5, 25, 31, 36.6, 58, -9), c(-79, -111, -114, -122, -137, -79)), rep(TRUE, 6))      # Panama City, Baja, upper Gulf of California, Monterey, Alaska, Peru
  expect_equal(in_east_pacific(c(-11, 63), c(-100, -139)), c(FALSE, FALSE))
})
test_that("known from farther south: the centre of the range lies south of the region; unknown ranges keep the earlier answer", {
  u <- data.frame(sci = c("a", "a", "a", "b", "c"), region = c("south", "central", "north", "north", "north"), from_south = c(FALSE, FALSE, FALSE, TRUE, TRUE))
  r <- data.frame(sci = c("a", "b"), cells = 50, q25 = c(28, 34), q50 = c(33, 39), q75 = c(35, 49))
  expect_equal(known_south(u, r), c(FALSE, TRUE, TRUE, FALSE, TRUE)); expect_equal(known_south(u, NULL), u$from_south)
  expect_equal(known_south(u, data.frame(sci = "a", cells = 3, q25 = NA, q50 = NA, q75 = NA)), u$from_south)
  expect_equal(round(km_north(c(36.6, 10), 15.75)), c(2319, -639))
})
test_that("each species is looked up once, and a service that is down leaves the ranges as they were", {
  d <- tempfile(); dir.create(d); f <- file.path(d, "ranges.rds"); asked <- character(); real <- range_points; on.exit(assign("range_points", real, envir = globalenv()))
  assign("range_points", function(sci, cfg) { asked <<- c(asked, sci); if (sci == "gone") stop("no answer"); at(10.25 + 0:14) }, envir = globalenv())
  suppressMessages({ update_ranges(c("a", "b", "a", NA), d); update_ranges(c("a", "b", "c"), d) }); expect_equal(asked, c("a", "b", "c")); expect_equal(readRDS(f)$sci, c("a", "b", "c"))
  expect_message(update_ranges(c("gone", "e"), d), "1 ranges left"); expect_equal(readRDS(f)$sci, c("a", "b", "c", "e"))
  before <- readRDS(f); asked <- character(); assign("range_points", function(sci, cfg) { asked <<- c(asked, sci); stop("no answer") }, envir = globalenv())
  suppressMessages(update_ranges(letters[6:20], d)); expect_length(asked, 3); expect_equal(readRDS(f), before)      # gives up after three failures in a row
  asked <- character(); assign("range_points", function(sci, cfg) { asked <<- c(asked, sci); NULL }, envir = globalenv()); suppressMessages(update_ranges(paste0("s", 1:9), d, most = 4)); expect_length(asked, 4)
})
test_that("the northern edge of a range map is measured on the open coast", {
  coast <- data.frame(lat = c(20, 24, 27), lon = c(-106, -112.2, -114.6)); gulf <- data.frame(lat = c(25, 31.5), lon = c(-110.5, -113.5)); both <- rbind(coast, gulf)
  expect_equal(north_edge(coast$lat, coast$lon), 27); expect_equal(north_edge(both$lat, both$lon), 27)      # the upper Gulf of California does not count
  expect_equal(north_edge(gulf$lat, gulf$lon), 22.9)                                                         # lives only in the Gulf: the tip of the peninsula
  expect_true(is.na(north_edge(c(25, 18), c(-90, -65)))); expect_true(is.na(north_edge(numeric(), numeric())))      # Gulf of Mexico, Caribbean, no map
  expect_equal(in_gulf(c(27.9, 28, 32.7, 34), c(-110.9, -115, -117.2, -119.7)), c(TRUE, FALSE, FALSE, FALSE))      # Guaymas, Vizcaino, San Diego, Santa Barbara
})
test_that("beyond the map starts at 100 km, and a species without a map is never beyond it", {
  expect_equal(beyond_map(c(99.9, 100, -500, NA)), c(FALSE, TRUE, FALSE, FALSE)); f <- file.path(root, "data", "range_edges.rds"); skip_if_not(file.exists(f), "no data files")
  e <- readRDS(f); expect_named(e, c("sci", "north")); expect_false(anyDuplicated(e$sci) > 0 || anyNA(e)); expect_true(all(e$north >= -10 & e$north <= 62.1)); expect_gt(nrow(e), 3000)
  n <- function(s) e$north[match(s, e$sci)]; expect_lt(n("Prionurus laticlavius"), 26); expect_gt(n("Sarda chiliensis"), 50); expect_true(is.na(n("Fregata magnificens")))      # surgeonfish, bonito, and a bird
  expect_equal(n("Azurina atrilobata"), n("Chromis atrilobata"))      # the name iNaturalist uses, and the older one of IUCN
})
