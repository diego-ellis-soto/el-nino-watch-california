sp <- function(id, region, n) data.frame(region = region, taxon_id = id, sci = paste("S", id), common = NA, rank = "species", n = n, ancestors = "")
test_that("status separates new to California, new to region, and rare", {
  before <- rbind(sp(1, "south", 40), sp(2, "north", 3), sp(3, "north", 500), sp(5, "north", 80))
  event  <- rbind(sp(1, "north", 2), sp(2, "north", 1), sp(3, "north", 9), sp(4, "south", 1), sp(5, "south", 1))
  u <- find_unusual(event, before)
  expect_equal(u$status[match(1:5, u$taxon_id)], c("new_region", "rare", NA, "new_ca", "new_region"))
  expect_true(u$from_south[u$taxon_id == 1]); expect_false(u$from_south[u$taxon_id == 5])
})
test_that("a mostly northern species is not 'from the south', even with some southern records", {
  before <- rbind(sp(1, "north", 473), sp(1, "south", 162), sp(2, "north", 11), sp(2, "south", 40))
  u <- find_unusual(rbind(sp(1, "central", 1), sp(2, "central", 1)), before)
  expect_equal(u$from_south[match(1:2, u$taxon_id)], c(FALSE, TRUE))
})
test_that("freshwater and land species are left out, sea and estuary species stay", {
  a <- c("48460,1,2,355675,47178,49216,1", "48460,1,47115,47114,47485,5", "48460,1,2,47178,85497", "48460,1,47115,9", NA, "")
  expect_equal(under(a, NOT_MARINE), c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE))
  expect_false(any(NOT_MARINE %in% c(PROJECT_TAXA, unlist(GROUPS))))
})
test_that("a species that was scarce and is suddenly common is listed as a surge", {
  before <- rbind(sp(1, "central", 16), sp(1, "south", 3553), sp(2, "central", 16))
  u <- find_unusual(rbind(sp(1, "central", 128), sp(2, "central", 16)), before)
  expect_equal(u$taxon_id, 1); expect_equal(u$status, "surge"); expect_true(u$from_south)
})
test_that("CPC weekly file parses, including touching negatives", {
  x <- parse_cpc_weekly(c(" Week          SST SSTA", " 02SEP1981     20.6-0.1     24.8-0.1     26.5-0.2     28.3-0.3",
                          " 16DEC2026     28.8 6.0     30.1 4.9     30.2 3.6     29.9 1.4"))
  expect_equal(x$nino34, c(-0.2, 3.6)); expect_equal(x$date[2], as.Date("2026-12-16"))
})
test_that("region means ignore land and follow the pixel index", {
  px <- data.frame(cell = c(1, 2, 3), lon = 0, lat = 0, region = c("north", "north", "south"))
  m <- matrix(c(1, 3, NA, 5), ncol = 1, dimnames = list(NULL, "2026-12-01"))
  r <- region_means(m, px)
  expect_equal(r$value[r$region == "north"], 2); expect_equal(r$value[r$region == "coast"], 2)
})
test_that("groups come from ancestry, and sharks are fishes", {
  expect_equal(group_of(c("48460,1,2,67561,99", "48460,1,2,196614,7", "48460,1,47115,3", "48460,1,48222")),
               c("birds", "fishes", "molluscs", "other"))
})
test_that("loons, grebes and leatherbacks are asked for and land in the right group", {
  expect_true(all(c("67562", "67563", "39675") %in% strsplit(project_query("north")$taxon_id, ",")[[1]]))
  expect_equal(group_of(c("48460,1,2,3,67562,4", "48460,1,2,3,67563,4", "48460,1,2,26036,39675,5")), c("birds", "birds", "turtles"))
  expect_true(all(EXTRA_TAXA %in% unlist(GROUPS)))
})
test_that("a refresh stops if the earlier years were counted with another species list", {
  d <- tempfile(); dir.create(d); saveRDS(list(taxa = PROJECT_TAXA), file.path(d, "history_inat.rds"))
  expect_error(refresh_inat(d), "build_history")
})
test_that("arrivals from Mexico count as from the south; a northern species does not", {
  u <- data.frame(taxon_id = 1:4, from_south = c(FALSE, FALSE, TRUE, FALSE), prior_here = c(0, 0, 0, 2), prior_all = c(0, 0, 40, 300))
  # 1: known in Mexico; 2: not; 3: already known from further south; 4: common farther north, rare in the south
  expect_equal(from_south(u, data.frame(taxon_id = c(1, 2, 4), n = c(500, 0, 30))), c(TRUE, FALSE, TRUE, FALSE))
  # Two records in Baja are enough for a species never recorded here (silverstripe chromis)
  expect_true(from_south(u[1, ], data.frame(taxon_id = 1, n = 2)))
})

test_that("museum and survey counts leave out iNaturalist and survey blanks", {
  n <- setNames(c(26, 3394, 60), c(GBIF_INAT, GBIF_PISCO, "another-dataset"))
  expect_equal(gbif_found(n), 60L)
  expect_equal(gbif_found(n, pisco_with_amount = 7), 67L)
  expect_equal(gbif_found(numeric()), 0L)
})

test_that("one place means within 10 km of each other, and a chain of near places does not count as one", {
  at <- function(km) one_place(36.7 + km / 111.195, rep(-121.9, length(km)), FALSE)
  expect_true(at(0)); expect_true(at(c(0, 9.9))); expect_false(at(c(0, 10.1)))
  expect_false(at(c(0, 8, 16)))                                                    # each 8 km from the next, 16 km from end to end
  expect_true(one_place(c(36.7, 36.7), c(-121.9, -122.01), FALSE)); expect_false(one_place(c(36.7, 36.7), c(-121.9, -122.02), FALSE))      # 9.8 and 10.7 km, east to west
  expect_true(one_place(c(36.7, NA), c(-121.9, NA), FALSE)); expect_true(one_place(numeric(), numeric(), logical()))
})
test_that("a hidden position is a second place only if its whole square is more than 10 km away", {
  corner <- list(c(36.61, 36.79), c(-121.99, -121.81))                             # opposite corners of one square, 26 km apart
  expect_true(one_place(corner[[1]], corner[[2]], TRUE)); expect_false(one_place(corner[[1]], corner[[2]], FALSE))
  ns <- function(a, b, hidden) one_place(c(a, b), c(-121.9, -121.9), hidden)
  expect_true(ns(36.61, 36.99, TRUE)); expect_false(ns(36.61, 37.01, TRUE))        # squares that touch; squares with another one between them
  expect_true(ns(36.72, 36.99, c(FALSE, TRUE))); expect_false(ns(36.70, 36.99, c(FALSE, TRUE)))      # an exact position 8.9 and 11.1 km from the edge of the square
  expect_true(one_place(c(36.7, 36.7), c(-121.99, -121.61), TRUE)); expect_false(one_place(c(36.7, 36.7), c(-121.99, -121.59), TRUE))      # the same from east to west
})
test_that("confirmed records decide on one place, and only animals far from home may be vagrants", {
  bird <- "48460,1,2,67561,99"; weed <- "48460,48222,1"
  u <- data.frame(sci = paste("Genus", letters[1:8]), rank = "species", region = "south", ancestors = c(bird, bird, bird, bird, weed, bird, bird, bird),
                  from_south = c(TRUE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE), status = c("new_ca", "new_ca", "rare", "new_region", "new_ca", "rare", "surge", "rare"))
  o <- function(id, sp, lat, grade = "research", region = "south") data.frame(id = id, species = paste("Genus", sp), region = region, lat = lat, lon = -118, obscured = FALSE, grade = grade)
  obs <- rbind(o(1, "a", 33), o(2, "a", 34, "needs_id"),      # the second place is not confirmed
               o(3, "b", 33), o(4, "c", 33),                  # c was never recorded so far north
               o(5, "d", 33), o(6, "d", 34), o(7, "e", 33),
               o(8, "f", 33, "needs_id"), o(9, "f", 34, "needs_id"),      # nothing confirmed yet
               o(11, "g", 33), o(12, "g", 33),                # suddenly common, so already known here
               o(13, "h", 33),
               o(10, "a", 37, region = "north"))              # another region does not count
  r <- seen_where(u, obs, data.frame(id = c(4, 3, 6), n = c(0, 2, NA)))
  expect_equal(r$one, c(TRUE, TRUE, TRUE, FALSE, TRUE, FALSE, TRUE, TRUE)); expect_equal(r$stray, c(TRUE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, TRUE))
})
