source(file.path(root, "R", "clusters.R"))

dead_at <- function(n, lat = 36.8, lon = -121.8, user = paste0("u", seq_len(n)), sci = "Uria aalge", group = "birds", ago = 0, day = as.Date("2026-11-01"), minutes = seq_len(n) * 60, area = "monterey_bay") {
  if (!n) return(NULL)
  d <- shift_years(rep(day, length.out = n), ago)
  data.frame(id = NA_real_, user = rep(user, length.out = n), date = d, taxon_id = match(sci, c("Uria aalge", "Zalophus californianus", "A", "B", "C", "D", "E", "F", "G")), sci = sci, group = group, lat = rep(lat, length.out = n), lon = rep(lon, length.out = n), obscured = FALSE, area = area,
             time = format(as.POSIXct(d, tz = "UTC") + 3600 * 8 + 60 * rep(minutes, length.out = n), "%Y-%m-%dT%H:%M:%S-07:00"), told = NA_integer_, many = FALSE)
}
season <- function(...) { d <- rbind(...); d$id <- seq_len(nrow(d)); flag_repeats(d) }
people <- make_effort(100, 100, "monterey_bay"); N <- as.Date(c("2026-10-01", "2026-12-20"))
for (a in setdiff(CFG$areas$key, "monterey_bay")) people <- rbind(people, make_effort(100, 100, a))

test_that("the number in a note is read, and other numbers are not", {
  expect_equal(told_dead(c("At least 50 dead birds on this part of beach", "about 20-25 dead shearwaters on a short stretch", "Counted 27 dead Common Murres in Cayucos today",
    "Dozens of dead murres washed up", "very many (16) dead birds I found", "There were hundreds of dead birds at this beach", "Hab\u00eda unas 30 aves muertas", "One of more than a dozen dead murres")), c(50, 20, 27, 24, 16, 200, 30, 12))
  expect_true(all(is.na(told_dead(c("this whale washed up deceased 8(", "Dead, 7 inches long", "Found dead on August 18 2023", "just a few deceased crabs at Pier 94", "Dead seal with 10+ vultures moving in", "I saw 40 pelicans flying", "", NA)))))
  expect_equal(told_many(c("Many dead birds along this section", "Lots of these dead near the pier", "Part of a large die-off", "dead murre", "Many people walked by", NA)), c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE))
})

test_that("possible duplicates: same person within 25 m and 5 minutes, others within 100 m and 3 days", {
  m <- function(x) x / 111195                                                                      # metres to degrees of latitude
  same <- season(dead_at(3, lat = 36.8 + c(0, m(10), m(200)), user = "a", minutes = c(0, 2, 3)))
  expect_equal(same$rep_of, c(NA, 1, NA)); expect_true(same$rep_self[2]); expect_equal(round(same$rep_m[2]), 10); expect_equal(same$rep_min[2], 2)
  expect_true(all(is.na(season(dead_at(2, user = "a", minutes = c(0, 6)))$rep_of)))                 # same spot, but 6 minutes apart
  other <- season(dead_at(1, user = "a"), dead_at(1, lat = 36.8 + m(80), user = "b", day = as.Date("2026-11-04")), dead_at(1, user = "c", day = as.Date("2026-11-09")))
  expect_equal(other$rep_of, c(NA, 1, NA)); expect_false(other$rep_self[2])
  expect_true(all(is.na(season(dead_at(1, user = "a"), dead_at(1, user = "a", sci = "Zalophus californianus"))$rep_of)))     # another species
  hidden <- dead_at(2, user = "a", minutes = c(0, 1)); hidden$obscured <- TRUE; expect_true(all(is.na(season(hidden)$rep_of)))
})

test_that("a pile of dead animals is found once, and marking duplicates never hides it", {
  d <- season(dead_at(30, user = c("a", "b", "c", "d"), minutes = 1:30 / 10), dead_at(2, ago = 1), dead_at(1, ago = 3), dead_at(3, lat = 33, lon = -117.3, area = "san_diego"))
  expect_gt(sum(!is.na(d$rep_of)), 20)
  z <- find_clusters(d, people, N); expect_equal(nrow(z), 1); expect_equal(z$n, 30); expect_equal(z$km, 2); expect_equal(z$people, 4); expect_equal(z$expected, 1); expect_equal(z$area, "monterey_bay")
})

test_that("one person's records still make a cluster, with a warning", {
  z <- find_clusters(season(dead_at(12, user = "a")), people, N); expect_equal(z$n, 12); expect_true(z$one_person); expect_false(z$maybe_same); expect_equal(z$top, 0)
  z <- find_clusters(season(dead_at(12, user = letters[1:4], minutes = 1:12 * 100)), people, N); expect_false(z$one_person)
})

test_that("one carcass that many people photographed gets the other warning", {
  z <- find_clusters(season(dead_at(10, sci = "Zalophus californianus", group = "mammals")), people, N); expect_equal(z$n, 10); expect_true(z$maybe_same); expect_false(z$one_person)
})

test_that("normal numbers, more observers and bags of shells are not clusters", {
  expect_null(find_clusters(season(dead_at(10), dead_at(8, ago = 1), dead_at(9, ago = 2), dead_at(9, ago = 3), dead_at(8, ago = 4)), people, N))
  busy <- people; busy$n[busy$date >= as.Date("2026-09-28")] <- 400
  expect_null(find_clusters(season(dead_at(12), dead_at(3, ago = 1), dead_at(3, ago = 2), dead_at(3, ago = 3), dead_at(3, ago = 4)), busy, N))
  expect_null(find_clusters(season(dead_at(14, user = "a", sci = rep(LETTERS[1:7], 2), group = "molluscs")), people, N))
  expect_equal(find_clusters(season(dead_at(14, user = letters[1:7], sci = "A", group = "molluscs")), people, N)$unit, "A")
})

test_that("the most common species is counted with its subspecies", {
  d <- season(dead_at(5, user = paste0("a", 1:5)), dead_at(4, sci = "Pelecanus occidentalis", user = paste0("b", 1:4)), dead_at(2, sci = "Pelecanus occidentalis californicus", user = paste0("c", 1:2)), dead_at(1, sci = "Gavia", user = "d"))
  d$species <- species_name(d$sci, rep(c("species", "subspecies", "genus"), c(9, 2, 1))); z <- find_clusters(d, people, N); expect_equal(nrow(z), 1); expect_equal(c(z$n, z$main_n, z$kinds), c(12, 6, 3)); expect_equal(z$main, "Pelecanus occidentalis")
})

test_that("town names are taken from place descriptions", {
  expect_equal(town_of(c("Jetty Rd, Moss Landing, CA 95039, USA", "Pacific Grove, CA, US", "San Mateo County, CA, USA", "North Pacific Ocean, CA, US", "CA, US", NA, "Half Moon Bay")), c("Moss Landing", "Pacific Grove", NA, NA, NA, NA, "Half Moon Bay"))
})
