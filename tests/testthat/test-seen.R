for (f in c("config", "signals")) source(file.path(root, "R", paste0(f, ".R")))
W <- as.Date(c("2026-10-01", "2026-12-24"))
row <- function(user, sp, date, area = "monterey_bay") data.frame(user = user, sp = sp, date = as.Date(date), area = area)
crowd <- function(ids, sp, date, area = "monterey_bay") row(ids, sp, date, area)

test_that("each observer counts once per species and site", {
  s <- rbind(row(1, 10, c("2026-10-02", "2026-10-02", "2026-11-05")), row(2, 10, "2026-10-09"), row(1, 11, "2026-10-02"), row(1, 10, "2026-10-03", "humboldt"),
             row(3, 10, "2026-09-30"), row(4, 10, "2025-10-05"))          # one before the window, one in the year before
  b <- seen_by_site(s, W)
  expect_equal(unname(b$x["monterey_bay", , 1]), c(2, 1)); expect_equal(b$x["humboldt", "10", 1], 1); expect_equal(b$x["monterey_bay", "10", 2], 1)
  expect_equal(unname(b$n["monterey_bay", 1:3, "all"]), c(2, 1, 0)); expect_equal(b$n[["humboldt", 1, "all"]], 1)
})
# 100 observers a year, all seeing species 1. Species 2 is seen by `now` this season and by `then` in each earlier year.
season <- function(now, then, people = 100, area = "monterey_bay") do.call(rbind, lapply(0:4, function(k) { d <- sprintf("%d-10-10", 2026 - k); m <- if (k) then else now; p <- if (k) 100 else people
  rbind(crowd(k * 1e4 + seq_len(p), 1, d, area), if (m) crowd(k * 1e4 + seq_len(m), 2, d, area)) }))
test_that("the ratio and interval agree with the rule used for deaths", {
  d <- find_changes(seen_by_site(season(30, 10, people = 150), W), "monterey_bay"); z <- d[d$taxon_id == 2, ]
  expect_equal(z$expected, 15); expect_equal(z$ratio, 2); expect_equal(z$change, "more")
  expect_equal(c(ratio = z$ratio, lo = z$lo, hi = z$hi), rate_ratio(30, 150, 40, 400), tolerance = 1e-6)
  expect_equal(d$change[d$taxon_id == 1], "same")                          # everyone saw it, in every year
})
test_that("declines are found, and species that vanished or are new have usable numbers", {
  at <- function(now, then) { d <- find_changes(seen_by_site(season(now, then), W), "monterey_bay"); d[d$taxon_id == 2, ] }
  expect_equal(at(5, 20)$change, "less"); expect_equal(at(16, 20)$change, "same"); expect_equal(at(0, 20)$ratio, 0); expect_equal(at(0, 20)$change, "less")
  z <- at(12, 0); expect_true(is.na(z$ratio)); expect_gt(z$lo, 1); expect_equal(z$change, "more"); expect_equal(at(4, 0)$change, "same")
})
test_that("more observers at one site do not change the result for the coast", {
  # Species 2 is always seen by half the observers in San Diego and by none in Humboldt. San Diego now has three times the observers.
  s <- rbind(season(0, 0, area = "humboldt"), season(150, 50, people = 300, area = "san_diego"))
  z <- find_changes(seen_by_site(s, W)); z <- z[z$taxon_id == 2, ]; expect_equal(z$ratio, 1); expect_equal(z$change, "same")
})

test_that("a species is compared with the same kind of life", {
  # The number of people recording sea life stays at 100, and 20 of them see species 2. Another 300 people now record birds (species 3).
  s <- rbind(season(20, 20), crowd(9e5 + 1:300, 3, "2026-10-10"), do.call(rbind, lapply(1:4, function(k) crowd(9e5 + 1:20, 3, sprintf("%d-10-10", 2026 - k)))))
  at <- function(peers) { d <- find_changes(seen_by_site(s, W, peers = peers), "monterey_bay"); d[d$taxon_id == 2, ] }
  expect_equal(at(NULL)$change, "less")                                              # against everyone it would look rare
  z <- at(c("1" = "sea life", "2" = "sea life", "3" = "birds")); expect_equal(z$ratio, 1); expect_equal(z$change, "same")
})
test_that("longer lists do not make a species look more common", {
  # 100 people a year. In earlier years 20 of them see each of species 2 to 11. This season everyone records twice as much: 40 see each. Species 12 goes from 20 to 100.
  s <- do.call(rbind, lapply(0:4, function(k) { d <- sprintf("%d-10-10", 2026 - k); each <- if (k) 20 else 40
    do.call(rbind, c(lapply(2:11, function(i) crowd(k * 1e4 + (i * 7 + seq_len(each)) %% 100, i, d)), list(crowd(k * 1e4 + seq_len(if (k) 20 else 100), 12, d)))) }))
  at <- function(peers) { d <- find_changes(seen_by_site(s, W, peers = peers), "monterey_bay"); setNames(d$change, d$taxon_id) }
  expect_equal(unname(at(setNames(rep("sea life", 11), 2:12))), c(rep("same", 10), "more"))
  expect_equal(unname(at(NULL)), rep("more", 11))                                    # divided by people alone, all would seem to increase
})
test_that("newcomers do not make the other species look rarer", {
  # 100 people a year. 50 of them see each of species 2 to 5 every year. This season 60 also see each of species 6 to 9, never seen before.
  s <- do.call(rbind, lapply(0:4, function(k) { d <- sprintf("%d-10-10", 2026 - k)
    do.call(rbind, c(lapply(2:5, function(i) crowd(k * 1e4 + (i * 13 + seq_len(50)) %% 100, i, d)), if (!k) lapply(6:9, function(i) crowd((i * 13 + seq_len(60)) %% 100, i, d)))) }))
  d <- find_changes(seen_by_site(s, W, peers = setNames(rep("sea life", 8), 2:9), new = 6:9), "monterey_bay"); d <- d[order(d$taxon_id), ]
  expect_equal(d$expected[1:4], rep(50, 4))
  expect_equal(d$change, rep(c("same", "more"), each = 4))
})
test_that("a group of species is added up at each site", {
  g <- group_by_site(seen_by_site(rbind(season(30, 10), season(5, 20, area = "san_diego")), W), 2); m <- g[g$site == "monterey_bay", ]; d <- g[g$site == "san_diego", ]
  expect_equal(c(m$now, m$expected, m$lo, m$hi), c(30, 10, 10, 10)); expect_equal(c(d$now, d$expected), c(5, 20)); expect_equal(g$now[g$site == "humboldt"], 0)
})

test_that("the usual number of changes comes from the earlier years alone", {
  # Species 2 jumps this season: that says nothing about the earlier years. Species 3 jumped in 2024: that is one change in a normal year.
  s <- rbind(season(60, 10), crowd(2e4 + 1:60, 3, "2024-10-10"), crowd(1e4 + 1:10, 3, "2025-10-10"), crowd(3e4 + 1:10, 3, "2023-10-10"), crowd(4e4 + 1:10, 3, "2022-10-10"))
  u <- usual_changes(seen_by_site(s, W), "monterey_bay"); expect_equal(unname(u["more", ]), c(0, 1, 0, 0)); expect_equal(sum(u["less", ]), 0)
  expect_equal(sum(usual_changes(seen_by_site(s, W), "monterey_bay", ids = 2)), 0)
})

test_that("the species of one kind of life are added up", {
  # Species 2 goes from 10 to 30 people and species 3 from 40 to 30: together 60 instead of 50. Species 1 has no kind.
  s <- rbind(season(30, 10), do.call(rbind, lapply(0:4, function(k) crowd(k * 1e4 + 1:(if (k) 40 else 30), 3, sprintf("%d-10-10", 2026 - k)))))
  b <- seen_by_site(s, W); d <- find_changes(b, "monterey_bay", of = c("2" = "slugs", "3" = "slugs")); expect_equal(nrow(d), 1); expect_equal(d$life, "slugs")
  expect_equal(c(d$people, d$expected, d$ratio, d$top, d$low), c(60, 50, 1.2, 50, 50)); expect_equal(unlist(d[paste0("y", 1:4)], use.names = FALSE), rep(50, 4)); expect_equal(d$change, "same")
  e <- find_changes(b, "monterey_bay"); f <- find_changes(b, "monterey_bay", of = c("1" = "1", "2" = "2", "3" = "3"))      # one species in each kind changes nothing
  expect_equal(f$life, as.character(e$taxon_id)); expect_equal(f[-1], e[-1]); expect_equal(e$change, c("same", "more", "same"))
})
test_that("the years of a kind come out in the right order, and the rule for ordinary years works on kinds too", {
  s <- do.call(rbind, lapply(0:4, function(k) { d <- sprintf("%d-10-10", 2026 - k); rbind(crowd(k * 1e4 + 1:100, 1, d), crowd(k * 1e4 + 1:c(20, 21, 60, 23, 24)[k + 1], 2, d)) }))
  b <- seen_by_site(s, W); of <- c("1" = "all", "2" = "kelps"); d <- find_changes(b, "monterey_bay", of); expect_equal(unlist(d[d$life == "kelps", paste0("y", 1:4)], use.names = FALSE), c(21, 60, 23, 24))
  u <- usual_changes(b, "monterey_bay", of = of); expect_equal(unname(u["more", ]), c(0, 1, 0, 0)); expect_equal(sum(usual_changes(b, "monterey_bay", ids = "all", of = of)), 0)
})
test_that("a record without a species name counts for a kind only when it can be no other", {
  sp <- data.frame(ancestors = c("1,50,60,61", "1,50,60,62", "1,50,70,71", "1,50,80,81", "1,90,91,92"), life = c("loons", "loons", "gulls", NA, "kelps"))
  expect_equal(life_of_wider(c(60, 61, 70, 50, 1, 80, 91), rep("1", 7), sp), c("loons", "loons", "gulls", NA, NA, NA, "kelps"))
  expect_equal(life_of_wider(c(999, 998), c(paste0("1,", LIFE$salps, ",999"), "1,998"), sp), c("salps", NA))      # no species of it seen yet: by its own place in the tree
})
test_that("the box at the top gets the largest rise and the largest fall, only from what stands out", {
  d <- data.frame(life = letters[1:6], change = c("more", "same", "more", "less", "less", "same"), times = c(1.6, 9, 5, .4, .1, .01)); b <- biggest(d)
  expect_equal(c(b$up$life, b$down$life), c("c", "e")); b <- biggest(d[d$change != "less", ]); expect_equal(b$up$life, "c"); expect_equal(nrow(b$down), 0)
  b <- biggest(d[d$change == "same", ]); expect_equal(c(nrow(b$up), nrow(b$down)), c(0, 0)); expect_equal(vapply(biggest(d[0, ]), nrow, 1L), c(up = 0L, down = 0L))
})
test_that("every species goes to the first kind that fits, and kinds stay inside one animal group", {
  loon <- "48460,1,2,3,67562,4000"; dolphin <- "2,40151,152871,1317261,41479,41482"; whale <- "2,40151,152871,41546,41547"; halibut <- "2,47178,1303727,1303751,5"; yellowtail <- "2,47178,1303727,6"; hagfish <- paste0("2,", GROUPS$fishes[4], ",7")
  expect_equal(life_of(c(loon, dolphin, whale, halibut, yellowtail, hagfish, "1,2,99")), c("loons", "dolphins", "whales", "flatfish", "jacks", "fishes", NA))
  expect_equal(group_of(c(loon, dolphin, halibut, "1,2,99")), c("birds", "mammals", "fishes", "other"))
})

test_that("nothing is compared while a month is missing, this season or in an earlier year", {
  k <- expand.grid(CFG$areas$key, c("10", "11", "12"), 2022:2026); done <- paste0(k[[1]], " ", k[[3]], "-", k[[2]])
  expect_true(months_in(W, done)); expect_false(months_in(W, done[-1])); expect_false(months_in(W, done[-150])); expect_false(months_in(c(as.Date("2026-07-01"), W[2]), done)); expect_false(months_in(W, NULL))
})

test_that("sightings are added up by animal group and range", {
  k <- data.frame(taxon_id = 1:2, group = c("birds", "fishes"), range = c("both", "southern"))
  g <- range_by_group(seen_by_site(season(30, 10), W), k, "southern", "monterey_bay")
  expect_equal(unlist(g[g$group == "fishes", c("now", "expected", "lo", "hi")], use.names = FALSE), c(30, 10, 10, 10)); expect_equal(sum(g$now[g$group != "fishes"]), 0)
  g <- range_by_group(seen_by_site(season(30, 10), W), k, c("both", "southern"), "monterey_bay", list(together = c("birds", "fishes"))); e <- range_by_group(seen_by_site(season(30, 10), W), k, c("both", "southern"), "monterey_bay")
  expect_equal(g$group, "together"); expect_equal(unlist(g[-1]), colSums(e[-1]))
})
test_that("a period is cut into calendar months", {
  w <- month_windows(as.Date(c("2026-07-01", "2027-01-05"))); expect_length(w, 7)
  expect_equal(w[[3]], as.Date(c("2026-09-01", "2026-09-30"))); expect_equal(w[[7]], as.Date(c("2027-01-01", "2027-01-05"))); expect_equal(month_windows(W + c(4, 0))[[1]][1], as.Date("2026-10-05"))
})

# Kind a: 100 living sightings in every year, and 30 dead now against 10 in each earlier year. Kind b: living and dead both double.
on <- function(k) sprintf("%d-10-10", 2026 - k)
alive <- do.call(rbind, lapply(0:4, function(k) rbind(crowd(k * 1e4 + 1:100, 1, on(k)), crowd(k * 1e4 + seq_len(if (k) 50 else 100), 2, on(k)))))
found <- function(n, sp, k) data.frame(user = paste0("u", k, "_", seq_len(n)), date = as.Date(on(k)), region = "monterey_bay", species = sp, sci = sp, life = tolower(sp))
dead <- do.call(rbind, lapply(0:4, function(k) rbind(found(if (k) 10 else 30, "A", k), found(if (k) 10 else 20, "B", k))))
against <- function(d, s = alive) dead_and_living(seen_by_site(s, W), d, c("1" = "a", "2" = "b"), W)
test_that("dead animals are compared with living ones of the same kind", {
  d <- dead_changes(against(dead)); a <- d[d$life == "a", ]; b <- d[d$life == "b", ]
  expect_equal(c(a$people, a$expected, a$ratio, a$alive), c(30, 10, 3, 100)); expect_equal(a$change, "more"); expect_equal(unlist(a[paste0("y", 1:4)], use.names = FALSE), rep(10, 4))
  expect_equal(c(ratio = a$ratio, lo = a$lo, hi = a$hi), rate_ratio(30, 100, 40, 400), tolerance = 1e-6)
  expect_equal(c(b$people, b$expected, b$ratio), c(20, 20, 1)); expect_equal(b$change, "same")          # more animals, but not more deaths for each
  expect_equal(unname(usual_dead_changes(against(dead))), matrix(0, 2, 4))
  again <- dead[dead$date == as.Date(on(0)), ]; again$date <- again$date + 5; expect_equal(dead_changes(against(rbind(dead, again)))$people, d$people)      # the same people once more
  gone <- dead_changes(against(dead[!(dead$life == "a" & dead$date == as.Date(on(0))), ])); expect_equal(gone$change[gone$life == "a"], "less")
})
test_that("a rise that depends on a few people does not stand out", {
  busy <- dead$life == "a" & dead$user %in% paste0("u0_", 1:20); d <- dead_changes(against(dead), against(dead[!busy, ])); expect_equal(d$ratio[d$life == "a"], 3); expect_equal(d$without[d$life == "a"], 1); expect_equal(d$change, c("same", "same"))
  expect_equal(dead_changes(against(dead), against(dead))$change, c("more", "same")); expect_equal(unname(usual_dead_changes(against(dead), against(dead[!busy, ]))), matrix(0, 2, 4))
})
test_that("dead animals are not compared with a handful of living ones", {
  few <- alive[alive$sp == 2 | alive$user %% 1e4 <= 2, ]; expect_equal(dead_changes(against(dead, few))$life, "b"); expect_equal(nrow(dead_changes(against(dead, alive[alive$date < as.Date("2026-01-01"), ]))), 0)
})
test_that("dead and living are compared site by site", {
  # In San Diego one in two is found dead, in Humboldt one in ten, every year. Now three times as many people look in San Diego.
  yr <- function(k, area, n, m) list(s = crowd(k * 1e4 + (if (area == "humboldt") 5000 else 0) + seq_len(n), 1, on(k), area), d = transform(found(m, "A", k), region = area, user = paste0(area, user)))
  z <- unlist(lapply(0:4, function(k) list(yr(k, "humboldt", 100, 10), yr(k, "san_diego", if (k) 100 else 300, if (k) 50 else 150))), recursive = FALSE)
  d <- dead_changes(against(do.call(rbind, lapply(z, `[[`, "d")), do.call(rbind, lapply(z, `[[`, "s")))); expect_equal(d$ratio, 1); expect_equal(d$expected, 160); expect_equal(d$change, "same")
})
