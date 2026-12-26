test_that("a genuine spike is flagged and its ratio is right", {
  s <- find_spikes(as_reports(rbind(make_dead(60), baseline(6))), make_effort(), W)
  expect_true(s$flag); expect_equal(s$ratio, 10, tolerance = 0.03); expect_equal(s$expected, 6, tolerance = 0.03)
})
test_that("more people looking is not a spike", {
  s <- find_spikes(as_reports(rbind(make_dead(60), baseline(6))), make_effort(now = 10000), W)
  expect_false(s$flag); expect_equal(s$ratio, 1, tolerance = 0.03)
})
test_that("one person's beach survey counts as one report", {
  r <- as_reports(make_dead(149, users = 1, same_day = TRUE))
  expect_equal(nrow(r), 1); expect_false(find_spikes(r, make_effort(), W)$flag)
})
test_that("many days by too few observers is not flagged", {
  expect_false(find_spikes(as_reports(make_dead(60, users = 2)), make_effort(), W)$flag)
})
test_that("a rate already reached in one earlier year is not flagged", {
  old <- rbind(make_dead(70, years_ago = 2), make_dead(1, years_ago = 1))
  s <- find_spikes(as_reports(rbind(make_dead(60), old)), make_effort(), W)
  expect_gt(s$lo, 1); expect_false(s$flag)
})
test_that("species never found dead before can be flagged, with no made-up ratio", {
  s <- find_spikes(as_reports(make_dead(19)), make_effort(), W)
  expect_true(s$flag); expect_true(is.na(s$ratio)); expect_gt(s$lo, 1)
})
test_that("random noise is rarely flagged", {
  set.seed(1)
  hits <- replicate(300, {
    x <- rbind(make_dead(rpois(1, 12)), do.call(rbind, lapply(1:4, function(k) make_dead(rpois(1, 12), years_ago = k))))
    s <- find_spikes(as_reports(x), make_effort(), W); isTRUE(any(s$flag))
  })
  expect_lt(mean(hits), 0.02)
})
test_that("effort is shared out over part weeks", {
  e <- data.frame(region = "north", date = as.Date("2026-12-14"), days = 7L, n = 70)
  expect_equal(effort_in(e, as.Date(c("2026-12-14", "2026-12-20"))), 70)
  expect_equal(effort_in(e, as.Date(c("2026-12-19", "2026-12-31"))), 20)
  expect_equal(effort_in(e, as.Date(c("2026-12-21", "2026-12-31"))), 0)
  # The current week is only partly over: all its people so far count
  now <- data.frame(region = "north", date = as.Date("2026-12-21"), days = 4L, n = 40)
  expect_equal(effort_in(now, as.Date(c("2026-10-01", "2026-12-24"))), 40)
})
test_that("the group table shows raw counts next to the rate per person", {
  r <- as_reports(rbind(make_dead(30, group = "fishes"), make_dead(10, group = "fishes", years_ago = 1), make_dead(30, group = "fishes", years_ago = 2)))
  g <- group_rates(r, make_effort(now = 1500), W); g <- g[g$group == "fishes", ]
  expect_equal(c(g$reports, g$min0, g$max0), c(30, 0, 30))
  expect_equal(g$ratio, 30 / 1500 / (40 / 4000), tolerance = 0.03)
})
test_that("no ratio is given for a group with almost no reports", {
  g <- group_rates(as_reports(rbind(make_dead(1, group = "turtles"), make_dead(1, group = "turtles", years_ago = 2))), make_effort(), W)
  g <- g[g$group == "turtles", ]; expect_equal(g$reports, 1); expect_true(all(is.na(c(g$ratio, g$lo, g$hi))))
})
test_that("the weekly chart always ends on the last day", {
  d <- weekly_rate(as_reports(make_dead(60)), make_effort(), "birds", as.Date("2026-07-01"), as.Date("2026-12-19"), "north")
  expect_equal(max(d$date), as.Date("2026-12-19")); expect_true(all(diff(d$date) == 7)); expect_gte(min(d$date), as.Date("2026-07-01"))
})
test_that("people are asked for only where needed, and the current week is marked as partial", {
  real <- inat_get; asked <- character()
  assign("inat_get", function(path, query, ...) { asked <<- c(asked, query$d1); list(total_results = 5L) }, envir = globalenv())
  on.exit(assign("inat_get", real, envir = globalenv()))
  weeks <- seq(as.Date("2026-09-28"), as.Date("2026-12-21"), by = 7)
  old <- expand.grid(region = CFG$regions$key, date = weeks[1:10], stringsAsFactors = FALSE); old$days <- 7L; old$n <- 99L
  p <- fetch_people(weeks, old, today = as.Date("2026-12-24"))
  expect_equal(nrow(p), 39); expect_equal(anyDuplicated(p[c("region", "date")]), 0)
  expect_equal(min(asked), "2026-11-16"); expect_true(all(p$n[p$date < as.Date("2026-11-16")] == 99))
  expect_equal(unique(p$days[p$date == as.Date("2026-12-21")]), 4L)
})
test_that("windows that cross New Year shift correctly", {
  expect_equal(shift_years(as.Date(c("2026-10-01", "2027-02-10")), 1), as.Date(c("2025-10-01", "2026-02-10")))
})
test_that("subspecies count towards their species and genera do not", {
  expect_equal(species_name(c("Pelecanus occidentalis californicus", "Uria", "Uria aalge"), c("subspecies", "genus", "species")),
               c("Pelecanus occidentalis", NA, "Uria aalge"))
})
