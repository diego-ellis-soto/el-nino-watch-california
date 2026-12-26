# The download of living-species sightings, with a stand-in for iNaturalist
test_that("sightings come in a few months at a time, then only what changed", {
  dir <- tempfile("seen"); dir.create(dir); on.exit(unlink(dir, recursive = TRUE), add = TRUE); real <- mget(c("fetch_seen", "fetch_spanish_names"), envir = globalenv()); on.exit(list2env(real, globalenv()), add = TRUE)
  saveRDS(list(dead = data.frame(id = 20251001), before = data.frame(region = "north", taxon_id = 1:3, sci = c("A a", "B b", "C c"), common = "x", n = 1, ancestors = "1,2")), file.path(dir, "history_inat.rds"))
  saveRDS(list(names_es = data.frame(taxon_id = 1:3, common_es = "x")), file.path(dir, "live_inat.rds"))
  asked <- character(); changed <- NULL; limit <- Inf
  assign("fetch_seen", function(area, d1, d2, since = NULL, cfg = CFG) {
    if (!is.null(since)) return(if (area == "humboldt") changed)
    if (length(asked) >= limit) stop("iNaturalist request failed: observations (429)")
    asked <<- c(asked, format(d1, "%Y-%m")); id <- as.numeric(format(d1, "%Y%m00")) + match(area, cfg$areas$key)
    data.frame(id = id, user = 1L, sp = 1L, date = d1 + 1, area = factor(area, cfg$areas$key)) }, envir = globalenv())
  assign("fetch_spanish_names", function(ids, cfg = CFG) stop("no names are missing"), envir = globalenv())
  day <- as.Date("2026-12-20"); span <- c(CFG$event_start, day); run <- function(...) suppressMessages(refresh_seen(dir, today = day, ...)); get <- function(f) readRDS(file.path(dir, f))

  # Spanish names left from an earlier file must not be taken for the list of species
  saveRDS(list(names_es = data.frame(taxon_id = 1L, common_es = "x")), file.path(dir, "live_seen.rds"))
  run(months = 3); done <- c(get("history_seen.rds")$done, get("live_seen.rds")$done)
  expect_equal(unique(asked), c("2026-12", "2025-12", "2024-12"))                             # the latest month first, in every year
  expect_false(months_in(c(as.Date("2026-12-01"), day), done)); run(months = 2)
  done <- c(get("history_seen.rds")$done, get("live_seen.rds")$done); expect_true(months_in(c(as.Date("2026-12-01"), day), done)); expect_false(months_in(span, done))

  limit <- length(asked) + 4; expect_message(refresh_seen(dir, today = day, months = 1), "6 downloads left for the next run")      # refused: keeps the four it got
  expect_equal(length(get("live_seen.rds")$done) + length(get("history_seen.rds")$done), 54); expect_error(run(months = Inf), "429"); limit <- Inf
  run(months = Inf); h <- get("history_seen.rds"); l <- get("live_seen.rds"); expect_true(months_in(span, c(h$done, l$done)))
  expect_equal(length(asked), 300); expect_false(anyDuplicated(paste(h$done)) > 0)            # 6 months, 5 years, 10 sites, each once
  expect_equal(nrow(h$seen), 240 - 1); expect_equal(nrow(l$seen), 60)                         # the record of a dead animal is not among them

  expect_true(all(l$names$named))
  changed <- data.frame(id = 20261201, user = 1L, sp = 2L, date = day, area = factor("humboldt", CFG$areas$key)); run()
  l <- get("live_seen.rds"); expect_equal(length(asked), 300); expect_equal(nrow(l$seen), 60); expect_equal(l$seen$sp[l$seen$id == 20261201], 2L); expect_setequal(l$names$taxon_id, 1:2)
})
test_that("the next month is downloaded a week ahead", {
  m <- unique(months_missing(c(CFG$event_start, as.Date("2026-12-27") + 7), character())$month); expect_equal(m[1:5], c("2027-01", "2026-01", "2025-01", "2024-01", "2023-01")); expect_length(m, 35)
})
test_that("the list of project members is read page by page", {
  dir <- tempfile("members"); dir.create(dir); real <- get("inat_get", envir = globalenv()); on.exit({ unlink(dir, recursive = TRUE); assign("inat_get", real, envir = globalenv()) }); asked <- integer()
  who <- function(i) list(user = list(id = i, login = paste0("p", i)))
  assign("inat_get", function(path, query, cfg = CFG, ...) { asked <<- c(asked, query$page); list(total_results = 3, results = if (query$page == 1) list(who(1), who(2)) else list(who(3))) }, envir = globalenv())
  refresh_members(dir); m <- readRDS(file.path(dir, "members.rds")); expect_equal(m$id, 1:3); expect_equal(m$login, c("p1", "p2", "p3")); expect_equal(asked, 1:2)
  assign("inat_get", function(...) list(total_results = 0, results = list()), envir = globalenv()); expect_error(refresh_members(dir), "no members"); expect_equal(nrow(readRDS(file.path(dir, "members.rds"))), 3)      # the old list stays
})
test_that("records without a species name are marked as such, and files that lack them start again", {
  dir <- tempfile("ranks"); dir.create(dir); real <- mget(c("fetch_seen", "fetch_spanish_names", "inat_get"), envir = globalenv()); on.exit({ unlink(dir, recursive = TRUE); list2env(real, globalenv()) }); hf <- file.path(dir, "history_seen.rds")
  saveRDS(list(dead = data.frame(id = 1), before = data.frame(region = "north", taxon_id = 1L, sci = "A a", common = "x", n = 1, ancestors = "1,2")), file.path(dir, "history_inat.rds")); saveRDS(list(names_es = data.frame(taxon_id = 1L, common_es = "x")), file.path(dir, "live_inat.rds"))
  assign("fetch_seen", function(area, d1, d2, since = NULL, cfg = CFG) data.frame(id = 1000 * (as.numeric(format(d1, "%Y%m")) * 100 + match(area, cfg$areas$key)) + 1:6, user = 1:6, sp = rep(c(1L, 900L), 3), date = d1 + 1, area = factor(area, cfg$areas$key)), envir = globalenv())
  assign("inat_get", function(path, ...) { stopifnot(path == "taxa/900"); list(results = list(list(id = 900, name = "Thaliacea", preferred_common_name = "Salps", ancestor_ids = list(1, 900), rank_level = 50))) }, envir = globalenv())
  assign("fetch_spanish_names", function(ids, cfg = CFG) stop("only species need a Spanish name"), envir = globalenv())
  run <- function() suppressMessages(refresh_seen(dir, today = as.Date("2026-12-20"), months = 2)); run(); l <- readRDS(file.path(dir, "live_seen.rds")); h <- readRDS(hf)
  expect_equal(l$names$named[match(c(1, 900), l$names$taxon_id)], c(TRUE, FALSE)); expect_equal(c(h$ranks, l$ranks), c("all", "all")); expect_length(h$done, 10)
  run(); expect_length(readRDS(hf)$done, 30); h$ranks <- NULL; saveRDS(h, hf); run(); h <- readRDS(hf); expect_length(h$done, 20); expect_equal(nrow(h$seen), 120)
})
test_that("old data are noticed even when an upload gave the files a new date", {
  f <- tempfile(c("a", "b", "missing")); on.exit(unlink(f)); file.create(f[1:2]); expect_lt(data_age(f), .1)
  expect_equal(data_age(f, Sys.time() - 3600 * c(1, 30)), 30, tolerance = .01); Sys.setFileTime(f[2], Sys.time() - 3600 * 50); expect_equal(data_age(f, Sys.time() - 3600 * 30), 50, tolerance = .01)
})
