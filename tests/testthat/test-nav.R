# Links from a summary to its evidence
code <- paste(unlist(lapply(c("app.R", "R/server_details.R", "R/server_ocean.R"), function(f) readLines(file.path(root, f), warn = FALSE, encoding = "UTF-8"))), collapse = "\n")
test_that("every link leads to a tab and a part of the page that exist", {
  for (r in names(ROUTES)) { expect_true(ROUTES[[r]]$tab %in% TABS, label = r); expect_true(grepl(paste0('id = "', ROUTES[[r]]$at, '"'), code, fixed = TRUE), label = paste(r, "leads to", ROUTES[[r]]$at)) }
  used <- unique(unlist(regmatches(code, gregexpr('(?<=go_link[(]"|tile[(]")[a-z]+(?=")', code, perl = TRUE)))); expect_gt(length(used), 12)
  expect_equal(setdiff(used, c(names(ROUTES), "map", "records")), character())
})
test_that("a link changes only the filters that are in the way", {
  expect_length(route("deaths", now = list(sp_show = "often"))$set, 0)
  expect_equal(route("often", now = list(sp_show = "all"))$set, list(sp_show = "often")); expect_length(route("often", now = list(sp_show = "often"))$set, 0)
  now <- list(rg_show = "south", rg_conf = TRUE, rg_one = "all"); r <- route("arrivals", now = now); expect_equal(r$set, list(rg_show = "new")); expect_equal(c(r$tab, r$at), c("range", "p_unusual"))
  expect_equal(route("arrivals", now = list(rg_show = "new", rg_conf = FALSE, rg_one = "47"))$set, list(rg_conf = TRUE, rg_one = "all"))
})
test_that("a named species or kind arrives as its own page, and a repeated click asks for nothing new", {
  expect_equal(route("dead", 5019L, list(one_dead = "4")), list(tab = "dead", at = "p_one", set = list(one_dead = "5019"))); expect_length(route("dead", "5019", list(one_dead = "5019"))$set, 0)
  expect_equal(route("sighting", 77, list(rg_show = "south", rg_one = "all"), fits = "rg_show")$set, list(rg_one = "77")); expect_equal(route("sighting", 77, list(rg_show = "south", rg_one = "all"))$set, list(rg_show = "all", rg_one = "77"))
  expect_equal(route("kind", "l_loons", list())$set, list(one_kind = "l_loons"))
})
test_that("unknown links and addresses do no harm", {
  expect_null(route("elsewhere")); expect_null(route(NULL)); expect_null(route(c("water", "heat"))); expect_null(route(5))
  expect_equal(asked_for("?place=monterey_bay&period=30&tab=dead"), list(place = "monterey_bay", period = "30", tab = "dead"))
  expect_equal(asked_for("?place=galapagos&period=<script>&tab=x"), list(place = "all", period = "start", tab = "now")); expect_equal(asked_for(NULL)$tab, "now")
})

test_that("a browser that saved an earlier version fetches the style and script files again once they have changed", {
  dir <- tempfile("www"); dir.create(dir); on.exit(unlink(dir, recursive = TRUE)); f <- file.path(dir, "map.js"); writeLines("old", f); was <- own_file("map.js", dir)
  expect_match(was, "^map[.]js[?]v=[0-9a-f]{8}$"); expect_identical(own_file("map.js", dir), was); writeLines("new", f); expect_false(own_file("map.js", dir) == was)
  code <- readLines(file.path(root, "app.R"), encoding = "UTF-8"); own <- list.files(file.path(root, "www"), "[.](css|js)$"); expect_gte(length(own), 3)
  for (x in own) { expect_true(any(grepl(sprintf('own_file("%s")', x), code, fixed = TRUE)), label = paste(x, "is asked for by its checksum")); expect_false(any(grepl(sprintf('= "%s"', x), code, fixed = TRUE)), label = paste(x, "is asked for without it")) }
})
