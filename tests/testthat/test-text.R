source(file.path(root, "R", "i18n.R")); source(file.path(root, "R", "charts.R"))
test_that("every text key used in the app exists in both languages", {
  code <- unlist(lapply(c(file.path(root, "app.R"), list.files(file.path(root, "R"), "R$", full.names = TRUE)), readLines, warn = FALSE, encoding = "UTF-8")); code <- code[!grepl("^ *#", code)]
  used <- unique(gsub('^L[(]"|"$', "", unlist(regmatches(code, gregexpr('L[(]"[a-z0-9_]+"', code)))))
  used <- setdiff(used, c("g_", "s_", "l_", "ch_"))        # prefixes completed at run time
  places <- c("coast", CFG$regions$key, CFG$areas$key)
  built <- c(paste0("g_", c("all", "other", names(GROUPS))), paste0("l_", names(LIFE)), paste0("ch_", c("more", "less", "same")), paste0("dl_", c("more", "less", "same")), paste0("t_", c("rise", "drop", "no_rise", "no_drop")), paste0("s_", c("new_ca", "new_region", "surge", "rare", "north")), places, paste0("h_", places),
             paste0("key_", c("temp", "heat", "chl", "bloom")), paste0("cat", 0:5), paste0("p_", PERIODS), paste0("lg_", c("cluster", "spike", "dead", "unusual", "beach", "pier", "mpa")), paste0("b_", c("natgeo", "ocean", "satellite", "light")))
  expect_equal(setdiff(c(used, built), names(TXT)), character())
  expect_true(all(lengths(TXT) == 2)); expect_true(all(nzchar(unlist(TXT))))
  expect_equal(names(TXT)[duplicated(names(TXT))], character())
})
test_that("both languages take the same number of values", {
  n <- function(i) vapply(TXT, function(s) lengths(regmatches(s[i], gregexpr("%s", s[i]))), 1L)
  expect_equal(n(1), n(2))
})
test_that("species names fall back sensibly in each language", {
  expect_equal(display_name(c("Common Murre", NA), c("Uria aalge", "Ascidia ceratodes")), c("Common Murre", "Ascidia ceratodes"))
  expect_equal(display_name(c("Common Murre", "Gumboot Chiton", NA), c("Uria aalge", "Cryptochiton stelleri", "X y"),
                            c("arao común", "Gumboot Chiton", NA)), c("Arao común", "Cryptochiton stelleri", "X y"))
})
test_that("month labels thin out to fit the width", {
  n <- function(to, width) length(date_ticks("2026-07-01", to, "en", width)$tickvals)
  expect_equal(n("2026-12-24", 1000), 6); expect_equal(n("2026-12-24", 290), 3)
  expect_lte(n("2027-11-30", 1000), 9);   expect_lte(n("2027-11-30", 290), 4); expect_equal(n("2026-07-20", 290), 1)
})
test_that("Methods has the same sections in both languages, each with its own title for the contents list", {
  h <- lapply(c("en", "es"), function(l) { x <- readLines(file.path(root, "www", paste0("methods_", l, ".md")), encoding = "UTF-8", warn = FALSE); list(titles = grep("^## ", x, value = TRUE), all = grep("^#+ ", x, value = TRUE)) })
  expect_equal(length(h[[1]]$titles), length(h[[2]]$titles)); expect_equal(sub(" .*", "", h[[1]]$all), sub(" .*", "", h[[2]]$all)); for (x in h) expect_false(anyDuplicated(x$titles) > 0)
})
