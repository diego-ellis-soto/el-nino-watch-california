root <- normalizePath(file.path(testthat::test_path(), "..", ".."))
for (f in c("config", "inat", "sst", "signals", "refresh", "ranges", "nav")) source(file.path(root, "R", paste0(f, ".R")))

W <- as.Date(c("2026-10-01", "2026-12-20"))
# n records of one species, by `users` people, spread over the window `years_ago`
make_dead <- function(n, users = n, sci = "Uria aalge", years_ago = 0, region = "north", group = "birds", same_day = FALSE) {
  if (n == 0) return(NULL)
  w <- shift_years(W, years_ago)
  data.frame(id = seq_len(n), user = paste0("u", rep_len(seq_len(users), n)),
             date = if (same_day) w[1] + 5 else w[1] + (seq_len(n) - 1) %% 80,
             region = region, sci = sci, rank = "species", common = "x", taxon_id = 1L, group = group,
             stringsAsFactors = FALSE)
}
# Flat effort: `now` people a week this season, `past` a week before that
make_effort <- function(now = 1000, past = 1000, region = "north") {
  wk <- seq(as.Date("2021-12-27"), as.Date("2026-12-21"), by = 7)
  data.frame(region = region, date = wk, days = 7L, n = ifelse(wk >= as.Date("2026-09-28"), now, past))
}
baseline <- function(per_year, ...) do.call(rbind, lapply(1:4, function(k) make_dead(per_year, years_ago = k, ...)))
