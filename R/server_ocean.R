# server_ocean.R - part of server() in app.R: the tab Ocean, its summaries on the first page, and the environmental context of a record.

ocean_key <- reactive(region() %||% "coast")
here_name <- function() L(ocean_key())
# "Data to 29 Dec 2026", and a warning when the last update failed: then the last good data stay on the page
source_note <- function(what, to, url, ...) { s <- DATA()$status[[what]]
  p(class = "sub small", ..., L("data_to", fmt_date(to, lang, TRUE)), if (!is.null(s) && !s$ok) tags$b(L("src_failed", format(s$tried, "%Y-%m-%d %H:%M", tz = TZ))), tags$a(href = url, target = "_blank", rel = "noopener", L("src_link"))) }
missing_data <- function(what) { s <- DATA()$status[[what]]; p(class = "empty", L("src_none"), if (!is.null(s)) L("src_tried", format(s$tried, "%Y-%m-%d %H:%M", tz = TZ))) }
has <- function(what) !is.null(DATA()[[what]])
pct <- function(x) paste0(num(100 * x), "%"); span_of <- function(a, b) if (format(a, "%m") == format(b, "%m")) paste0(as.POSIXlt(a)$mday, "\u2013", fmt_date(b, lang)) else paste0(fmt_date(a, lang), "\u2013", fmt_date(b, lang))

# ---- The summaries on the first page
heat_now <- reactive({ s <- DATA()$heat$share; if (is.null(s)) return(NULL); s <- s[s$region == ocean_key() & s$cells > 0, ]; s[which.max(as.numeric(s$date)), ] })
chl_place <- reactive({ d <- DATA()$chl$places; if (!is.null(d)) d[d$region == ocean_key(), ] })
chl_now <- reactive({ d <- chl_place(); d <- d[!is.na(d$change), ]; if (NROW(d)) d[which.max(as.numeric(d$to)), ] })
upwell_now <- reactive({ u <- DATA()$upwell; if (is.null(u)) return(NULL); lapply(u[c("cuti", "beuti")], function(m) tail(upwell_series(m, ocean_key(), max(as.Date(rownames(m))) - 1), 1)) })
rain_now <- reactive({ r <- DATA()$rain; if (!is.null(r)) { d <- rain_at(r, ocean_key()); tail(d[!is.na(d$diff), ], 1) } })
rain_share <- function(d) if (d$normal >= 5) pct(d$value / d$normal)      # in a dry month, a part of almost nothing says nothing
ocean_tiles <- function(tile) {
  none <- function(go, lab) tile(go, L(lab), "\u2013", L("t_nodata")); h <- heat_now(); k <- chl_now(); u <- upwell_now(); r <- rain_now()
  tagList(if (is.null(h)) none("heat", "t_heat") else tile("heat", L("t_heat"), pct(h$share), if (h$share > 0) L("t_heat_note", fmt_date(h$date, lang), num(h$typical)) else L("t_heat_zero", fmt_date(h$date, lang))),
    if (is.null(k)) (if (has("chl")) tile("chl", L("t_chl"), "\u2013", L("t_chl_cloud")) else none("chl", "t_chl")) else tile("chl", L("t_chl"), tagList(times_text(from_log(k$change)), span(class = "unit", L("t_usual"))), L("t_chl_note", span_of(k$from, k$to), pct(k$seen))),
    if (is.null(u)) none("upwell", "t_upwell") else tile("upwell", L("t_upwell"), tagList(plus0(u$beuti$now), span(class = "unit", "mmol/m/s")), L("t_upwell_note", plus0(u$beuti$mid), fmt_date(u$beuti$date, lang))),
    if (is.null(r)) none("rain", "t_rain") else if (is.null(rain_share(r))) tile("rain", L("t_rain"), tagList(num(r$value), span(class = "unit", "mm")), L("t_rain_dry", month_year(r$month, lang), num(r$normal)))
      else tile("rain", L("t_rain"), rain_share(r), L("t_rain_note", month_year(r$month, lang), num(r$value), num(r$normal))))
}
plus0 <- function(x, d = 1) sub("-", "\u2212", num(round(x, d) + 0, d), fixed = TRUE)      # no "-0.0"

# ---- Temperature
ssta <- reactive({ s <- DATA()$sst; s[s$product == "ssta" & s$region %in% (region() %||% c("coast", CFG$regions$key)), ] })
output$ssta <- renderPlotly(chart_ssta(ssta(), L, lang, wide("ssta"), mark = max(ssta()$date)))
output$ssta_text <- renderUI({ s <- ssta(); s <- s[s$region == ocean_key(), ]; x <- s[which.max(as.numeric(s$date)), ]; p(tags$b(L("oc_line", here_name(), fmt_date(x$date, lang, TRUE), signed(x$value)))) })
wide_ssta <- function(s) { days <- sort(unique(s$date), decreasing = TRUE); days <- days[seq(1, length(days), by = 7)]
  ks <- intersect(c("coast", CFG$regions$key, CFG$areas$key), s$region); out <- data.frame(fmt_date(days, lang, TRUE))
  for (k in ks) out[[k]] <- signed(s$value[s$region == k][match(days, s$date[s$region == k])]); setNames(out, c(L("c_date"), reg(ks))) }
output$ssta_tbl <- renderUI({ w <- wide_ssta(ssta()); plain_table(w, 2:ncol(w)) })

# ---- Month by month over decades: the water since 1985 and rain since 1950, drawn alike
month_end <- function(m) seq(m, by = "month", length.out = 2)[2] - 1
temp_months <- reactive({ D <- DATA(); a <- D$monthly[D$monthly$region == ocean_key(), ]; a <- a[order(a$date), ]; v <- D$monthly_sst[D$monthly_sst$region == ocean_key(), ]; v <- v$value[match(a$date, v$date)]; data.frame(month = a$date, value = v, normal = v - a$value, diff = a$value) })
rain_months <- reactive({ r <- DATA()$rain; validate(need(r, L("src_none"))); rain_at(r, ocean_key()) })
periods <- reactive(enso_periods(DATA()$rain$roni))
# The month menus open at the newest month and keep what the visitor picks
month_menu <- function(id, d) { now <- isolate(input[[id]]); updateSelectInput(session, id, choices = setNames(1:12, if (lang == "es") MONTHS_LONG_ES else month.name), selected = if (isTRUE(now %in% 1:12)) now else as.POSIXlt(max(d$month[!is.na(d$diff)]))$mon + 1) }
observe(month_menu("temp_month", temp_months())); observe(month_menu("rain_month", rain_months()))
# The newest month among the same months of all years
ranked <- function(d, up, down) { d <- d[!is.na(d$diff), ]; now <- tail(d, 1); old <- head(d$value[as.POSIXlt(d$month)$mon == as.POSIXlt(now$month)$mon], -1); above <- sum(old < now$value); below <- sum(old > now$value); k <- max(above, below)
  L(if (above >= below) up else down, if (k == length(old)) L("hs_all", k) else L("hs_some", k, length(old))) }
history_key <- function(d, look, form) { end <- scale_end(d$diff, look); round_look <- list(digits = if (end == round(end)) 0 else 1); mark <- function(col, text) span(tags$i(class = "strip", style = paste0("background:", col)), text)
  div(class = "history-key", if (!isTRUE(form == "calendar")) span(tags$i(class = "mean"), L("hs_mean")),
    if (isTRUE(form == "calendar") || is.null(look$up)) span(paste0("\u2264 ", from_normal(-end, round_look)), tags$i(class = "ramp", style = sprintf("background:linear-gradient(to right,%s)", paste(look$ramp, collapse = ","))), paste0("\u2265 ", from_normal(end, round_look), " ", look$unit)),
    if (nrow(periods())) tagList(mark(NINO_COL, "El Niño"), mark(NINA_COL, "La Niña"), tags$a(href = RAIN$index, target = "_blank", rel = "noopener", L("hs_index")))) }
# A row for each year, a column for each month
history_table <- function(d, look) { y <- as.integer(format(d$month, "%Y")); rows <- max(y):min(y); w <- matrix("", length(rows), 12); w[cbind(match(y, rows), as.POSIXlt(d$month)$mon + 1)] <- from_normal(d$diff, look); plain_table(setNames(data.frame(rows, w), c(L("c_year"), if (lang == "es") MONTHS_ES else month.abb)), 2:13) }
output$temp_text <- renderUI({ x <- tail(temp_months(), 1); tagList(p(tags$b(L("oc_line", here_name(), month_year(x$month, lang), signed(x$diff))), ranked(temp_months(), "hs_warmer", "hs_cooler")), source_note("sst", month_end(x$month), "https://coralreefwatch.noaa.gov/product/5km/index_5km_ssta.php")) })
output$temp_all <- renderPlotly(chart_history(temp_months(), periods(), L, lang, wide("temp_all"), LOOK$temp, req(input$temp_form), as.integer(input$temp_years)))
output$temp_key <- renderUI(history_key(temp_months(), LOOK$temp, input$temp_form))
output$temp_same <- renderPlotly(chart_same(temp_months(), periods(), as.integer(req(input$temp_month)), L, lang, wide("temp_same"), LOOK$temp))
output$temp_tbl <- renderUI(history_table(temp_months(), LOOK$temp))
output$rain_text <- renderUI({
  x <- rain_now(); if (is.null(x)) return(missing_data("rain")); k <- counties_of(ocean_key()); part <- rain_share(x); mm <- num(x$value); inches <- num(x$value / 25.4, 1); when <- month_year(x$month, lang)
  tagList(p(tags$b(if (is.null(part)) L("rn_line_dry", here_name(), when, mm, inches, num(x$normal)) else L("rn_line", here_name(), when, mm, inches, part, num(x$normal))), ranked(rain_months(), "hs_wetter", "hs_drier")),
    source_note("rain", month_end(x$month), RAIN$page, if (length(k) == nrow(COUNTIES)) L("rn_all") else L(if (length(k) > 1) "rn_some" else "rn_one", paste(county_name(COUNTIES$name[COUNTIES$id %in% k], lang), collapse = ", ")), L("rn_next"))) })
output$rain_all <- renderPlotly(chart_history(rain_months(), periods(), L, lang, wide("rain_all"), LOOK$rain, req(input$rain_form), as.integer(input$rain_years)))
output$rain_key <- renderUI({ req(has("rain")); history_key(rain_months(), LOOK$rain, input$rain_form) })
output$rain_same <- renderPlotly(chart_same(rain_months(), periods(), as.integer(req(input$rain_month)), L, lang, wide("rain_same"), LOOK$rain))
output$rain_tbl <- renderUI(history_table(rain_months(), LOOK$rain))

# ---- Marine heatwaves
cat_name <- function(k) vapply(k, function(i) L(paste0("cat", i)), "", USE.NAMES = FALSE)
output$heat_text <- renderUI({
  h <- heat_now(); if (is.null(h)) return(missing_data("heat"))
  tagList(p(tags$b(L("ht_line", here_name(), fmt_date(h$date, lang, TRUE), pct(h$share))), if (h$share > 0) L("ht_days", num(h$typical), num(h$longest)), if (h$share > 0) L("ht_strong", pct(h$c4 + h$c5)), L("ht_cells", num(h$cells), num(h$of))), source_note("heat", h$date, HEAT$page)) })
heat_share <- reactive({ s <- DATA()$heat$share; validate(need(s, L("src_none"))); s <- s[s$region == ocean_key() & s$cells > 0, ]; s[s$date > max(s$date) - 396, ] })
output$heat_share <- renderPlotly(chart_heat_share(heat_share(), L, lang, wide("heat_share")))
output$heat_share_tbl <- renderUI({ s <- heat_share(); s <- s[rev(seq(nrow(s), 1, by = -7)), ]; s <- s[rev(seq_len(nrow(s))), ]
  plain_table(setNames(data.frame(fmt_date(s$date, lang, TRUE), pct(s$share), lapply(paste0("c", 1:5), function(k) pct(s[[k]])), ifelse(is.na(s$typical), "\u2013", num(s$typical)), paste0(num(s$cells), "/", num(s$of))),
    c(L("c_date"), L("ht_all"), cat_name(1:5), L("c_typical"), L("c_cells"))), 2:9) })
# One place: a named spot, or the point of the last sighting or cluster looked at
observe({ s <- HEAT$spots; if (!is.null(region())) s <- s[s$area %in% sites(), ]; now <- isolate(input$heat_spot); updateSelectInput(session, "heat_spot", choices = setNames(s$name, s$name), selected = if (isTRUE(now %in% s$name)) now else if ("Monterey Bay" %in% s$name) "Monterey Bay" else s$name[1]) })
spot <- reactive({ D <- DATA(); validate(need(D$heat, L("src_none"))); s <- HEAT$spots[HEAT$spots$name == req(input$heat_spot), ]; req(nrow(s)); cell <- near_cell(s$lat, s$lon, D$px); h <- D$heat; n <- heat_normal_at(D$normal, cell$row, h$days); t <- h$sst[s$name, ] / 100
  list(name = s$name, cell = cell, line = data.frame(date = h$days, temp = t, mean = n$mean, high = n$high), events = heat_events(h$category[cell$row, ], h$days, t - n$mean)) })
output$heat_line <- renderPlotly({ s <- spot(); d <- s$line; from <- max(d$date) - 396; e <- s$events; chart_heat_line(d[d$date >= from, ], e[e$to >= from, ], L, lang, wide("heat_line")) })
output$heat_events <- renderUI({ s <- spot(); e <- s$events; e <- e[rev(seq_len(nrow(e))), ]; if (!nrow(e)) return(p(class = "empty", L("ht_none", s$name)))
  dash <- function(x, f) ifelse(is.na(x), "\u2013", f(x))
  tagList(p(class = "sub small", L("ht_spot", s$name, num(s$cell$lat, 2), num(abs(s$cell$lon), 2))),
    div(class = "scroll", plain_table(setNames(data.frame(paste0(fmt_date(e$from, lang, TRUE), ifelse(e$open, " *", "")), ifelse(e$ongoing, L("ht_ongoing"), fmt_date(e$to, lang, TRUE)), num(e$days), dash(e$peak, function(x) paste(signed(x), "°C")), dash(e$peak_day, function(x) fmt_date(x, lang)), dash(e$degree_days, function(x) num(x)), cat_name(e$category)),
      c(L("c_began"), L("c_ended"), L("c_days"), L("c_peak"), L("c_peak_day"), L("c_degree"), L("c_category"))), c(3, 4, 6))), if (any(e$open)) p(class = "sub small", L("ht_open", fmt_date(min(s$line$date), lang, TRUE)))) })
heat_past <- reactive({ h <- DATA()$heat; validate(need(h, L("src_none"))); d <- rbind(h$past, h$share); daily_events(d[d$region == ocean_key() & d$cells > 0, c("date", "share")], "share") })
output$heat_past <- renderPlotly(chart_events(transform(heat_past(), value = 100 * value), L, lang, wide("heat_past"), "%", 0))
output$heat_past_tbl <- renderUI(event_months(heat_past(), pct))

# ---- Chlorophyll, with temperature and heatwaves on the same time axis
output$chl_text <- renderUI({
  if (!has("chl")) return(missing_data("chl")); k <- chl_now(); d <- chl_place(); if (is.null(k)) return(p(class = "empty", L("t_chl_cloud")))
  tagList(p(tags$b(L("cp_line", here_name(), span_of(k$from, k$to), num(k$value, 2), num(k$usual, 2), times_text(from_log(k$change)))), if (!is.na(k$lo)) L(switch(level_of(k$change, k$lo, k$hi), low = "cp_low", high = "cp_high", "cp_mid"), times_text(from_log(k$lo)), times_text(from_log(k$hi))), L("cp_seen", pct(k$seen), num(k$cells), num(k$of))),
    if (any(is.na(d$change))) p(L("cp_gaps", sum(is.na(d$change)), nrow(d), pct(CHL$min_seen))), source_note("chl", k$to, "https://coastwatch.noaa.gov/cwn/products/noaa-viirs-chlorophyll-concentration.html")) })
chl_series <- reactive({ D <- DATA(); validate(need(D$chl, L("src_none"))); d <- chl_place(); h <- D$chl_history$past; h <- h[h$region == ocean_key(), ]; ago <- function(y) h$change[match(paste(y, d$k), paste(h$year, h$week))]; d$then <- ago(2015 + as.integer(format(d$from, "%Y")) - as.integer(format(CHL$first, "%Y"))); d })
output$chl <- renderPlotly({ d <- chl_series(); s <- DATA()$sst; s <- s[s$product == "ssta" & s$region == ocean_key() & s$date >= min(d$from), ]; h <- DATA()$heat$share; if (!is.null(h)) h <- h[h$region == ocean_key() & h$date >= min(d$from), ]; chart_chl(d, s, h, L, lang, wide("chl")) })
output$chl_tbl <- renderUI({ d <- chl_series(); d <- d[rev(seq_len(nrow(d))), ]; gap <- function(x, f) ifelse(is.na(x), "\u2013", f(x))
  plain_table(setNames(data.frame(vapply(seq_len(nrow(d)), function(i) span_of(d$from[i], d$to[i]), ""), gap(d$value, function(x) num(x, 2)), gap(d$usual, function(x) num(x, 2)), gap(d$change, function(x) times_text(from_log(x))), pct(d$seen), ifelse(is.na(d$sensor), "\u2013", c(npp = "Suomi NPP", n20 = "NOAA-20")[d$sensor])),
    c(L("c_week"), L("c_mgm3"), L("c_usual_mg"), L("c_ratio"), L("c_seen"), L("c_satellite"))), 2:5) })

# ---- Upwelling: water and nitrate, always apart
lat_text <- function(b) paste0(paste(unique(range(b)), collapse = "\u2013"), "\u00b0 N")      # the latitude bands of a place
lat_span <- function(a, b = a, digits = 0) { f <- function(x) num(abs(x), digits); side <- function(x) ifelse(x < 0, "\u00b0 S", "\u00b0 N"); one <- f(a) == f(b) & side(a) == side(b)
  ifelse(is.na(a), "", ifelse(one, paste0(f(b), side(b)), paste0(f(a), ifelse(side(a) == side(b), "", side(a)), "\u2013", f(b), side(b)))) }      # from one latitude to another, for many species at once
upwell_line <- function(what) reactive({ u <- DATA()$upwell; validate(need(u, L("src_none"))); m <- u[[what]]; upwell_series(m, ocean_key(), max(as.Date(rownames(m))) - 396) })
cuti <- upwell_line("cuti"); beuti <- upwell_line("beuti")
output$upwell_text <- renderUI({
  u <- upwell_now(); if (is.null(u)) return(missing_data("upwell")); w <- u$cuti; n <- u$beuti; b <- bands_of(ocean_key())
  rank <- function(x) if (x$below > x$above) L("up_above", x$below, x$years) else L("up_below", x$above, x$years)
  tagList(p(tags$b(L("up_when", here_name(), fmt_date(w$date, lang, TRUE))), L("up_water", plus0(w$now, 2), plus0(w$mid, 2)), rank(w), L("up_nitrate", plus0(n$now, 1), plus0(n$mid, 1)), rank(n)),
    if (w$now >= w$mid && n$mid > .2 && n$now < .25 * n$mid) p(L("up_empty")),
    p(class = "sub", L("up_bands", lat_text(b)), if (local()) L("up_match")), source_note("upwell", w$date, UPWELL$page)) })
output$cuti <- renderPlotly(chart_upwell(cuti(), L, lang, wide("cuti"), 2)); output$beuti <- renderPlotly(chart_upwell(beuti(), L, lang, wide("beuti"), 1))
output$upwell_tbl <- renderUI({ a <- cuti(); b <- beuti(); i <- seq(nrow(a), 1, by = -14)
  plain_table(setNames(data.frame(fmt_date(a$date[i], lang, TRUE), plus0(a$now[i], 2), paste(plus0(a$mid[i], 2), " (", plus0(a$lo[i], 2), L("to"), plus0(a$hi[i], 2), ")"), plus0(b$now[i], 1), paste(plus0(b$mid[i], 1), " (", plus0(b$lo[i], 1), L("to"), plus0(b$hi[i], 1), ")")),
    c(L("c_to30"), L("c_cuti"), L("c_usual_range"), L("c_beuti"), L("c_usual_range"))), 2:5) })

# ---- This El Niño against earlier ones: here, and in the tropical Pacific
# A row for each month since January of the first year, a column for each event
event_months <- function(e, f) { e <- e[order(e$k), ]; e$m <- ceiling(e$k - 1e-9); if (!all(e$k == e$m)) e <- stats::aggregate(value ~ event + m, e, mean); w <- reshape(e[c("event", "m", "value")], idvar = "m", timevar = "event", direction = "wide"); w <- w[order(w$m), ]
  plain_table(setNames(data.frame(month_label(w$m, lang), lapply(w[-1], function(x) ifelse(is.na(x), "", f(x)))), c(L("c_month"), sub("value.", "", names(w)[-1]))), 2:ncol(w)) }
events <- reactive(event_table(DATA()$monthly, ocean_key()))
output$events <- renderPlotly(chart_events(events(), L, lang, wide("events")))
output$events_tbl <- renderUI(event_months(events(), signed))
nino <- reactive(DATA()$enso[DATA()$enso$date >= as.Date("2025-01-01"), ])
output$nino_text <- renderUI({ n <- tail(nino(), 1); p(tags$b(L("ni_line", fmt_date(n$date, lang, TRUE), signed(n$nino34)))) })
output$nino <- renderPlotly(chart_nino(nino(), L, lang, wide("nino")))
output$nino_tbl <- renderUI({ n <- nino()[rev(seq_len(nrow(nino()))), ]
  plain_table(setNames(data.frame(fmt_date(n$date, lang, TRUE), signed(n$nino34)), c(L("c_date"), "Niño 3.4, °C")), 2) })
nino_past <- reactive({ n <- DATA()$enso; m <- stats::aggregate(list(value = n$nino34), list(date = as.Date(format(n$date, "%Y-%m-01"))), mean); event_table(cbind(m, region = "nino34"), "nino34") })
output$nino_past <- renderPlotly(chart_events(nino_past(), L, lang, wide("nino_past")))
output$nino_past_tbl <- renderUI(event_months(nino_past(), signed))

# ---- Environmental context of a record or a cluster
context_table <- function(lat, lon, hidden, area, day) {
  x <- context_at(DATA(), lat, lon, area, day, hidden); if (is.null(x)) return(p(class = "empty", L("cx_far"))); no <- "\u2013"
  of <- function(m, f) if (is.na(m$value)) no else tagList(f(m$value), if (m$days < m$of) span(class = "why", L("cx_of", m$days, m$of)))
  temp <- if (is.null(x$temp)) list(no, no, no) else lapply(x$temp$means, of, f = function(v) paste(signed(v), "°C"))
  h <- x$heat; heat <- if (is.null(h)) list(no, no, no) else if (!is.null(h$share)) list(L("cx_share", pct(h$share)), no, no) else
    list(if (h$days) tagList(L("cx_day", h$days), span(class = "why", cat_name(max(h$category, 1)))) else L("cx_none"), if (h$week$days) L("cx_of", h$week$hot, h$week$days) else no, if (h$month$days) L("cx_of", h$month$hot, h$month$days) else no)
  k <- x$chl; chl <- list(no, if (is.null(k$last)) no else tagList(times_text(from_log(k$last$change)), span(class = "why", span_of(k$last$from, k$last$to))), if (is.null(k$month)) no else tagList(times_text(k$month), span(class = "why", L("cx_weeks", k$weeks))))
  u <- x$upwell; up <- function(w, d) if (is.null(u)) list(no, no, no) else lapply(1:3, function(i) { v <- u[[w]][[i]]; if (is.na(v[["value"]])) return(no); n <- c(1, 7, 30)[i]; tagList(plus0(v[["value"]], d), if (v[["days"]] < n) span(class = "why", L("cx_of", v[["days"]], n)), if (i == 3 && !is.null(u$usual)) span(class = "why", L("cx_usual", plus0(u$usual[[w]]$mid, d)))) })
  row <- function(name, v) tags$tr(tags$th(scope = "row", name), lapply(v, function(z) tags$td(class = "num", z)))
  when <- function(d) if (is.null(d)) "" else if (d < day) L("cx_until", fmt_date(d, lang, TRUE)) else L("cx_on", fmt_date(d, lang, TRUE)); src <- function(url, name) tags$a(href = url, target = "_blank", rel = "noopener", name)
  tagList(
    tags$table(class = "plain ctx", tags$thead(tags$tr(tags$th(scope = "col", span(class = "visually-hidden", L("cx_what"))), lapply(c("cx_1", "cx_7", "cx_30"), function(w) tags$th(scope = "col", class = "num", L(w))))),
      tags$tbody(row(L("cx_temp"), temp), row(L("cx_heat"), heat), row(L("cx_chl"), chl), row(L("cx_cuti"), up("cuti", 2)), row(L("cx_beuti"), up("beuti", 1)))),
    tags$details(class = "tbl", tags$summary(L("cx_sources")), tags$ul(class = "srcs",
      tags$li(tags$b(L("cx_temp")), ". ", if (is.null(x$cell)) L("cx_area", L(area)) else L("cx_cell", num(x$cell$km, 1)), when(x$temp$last), L("cx_temp_base"), src("https://coralreefwatch.noaa.gov/product/5km/index_5km_ssta.php", "NOAA Coral Reef Watch")),
      tags$li(tags$b(L("cx_heat")), ". ", if (is.null(x$cell)) L("cx_area", L(area)) else L("cx_same_cell"), when(h$day), L("cx_heat_base"), src(HEAT$page, "NOAA Coral Reef Watch")),
      tags$li(tags$b(L("cx_chl")), ". ", if (is.null(k)) L("cx_nochl") else tagList(if (is.null(x$cell)) L("cx_area", L(area)) else L("cx_around", CHL$near_km, k$cells), L("cx_seen", pct(mean(k$seen)))), L("cx_chl_base"), src("https://coastwatch.noaa.gov/cwn/products/noaa-viirs-chlorophyll-concentration.html", "NOAA CoastWatch")),
      tags$li(tags$b(L("cx_up")), ". ", if (is.null(u)) L("src_none") else tagList(L("cx_band", lat_text(u$bands)), when(u$last)), L("cx_up_base"), src(UPWELL$page, "Jacox et al. 2018")))))
}
# A cluster lasts for weeks: its first day is shown, and its last one can be opened
context_block <- function(lat, lon, hidden, area, from, to = from) tagList(
  tags$h3(L("cx_title")), p(class = "sub small", L("cx_sub")), if (to > from) tags$p(tags$b(L("cx_first", fmt_date(from, lang, TRUE)))), context_table(lat, lon, hidden, area, from),
  if (to > from) tags$details(class = "tbl", tags$summary(L("cx_last", fmt_date(to, lang, TRUE))), context_table(lat, lon, hidden, area, to)))
