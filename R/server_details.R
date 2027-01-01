# server_details.R - part of server() in app.R: the links between summaries and evidence, the panel with the details of one
# cluster or sighting, and the pages of a single species or kind of marine life.

# ---- Links
# After the filters and the tab are set, www/nav.js brings this part of the page into view. `close`: on a small screen, close the details first
show_part <- function(at, close = FALSE) session$onFlushed(function() session$sendCustomMessage("show", list(at = at, close = close)), once = TRUE)
observeEvent(input$go, {
  g <- input$go
  if (g$to == "map") return(show_on_map(g$arg)); if (g$to == "records") return(show_records(g$arg))
  now <- list(sp_show = input$sp_show, rg_show = input$rg_show, rg_conf = input$rg_conf, rg_one = input$rg_one, one_dead = input$one_dead, one_kind = input$one_kind)
  fits <- character()
  if (g$to == "sighting") {      # leave "Show" as it is when this species is in that list anyway
    x <- uobs(); x <- x[x$parent %in% as.integer(g$arg), ]; sure <- any(x$grade == "research"); if (!sure && isTRUE(input$rg_conf)) updateCheckboxInput(session, "rg_conf", value = FALSE)
    if (nrow(under_show(if (sure) confirmed(x) else x, input$rg_show))) fits <- "rg_show"
  }
  r <- route(g$to, g$arg, now, fits); req(r)
  for (k in names(r$set)) switch(k, rg_conf = updateCheckboxInput(session, k, value = r$set[[k]]), one_dead = pick_dead(r$set[[k]]), one_kind = pick_kind(r$set[[k]]), updateSelectInput(session, k, selected = r$set[[k]]))
  updateTabsetPanel(session, "tab", r$tab); show_part(r$at, TRUE)
})

# The records table can show only those of one cluster or species. A cluster belongs to one place and period, so it is dropped when they change.
# It is listed under the area with most of its animals, but its records are always complete, also those across the border of that area.
only <- reactiveVal(NULL)
listed <- reactive({ o <- only(); if (!is.null(o$ids)) { d <- DATA()$dead; d[d$id %in% o$ids, ] } else { d <- animals(); if (is.null(o)) d else d[d$species %in% o$species, ] } })
observeEvent(list(region(), input$period), if (!is.null(only()$ids)) only(NULL), ignoreInit = TRUE)
output$only <- renderUI({ o <- only(); req(o)
  div(class = "only", role = "status", span(L("only", o$name)), tags$button(type = "button", id = "all_records", class = "linkish action-button", L("only_all", num(nrow(animals()))))) })
observeEvent(input$all_records, only(NULL))
show_records <- function(id) {
  if (startsWith(id, "cluster-")) { i <- as.integer(sub("cluster-", "", id)); z <- clusters(); req(i <= NROW(z)); only(list(ids = z$ids[[i]], name = paste0(L("cl_number", i), ": ", z$name[i]))) }
  else { x <- one_dead(id); only(list(species = x$species, name = x$label)) }
  updateTabsetPanel(session, "tab", "dead"); show_part("p_records", TRUE)
}
# On the map of the tab that is open. Only the layer that would hide the result is switched on.
show_on_map <- function(id) {
  k <- strsplit(id, "-")[[1]]; at <- if (k[1] == "cluster") { z <- clusters(); req(as.integer(k[2]) <= NROW(z)); z[as.integer(k[2]), c("lat", "lon", "km")] } else { u <- uobs(); u <- u[num2id(u$id) == k[2], ]; req(nrow(u)); list(lat = u$lat, lon = u$lon, km = if (u$obscured) 15 else 5, ring = TRUE) }
  own <- input$tab == "dead" && k[1] == "cluster"; layer <- if (k[1] == "cluster") "cluster" else "unusual"
  if (!own && !layer %in% input$show) updateCheckboxGroupInput(session, "show", selected = c(input$show, layer))
  if (!own) updateTabsetPanel(session, "tab", "now")
  zoom_to[[if (own) "dead_map" else "map"]] <- as.list(at); show_part(if (own) "dead_map_box" else "map_box", TRUE)
}

# ---- Details of a cluster or a sighting, opened from a marker or from a list
detail <- reactiveVal(NULL)
open_detail <- function(id) if (length(id) == 1) { id <- sub("^ring", "cluster", id); was <- isolate(detail()); detail(id); session$sendCustomMessage("detail", if (identical(was, id)) "same" else "new") }
observeEvent(input$open, open_detail(input$open))
observeEvent(input$map_marker_click, open_detail(input$map_marker_click$id)); observeEvent(input$dead_map_marker_click, open_detail(input$dead_map_marker_click$id))
observeEvent(list(region(), window()), if (!is.null(detail())) { detail(NULL); session$sendCustomMessage("detail", FALSE) }, ignoreInit = TRUE)
output$detail_body <- renderUI({
  id <- detail(); if (is.null(id)) return(NULL); k <- strsplit(id, "-")[[1]]
  if (k[1] == "cluster") cluster_detail(as.integer(k[2])) else sighting_detail(k[2])
})
outputOptions(output, "detail_body", suspendWhenHidden = FALSE)
detail_title <- function(...) tags$h2(id = "detail_title", tabindex = "-1", ...)
fact_list <- function(x) tags$dl(class = "facts2", lapply(names(x)[lengths(x) > 0], function(n) tagList(tags$dt(n), tags$dd(x[[n]]))))
coords <- function(lat, lon, digits = 2) paste0(num(lat, digits), "\u00b0 N, ", num(abs(lon), digits), "\u00b0 ", L("west"))
IN_A_LINK <- 600      # iNaturalist takes at least this many records in one address (tried 31 December 2026)
on_inat <- function(ids) paste0("https://www.inaturalist.org/observations?verifiable=any&place_id=any&id=", paste(num2id(ids), collapse = ","))      # without "any", iNaturalist hides some of them

cluster_detail <- function(i) {
  z <- clusters(); req(i <= NROW(z)); z <- z[i, ]; d <- DATA()$dead; d <- d[d$id %in% z$ids[[1]], ]; y <- cluster_years(DATA()$carcass, DATA()$effort_area, window(), z)
  # One line for each taxon, at the rank it was identified to. Species lead to their own page.
  d$key <- ifelse(is.na(d$species), d$sci, d$species); s <- d[!duplicated(d$key), ]; s$n <- as.vector(table(d$key)[s$key]); s <- s[order(-s$n), ]; sp <- spikes(); s$go <- sp$taxon_id[match(s$species, sp$species)]
  line <- function(j) { nm <- name_of(s$taxon_id[j], s$common[j], s$key[j]); tags$tr(tags$th(scope = "row", if (!is.na(s$species[j]) && !is.na(s$go[j])) go_link("dead", nm, s$go[j]) else tags$a(href = paste0("https://www.inaturalist.org/taxa/", s$taxon_id[j]), target = "_blank", rel = "noopener", nm),
    if (is.na(s$species[j])) span(class = "why", rank_of(s$rank[j], lang))), tags$td(class = "num", num(s$n[j]))) }
  next_to <- table(reg(d$area[d$area != z$area])); next_to <- if (length(next_to)) paste0(" (", paste(L("det_next", num(as.vector(next_to)), names(next_to)), collapse = "; "), ")")      # animals across the border of the area
  id <- paste0("cluster-", i); dates <- if (z$from == z$to) fmt_date(z$from, lang, TRUE) else L("day_to_day", fmt_date(z$from, lang, TRUE), fmt_date(z$to, lang, TRUE))
  tagList(
    detail_title(span(class = "no", i), z$name), p(class = "lead", z$times), if (nzchar(z$caution)) p(class = "caution", z$caution),
    div(class = "acts", go_link("map", L("cl_map"), id, "btn btn-default"), go_link("records", L("see_records"), id, "btn btn-default")),
    fact_list(setNames(list(paste0(if (!identical(z$where, reg(z$area))) paste0(z$where, ", "), reg(z$area), next_to), L("det_circle", z$km, coords(z$lat, z$lon)), if (z$days > 1) L("det_dates", dates, z$days) else dates,
        num(z$n), num(nrow(as_reports(d))), L("det_people", num(z$people), num(z$busiest)), if (z$repeats) num(z$repeats)),
      c(L("c_where"), L("det_area"), L("c_dates"), L("c_dead"), L("det_reports"), L("c_observers"), L("c_repeats")))),
    tags$h3(L("det_species")), tags$table(class = "plain", tags$tbody(lapply(seq_len(min(nrow(s), 12)), line))), if (nrow(s) > 12) p(class = "sub small", L("det_more", nrow(s) - 12)),
    tags$h3(L("det_history")), p(class = "sub small", L("det_history_sub")), plain_table(setNames(data.frame(y$year, num(y$n), num(y$value, 1)), c(L("c_year"), L("c_dead"), L("c_scaled"))), 2:3),
    p(class = "sub small", L("cl_rule", CLUSTER$min_n, CLUSTER$min_ratio)),
    context_block(z$lat, z$lon, FALSE, z$area, z$from, z$to),
    p(tags$a(href = on_inat(head(z$ids[[1]], IN_A_LINK)), target = "_blank", rel = "noopener", if (z$n > IN_A_LINK) L("det_some_inat", num(IN_A_LINK), num(z$n)) else L("det_all_inat", num(z$n)))))
}

sighting_detail <- function(id) {
  u <- uobs(); x <- u[num2id(u$id) == id, ]; if (!nrow(x)) return(tagList(detail_title(L("no_unusual")))); x <- x[1, ]; same <- u[u$parent == x$parent & u$region == x$region, ]; nm <- name_of(x$parent, x$sp_common, x$species); go <- paste0("sighting-", id)
  tagList(
    detail_title(nm), if (nm != x$species) p(class = "sci", x$species),
    if (!is.na(x$photo) && !is.na(x$photo_license)) tags$figure(class = "photo", tags$img(src = x$photo, alt = nm), tags$figcaption(x$photo_by)),
    tags$ul(class = "flags", if (x$is_north) tags$li(class = "north", L("s_north")), tags$li(class = if (x$status == "rare") NULL else "first", L(paste0("s_", x$status))), tags$li(class = if (x$one) "one" else "many", seen_in(x))),
    div(class = "acts", if (!is.na(x$lat)) go_link("map", L("cl_map"), go, "btn btn-default"), go_link("sighting", L("see_sightings"), x$parent, "btn btn-default")),
    fact_list(setNames(list(fmt_date(x$date, lang, TRUE), if (x$obscured) L("obscured") else paste(c(place_txt(x)[nzchar(place_txt(x))], coords(x$lat, x$lon)), collapse = "; "), L(if (x$grade == "research") "research" else "needs_id"),
        L("det_same", num(nrow(same)), num(length(unique(same$user))), L(x$region)), num(x$prior_here), num(x$prior_all - x$prior_here), if (!is.na(x$gbif)) num(x$gbif), if (!is.na(x$q50)) L("det_range", lat_span(x$q25, x$q75), lat_span(x$q50), num(x$cells)), if (!is.na(x$km_north)) far_txt(x$km_north),
        if (nzchar(no_map(x$map))) no_map(x$map) else if (x$map == "edge") tagList(L("det_map", lat_span(x$map_north, digits = 1)), if (x$beyond) L("det_beyond", num(round(x$km_map, -1))), tags$a(href = paste0("https://www.iucnredlist.org/search?query=", utils::URLencode(x$species, reserved = TRUE), "&searchType=species"), target = "_blank", rel = "noopener", L("iucn_page")))),
      c(L("c_date"), L("c_where"), L("c_grade"), L("c_records"), L("det_prior", L(x$region)), L("det_prior_rest"), L("card_gbif", L(x$region)), L("card_range"), L("card_far"), L("det_map_k")))),
    context_block(x$lat, x$lon, x$obscured, x$area, x$date),
    p(tags$a(href = x$uri, target = "_blank", rel = "noopener", L("popup_open"))))
}

# ---- One species found dead: the same dates in every year, and its records
one_label <- function(s) name_of(s$taxon_id, s$common, s$species)
# The menu lists every species reported in this place and period, the unusual ones first
dead_menu <- function(chosen) { s <- spikes(); if (!is.null(s)) s <- s[order(-s$flag, -s$reports), ]; k <- setNames(as.character(s$taxon_id), if (NROW(s)) paste0(one_label(s), " (", s$reports, ")"))
  if (length(chosen) && nzchar(chosen) && !chosen %in% k) { d <- DATA()$dead; j <- match(as.integer(chosen), d$taxon_id); if (!is.na(j)) k <- c(k, setNames(chosen, paste0(name_of(d$taxon_id[j], d$common[j], d$sci[j]), " (0)"))) }
  k }
pick_dead <- function(id) updateSelectInput(session, "one_dead", choices = dead_menu(id), selected = id)
observe({ k <- dead_menu(isolate(input$one_dead)); now <- isolate(input$one_dead); updateSelectInput(session, "one_dead", choices = k, selected = if (isTRUE(now %in% k)) now else k[1]) })
one_dead <- function(id = input$one_dead) {
  req(nzchar(id %||% "")); id <- as.integer(sub("^taxon-", "", id)); s <- spikes(); j <- match(id, s$taxon_id); if (!is.na(j)) return(cbind(s[j, ], label = one_label(s[j, ])))
  d <- DATA()$dead; j <- match(id, d$taxon_id); req(!is.na(j)); data.frame(species = d$species[j], common = d$common[j], taxon_id = id, reports = 0, observers = 0, expected = NA, ratio = NA, lo = NA, hi = NA, beats_all = FALSE, flag = FALSE, label = name_of(id, d$common[j], d$sci[j]))
}
one_years <- reactive({ x <- one_dead(); species_years(reports(), effort(), window(), x$species, region()) })
output$one_text <- renderUI({ x <- one_dead(); y <- one_years(); usual <- mean(y$value[-1])
  # Which parts of the rule are not met?
  no <- c(if (x$reports < CFG$min_reports) L("no_reports", CFG$min_reports), if (x$observers < CFG$min_observers) L("no_people", CFG$min_observers), if (!isTRUE(x$beats_all)) L("no_beats"), if (!is.na(x$ratio) && x$ratio < CFG$min_ratio) L("no_ratio", CFG$min_ratio), if (x$reports && !isTRUE(x$lo > 1)) L("no_chance"))
  tagList(p(tags$b(paste0(x$label, ": ")), L("one_line", num(x$reports), num(x$observers), num(count_dead_of(x$species)), num(if (is.na(x$expected)) usual else x$expected, 1)), if (x$reports) paste0(ratio_txt(x$ratio), ".")),
    p(if (x$flag) tags$b(L("one_flag")) else L("one_ok", paste(no, collapse = "; ")))) })
count_dead_of <- function(s) sum(animals()$species %in% s)
output$one_years <- renderPlotly({ x <- one_dead(); chart_years(one_years(), if (is.na(x$expected)) mean(one_years()$value[-1]) else x$expected, L, wide("one_years"), L("c_reports")) })
output$one_tbl <- renderUI({ y <- one_years(); plain_table(setNames(data.frame(y$year, num(y$n), num(y$people), num(y$value, 1)), c(L("c_year"), L("c_reports"), L("c_observers"), L("c_scaled"))), 2:4) })
output$one_more <- renderUI({ x <- one_dead(); div(class = "acts", go_link("records", L("one_records", x$label), paste0("taxon-", x$taxon_id), "btn btn-default"),
  tags$a(class = "btn btn-default", href = paste0("https://www.inaturalist.org/taxa/", x$taxon_id), target = "_blank", rel = "noopener", L("one_inat"))) })

# ---- One kind of marine life: the same dates in every year, its species and its records
all_life <- reactive({ req(site_counts()); life_changes(kinds_of("all")) })
kind_menu <- reactive({ d <- all_life(); d <- d[order(d$label), ]; setNames(d$life, d$label) })
pick_kind <- function(id) updateSelectInput(session, "one_kind", choices = kind_menu(), selected = id)
observe({ k <- kind_menu(); now <- isolate(input$one_kind); top <- unlist(lapply(biggest(all_life()), `[[`, "life")); updateSelectInput(session, "one_kind", choices = k, selected = if (isTRUE(now %in% k)) now else if (length(top)) top[[1]] else k[1]) })
one_kind <- reactive({ req(input$one_kind); d <- all_life(); d <- d[d$life == input$one_kind, ]; req(nrow(d)); d })
kind_years <- reactive({ d <- one_kind(); data.frame(year = year_names(window()), value = unlist(d[c("people", "y1", "y2", "y3", "y4")]), now = c(TRUE, rep(FALSE, 4)), row.names = NULL) })
kind_taxa <- reactive({ D <- DATA(); D$every[D$every$life %in% input$one_kind, ] })
kind_rows <- reactive({ D <- DATA(); d <- rbind(D$seen, D$loose); d <- d[in_window(d$date, window()) & d$area %in% sites() & d$sp %in% kind_taxa()$taxon_id, ]; d[order(-as.numeric(d$date)), ] })
output$kind_text <- renderUI({ wait(); if (!NROW(all_life())) return(p(class = "empty", L("lf_none"))); d <- one_kind()
  tagList(p(tags$b(paste0(d$label, ": ")), L("kd_line", num(d$people), num(d$expected, if (d$expected < 10) 1 else 0), d$tag, L(paste0("ch_", d$change)))), p(class = "sub", L("lf_rule"))) })
output$kind_years <- renderPlotly({ d <- one_kind(); chart_years(kind_years(), d$expected, L, wide("kind_years"), L("bs_seen")) })
output$kind_tbl <- renderUI({ y <- kind_years(); plain_table(setNames(data.frame(y$year, num(y$value, 1)), c(L("c_year"), L("c_scaled"))), 2) })
output$kind_species <- renderUI({ x <- one_kind(); k <- kind_taxa(); D <- DATA()$kinds; d <- find_changes(site_counts(), sites()); d <- d[d$taxon_id %in% k$taxon_id, ]; d <- with_times(d); d <- d[order(-d$people), ]; rest <- x$people - sum(d$people)
  d <- head(d[d$people > 0, ], 15); j <- match(d$taxon_id, D$taxon_id); nm <- name_of(d$taxon_id, D$common[j], D$sci[j]); new <- d$taxon_id %in% DATA()$new
  t <- data.frame(nm, num(d$people), ifelse(new, "\u2013", num(d$expected, 1)), ifelse(new, L("kd_new"), d$tag)); if (rest > 0) t <- rbind(t, setNames(data.frame(L("kd_unnamed"), num(rest), "", ""), names(t)))
  plain_table(setNames(t, c(L("c_species"), L("bs_seen"), L("c_expected"), L("c_ratio"))), 2:4) })
output$kind_note <- renderUI(p(class = "sub", L("kd_note", num(one_kind()$people), num(nrow(kind_rows())))))
output$kind_records <- renderDT({ d <- kind_rows(); some(d); k <- kind_taxa(); j <- match(d$sp, k$taxon_id)
  dt(setNames(data.frame(as.character(d$date), name_of(d$sp, k$common[j], k$sci[j]), reg(as.character(d$area)), open_link(paste0("https://www.inaturalist.org/observations/", num2id(d$id)))), c(L("c_date"), L("c_species"), L("c_area"), L("c_link"))), 4) })
