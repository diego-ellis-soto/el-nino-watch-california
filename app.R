# El Niño Watch dashboard - California coast
# Task 2 of the OPC / California Academy of Sciences agreement (December 2026).
#
# The app reads the files in data/ and never calls iNaturalist or the water sources while someone waits.
# When those files are older than CFG$stale_hours it runs scripts/refresh.R in the
# background and picks up the new files when they land.

suppressPackageStartupMessages({
  library(shiny); library(bslib); library(leaflet); library(plotly); library(DT); library(htmltools)
})
# Spanish text and names like "Niño" need UTF-8, which some servers do not set
if (!isTRUE(l10n_info()[["UTF-8"]])) for (l in c("C.UTF-8", "en_US.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", l)))) break
for (f in c("config", "inat", "sst", "signals", "clusters", "refresh", "water", "heat", "chlorophyll", "upwelling", "rain", "ranges", "context", "i18n", "charts", "map", "nav")) source(file.path("R", paste0(f, ".R")), encoding = "UTF-8")

TZ <- "America/Los_Angeles"   # servers run in UTC; dates here are California dates
PLACES <- readRDS("data/places.rds"); LAND <- rings(PLACES$land)

# ---- Data loading ------------------------------------------------------------------

load_all <- function() {
  validate(need(all(file.exists(FILES)), "The first data download is running. This takes about 10 minutes. / La primera descarga de datos está en curso. Tarda unos 10 minutos."))
  hi <- readRDS("data/history_inat.rds"); li <- readRDS("data/live_inat.rds")
  hs <- readRDS("data/history_sst.rds");  ds <- readRDS("data/daily_sst.rds")
  water <- if (file.exists(WATER_FILE)) readRDS(WATER_FILE)
  dead <- rbind(hi$dead[!is.na(hi$dead$date) & hi$dead$date >= CFG$event_start, ], li$dead)
  dead <- dead[!is.na(dead$region), ]
  es <- setNames(li$names_es$common_es, li$names_es$taxon_id)
  tag_place <- function(d) {
    d$place <- NA_character_
    i <- which(!d$obscured & !is.na(d$lat))
    if (!length(i)) return(d)
    p <- sf::st_as_sf(d[i, c("lon", "lat")], coords = c("lon", "lat"), crs = 4326)
    pick <- function(poly) poly$name[vapply(sf::st_intersects(p, poly), function(k) if (length(k)) k[1] else NA_integer_, 1L)]
    old <- sf::sf_use_s2(FALSE); on.exit(sf::sf_use_s2(old))
    suppressMessages({ m <- pick(PLACES$mpa)
      near <- sf::st_nearest_feature(p, PLACES$county) })
    d$place[i] <- ifelse(is.na(m), PLACES$county$name[near], m)
    d
  }
  finish <- function(d) {
    d <- tag_place(d); d$area <- area_of(d$region, d$lat, d$lon)
    d$ssta <- ssta_at(d$lon, d$lat, d$date, ds$maps)
    d$ssta[d$obscured] <- NA
    d
  }
  dead <- finish(dead); dead$species <- species_name(dead$sci, dead$rank)
  dead <- flag_repeats(dead); dead$told <- told_dead(dead$note); dead$many <- told_many(dead$note)
  all_dead <- rbind(hi$dead, li$dead); by_area <- all_dead; by_area$region <- area_of(by_area$region, by_area$lat, by_area$lon)
  # Every dead animal of the five years, for the cluster search
  carcass <- all_dead[c("id", "user", "date", "taxon_id", "sci", "group", "lat", "lon", "obscured")]; carcass$area <- by_area$region
  k <- match(carcass$id, dead$id); for (v in c("rep_of", "rep_self", "told", "many")) carcass[[v]] <- dead[[v]][k]; carcass$many[is.na(k)] <- FALSE
  # Living species: who saw what. Dead animals are taken out here, because a record can be marked dead later.
  seen <- NULL; kinds <- NULL; peers <- NULL; new <- NULL; seen_done <- NULL; loose <- NULL; every <- NULL
  lv <- if (all(file.exists(SEEN_FILES))) readRDS(SEEN_FILES[2])
  if (!is.null(lv[["names"]])) {      # the first download saves the names last
    hv <- readRDS(SEEN_FILES[1]); seen_done <- c(hv$done, lv$done); seen <- rbind(hv$seen, one_a_day(lv$seen[!lv$seen$id %in% all_dead$id, ]))
    kinds <- lv$names; if (is.null(kinds$named)) kinds$named <- TRUE; kinds$group <- group_of(kinds$ancestors); kinds$life <- life_of(kinds$ancestors); not_sea <- kinds$taxon_id[under(kinds$ancestors, NOT_MARINE)]
    seen <- seen[!seen$sp %in% not_sea, ]; wide <- kinds[!kinds$named, ]; kinds <- kinds[kinds$named & is_visible_life(kinds$ancestors) & !kinds$taxon_id %in% not_sea, ]
    # Records without a species name count only for kinds of marine life. Some kinds, such as salps, often wait months for a name.
    loose <- seen[seen$sp %in% wide$taxon_id, ]; seen <- seen[!seen$sp %in% wide$taxon_id, ]; wide <- wide[is_visible_life(wide$ancestors), ]; loose <- loose[loose$sp %in% wide$taxon_id, ]
    wide$life <- life_of_wider(wide$taxon_id, wide$ancestors, kinds); every <- rbind(kinds, wide)[c("taxon_id", "sci", "common", "group", "life")]
    peers <- setNames(unname(PEERS[kinds$group]), kinds$taxon_id)
    r <- species_range(seen_by_site(seen, c(CFG$event_start, as.Date(lv$built, tz = TZ)), peers = peers)); kinds$range <- r$range[match(kinds$taxon_id, r$taxon_id)]
    new <- kinds$taxon_id[is.na(kinds$range)]      # newcomers: too few people saw them in the earlier years to know their range
    more <- lv$names_es; es <- c(es, setNames(more$common_es, more$taxon_id)[!more$taxon_id %in% names(es)])
  }
  STATE$seen_todo <- !months_in(c(CFG$event_start, today_ca() + 7), seen_done)
  by_area <- as_reports(by_area); by_area$life <- if (is.null(kinds)) life_of(by_area$ancestors) else ifelse(is.na(species_name(by_area$sci, by_area$rank)), life_of_wider(by_area$taxon_id, by_area$ancestors, kinds), life_of(by_area$ancestors))
  # The ocean indicators. Each stands alone: when a file is missing, only its own part of the page says so.
  get <- function(name) { f <- file.path("data", name); if (file.exists(f)) tryCatch(readRDS(f), error = function(e) { message(name, " cannot be read: ", conditionMessage(e)); NULL }) }
  normal <- get("heat_normal.rds"); heat <- if (!is.null(normal)) get("heat.rds"); chl_history <- get("history_chl.rds"); chl <- if (!is.null(chl_history)) get("chl.rds"); upwell <- get("upwelling.rds"); rain <- get("rain.rds")
  ranges <- get("ranges.rds"); edges <- get("range_edges.rds"); li$unusual$from_south <- known_south(li$unusual, ranges)
  STATE$built <- list(sst = ds$built, water = water$built, inat = li$built, seen = if (!is.null(kinds)) lv$built, heat = heat$built, chl = chl$built, upwell = upwell$built, rain = rain$built)
  list(dead = dead, carcass = carcass, seen = seen, seen_done = seen_done, seen_time = lv$built, kinds = kinds, peers = peers, new = new, loose = loose, every = every, reports = as_reports(all_dead), effort = rbind(hi$people, li$people),
       reports_area = by_area, members = if (file.exists(MEMBERS_FILE)) readRDS(MEMBERS_FILE), effort_area = rbind(hi$people_areas, li$people_areas), water = water,
       unusual = seen_where(li$unusual, li$unusual_obs, li$north), uobs = finish(li$unusual_obs), north = li$north, ranges = ranges, edges = edges, gbif = li$gbif, es = es,
       sst = ds$means, sst_time = ds$built, maps = ds$maps, enso = ds$enso, monthly = hs$ssta, monthly_sst = hs$sst, px = hs$px,
       heat = heat, normal = normal, chl = chl, chl_history = chl_history, upwell = upwell, rain = rain, status = get("status.rds"),
       inat_time = li$built, ocean_date = max(ds$means$date))
}

FILES <- c("data/live_inat.rds", "data/daily_sst.rds"); WATER_FILE <- "data/water.rds"
SEEN_FILES <- c("data/history_seen.rds", "data/live_seen.rds"); MEMBERS_FILE <- "data/members.rds"
OCEAN_FILES <- file.path("data", c("heat_normal.rds", "heat.rds", "history_chl.rds", "chl.rds", "upwelling.rds", "rain.rds", "status.rds"))
STATE <- new.env()

# Clusters for one period, kept until the records change
CLUSTERS <- new.env()
clusters_in <- function(w, data) {
  stamp <- format(as.numeric(data$inat_time)); if (!identical(CLUSTERS$stamp, stamp)) { rm(list = ls(CLUSTERS), envir = CLUSTERS); CLUSTERS$stamp <- stamp }
  key <- paste(w, collapse = " "); if (is.null(CLUSTERS[[key]])) CLUSTERS[[key]] <- list(find_clusters(data$carcass, data$effort_area, w))
  CLUSTERS[[key]][[1]]
}

# Sightings of living species in each month since the event began, kept until the records or the day change.
# Months that are still being downloaded are left out.
MONTHS <- new.env()
month_counts <- function(data) {
  stamp <- paste(as.numeric(data$seen_time), today_ca())
  if (!identical(MONTHS$stamp, stamp)) {
    w <- month_windows(c(CFG$event_start, today_ca())); w <- w[vapply(w, months_in, TRUE, data$seen_done)]
    MONTHS$counts <- lapply(w, function(x) list(month = x[1], b = seen_by_site(data$seen, x, peers = data$peers, new = data$new))); MONTHS$stamp <- stamp
  }
  MONTHS$counts
}

updating <- function() !is.null(STATE$proc) && STATE$proc$is_alive()
start_refresh_if_stale <- function() {
  if (!is.null(STATE$proc) && !updating()) {      # an update has ended: its log also goes to the app's own log, the only one a server shows
    try(message(paste(c("Data update ended:", readLines("refresh.log", warn = FALSE)), collapse = "\n")), silent = TRUE); STATE$proc <- NULL
  }
  rested <- is.null(STATE$tried) || as.numeric(difftime(Sys.time(), STATE$tried, units = "hours")) > 1          # when a source is down, try again in an hour
  # Only the sources that are due, so that one that is down does not send the others to work every hour
  due <- due_sources(STATE$built); if (is.null(STATE$built) && all(file.exists(FILES))) due <- setdiff(due, "members")      # the list of members is never uploaded: a new server gets it once the data are loaded
  if (isTRUE(STATE$seen_todo)) due <- union(due, "seen")      # go on with the sightings that are still to come
  if (!updating() && rested && length(due) && !nzchar(Sys.getenv("NO_REFRESH"))) {
    STATE$tried <- Sys.time()
    STATE$proc <- callr::rscript_process$new(callr::rscript_process_options(script = "scripts/refresh.R", cmdargs = due, stdout = "refresh.log", stderr = "2>&1"))
  }
}

# Changes when there is something new to load. An update writes several files over some minutes: visitors
# keep the data they have until it is finished, so the page redraws once.
data_stamp <- function() {
  if (is.null(STATE$stamp) || !STATE$had_all || !updating()) {
    STATE$stamp <- paste(file.mtime(c(FILES, WATER_FILE, SEEN_FILES, MEMBERS_FILE, OCEAN_FILES)), collapse = " "); STATE$had_all <- all(file.exists(FILES))
  }
  STATE$stamp
}

# One copy of the data, shared by every visitor
DATA <- reactivePoll(60 * 1000, NULL, checkFunc = function() { start_refresh_if_stale(); data_stamp() }, valueFunc = load_all)

# ---- Page --------------------------------------------------------------------------

lang_of <- function(qs) if (identical(parseQueryString(qs %||% "")$lang, "es")) "es" else "en"

# `tools`: the controls of a panel, beside its title. `id`: for the links that lead to it, see R/nav.R
panel <- function(title, ..., sub = NULL, tools = NULL, id = NULL) {
  tags$section(class = "panel", id = id,
    div(class = "panel-top", div(tags$h2(title), if (!is.null(sub)) tags$p(class = "sub", sub)), if (!is.null(tools)) div(class = "tools", tools)), ...)
}
# The Methods text with a list of its headings beside it
methods_page <- function(lang, L) {
  text <- includeMarkdown(sprintf("www/methods_%s.md", lang)); h <- regmatches(text, gregexpr("<h2 id=[^>]*>.*?</h2>", text, perl = TRUE))[[1]]
  item <- function(x) tags$li(tags$a(href = paste0("#", sub('^<h2 id="([^"]*)".*', "\\1", x)), HTML(gsub("<[^>]+>", "", x))))
  div(class = "doc", tags$nav(class = "toc", `aria-label` = L("on_page"), tags$p(L("on_page")), tags$ul(lapply(h, item))), tags$section(class = "panel prose", text))
}
arrow <- function(up) HTML(sprintf('<svg class="arrow %s" aria-hidden="true" viewBox="0 0 20 20"><path d="%s"/></svg>', if (up) "up" else "down", if (up) "M10 17V4M4.5 9.5L10 4l5.5 5.5" else "M10 3v13M4.5 10.5L10 16l5.5-5.5"))
# Whole coast, then the large regions, then the local areas from north to south
place_choices <- function(L) {
  named <- function(k) as.list(setNames(k, vapply(k, L, "")))
  c(setNames(list("all"), L("coast")), setNames(list(named(CFG$regions$key), named(CFG$areas$key)), c(L("regions"), L("areas"))))
}
# A link to the evidence elsewhere in the app, see R/nav.R
go_link <- function(to, text, arg = NULL, class = "linkish") tags$button(type = "button", class = class, `data-go` = to, `data-arg` = arg, text)
as_table <- function(id, L) tags$details(class = "tbl", tags$summary(L("as_table")), div(class = "scroll", uiOutput(id)))

# One thing month by month over decades, see chart_history(). `id` starts the names of its menus and charts: "temp" or "rain"
history_parts <- function(id, name, form, years, L, chart, pick) tagList(
  div(class = "part-top", tags$h3(class = "part", L("hs_every")), div(class = "tools", pick(paste0(id, "_form"), "hs_form", c("bars", "calendar"), c("hs_bars", "hs_calendar"), form), pick(paste0(id, "_years"), "hs_years", c("0", "10", "3"), c("hs_0", "hs_10", "hs_3"), years))),
  p(class = "sub", L(paste0("hs_", id))), chart(paste0(id, "_all"), paste0(name, ". ", L("hs_every")), HISTORY$all), uiOutput(paste0(id, "_key")),
  div(class = "part-top", tags$h3(class = "part", L("hs_same")), pick(paste0(id, "_month"), "c_month", character(), character())), chart(paste0(id, "_same"), paste0(name, ". ", L("hs_same")), HISTORY$same), as_table(paste0(id, "_tbl"), L))

# The tab Ocean: here first (water, rain, heatwaves, chlorophyll, upwelling), then the tropical Pacific. `chart` and `pick` are the helpers of ui().
ocean_page <- function(L, chart, pick) tagList(
  tags$nav(class = "jump", `aria-label` = L("on_page"), Map(function(to, key) go_link(to, L(key)), c("water", "months", "rain", "heat", "chl", "upwell", "nino"), c("jp_water", "jp_months", "jp_rain", "t_heat", "t_chl", "t_upwell", "jp_nino"))),
  panel(L("oc_title"), id = "p_water", sub = L("oc_sub"), uiOutput("ssta_text"), chart("ssta", L("oc_title"), 360), as_table("ssta_tbl", L),
    tags$h3(class = "part", L("en_title")), p(class = "sub", L("en_sub")), chart("events", L("en_title"), 380), as_table("events_tbl", L)),
  panel(L("hs_title"), id = "p_months", sub = L("hs_sub"), uiOutput("temp_text"), history_parts("temp", L("hs_title"), "calendar", "0", L, chart, pick)),
  panel(L("rn_title"), id = "p_rain", sub = L("rn_sub"), uiOutput("rain_text"), history_parts("rain", L("rn_title"), "bars", "10", L, chart, pick)),
  panel(L("ht_title"), id = "p_heat", sub = L("ht_sub"), tools = go_link("layer", L("cl_map"), "heat", "btn btn-default"), uiOutput("heat_text"),
    tags$h3(class = "part", L("ht_part1")), p(class = "sub", L("ht_part1_sub")), chart("heat_share", L("ht_part1"), 320), as_table("heat_share_tbl", L),
    div(class = "part-top", tags$h3(class = "part", L("ht_part2")), pick("heat_spot", "ht_spots", character(), character())), p(class = "sub", L("ht_part2_sub")),
    chart("heat_line", L("ht_part2"), 340), uiOutput("heat_events"),
    tags$h3(class = "part", L("ht_part3")), p(class = "sub", L("ht_part3_sub")), chart("heat_past", L("ht_part3"), 320), as_table("heat_past_tbl", L)),
  panel(L("cp_title"), id = "p_chl", sub = L("cp_sub"), tools = go_link("layer", L("cl_map"), "chl", "btn btn-default"), uiOutput("chl_text"), chart("chl", L("cp_title"), 560), as_table("chl_tbl", L), p(class = "sub warn", L("cp_warn"))),
  panel(L("up_title"), id = "p_upwell", sub = L("up_sub"), uiOutput("upwell_text"),
    tags$h3(class = "part", L("up_part1")), p(class = "sub", L("up_part1_sub")), chart("cuti", L("up_part1"), 300),
    tags$h3(class = "part", L("up_part2")), p(class = "sub", L("up_part2_sub")), chart("beuti", L("up_part2"), 300), as_table("upwell_tbl", L)),
  panel(L("ni_title"), id = "p_nino", sub = L("ni_sub"), uiOutput("nino_text"), chart("nino", L("ni_title"), 340), as_table("nino_tbl", L),
    tags$h3(class = "part", L("ni_part2")), p(class = "sub", L("ni_part2_sub")), chart("nino_past", L("ni_part2"), 360), as_table("nino_past_tbl", L)))

ui <- function(req) {
  lang <- lang_of(req$QUERY_STRING); L <- function(k, ...) tr(k, lang, ...); ask <- asked_for(req$QUERY_STRING)
  pick <- function(id, label, keys, texts, selected = NULL) selectInput(id, L(label), setNames(keys, vapply(texts, L, "")), selected, selectize = FALSE)
  chart <- function(id, name, height = "auto") div(role = "figure", `aria-label` = L("chart_alt", name), plotlyOutput(id, height = height))      # named for screen readers
  other <- if (lang == "es") "en" else "es"
  groups <- setNames(c("all", names(GROUPS)), vapply(c("all", names(GROUPS)), function(g) L(paste0("g_", g)), ""))
  life <- c(setNames(c("all", "sea"), c(L("g_life"), L("g_sea"))), groups[-1], setNames("other", L("g_seaweeds")))      # living species
  page <- bslib::page_fluid(
    lang = lang, theme = bslib::bs_theme(version = 5), title = L("title"),
    tags$head(lapply(c("400", "600"), function(w) tags$link(rel = "preload", href = sprintf("fonts/source-sans-%s.woff2", w), as = "font", type = "font/woff2", crossorigin = NA)),
              tags$link(rel = "stylesheet", href = own_file("style.css")), tags$link(rel = "icon", type = "image/svg+xml", href = "favicon.svg"),
              tags$meta(name = "description", content = L("subtitle")), tags$meta(name = "theme-color", content = "#0b2a45"),
              tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"), tags$script(src = own_file("map.js")), tags$script(src = own_file("nav.js"))),
    tags$a(class = "skip", href = "#main", L("skip")),
    tags$header(class = "top",
      div(class = "bar", tags$p(class = "updated", textOutput("updated", inline = TRUE)),
        tags$a(class = "lang", href = paste0("?lang=", other), lang = other, hreflang = other, L("other_lang"))),
      div(class = "head",
        div(class = "intro", tags$h1(L("title")), tags$p(L("subtitle"))),
        uiOutput("stripes", container = tags$figure, class = "stripes", `aria-labelledby` = "stripes_title"),
        div(class = "filters",
          selectInput("region", L("place"), place_choices(L), ask$place, selectize = FALSE),
          pick("period", "period", PERIODS, paste0("p_", PERIODS), ask$period),
          tags$p(class = "help", `aria-live` = "polite", textOutput("place_help", inline = TRUE))))),
      tags$main(id = "main", tabindex = "-1",
        tags$button(type = "button", id = "back", class = "back", hidden = NA, HTML('<svg aria-hidden="true" viewBox="0 0 20 20"><path d="M12.5 4L6.5 10l6 6"/></svg>'), L("back")),
        tabsetPanel(id = "tab", selected = ask$tab,
          tabPanel(L("tab_now"), value = "now",
            uiOutput("tiles"),
            div(class = "two",
              panel(L("map_title"), tools = tagList(
                  pick("sea", "sea_by", c("temp", "heat", "chl", "bloom", "none"), c("sea_temp", "sea_heat", "sea_chl", "sea_bloom", "sea_none")),
                  selectInput("base", L("base"), setNames(names(BASES), vapply(paste0("b_", names(BASES)), L, "")), selectize = FALSE)),
                uiOutput("sea_note"),
                div(class = "mapbox", id = "map_box", role = "region", `aria-label` = L("map_alt"), leafletOutput("map", height = 640), uiOutput("sea_key")),
                uiOutput("day_ui"),
                div(class = "layers", checkboxGroupInput("show", L("layers"), inline = TRUE, selected = c("cluster", "spike", "dead", "unusual", "pier", "mpa"),
                  choiceValues = LAYERS, choiceNames = lapply(LAYERS, function(k) tagList(symbol(k), L(paste0("lg_", k)))))),
                tags$p(class = "sub small", L("lg_rings")), tags$p(class = "sub small", L("lg_shapes"))),
              div(panel(L("stands_out"), uiOutput("standout"), go_link("often", L("see_dead"))),
                  panel(L("cl_short_title"), uiOutput("cluster_list"), go_link("deaths", L("see_clusters"))),
                  panel(L("moving_north"), uiOutput("northlist"), uiOutput("north_more"), go_link("shifts", L("see_range")))))),
          tabPanel(L("tab_dead"), value = "dead",
            panel(L("rate_title"), sub = L("rate_sub"), tools = selectInput("group", L("group"), groups, selectize = FALSE),
              chart("rate", L("rate_title"), 340), as_table("rate_tbl", L)),
            panel(L("cl_title"), id = "p_clusters", sub = L("cl_sub"), uiOutput("dead_count"),
              div(class = "halves", div(class = "mapbox", id = "dead_map_box", role = "region", `aria-label` = L("dead_map_alt"), leafletOutput("dead_map", height = 540)), uiOutput("clusters")),
              as_table("clusters_tbl", L)),
            panel(L("sp_title"), id = "p_species", sub = L("sp_sub"), tools = pick("sp_show", "rg_filter", c("all", "often"), c("sp_all", "sp_often")),
              uiOutput("sp_rule"), chart("species", L("sp_title")), as_table("species_tbl", L)),
            panel(L("one_title"), id = "p_one", sub = L("one_sub"), tools = selectInput("one_dead", L("c_species"), character(), selectize = FALSE),
              uiOutput("one_text"), chart("one_years", L("one_title"), 260), as_table("one_tbl", L), uiOutput("one_more")),
            panel(L("dl_title"), sub = L("dl_sub"), uiOutput("dl_text"), chart("alive", L("dl_title")), as_table("alive_tbl", L)),
            panel(L("grp_title"), sub = L("grp_sub"), div(class = "scroll", uiOutput("groups"))),
            panel(L("nt_title"), sub = L("nt_sub"), uiOutput("notes")),
            panel(L("rec_title"), id = "p_records", tools = downloadButton("dl_dead", L("download")), uiOutput("only"), uiOutput("rec_sub"), DTOutput("records"))),
          tabPanel(L("tab_range"), value = "range",
            panel(L("rg_title"), id = "p_unusual", sub = L("rg_sub"), tools = tagList(
                pick("rg_show", "rg_filter", c("south", "north", "new", "all"), c("rf_south", "rf_north", "rf_new", "rf_all")),
                selectInput("rg_one", L("c_species"), setNames("all", L("rg_every")), selectize = FALSE),
                checkboxInput("rg_conf", L("rg_conf"), TRUE)),
              uiOutput("rg_count"), uiOutput("cards"), div(class = "fold", tags$h3(class = "part", id = "p_ranges", L("rr_title")), tags$p(class = "sub", L("rr_sub")), uiOutput("ranges_text"), chart("ranges", L("rr_title")), as_table("ranges_tbl", L)),
              tags$h3(class = "part", L("rg_table")), div(class = "inline", downloadButton("dl_unusual", L("download"))), DTOutput("unusual")),
            panel(L("bs_title"), sub = L("bs_sub"), tools = selectInput("bs_group", L("group"), life, "sea", selectize = FALSE), uiOutput("bs_text"),
              tags$h3(class = "part", L("bs_part")),
              div(class = "halves", div(tags$h4(L("cf_southern")), chart("sites_south", paste0(L("bs_part"), ": ", L("cf_southern")))), div(tags$h4(L("cf_northern")), chart("sites_north", paste0(L("bs_part"), ": ", L("cf_northern"))))),
              tags$p(class = "sub small", L("bs_few")), as_table("sites_tbl", L),
              tags$h3(class = "part", L("bm_title")), tags$p(class = "sub", L("bm_sub")),
              div(class = "halves", div(tags$h4(L("bm_south")), chart("months_south", paste0(L("bm_title"), ": ", L("bm_south")))), div(tags$h4(L("bm_north")), chart("months_north", paste0(L("bm_title"), ": ", L("bm_north"))))),
              as_table("months_tbl", L)),
            panel(L("id_title"), sub = L("id_sub"), DTOutput("needs_id"))),
          tabPanel(L("tab_change"), value = "change",
            div(class = "inline", selectInput("ch_group", L("group"), life, selectize = FALSE)),
            panel(L("lf_title"), sub = L("lf_sub"), uiOutput("lf_text"), chart("life", L("lf_title")), as_table("life_tbl", L)),
            panel(L("kd_title"), id = "p_kind", sub = L("kd_sub"), tools = selectInput("one_kind", L("c_life"), character(), selectize = FALSE), uiOutput("kind_text"), chart("kind_years", L("kd_title"), 260), as_table("kind_tbl", L),
              tags$h3(class = "part", L("kd_species")), div(class = "scroll", uiOutput("kind_species")), tags$h3(class = "part", L("kd_records")), uiOutput("kind_note"), DTOutput("kind_records")),
            panel(L("ch_title"), sub = L("ch_sub"), uiOutput("ch_text"), chart("changes", L("ch_title")), as_table("changes_tbl", L))),
          tabPanel(L("tab_ocean"), value = "ocean", ocean_page(L, chart, pick)),
          tabPanel(L("tab_water"), value = "water",
            panel(L("bl_title"), id = "p_piers", sub = L("bl_sub"), uiOutput("piers_text"), chart("piers", L("bl_title")), as_table("piers_tbl", L), tags$p(class = "sub", L("bl_model"))),
            panel(L("be_title"), uiOutput("beach_text"), div(class = "scroll", uiOutput("beach_areas")),
              div(class = "inline", downloadButton("dl_beach", L("download"))), DTOutput("beaches"))),
          tabPanel(L("tab_about"), value = "about", methods_page(lang, L)))),
      tags$aside(id = "detail", class = "offcanvas offcanvas-end", tabindex = "-1", `aria-labelledby` = "detail_title", `data-bs-scroll` = "true", `data-bs-backdrop` = "false",      # opens beside the map or the list
        tags$button(type = "button", class = "btn-close", `data-bs-dismiss` = "offcanvas", `aria-label` = L("close")), uiOutput("detail_body", class = "offcanvas-body")),
      tags$footer(class = "foot", tags$p(paste0(L("contact"), " ", CFG$contact[["name"]], ", "), tags$a(href = paste0("mailto:", CFG$contact[["email"]]), CFG$contact[["email"]])), tags$p(L("sources"))))
  page
}

# ---- Server ------------------------------------------------------------------------

plain_table <- function(d, num = integer()) {
  cls <- function(j) if (j %in% num) "num" else NULL
  tags$table(class = "plain",
    tags$thead(tags$tr(lapply(seq_along(d), function(j) tags$th(scope = "col", class = cls(j), names(d)[j])))),
    tags$tbody(lapply(seq_len(nrow(d)), function(i) tags$tr(lapply(seq_along(d), function(j)
      if (j == 1) tags$th(scope = "row", d[[j]][i])
      else tags$td(class = cls(j), d[[j]][i]))))))
}

server <- function(input, output, session) {
  lang <- isolate(lang_of(session$clientData$url_search)); L <- function(k, ...) tr(k, lang, ...)
  num <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = ",")
  name_of <- function(id, common, sci) display_name(common, sci, if (lang == "es") unname(DATA()$es[as.character(id)]))
  grp <- function(g) vapply(g, function(x) L(paste0("g_", x)), "", USE.NAMES = FALSE)
  reg <- function(r) vapply(r, function(x) if (is.na(x)) "" else L(x), "", USE.NAMES = FALSE)

  # The chosen place: NULL for the whole coast, else the key of a region or of a local area
  region <- reactive(if (input$region == "all") NULL else input$region)
  local  <- reactive(isTRUE(region() %in% CFG$areas$key))
  reports <- reactive(if (local()) DATA()$reports_area else DATA()$reports)
  effort  <- reactive(if (local()) DATA()$effort_area else DATA()$effort)
  output$place_help <- renderText(paste(L(paste0("h_", region() %||% "coast")), if (local()) L("h_small")))
  today  <- reactive(as.Date(DATA()$inat_time, tz = TZ))
  window <- reactive(c(switch(input$period, event = CFG$event_start, start = CFG$project_start,
    max(CFG$event_start, today() - as.integer(input$period) + 1)), today()))
  some <- function(d) validate(need(NROW(d) > 0, L("no_data")))         # a small area can have no records
  why  <- function(status) vapply(status, function(s) L(paste0("s_", s)), "", USE.NAMES = FALSE)
  seen_in <- function(d) ifelse(d$one, ifelse(d$stray, L("s_stray"), L("s_one")), L("s_many"))      # see seen_where()
  # Where there is no IUCN map to compare with, the card says so (`short`: for a table). Empty when there is one, or when the file is missing
  no_map <- function(m, short = FALSE) vapply(m, function(v) if (v %in% c("none", "bird")) L(paste0("map_", v, if (short) "_short")) else "", "", USE.NAMES = FALSE)
  in_region <- function(d) if (is.null(region())) d else d[(if (local()) d$area else d$region) %in% region(), ]

  spikes <- reactive({ s <- find_spikes(reports(), effort(), window(), region()); s[s$group != "other", ] })      # animals only: the charts and lists leave seaweeds out too
  flagged <- reactive({ s <- spikes(); s[s$flag, ] })
  dead <- reactive({ d <- in_region(DATA()$dead); d[in_window(d$date, window()), ] })
  animals <- reactive({ d <- dead(); d[d$group != "other", ] })
  count_dead <- function(s) { n <- table(animals()$species); as.integer(n[match(s, names(n))]) }                 # every dead animal of a species, not only reports

  with_county <- function(p) ifelse(p %in% PLACES$county$name, L("county", county_name(p, lang)), p)
  # Clusters of dead animals in the chosen place, with what to call them
  clusters <- reactive({
    z <- clusters_in(window(), DATA()); if (is.null(z)) return(NULL)
    if (!is.null(region())) z <- z[(if (local()) z$area else CFG$areas$region[match(z$area, CFG$areas$key)]) == region(), ]
    if (!nrow(z)) return(NULL)
    d <- DATA()$dead; k <- match(z$main, d$sci); k <- ifelse(is.na(k), match(z$main, d$species), k); z$species <- name_of(d$taxon_id[k], d$common[k], d$sci[k])
    z$whole <- z$unit %in% WHOLE_GROUPS; z$what <- ifelse(z$whole, grp(z$group), z$species)
    top <- function(x) if (any(!is.na(x))) names(which.max(table(x))) else NA_character_
    z$where <- vapply(seq_len(nrow(z)), function(i) { x <- d[d$id %in% z$ids[[i]], ]; w <- top(x$town); if (is.na(w)) w <- with_county(top(x$place)); if (is.na(w)) reg(z$area[i]) else w }, "")
    n <- function(x) ifelse(x < 10, num(x, 1), num(x)); day <- function(x) fmt_date(x, lang)
    z$name <- L("cl_name", z$what, z$where); z$times <- ifelse(z$top == 0, L("spike_none"), L("spike_x", n(z$ratio)))
    z$text <- paste(ifelse(z$top == 0, L("cl_line_new", num(z$n), z$km), L("cl_line", num(z$n), z$km, n(z$expected))),
      ifelse(z$whole & z$kinds > 1, L("cl_mostly", z$species, num(z$main_n)), ""),
      ifelse(z$from == z$to, ifelse(z$people == 1, L("cl_day1p1", day(z$from)), L("cl_day1", z$people, day(z$from))),
             ifelse(z$people == 1, L("cl_person1", day(z$from), day(z$to)), L("cl_people", z$people, day(z$from), day(z$to)))),
      ifelse(z$told %in% 10:5000, L("cl_told", num(z$told)), ifelse(z$many, L("cl_many"), "")))
    z$text <- trimws(gsub(" +", " ", z$text)); z$caution <- ifelse(z$maybe_same, L("cl_same"), ifelse(z$one_person, L("cl_one"), ""))
    z
  })

  # Unusual sightings: one row per species and region, joined to its records
  uobs <- reactive({
    d <- in_region(DATA()$uobs); d <- d[in_window(d$date, window()), ]
    u <- DATA()$unusual; u$species <- species_name(u$sci, u$rank)
    k <- match(paste(d$species, d$region), paste(u$species, u$region))
    for (v in c("status", "from_south", "one", "stray")) d[[v]] <- u[[v]][k]
    d$parent <- u$taxon_id[k]
    d$prior_here <- u$prior_here[k]; d$prior_all <- u$prior_all[k]; d$sp_common <- u$common[k]
    d$gbif <- DATA()$gbif$n[match(paste(u$sci[k], d$region), paste(DATA()$gbif$sci, DATA()$gbif$region))]
    n <- DATA()$north; d$is_north <- d$id %in% n$id[!is.na(n$n) & n$n == 0]
    r <- DATA()$ranges; j <- match(u$sci[k], r$sci); for (v in c("cells", "q25", "q50", "q75")) d[[v]] <- if (is.null(r)) rep(NA_real_, nrow(d)) else r[[v]][j]
    d$km_north <- km_north(d$lat, d$q50)
    e <- DATA()$edges; d$map_north <- if (is.null(e)) rep(NA_real_, nrow(d)) else e$north[match(u$species[k], e$sci)]
    d$map <- if (is.null(e)) rep("", nrow(d)) else ifelse(!is.na(d$map_north), "edge", ifelse(under(d$ancestors, 3), "bird", "none"))      # is there an IUCN map to compare with? 3: birds
    d$km_map <- km_north(d$lat, d$map_north); d$beyond <- beyond_map(d$km_map)
    d[!is.na(k), ]
  })
  NEW <- c("new_ca", "new_region")
  # "north": either sign is enough, and all records of the species count, so that one without an IUCN map is listed and ranked like the others
  under_show <- function(d, show) { a <- paste(d$species, d$region)
    switch(show %||% "south", south = d[d$from_south | d$is_north, ], north = d[a %in% a[d$is_north | d$beyond], ], new = d[d$status %in% NEW, ], d) }
  confirmed <- function(d) d[d$grade == "research", ]
  unusual <- reactive({
    d <- uobs(); if (isTRUE(input$rg_conf)) d <- confirmed(d)
    d <- under_show(d, input$rg_show); if (!identical(input$rg_one %||% "all", "all")) d <- d[d$parent %in% as.integer(input$rg_one), ]
    if (!nrow(d)) return(NULL)
    rows <- lapply(split(d, paste(d$species, d$region)), function(s) {
      s <- s[order(-s$is_north, is.na(s$photo_license), -as.numeric(s$date)), ]
      cbind(s[1, ], n = nrow(s), people = length(unique(s$user)), latest = max(s$date), any_north = any(s$is_north), any_beyond = any(s$beyond), top = if (all(is.na(s$lat))) NA else max(s$lat, na.rm = TRUE))
    })
    r <- do.call(rbind, rows)
    r[order(-r$any_north, match(r$status, c("new_ca", "new_region", "surge", "rare")), r$prior_here, -r$n), ]
  })

  output$updated <- renderText(L("updated", fmt_date(DATA()$ocean_date, lang, TRUE),
    paste(fmt_date(today(), lang, TRUE), format(DATA()$inat_time, "%H:%M", tz = TZ), "PT")))

  # One stripe for each week, in the header
  output$stripes <- renderUI({
    key <- region() %||% "coast"; w <- weekly_water(DATA()$sst, key); req(w); n <- nrow(w); k <- SEA_KEYS$temp; cap <- k$limits;      # the map's own colours
    day <- function(d) fmt_date(d, lang, TRUE)
    at <- seq(as.Date(format(w$from[1], "%Y-%m-01")), w$from[n], by = "3 months"); at <- at[at >= w$from[1] - 15]; m <- as.POSIXlt(at)$mon + 1; mon <- if (lang == "es") MONTHS_ES[m] else month.abb[m]
    ramp <- colorRampPalette(k$ramp, space = "Lab")(121); hex <- function(v) ramp[1 + round((pmax(cap[1], pmin(cap[2], v)) - cap[1]) / diff(cap) * 120)]
    tagList(
      tags$figcaption(span(id = "stripes_title", L("st_title")), span(class = "scale", "\u22126", tags$i(style = sprintf("background:linear-gradient(to right,%s)", paste(k$ramp, collapse = ","))), "+6 °C")),
      div(class = "bars", role = "img", `aria-label` = L("st_alt", L(key), signed(w$value[1]), day(w$from[1]), signed(w$value[n]), day(w$from[n])),
        lapply(seq_len(n), function(i) tags$i(style = paste0("background:", hex(w$value[i])), title = L("st_week", day(w$from[i]), signed(w$value[i]))))),
      div(class = "ticks", `aria-hidden` = "true", lapply(seq_along(at), function(i) span(style = sprintf("left:%.1f%%", max(0, 100 * as.numeric(at[i] - w$from[1]) / (7 * n))),
        paste0(mon[i], if (i == 1 || m[i] < 4) paste0(" ", format(at[i], "%Y")))))))
  })

  # Every summary leads to its evidence (R/nav.R). "\u2013" means that there are no data, which is not the same as none
  tile <- function(go, lab, v, note, arg = NULL) tags$button(type = "button", class = "tile", `data-go` = go, `data-arg` = arg, span(class = "lab", lab), span(class = "val", v), span(class = "note", note))
  output$tiles <- renderUI({
    key <- region() %||% "coast"; s <- DATA()$sst; s <- s[s$region == key, ]; last <- max(s$date)
    val <- function(p) s$value[s$product == p & s$date == last]
    en <- tail(DATA()$enso, 1); u <- uobs(); u <- u[u$status %in% NEW, ]
    u <- u[order(u$grade != "research"), ]; u <- u[!duplicated(paste(u$species, u$region)), ]; new <- confirmed(u)      # one row per species and region
    sp <- spikes()
    div(class = "tiles",
      div(role = "group", `aria-label` = L("tab_ocean"), tile("water", L("t_ssta"), paste(signed(val("ssta")), "°C"), L("t_ssta_note", num(val("sst"), 1), fmt_date(last, lang))), ocean_tiles(tile),
        tile("nino", L("t_nino"), paste(signed(en$nino34), "°C"), L("t_nino_note", fmt_date(en$date, lang)))),
      div(role = "group", `aria-label` = L("tab_dead"),
        tile("deaths", L("t_dead"), num(nrow(animals())), L("t_dead_note", num(length(unique(animals()$user))), num(NROW(clusters())))),
        tile("often", L("t_spikes"), NROW(flagged()), L("t_spikes_note", num(sum(sp$reports)), num(NROW(sp)))), toxin_tile(tile)),
      div(role = "group", `aria-label` = L("t_living"),
        tile("arrivals", L("t_new"), nrow(new), paste(if (nrow(new)) L("t_new_where", sum(!new$one), sum(new$one)), L("t_new_wait", nrow(u) - nrow(new)))), change_tiles(tile)))
  })
  # The kinds of marine life that rose and fell most, from the tab "More and less common"
  change_tiles <- function(tile) {
    if (is.null(site_counts())) return(lapply(c("t_rise", "t_drop"), function(k) tile("kind", L(k), "\u2013", L("ch_wait"))))
    b <- biggest(life_changes(kinds_of("all")))
    box <- function(x, title, none) if (!nrow(x)) tile("kind", L(title), L("t_none"), L(none)) else
      tile("kind", L(title), tagList(arrow(title == "t_rise"), x$short), L("t_counts", x$label, num(x$people), num(x$expected, if (x$before > 0 && x$expected < 10) 1 else 0)), x$life)      # a large change can rest on few sightings
    list(box(b$up, "t_rise", "t_no_rise"), box(b$down, "t_drop", "t_no_drop"))
  }
  # Toxin measured at piers in the chosen place and period: the highest result, and how many piers went over the level
  toxin_tile <- function(tile) {
    if (is.null(pier())) return(tile("toxin", L("t_toxin"), "\u2013", L("no_layer")))
    k <- pier_now(); k <- k[!is.na(k$toxin), ]; if (!NROW(k)) return(tile("toxin", L("t_toxin"), "\u2013", L("t_toxin_none")))
    top <- k[order(-k$toxin, -as.numeric(k$date))[1], ]; over <- unique(k$name[k$toxin > WATER$toxin])
    tile("toxin", L("t_toxin"), L("n_of", length(over), length(unique(k$name))), if (top$toxin == 0) L("t_toxin_zero") else L("t_toxin_note", num(top$toxin, 2), top$name, fmt_date(top$date, lang)))
  }

  ratio_txt <- function(r) ifelse(is.na(r), L("spike_none"), L("spike_x", num(r, ifelse(!is.na(r) & r >= 10, 0, 1))))
  output$standout <- renderUI({
    f <- head(flagged(), 7)
    if (!NROW(f)) return(p(class = "empty", L("no_spikes")))
    tags$ul(class = "facts", lapply(seq_len(nrow(f)), function(i) tags$li(
      span(class = "big", ratio_txt(f$ratio[i])),
      go_link("dead", name_of(f$taxon_id[i], f$common[i], f$species[i]), f$taxon_id[i], "linkish name"),
      span(class = "why", L("spike_line", f$reports[i], f$observers[i], if (f$expected[i] < 10) num(f$expected[i], 1) else num(f$expected[i]))))))
  })
  output$northlist <- renderUI({
    d <- uobs(); d <- d[d$is_north & d$grade == "research", ]; d <- head(d[order(d$prior_all == 0, -as.numeric(d$date)), ], 6)
    if (!nrow(d)) return(p(class = "empty", L("no_north")))
    tags$ul(class = "facts", lapply(seq_len(nrow(d)), function(i) tags$li(
      go_link("sighting", name_of(d$parent[i], d$sp_common[i], d$species[i]), d$parent[i], "linkish name"),
      span(class = "why", L("north_line", paste0(fmt_date(d$date[i], lang), ", ", d$place[i]), num(d$lat[i], 2))),
      if (d$one[i]) span(class = "why", seen_in(d[i, ])))))
  })

  # ---- Map
  sea <- reactive(input$sea %||% "temp")
  # The days that can be shown, and the one to start on. This changes only when the days do, so that
  # new sightings arriving do not reset the slider while someone is playing it.
  sea_days <- reactiveVal()
  observe({
    # A week of chlorophyll is shown on its middle day. Weeks lost to cloud stay in the list, so that the map shows the gap.
    d <- as.Date(switch(sea(), temp = colnames(DATA()$maps), heat = colnames(DATA()$heat$duration), chl = format(DATA()$chl$weeks$from + 3), bloom = colnames(DATA()$water$bloom$maps)))
    d <- d[d >= CFG$event_start - 27]
    if (sea() %in% c("temp", "bloom")) d <- d[d >= CFG$event_start]
    sea_days(if (length(d)) list(days = d, start = if (sea() == "bloom") d[which.min(abs(as.numeric(d - today_ca())))] else max(d)))
  }, priority = 10)
  sea_now <- reactive({ s <- req(sea_days()); s$days[which.min(abs(as.numeric(s$days - as.Date(req(input$day)))))] })
  output$day_ui <- renderUI({
    s <- sea_days(); if (is.null(s)) return(NULL)
    # The player itself is in www/map.js: it moves the slider from its first to its last day
    field <- function(id, label, x) div(class = "form-group", tags$label(class = "control-label", `for` = id, label), x)
    pick  <- function(id, day) tags$input(type = "date", id = id, class = "form-control", min = format(min(s$days)), max = format(max(s$days)), value = format(day))
    tagList(
      div(class = "player", tags$button(type = "button", id = "play", `data-play` = L("play"), `data-pause` = L("pause"), L("play")),
        sliderInput("day", L("map_date"), min(s$days), max(s$days), s$start, step = 1, timeFormat = "%Y-%m-%d", width = "100%", ticks = FALSE)),
      tags$details(class = "tbl", tags$summary(L("anim")), div(class = "inline",
        field("from_day", L("anim_from"), pick("from_day", min(s$days))), field("to_day", L("anim_to"), pick("to_day", max(s$days))),
        field("speed", L("anim_speed"), tags$select(id = "speed", class = "form-select", tags$option(value = "slow", L("anim_slow")),
          tags$option(value = "normal", selected = NA, L("anim_normal")), tags$option(value = "fast", L("anim_fast")))),
        tags$button(type = "button", id = "all_days", L("anim_reset")))))
  })
  output$sea_note <- renderUI(if (sea() != "none" && is.null(sea_days())) tags$p(class = "sub warn", L("no_layer")) else if (sea() == "bloom") tags$p(class = "sub warn", L("bloom_warn")))
  # The last real toxin test in the chosen place, up to the day shown, to set against the model
  real_test <- function(day) {
    if (is.null(pier())) return(NULL)
    t <- last_toxin(pier(), day); if (is.null(t)) return(div(class = "real", L("test_no")))
    v <- num(t$toxin, 2)
    div(class = "real", tags$b(L("test_real", if (t$toxin == 0) L("test_zero") else if (t$toxin > WATER$toxin) L("test_over", v) else L("test_under", v))),
      div(class = "when", paste0(t$name, ", ", fmt_date(t$date, lang, TRUE))))
  }
  output$sea_key <- renderUI({
    if (is.null(sea_days())) return(NULL)
    what <- sea(); day <- sea_now(); k <- SEA_KEYS[[what]]; full <- fmt_date(day, lang, TRUE); place <- region() %||% "coast"
    when <- switch(what, temp = full, bloom = { ahead <- DATA()$water$bloom$days$ahead[match(day, DATA()$water$bloom$days$date)]; if (ahead == 0) L("bloom_now", full) else L("bloom_ahead", full, fmt_date(day - ahead, lang)) },
      heat = { s <- DATA()$heat$share; s <- s[s$region == place & s$date == day, ]; tagList(full, if (nrow(s)) div(L("key_heat_share", L(place), num(100 * s$share), num(s$cells), num(s$of)))) },
      chl = { w <- DATA()$chl$places; w <- w[w$region == place & w$from == day - 3, ]; tagList(paste0(fmt_date(day - 3, lang), " \u2013 ", fmt_date(day + 3, lang, TRUE)), div(L("key_chl_seen", L(place), num(100 * w$seen)))) })
    div(class = paste("sea-key", what), div(class = "what", L(paste0("key_", what))),
      div(class = "bar", style = sprintf("background:linear-gradient(to right,%s)", paste(grDevices::colorRampPalette(k$ramp, space = "Lab")(25), collapse = ","))),
      div(class = "ends", lapply(k$ticks, function(x) span(if (x == "at_normal") L(x) else x))),
      if (what == "chl") div(class = "when", L("key_chl_gap")), div(class = "when", when), if (what == "bloom") real_test(day))
  })
  # Without fading: while the page is busy with charts, a fading map can keep a tile of the last zoom, with huge blurred names, under the new ones
  new_map <- function(base) leaflet(options = leafletOptions(minZoom = 5, maxZoom = 16, preferCanvas = TRUE, fadeAnimation = FALSE)) |>
    addMapPane("sea", 250) |> addMapPane("labels", 450) |> addMapPane("points", 460) |> add_base(base)
  output$map <- renderLeaflet({
    new_map(isolate(input$base)) |>
      addPolygons(data = PLACES$mpa, group = "mpa", color = "#14432a", weight = 1.2, opacity = .9, fillColor = "#14432a", fillOpacity = .06, label = ~name,
                  options = pathOptions(pane = "points")) |>
      addScaleBar("bottomright") |> fitBounds(-124.6, 32.5, -117, 42) |>
      htmlwidgets::onRender("function(el, x, d) { seaMap(this, d); }", list(land = LAND, opacity = .82))
  })
  observeEvent(input$base, add_base(leafletProxy("map"), input$base), ignoreInit = TRUE)
  observe({
    req(input$tab == "now")
    session$sendCustomMessage("sea", if (is.null(sea_days())) list(src = "") else sea_day(sea(), sea_now(), DATA()))
  })
  # A map can only be drawn on once it is in the page, which takes a moment after its tab is opened. It reports what it shows as soon as it is there.
  there <- reactiveValues(); on_map <- function(id) { req(there[[id]]); leafletProxy(id) }
  lapply(c("map", "dead_map"), function(id) observeEvent(input[[paste0(id, "_bounds")]], there[[id]] <- TRUE, once = TRUE))
  observe({ m <- on_map("map"); on <- input$show; for (g in LAYERS) if (g %in% on) showGroup(m, g) else hideGroup(m, g) })
  # Outline the strip of coast that the records come from, and zoom to it: once for each choice of place, so that someone who
  # comes back to a map finds it as they left it. zoom_to$map and zoom_to$dead_map take a point to zoom to, with a radius in km.
  # `ring` marks that point, because a sighting looks like its neighbours. Clusters have a number. It is drawn last, on top of the dots.
  zoom_to <- reactiveValues(); fitted <- new.env()
  fit_map <- function(id, tab) observe({
    req(input$tab == tab); m <- on_map(id); key <- region() %||% "all"; z <- zoom_to[[id]]
    if (!identical(fitted[[id]], key)) {
      fitted[[id]] <- key; clearGroup(clearGroup(m, "place"), "chosen"); b <- c(-124.6, 32.5, -117, 42)
      if (key != "all") { a <- PLACES$strips[PLACES$strips$key == key, ]; b <- unname(sf::st_bbox(a)); o <- pathOptions(interactive = FALSE)
        addPolygons(m, data = a, group = "place", fill = FALSE, color = "#fff", weight = 4.5, opacity = .85, options = o) |>
          addPolygons(data = a, group = "place", fill = FALSE, color = "#191919", weight = 1.5, opacity = .9, options = o) }
      if (is.null(z)) fitBounds(m, b[1], b[2], b[3], b[4])
    }
    if (!is.null(z)) { zoom_to[[id]] <- NULL; r <- max(3, 1.25 * z$km) / 111; w <- r / cos(z$lat * pi / 180); fitBounds(m, z$lon - w, z$lat - r, z$lon + w, z$lat + r); clearGroup(m, "chosen")
      if (isTRUE(z$ring)) for (k in 1:2) addCircleMarkers(m, z$lon, z$lat, radius = 14, group = "chosen", fill = FALSE, color = c("#fff", "#191919")[k], weight = c(6.5, 3)[k], opacity = 1, options = pathOptions(pane = "points", interactive = FALSE)) }
  }, priority = -1)
  fit_map("map", "now"); fit_map("dead_map", "dead")

  e <- function(x) htmlEscape(as.character(x))
  POPUP <- popupOptions(autoPanPaddingTopLeft = c(12, 130), maxWidth = 260)     # pop-ups open below the colour legend
  popup <- function(d, name, head) {
    paste0("<strong>", e(name), "</strong><br>", e(head), "<br>", e(fmt_date(d$date, lang, TRUE)),
      ifelse(d$obscured, paste0("<br>", e(L("obscured"))), ifelse(is.na(d$place), "", paste0("<br>", e(d$place)))),
      ifelse(is.na(d$ssta), "", paste0("<br>", e(L("popup_ssta", signed(d$ssta))))),
      "<br><a target='_blank' rel='noopener' href='", e(d$uri), "'>", e(L("popup_open")), "</a>")
  }
  # Dead animals, for both maps. Clusters carry the same numbers here as in the lists. A click on one opens its details (R/server_details.R).
  add_points <- function(m, x, group, rad, name, ...) if (!nrow(x)) m else
    addCircleMarkers(m, data = x, lng = ~lon, lat = ~lat, radius = rad, group = group, label = name, options = pathOptions(pane = "points", base = rad), stroke = TRUE, opacity = 1, ...)
  draw_dead <- function(id) {
    m <- on_map(id); d <- dead(); d <- d[!is.na(d$lat) & d$group != "other", ]; hot <- d$species %in% flagged()$species; nm <- name_of(d$taxon_id, d$common, d$sci)
    for (g in c("cluster", "dead", "spike")) m <- clearGroup(m, g)
    # Rings first, so that the dots stay on top of them. www/map.js keeps them at their true size.
    z <- clusters(); if (!is.null(z)) { z$i <- seq_len(nrow(z)); z <- z[order(-z$km), ]
      m <- m |> addCircleMarkers(z$lon, z$lat, radius = 9, group = "cluster", fill = FALSE, color = "#fff", weight = 5.5, opacity = .85, options = pathOptions(pane = "points", km = z$km, interactive = FALSE)) |>
        addCircleMarkers(z$lon, z$lat, radius = 9, layerId = paste0("ring-", z$i), group = "cluster", color = "#7f1d1d", weight = 2.5, opacity = 1, dashArray = ifelse(nzchar(z$caution), "5 5", ""), fillColor = "#7f1d1d", fillOpacity = .06, label = paste0(z$i, ": ", z$name), options = pathOptions(pane = "points", km = z$km)) }
    m <- m |> add_points(d[!hot, ], "dead", 3, nm[!hot], popup = popup(d[!hot, ], nm[!hot], L("popup_dead")), popupOptions = POPUP, color = "#fff", weight = .8, fillColor = "#4d4d4d", fillOpacity = .85) |>
      add_points(d[hot, ], "spike", 4.5, nm[hot], popup = popup(d[hot, ], nm[hot], L("lg_spike")), popupOptions = POPUP, color = "#fff", weight = 1, fillColor = "#d9480f", fillOpacity = .95)
    if (!is.null(z)) { z <- z[order(-z$i), ]; m <- addMarkers(m, z$lon, z$lat, layerId = paste0("cluster-", z$i), group = "cluster", icon = number_icon(z$i), label = paste0(z$i, ": ", z$name),
      options = markerOptions(alt = paste0(L("cl_number", z$i), ": ", z$name), zIndexOffset = 1000 * (nrow(z) - z$i))) }
    m
  }
  observe({ req(input$tab == "now"); draw_dead("map") })
  observe({
    req(input$tab == "now"); m <- on_map("map"); u <- confirmed(uobs()); u <- u[!is.na(u$lat) & (u$is_north | u$status %in% NEW), ]
    m |> clearGroup("unusual") |> add_points(u, "unusual", 4.5, name_of(u$parent, u$sp_common, u$species), layerId = paste0("sighting-", num2id(u$id)), color = "#1b64be", weight = 2.5, fillColor = "#fff", fillOpacity = 1)
  })
  output$dead_map <- renderLeaflet(new_map("light") |> addScaleBar("bottomright") |> fitBounds(-124.6, 32.5, -117, 42) |> htmlwidgets::onRender("function(el) { trueSize(this); }"))
  observe({ req(input$tab == "dead"); draw_dead("dead_map") })
  # Water samples: the latest at each site
  observe({
    req(input$tab == "now"); m <- on_map("map") |> clearGroup("beach") |> clearGroup("pier")
    add <- function(m, x, group, shape, name, text) if (!NROW(x)) m else addMarkers(m, x$lon, x$lat, group = group, label = name, options = markerOptions(alt = paste0(L(paste0("lg_", group)), ": ", name)),
      popup = paste0("<strong>", e(name), "</strong><br>", text), popupOptions = POPUP, icon = sample_icon(shape, x$over, x$date < today_ca() - WATER$old_days))
    b <- latest_beach(); k <- latest_pier()
    m |> add(b, "beach", "drop", b$name, if (NROW(b)) paste0(ifelse(is.na(b$spot), "", paste0(e(b$spot), "<br>")), "<b>", ifelse(b$over, L("beach_over"), L("beach_ok")), "</b><br>",
        e(L("latest", fmt_date(b$date, lang, TRUE))), ifelse(b$date < today_ca() - WATER$old_days, paste0(". ", L("old_test")), ""), "<br>", e(count_txt(b)))) |>
      add(k, "pier", "diamond", k$name, if (NROW(k)) paste0("<b>", ifelse(k$over, L("pier_over"), L("pier_ok")), "</b>",
        ifelse(is.na(k$algae), "", paste0("<br>", e(L("pier_algae", num(k$algae), fmt_date(k$algae_date, lang, TRUE))))),
        ifelse(is.na(k$toxin), "", paste0("<br>", e(L("pier_toxin", num(k$toxin, 2), fmt_date(k$toxin_date, lang, TRUE)))))))
  })

  # ---- Deaths
  rate <- reactive(weekly_rate(reports(), effort(), input$group,
    CFG$event_start, today(), region()))
  wide <- function(id) { w <- session$clientData[[paste0("output_", id, "_width")]]; if (isTRUE(w > 0)) w else 900 }       # pixels
  output$rate <- renderPlotly({ validate(need(any(!is.na(rate()$now)), L("no_data"))); chart_rate(rate(), L, lang, wide("rate")) })
  output$rate_tbl <- renderUI({ d <- rate()[order(-as.numeric(rate()$date)), ]
    plain_table(setNames(data.frame(fmt_date(d$date, lang, TRUE), num(d$now, 1), num(d$mid, 1), paste(num(d$lo, 1), "–", num(d$hi, 1))),
      c(L("c_date"), L("c_now"), L("c_normal"), L("c_range"))), 2:4) })
  TOP_CLUSTERS <- 5; TOP_NOTES <- 12
  cluster_items <- function(z, k, text) tags$ol(class = "facts ranked", lapply(k, function(i) tags$li(
    span(class = "big", z$times[i]), tags$button(type = "button", class = "linkish name", `data-open` = paste0("cluster-", i), span(class = "no", i), span(class = "nm", z$name[i])),
    span(class = "why", text[i]), if (nzchar(z$caution[i])) span(class = "caution", z$caution[i]))))
  no_cluster <- function() p(class = "empty", L("cl_none"), L("cl_rule", CLUSTER$min_n, CLUSTER$min_ratio))
  output$clusters <- renderUI({ z <- clusters(); if (is.null(z)) return(no_cluster()); cluster_items(z, seq_len(nrow(z)), z$text) })
  output$cluster_list <- renderUI({ z <- clusters(); if (is.null(z)) return(no_cluster()); n <- nrow(z)
    tagList(cluster_items(z, seq_len(min(TOP_CLUSTERS, n)), L("cl_short", num(z$n), z$km, fmt_date(z$from, lang), fmt_date(z$to, lang))), if (n > TOP_CLUSTERS) p(class = "sub", L("cl_more", TOP_CLUSTERS, n))) })
  # The same numbers as on the first page
  output$dead_count <- renderUI({ d <- animals(); p(tags$b(L("dead_count", num(nrow(d)), num(length(unique(d$user))), num(NROW(clusters())))), if (anyNA(d$lat)) L("dead_mapped", num(sum(!is.na(d$lat))))) })
  output$clusters_tbl <- renderUI({ z <- clusters(); some(z)
    plain_table(setNames(data.frame(z$what, paste0(z$where, " (", reg(z$area), ")"), z$km, num(z$n), num(z$expected, 1), ifelse(z$top == 0, "\u2013", num(z$ratio, 1)), num(z$people), num(z$busiest), num(z$repeats),
      paste(fmt_date(z$from, lang), "\u2013", fmt_date(z$to, lang)), ifelse(z$maybe_same, L("cw_same"), ifelse(z$one_person, L("cw_one"), ""))),
      c(L("c_what"), L("c_where"), L("c_within"), L("c_dead"), L("c_expected"), L("c_ratio"), L("c_observers"), L("c_busiest"), L("c_repeats"), L("c_dates"), L("cl_warn"))), 3:9) })
  # Notes that tell of 10 or more dead animals, or of many: one row for each person and day
  told_txt <- function(d) ifelse(is.na(d$told), L("nt_many"), L("nt_plus", num(d$told)))
  notes <- reactive({ d <- animals(); d <- d[d$told %in% 10:5000 | d$many, ]; d <- d[order(-ifelse(is.na(d$told), 0, d$told), -as.numeric(d$date)), ]; d[!duplicated(d[c("user", "date")]), ] })
  output$notes <- renderUI({
    d <- notes(); if (!nrow(d)) return(p(class = "empty", L("nt_none"))); nm <- name_of(d$taxon_id, d$common, d$sci); where <- ifelse(is.na(d$town), with_county(place_txt(d)), d$town)
    items <- function(k) tags$ul(class = "facts", lapply(k, function(i) tags$li(span(class = "big", told_txt(d[i, ])),
      tags$a(class = "name", href = d$uri[i], target = "_blank", rel = "noopener", nm[i]), span(class = "why", paste(c(where[i][nzchar(where[i])], fmt_date(d$date[i], lang, TRUE)), collapse = ", ")))))
    tagList(items(seq_len(min(TOP_NOTES, nrow(d)))), if (nrow(d) > TOP_NOTES) tags$details(class = "tbl", tags$summary(L("nt_all", nrow(d))), items((TOP_NOTES + 1):nrow(d))))
  })
  often <- reactive({ s <- spikes(); if (identical(input$sp_show, "often")) s[s$flag, ] else s })
  output$sp_rule <- renderUI(p(tags$b(L("sp_count", NROW(flagged()), NROW(spikes()))), L("sp_rule", CFG$min_reports, CFG$min_observers, CFG$min_ratio)))
  output$species <- renderPlotly({
    s <- often(); validate(need(NROW(s) > 0, L(if (NROW(spikes())) "sp_none" else "no_data"))); s <- s[order(-s$flag, -s$reports), ]; s <- head(s, max(15, sum(s$flag))); s$dead <- count_dead(s$species)
    s$label <- name_of(s$taxon_id, s$common, s$species); chart_species(s, L, wide("species")) })
  species_frame <- reactive({ s <- often(); some(s)
    setNames(data.frame(name_of(s$taxon_id, s$common, s$species), grp(s$group), num(count_dead(s$species)), s$reports, s$observers, num(s$expected, 1),
      ifelse(is.na(s$ratio), "–", num(s$ratio, 1)),
      ifelse(is.na(s$lo), "–", paste(num(s$lo, 1), "–", ifelse(is.finite(s$hi), num(s$hi, 1), "∞"))),
      ifelse(s$flag, L("c_yes"), L("c_no"))),
      c(L("c_species"), L("c_group"), L("c_dead"), L("c_reports"), L("c_observers"), L("c_expected"), L("c_ratio"), L("c_ci"), L("c_flag"))) })
  output$species_tbl <- renderUI(plain_table(species_frame(), 3:8))
  output$groups <- renderUI({ g <- group_rates(reports(), effort(), window(), region())
    plain_table(setNames(data.frame(grp(g$group), num(as.integer(table(factor(animals()$group, g$group)))), num(g$reports), paste(num(g$min0), "–", num(g$max0)),
      num(g$now, 1), num(g$normal, 1), ifelse(is.na(g$ratio), "–", num(g$ratio, 1)),
      ifelse(is.na(g$lo), "–", paste(num(g$lo, 1), "–", ifelse(is.finite(g$hi), num(g$hi, 1), "∞")))),
      c(L("c_group"), L("c_dead"), L("c_reports"), L("c_before"), L("c_now"), L("c_normal"), L("c_ratio"), L("c_ci"))), 2:8) })

  link <- function(uri, label) sprintf('<a href="%s" target="_blank" rel="noopener">%s</a>', htmlEscape(uri, TRUE), label)
  open_link <- function(url) sprintf('<a href="%s" target="_blank" rel="noopener" aria-label="%s">%s</a>', htmlEscape(url, TRUE), L("popup_open"), L("open"))      # short, for tables
  dt <- function(d, link_col) datatable(d, rownames = FALSE, escape = if (link_col[1]) -link_col else TRUE, selection = "none",
    options = list(pageLength = 10, dom = "ftip", scrollX = TRUE,
      columnDefs = list(list(className = "dt-nowrap", targets = unique(c(0, link_col - 1, which(vapply(d, function(x) all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)), TRUE)) - 1)))),
      language = if (lang == "es") list(search = "Buscar:", info = "_START_ a _END_ de _TOTAL_", infoEmpty = "0", zeroRecords = "Sin resultados",
        infoFiltered = "", paginate = list(previous = "Anterior", `next` = "Siguiente")) else list(infoFiltered = "")))
  place_txt <- function(d) ifelse(d$obscured, L("obscured"), ifelse(is.na(d$place), "", d$place))
  output$rec_sub <- renderUI({ d <- listed(); p(class = "sub", L("rec_sub", num(nrow(d)), num(length(unique(d$user))), num(sum(!is.na(d$rep_of))))) })
  remark <- function(d) { m <- num(d$rep_m); days <- num(d$rep_min / 1440)
    dup <- ifelse(d$rep_self, ifelse(is.na(d$rep_min), L("rm_self0", m), L("rm_self", m, num(ceiling(d$rep_min)))), ifelse(d$rep_min == 0, L("rm_other0", m), L("rm_other", m, days)))
    dup <- ifelse(is.na(d$rep_of), "", link(paste0("https://www.inaturalist.org/observations/", num2id(d$rep_of)), htmlEscape(dup)))
    said <- ifelse(d$told %in% 10:5000 | d$many, htmlEscape(L("rm_told", told_txt(d))), ""); paste0(dup, ifelse(nzchar(dup) & nzchar(said), "<br>", ""), said) }
  num2id <- function(x) formatC(x, format = "f", digits = 0, big.mark = "")
  output$records <- renderDT({ d <- listed(); some(d); d <- d[order(-as.numeric(d$date)), ]
    dt(setNames(data.frame(as.character(d$date), name_of(d$taxon_id, d$common, d$sci), grp(d$group), reg(d$area), place_txt(d),
      ifelse(is.na(d$ssta), "", signed(d$ssta)), ifelse(d$grade == "research", L("research"), L("needs_id")), remark(d), open_link(d$uri)),
      c(L("c_date"), L("c_species"), L("c_group"), L("c_area"), L("c_place"), L("c_ssta"), L("c_grade"), L("c_remarks"), L("c_link"))), 8:9) })
  csv <- function(d) d[intersect(c("id", "uri", "date", "region", "area", "place", "taxon_id", "sci", "rank", "common", "group", "lat", "lon", "obscured", "ssta", "user", "grade"), names(d))]
  output$dl_dead <- downloadHandler(function() paste0("el-nino-watch-dead-", today(), ".csv"),
    function(file) { d <- if (is.null(only())) dead() else listed(); write.csv(cbind(csv(d), data.frame(time = d$time, town = d$town, possible_duplicate_of = num2id(d$rep_of), duplicate_by_same_person = d$rep_self, duplicate_metres = round(d$rep_m), duplicate_minutes = round(d$rep_min, 1),
      dead_in_note = d$told, note_says_many = d$many)), file, row.names = FALSE, na = "") })

  # ---- Unusual sightings
  SHOW <- 12
  output$cards <- renderUI({
    u <- unusual(); if (is.null(u)) return(p(class = "empty", L("no_unusual"), if (identical(input$rg_show, "north")) L("rg_rule_north", BEYOND) else if (identical(input$rg_show, "new")) L("rg_rule_new") else L("rg_rule", CFG$rare_max)))
    k <- head(u, SHOW)
    tagList(
      tags$ul(class = "cards", lapply(seq_len(nrow(k)), function(i) { x <- k[i, ]; nm <- name_of(x$parent, x$sp_common, x$species)
        tags$li(class = "sp",
          div(class = "pic", if (!is.na(x$photo) && !is.na(x$photo_license)) tags$img(src = x$photo, alt = nm, loading = "lazy")
            else tags$a(href = x$uri, target = "_blank", rel = "noopener", L("popup_open")), span(class = "where", L(x$region))),
          div(class = "body",
            tags$h3(tags$a(href = x$uri, target = "_blank", rel = "noopener", nm)),
            if (nm != x$species) span(class = "sci", x$species),
            tags$ul(class = "flags", if (x$any_north) tags$li(class = "north", L("s_north")),
              tags$li(class = if (x$status == "rare") NULL else "first", L(paste0("s_", x$status))), tags$li(class = if (x$one) "one" else "many", seen_in(x))),
            tags$p(L("card_seen", if (x$n == 1) L("n_record1") else L("n_records", x$n),
                  if (x$people == 1) L("n_person1") else L("n_people", x$people), fmt_date(x$latest, lang))),
            tags$p(class = "k", L("card_earlier")),
            tags$dl(tags$dt(L("card_here", L(x$region))), tags$dd(num(x$prior_here)), tags$dt(L("card_rest")), tags$dd(num(x$prior_all - x$prior_here)),
              if (!is.na(x$gbif)) tagList(tags$dt(L("card_gbif", L(x$region))), tags$dd(num(x$gbif)))),
            if (!is.na(x$q50)) tags$dl(tags$dt(L("card_range")), tags$dd(lat_span(x$q25, x$q75)), if (!is.na(x$top)) tagList(tags$dt(L("card_far")), tags$dd(far_txt(km_north(x$top, x$q50))))),
            if (nzchar(no_map(x$map))) tags$p(class = "nomap", no_map(x$map)) else if (x$map == "edge") tags$dl(tags$dt(L("card_map")), tags$dd(L("map_ends", lat_span(x$map_north, digits = 1))), if (beyond_map(km_north(x$top, x$map_north))) tagList(tags$dt(L("card_beyond")), tags$dd(tags$b(far_txt(km_north(x$top, x$map_north)))))),
            if (!is.na(x$ssta)) tags$dl(tags$dt(L("card_water")), tags$dd(paste(signed(x$ssta), "°C"))),
            tags$button(type = "button", class = "linkish", `data-open` = paste0("sighting-", num2id(x$id)), `aria-label` = paste0(L("det_open"), ": ", nm), L("det_open")),
            if (!is.na(x$photo) && !is.na(x$photo_license)) div(class = "credit", x$photo_by)))
      })),
      if (nrow(u) > SHOW) p(class = "sub", L("more", SHOW, nrow(u))))
  })
  output$rg_count <- renderUI({ u <- unusual(); if (!is.null(u)) p(tags$b(L(if (nrow(u) == 1) "rg_count1" else "rg_count", num(nrow(u))))) })
  observe({ u <- uobs(); u <- u[!duplicated(u$parent), ]; nm <- name_of(u$parent, u$sp_common, u$species); o <- order(nm); now <- isolate(input$rg_one)
    updateSelectInput(session, "rg_one", choices = setNames(c("all", u$parent[o]), c(L("rg_every"), nm[o])), selected = if (isTRUE(now %in% u$parent)) now else "all") })
  output$unusual <- renderDT({ u <- unusual(); some(u)
    dt(setNames(data.frame(name_of(u$parent, u$sp_common, u$species), u$species, reg(u$region),
      paste0(why(u$status), ifelse(u$any_north, paste0("; ", L("s_north")), ""), ifelse(u$any_beyond, paste0("; ", L("s_beyond")), "")), seen_in(u),
      u$n, u$people, u$prior_here, as.character(u$latest), open_link(u$uri)),
      c(L("c_species"), "Taxon", L("c_region"), L("c_why"), L("c_seen_in"), L("c_records"), L("c_observers"), L("c_prior"), L("c_date"), L("c_link"))), 10) })
  output$dl_unusual <- downloadHandler(function() paste0("el-nino-watch-unusual-", today(), ".csv"),
    function(file) { u <- uobs(); write.csv(cbind(csv(u), u[c("status", "is_north", "prior_here", "prior_all", "gbif")], one_place_only = u$one, possible_vagrant = u$stray, known_from_south = u$from_south,
      range_lat_25 = u$q25, range_lat_centre = u$q50, range_lat_75 = u$q75, range_squares = u$cells, km_north_of_centre = round(u$km_north), iucn_map_north_edge = u$map_north, km_north_of_iucn_map = round(pmax(0, u$km_map))), file, row.names = FALSE, na = "") })
  # Where these species usually live: one row for each species, at its northernmost sighting in this place and period
  far_txt <- function(km) { v <- num(abs(round(km, -1))); ifelse(is.na(km), "", ifelse(km < 0, L("km_south", v), L("km_north", v))) }
  far <- reactive({ u <- unusual(); if (is.null(u)) return(NULL); u <- u[order(-u$top), ]; u <- u[!duplicated(u$parent), ]; u$km <- km_north(u$top, u$q50); u$km_map <- km_north(u$top, u$map_north); u$label <- name_of(u$parent, u$sp_common, u$species); u[order(-u$km), ] })
  output$ranges_text <- renderUI({ d <- far(); req(d); if (is.null(DATA()$ranges)) return(p(class = "empty", L("src_none"))); k <- !is.na(d$km); if (!any(k)) return(p(class = "empty", L("rr_none"))); m <- !is.na(d$map_north); u <- unusual()
    tagList(p(L("rr_north", num(length(unique(u$parent[u$any_north])))), if (any(m)) L("rr_beyond", BEYOND, num(length(unique(u$parent[u$any_beyond]))), num(sum(m)))), p(class = "sub", if (sum(k) > FAR) L("rr_first", FAR, num(sum(k))), if (any(!k)) L("rr_few", num(sum(!k))))) })
  FAR <- 15
  output$ranges <- renderPlotly({ d <- far(); some(d); d <- d[!is.na(d$km), ]; some(d); d <- head(d, FAR); d$tag <- far_txt(d$km)
    k <- if (is.null(region())) "south" else if (local()) CFG$areas$region[CFG$areas$key == region()] else region(); from <- RANGE$edge[[k]]; chart_ranges(d, L, wide("ranges"), c(from, if (is.null(region())) 42 else min(c(42, RANGE$edge[RANGE$edge > from])))) })
  output$ranges_tbl <- renderUI({ d <- far(); d <- d[!is.na(d$km), ]; req(NROW(d) > 0)
    plain_table(setNames(data.frame(d$label, reg(d$region), lat_span(d$q25, d$q75), lat_span(d$q50), lat_span(d$top, digits = 1), far_txt(d$km), ifelse(d$map == "edge", lat_span(d$map_north, digits = 1), no_map(d$map, short = TRUE)), ifelse(beyond_map(d$km_map), far_txt(d$km_map), "")), c(L("c_species"), L("c_region"), L("rr_bar"), L("rr_centre"), L("rr_dot"), L("card_far"), L("rr_edge"), L("card_beyond"))), 3:8) })
  output$needs_id <- renderDT({ d <- uobs(); d <- d[d$grade != "research", ]; some(d)
    d <- d[order(match(d$status, c("new_ca", "new_region", "surge", "rare")), -as.numeric(d$date)), ]
    dt(setNames(data.frame(as.character(d$date), name_of(d$parent, d$sp_common, d$species), d$species, reg(d$area),
      why(d$status), open_link(d$uri)),
      c(L("c_date"), L("c_species"), "Taxon", L("c_area"), L("c_why"), L("c_link"))), 6) })

  # ---- More and less common: living animals and seaweeds, by kind and by species
  site_counts <- reactive(if (!is.null(DATA()$seen) && months_in(window(), DATA()$seen_done)) seen_by_site(DATA()$seen, window(), peers = DATA()$peers, new = DATA()$new))
  sites <- reactive(if (is.null(region())) CFG$areas$key else if (local()) region() else CFG$areas$key[CFG$areas$region == region()])
  members <- function(g) if (length(g) > 1) g else switch(g %||% "all", all = names(PEERS), sea = SEA_LIFE, g)      # the animal groups behind a choice
  picked <- reactive({ k <- DATA()$kinds; k[k$group %in% members(input$ch_group), ] })
  # Never seen on these dates before, or not seen at all now: there is no exact ratio, so use the end of its interval
  with_times <- function(d) { d$times <- ifelse(d$before == 0, d$lo, ifelse(d$people == 0, d$hi, d$ratio)); t <- times_text(d$times)
    d$tag <- ifelse(d$before == 0, L("at_least", t), ifelse(d$people == 0, L("at_most", t), t)); d$short <- paste0(ifelse(d$before == 0, ">", ifelse(d$people == 0, "<", "")), t); d }      # `short` for phones
  TOP <- 12
  to <- function(a, b) if (a == b) a else L("n_to_n", a, b)      # "64 to 94", or one number when both look the same
  wait <- function() validate(need(site_counts(), L("ch_wait")))      # one message in each panel

  # Kinds of marine life, such as loons or kelps. `key` starts the names of the three results in R/i18n.R.
  kind_name <- function(k) vapply(k, function(x) L(paste0("l_", x)), "", USE.NAMES = FALSE)
  say <- function(d, k, key = "ch_") { x <- d[d$change == k, ]; if (k == "less") x <- x[rev(seq_len(nrow(x))), ]; if (nrow(x)) p(tags$b(paste0(L(paste0(key, k)), ":")), paste0(paste0(x$label, " (", x$tag, ")", collapse = ", "), ".")) }
  kinds_table <- function(d, key = "ch_", without = NULL) {      # one column for each year; `without` is one more column of numbers
    year <- year_names(window())
    t <- data.frame(d$label, num(d$y4), num(d$y3), num(d$y2), num(d$y1), num(d$people), d$tag); if (!is.null(without)) t$without <- without; t$change <- vapply(d$change, function(k) L(paste0(key, k)), "")
    plain_table(setNames(t, c(L("c_life"), rev(year), L("c_ratio"), if (!is.null(without)) L("c_without"), L("c_change"))), seq(2, ncol(t) - 1))
  }
  # Here records without a species name count too. Everything about single species leaves them out.
  kind_counts <- reactive({ req(site_counts()); D <- DATA(); seen_by_site(rbind(D$seen, D$loose), window(), peers = setNames(unname(PEERS[D$every$group]), D$every$taxon_id), new = D$new) })
  kinds_of <- function(g) { k <- DATA()$every; k <- k[k$group %in% members(g), ]; setNames(k$life, k$taxon_id) }
  life_changes <- function(of) {
    d <- find_changes(kind_counts(), sites(), of); d <- with_times(d[pmax(d$people, d$expected) >= CFG$min_reports, ])      # below that, the ratio jumps about
    d$label <- kind_name(d$life); d[order(-d$times), ]
  }
  by_life <- reactive({ req(site_counts()); life_changes(kinds_of(input$ch_group)) })
  output$lf_text <- renderUI({ wait(); d <- by_life(); some(d); u <- num(range(colSums(usual_changes(kind_counts(), sites(), of = kinds_of(input$ch_group)))))
    tagList(p(tags$b(if (any(d$change != "same")) L("lf_text", num(sum(d$change != "same")), num(nrow(d))) else L("lf_none")), L("lf_usual", to(u[1], u[2]))), say(d, "more"), say(d, "less"), p(class = "sub", L("lf_rule"))) })
  output$life <- renderPlotly({ d <- by_life(); some(d); i <- seq_len(nrow(d)); chart_life(d[d$change != "same" | i <= TOP | i > nrow(d) - TOP, ], L, wide("life")) })
  output$life_tbl <- renderUI({ d <- by_life(); some(d); tagList(p(class = "sub small", L("lf_table")), kinds_table(d)) })

  # Dead animals against living ones of the same kind, in the tab Deaths. The project's members look for dead animals
  # on purpose, so the same is counted once more without them. Seaweeds are never marked dead.
  dead_living <- reactive({ req(site_counts()); D <- DATA(); of <- kinds_of(setdiff(names(PEERS), "other")); r <- D$reports_area; m <- D$members; s <- rbind(D$seen, D$loose)
    list(all = dead_and_living(kind_counts(), r, of, window()),
      without = if (NROW(m)) dead_and_living(seen_by_site(s[!s$user %in% m$id, ], window()), r[!r$user %in% m$login, ], of, window())) })
  by_dead <- reactive({ d <- dead_changes(dead_living()$all, dead_living()$without, sites()); d <- with_times(d[pmax(d$people, d$expected) >= CFG$min_reports, ])
    d$label <- kind_name(d$life); d$tested <- if (is.null(d$without)) NULL else ifelse(is.finite(d$without), times_text(d$without), "\u2013"); d[order(-d$times), ] })
  output$dl_text <- renderUI({ wait(); d <- by_dead(); validate(need(nrow(d) > 0, L("dl_few"))); n <- num(count_changes(d)); u <- apply(usual_dead_changes(dead_living()$all, dead_living()$without, sites()), 1, range); u[] <- num(u)
    tagList(if (is.null(d$tested)) p(class = "caution", tags$b(L("dl_pending"))),
      p(tags$b(if (any(d$change != "same")) L("dl_text", n[1], n[2]) else L("lf_none")), L("ch_usual", to(u[1, "more"], u[2, "more"]), to(u[1, "less"], u[2, "less"]))), say(d, "more", "dl_"), say(d, "less", "dl_"),
      p(class = "sub", L("lf_rule"), if (!is.null(d$tested)) L("dl_members"))) })
  output$alive <- renderPlotly({ d <- by_dead(); req(nrow(d) > 0); d$note <- paste0("<br>", L("dl_alive"), ": ", num(d$alive), if (!is.null(d$tested)) paste0("<br>", L("c_without"), ": ", d$tested))
    chart_life(d[d$change != "same" | seq_len(nrow(d)) <= TOP, ], L, wide("alive"), "dl_", "dl_dead") })
  output$alive_tbl <- renderUI({ d <- by_dead(); req(nrow(d) > 0); tagList(p(class = "sub small", L("dl_table")), kinds_table(d, "dl_", d$tested)) })

  # Species. Those that too few people saw in the earlier years are left out: there is nothing to compare with. New arrivals are range shifts.
  shown <- reactive(setdiff(picked()$taxon_id, DATA()$new))
  changes <- reactive({
    req(site_counts())
    d <- find_changes(site_counts(), sites()); d <- with_times(d[d$taxon_id %in% shown(), ]); k <- DATA()$kinds; d <- cbind(d, k[match(d$taxon_id, k$taxon_id), c("sci", "common", "group")])
    d$label <- name_of(d$taxon_id, d$common, d$sci); twin <- d$label %in% d$label[duplicated(d$label)]; d$label[twin] <- paste0(d$label[twin], " (", d$sci[twin], ")")
    d[order(match(d$change, c("more", "less", "same")), -abs(d$people - d$expected)), ]      # the largest changes first
  })
  output$ch_text <- renderUI({ wait(); n <- table(factor(changes()$change, c("more", "less")))
    u <- apply(usual_changes(site_counts(), sites(), shown()), 1, range); u[] <- num(u)
    p(L("ch_text", L(region() %||% "coast"), num(n[["more"]]), num(n[["less"]])), L("ch_usual", to(u[1, "more"], u[2, "more"]), to(u[1, "less"], u[2, "less"])), if (max(n) > TOP) L("ch_top", TOP)) })
  output$changes <- renderPlotly({
    d <- changes(); d <- rbind(head(d[d$change == "more", ], TOP), head(d[d$change == "less", ], TOP)); validate(need(nrow(d) > 0, L("ch_none")))
    chart_changes(d[order(-d$times), ], L, wide("changes")) })
  output$changes_tbl <- renderUI({ d <- changes(); d <- d[d$change != "same", ]; some(d)
    plain_table(setNames(data.frame(d$label, ifelse(d$group == "other", L("g_seaweeds"), grp(d$group)), num(d$people), num(d$expected, 1), d$tag, paste(num(d$lo, 1), "\u2013", ifelse(is.finite(d$hi), num(d$hi, 1), "\u221e")), vapply(d$change, function(k) L(paste0("ch_", k)), "")),
      c(L("c_species"), L("c_group"), L("ch_people"), L("c_expected"), L("c_ratio"), L("c_ci"), L("c_change"))), 3:6) })

  # ---- Range shifts: southern and northern species, site by site
  by_site <- function(range) { req(site_counts()); k <- DATA()$kinds
    d <- group_by_site(site_counts(), k$taxon_id[k$range %in% range & k$group %in% members(input$bs_group)]); d$label <- reg(d$site); d[d$observers > 0 & d$expected > 0, ] }
  enough <- function(d) d[d$expected >= CFG$min_reports, ]      # below that, the ratio jumps about
  side_of <- function(side, at = CFG$areas$key) at[(CFG$areas$region[match(at, CFG$areas$key)] == "south") == (side == "south")]
  # Species of one range on one side of Point Conception, added up over the sites `at`. NULL where too few are expected
  one_side <- function(range, group, side, at = CFG$areas$key) { req(site_counts()); at <- side_of(side, at)
    d <- if (length(at)) range_by_group(site_counts(), DATA()$kinds, range, at, list(sum = members(group))); if (isTRUE(d$expected >= CFG$min_reports)) lapply(d[c("now", "lo", "hi")] / d$expected, times_text) }
  output$bs_text <- renderUI({ wait(); say <- function(range, side, key) { d <- one_side(range, input$bs_group, side); y <- one_side("both", input$bs_group, side); if (!is.null(d)) p(L(key, d$now, to(d$lo, d$hi)), if (!is.null(y)) L("bs_yard", y$now)) }
    tagList(say("southern", "north", "bs_south"), say("northern", "south", "bs_north")) })
  site_chart <- function(range, other, col, id) renderPlotly({ d <- enough(by_site(range)); some(d); chart_sites(d, L, col, wide(id), enough(by_site("both")), enough(by_site(other))) })
  output$sites_south <- site_chart("southern", "northern", NOW_COL, "sites_south")
  output$sites_north <- site_chart("northern", "southern", LESS_COL, "sites_north")
  output$sites_tbl <- renderUI({ d <- lapply(c("southern", "both", "northern"), by_site); ks <- intersect(CFG$areas$key, unlist(lapply(d, `[[`, "site"))); d <- lapply(d, function(x) { x <- x[match(ks, x$site), ]; data.frame(now_of(x), times_of(x)) })
    plain_table(setNames(data.frame(reg(ks), num(site_counts()$n[ks, 1, "all"]), d), c(L("c_site"), L("c_watchers"), L("c_south_now"), L("c_ratio"), L("c_both_now"), L("c_ratio"), L("c_north_now"), L("c_ratio"))), 2:8) })

  # Month by month since July: southern species north of Point Conception, northern species south of it
  by_month <- function(range, side) { req(DATA()$seen); d <- do.call(rbind, lapply(month_counts(DATA()), function(m) cbind(month = m$month, range_by_group(m$b, DATA()$kinds, range, side_of(side), list(sum = members(input$bs_group)))[-1]))); some(d); d }
  month_chart <- function(range, side, other, col, id) renderPlotly({ d <- enough(by_month(range, side)); some(d); chart_months(d, L, lang, col, wide(id), enough(by_month("both", side)), enough(by_month(other, setdiff(c("north", "south"), side)))) })
  output$months_south <- month_chart("southern", "north", "northern", NOW_COL, "months_south")
  output$months_north <- month_chart("northern", "south", "southern", LESS_COL, "months_north")
  output$months_tbl <- renderUI({ s <- by_month("southern", "north"); n <- by_month("northern", "south"); m <- as.POSIXlt(s$month)$mon + 1; yard <- function(side) { d <- by_month("both", side); d[d$expected < CFG$min_reports, -1] <- NA; times_of(d) }
    s[s$expected < CFG$min_reports, -1] <- NA; n[n$expected < CFG$min_reports, -1] <- NA
    plain_table(setNames(data.frame(paste(if (lang == "es") MONTHS_ES[m] else month.abb[m], format(s$month, "%Y")), now_of(s), times_of(s), yard("north"), now_of(n), times_of(n), yard("south")),
      c(L("c_month"), L("bm_south"), L("c_ratio"), L("bm_yard"), L("bm_north"), L("c_ratio"), L("bm_yard"))), 2:7) })

  # "826 (321)" and "2.6x above": sightings now and expected, and whether that is beyond every earlier year
  now_of <- function(d) ifelse(is.na(d$now), "\u2013", paste0(num(d$now), " (", num(d$expected), ")"))
  times_of <- function(d) ifelse(is.na(d$now), "\u2013", paste0(times_text(d$now / d$expected), ifelse(d$now > d$hi, " \u25b2", ifelse(d$now < d$lo, " \u25bc", ""))))

  # On the first page: southern fish, invertebrates and seaweeds north of Point Conception, in the chosen place
  output$north_more <- renderUI({
    d <- one_side("southern", "sea", "north", sites()); req(d); p(L(if (is.null(region())) "no_coast" else "no_place", d$now)) })

  # ---- Water quality
  beach <- reactive({ b <- DATA()$water$beaches; if (!is.null(b)) in_region(b) })
  pier  <- reactive({ k <- DATA()$water$piers; if (!is.null(k)) in_region(k) })
  latest_beach <- reactive({ b <- beach(); if (is.null(b)) return(NULL); b <- b[order(b$date, decreasing = TRUE), ]; b[!duplicated(b[c("county", "site")]), ] })
  latest_pier  <- reactive(latest_samples(pier()))
  count_txt <- function(b) { v <- function(x) ifelse(is.na(x), L("not_tested"), num(x)); L("beach_counts", v(b$enterococcus), v(b$fecal), v(b$total)) }
  pier_now <- reactive({ k <- pier(); k[in_window(k$date, window()), ] })
  # The station behind the summary on the first page: the highest toxin result, its date and its source
  output$piers_text <- renderUI({
    if (is.null(pier())) return(missing_data("water")); k <- pier_now(); if (!NROW(k)) return(NULL)      # then the chart says that there are no samples
    t <- k[!is.na(k$toxin), ]; if (!nrow(t)) return(p(tags$b(L("t_toxin_none")), L("bl_tests", 0, nrow(k))))
    top <- t[order(-t$toxin, -as.numeric(t$date))[1], ]; over <- unique(t$name[t$toxin > WATER$toxin])
    p(tags$b(L("bl_over", length(over), length(unique(t$name)))), if (top$toxin == 0) L("t_toxin_zero") else L("t_toxin_note", num(top$toxin, 2), top$name, fmt_date(top$date, lang, TRUE)), L("bl_tests", nrow(t), nrow(k)),
      tags$a(href = paste0("https://erddap.sccoos.org/erddap/tabledap/HABs-", top$site, ".html"), target = "_blank", rel = "noopener", L("bl_source", top$name)))
  })
  output$piers <- renderPlotly({ k <- pier_now(); validate(need(NROW(k) > 0, L("bl_none"))); chart_piers(k, L, lang, wide("piers")) })
  output$piers_tbl <- renderUI({
    k <- pier_now(); req(NROW(k) > 0); z <- latest_samples(k); n <- table(factor(k$site, z$site)); o <- tapply(sample_over(k), factor(k$site, z$site), sum)
    on <- function(v, d) ifelse(is.na(v), "\u2013", paste0(v, " (", fmt_date(d, lang), ")"))
    plain_table(setNames(data.frame(z$name, on(num(z$algae), z$algae_date), on(num(z$toxin, 2), z$toxin_date), mapply(function(a, b) L("n_of", a, b), o, n)),
      c(L("c_pier"), L("c_algae"), L("c_toxin"), L("c_overn"))), 2:4) })
  beach_now <- reactive({ b <- beach(); b[in_window(b$date, window()), ] })
  output$beach_text <- renderUI({
    b <- DATA()$water$beaches; if (is.null(b)) return(p(class = "empty", L("no_layer")))
    to <- function(k) fmt_date(max(b$date[b$source == k]), lang)
    tagList(p(class = "sub", L("be_sub", to("state")), if (any(b$source == "county")) L("be_cruz", to("county"))), p(class = "sub warn", L("be_swim"),
      tags$a(href = "https://www.waterboards.ca.gov/water_issues/programs/beaches/beach_water_quality/", target = "_blank", rel = "noopener", L("be_state")), " \u00b7 ",
      tags$a(href = "https://www.sdbeachinfo.com", target = "_blank", rel = "noopener", L("be_sd"))))
  })
  output$beach_areas <- renderUI({
    b <- beach_now(); if (!NROW(b)) return(p(class = "empty", L("be_none")))
    ks <- intersect(CFG$areas$key, b$area); f <- factor(b$area, ks); n <- as.vector(table(f)); o <- as.vector(tapply(b$over, f, sum))
    plain_table(setNames(data.frame(reg(ks), as.vector(tapply(paste(b$county, b$site), f, function(x) length(unique(x)))), num(n), paste0(num(o), " (", num(100 * o / n), "%)"),
      fmt_date(as.Date(tapply(as.numeric(b$date), f, max), origin = "1970-01-01"), lang, TRUE)), c(L("c_area"), L("c_sites"), L("c_tests"), L("c_share"), L("c_latest"))), 2:5) })
  output$beaches <- renderDT({
    b <- beach_now(); req(NROW(b) > 0); id <- paste(b$county, b$site); z <- b[order(b$date, decreasing = TRUE), ]; z <- z[!duplicated(z[c("county", "site")]), ]
    n <- table(id)[paste(z$county, z$site)]; o <- tapply(b$over, id, sum)[paste(z$county, z$site)]; z <- z[k <- order(-o / n, -o), ]
    dt(setNames(data.frame(z$name, ifelse(is.na(z$spot), "", z$spot), z$county, as.character(z$date), ifelse(z$over, L("beach_over"), L("beach_ok")), as.vector(o[k]), as.vector(n[k])),
      c(L("c_beach"), L("c_spot"), L("c_county"), L("c_latest"), L("c_result"), L("c_share"), L("c_tests"))), 0) })
  output$dl_beach <- downloadHandler(function() paste0("el-nino-watch-beach-tests-", today(), ".csv"),
    function(file) write.csv(beach_now()[c("county", "site", "name", "spot", "date", "region", "area", "lat", "lon", "enterococcus", "fecal", "total", "over", "source")], file, row.names = FALSE, na = ""))

  # ---- Ocean, and the details of a cluster or a sighting: two files that use everything defined above
  for (f in c("server_ocean", "server_details")) source(file.path("R", paste0(f, ".R")), local = TRUE, encoding = "UTF-8")
}

shinyApp(ui, server)
