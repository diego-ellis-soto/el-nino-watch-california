# nav.R - from a summary to the evidence behind it. The clicks themselves are handled in www/nav.js.
#
# A link says data-go="route" and, for one species or kind, data-arg="its id". Each route names
#   tab, at   the tab and the part of the page to show
#   set       filters the result needs. Without them the page would show something else than the summary counted
#   pick      the menu that takes the species or kind from the link
# Place and period always stay as they are. Any other filter is changed only when it is in the way.
ROUTES <- list(
  water    = list(tab = "ocean",  at = "p_water"),
  heat     = list(tab = "ocean",  at = "p_heat"),
  chl      = list(tab = "ocean",  at = "p_chl"),
  upwell   = list(tab = "ocean",  at = "p_upwell"),
  months   = list(tab = "ocean",  at = "p_months"),
  rain     = list(tab = "ocean",  at = "p_rain"),
  nino     = list(tab = "ocean",  at = "p_nino"),
  deaths   = list(tab = "dead",   at = "p_clusters"),
  often    = list(tab = "dead",   at = "p_species", set = list(sp_show = "often")),
  dead     = list(tab = "dead",   at = "p_one",     pick = "one_dead"),
  arrivals = list(tab = "range",  at = "p_unusual", set = list(rg_show = "new", rg_conf = TRUE, rg_one = "all")),
  shifts   = list(tab = "range",  at = "p_unusual", set = list(rg_show = "north", rg_one = "all")),
  sighting = list(tab = "range",  at = "p_unusual", set = list(rg_show = "all"), pick = "rg_one"),
  kind     = list(tab = "change", at = "p_kind",    pick = "one_kind"),
  toxin    = list(tab = "water",  at = "p_piers"),
  layer    = list(tab = "now",    at = "map_box",   pick = "sea"))      # a colour of the sea on the first map

# `now`: the filters as they are. `fits`: filters that may stay although they differ, because the result is visible anyway.
# Gives the tab, the part of the page and only the filters that must change. NULL for a route that does not exist.
route <- function(to, arg = NULL, now = list(), fits = character()) {
  r <- if (is.character(to) && length(to) == 1) ROUTES[[to]]; if (is.null(r)) return(NULL)
  want <- r$set; if (!is.null(r$pick) && length(arg) == 1) want[[r$pick]] <- as.character(arg)
  list(tab = r$tab, at = r$at, set = want[!names(want) %in% fits & !vapply(names(want), function(k) identical(now[[k]], want[[k]]), NA)])
}

TABS <- c("now", "dead", "range", "change", "ocean", "water", "about"); PERIODS <- c("event", "start", "60", "30")
# Place, period and tab from the address, so that the other language opens at the same place. Anything unknown is ignored.
asked_for <- function(qs, cfg = CFG) {
  q <- shiny::parseQueryString(if (is.null(qs)) "" else qs); one <- function(x, ok, none) if (length(x) == 1 && x %in% ok) x else none
  list(place = one(q$place, c("all", cfg$regions$key, cfg$areas$key), "all"), period = one(q$period, PERIODS, "start"), tab = one(q$tab, TABS, "now"))
}

# Address of a style or script file in www/. It ends in the file's checksum. Without that, browsers that had opened an earlier version of the
# app went on using the files they had saved, and the new page came out broken.
own_file <- function(f, dir = "www") paste0(f, "?v=", substr(tools::md5sum(file.path(dir, f)), 1, 8))
