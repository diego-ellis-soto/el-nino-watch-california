# config.R - everything that defines "the California coast", "marine" and "this El Niño".

CFG <- list(
  contact = c(name = "Diego Ellis Soto", email = "dellisso@ucsc.edu"),      # shown at the bottom of every page, never sent anywhere

  # iNaturalist -------------------------------------------------------------
  project_id    = 313723L,   # El Niño Watch California: 2026-2027
  project_start = as.Date("2026-10-01"),
  # Southern species began arriving in July 2026, before the campaign. "Earlier records"
  # therefore end on 30 June, or the first arrivals would count as already known here.
  event_start   = as.Date("2026-07-01"),
  # Snapshot Cal Coast polygons: the same three coastal regions as the DOB
  # (Oregon border - Pigeon Point - Point Conception - Mexico border).
  regions = data.frame(
    key = c("north", "central", "south"), place_id = c(133888L, 133886L, 133884L),
    lat_min = c(37.1757, 34.4481, 32.4), lat_max = c(42.01, 37.1757, 34.4481),
    stringsAsFactors = FALSE),
  # Local areas inside those regions, north to south: a box each, cut where the county lines meet
  # the shore. Records and people are both picked with the same box, so rates stay comparable.
  areas = read.table(header = TRUE, stringsAsFactors = FALSE, text = "
    key           region  lat_min lat_max lon_min  lon_max
    humboldt      north   40.00   42.10   -126     -121
    mendocino     north   38.77   40.00   -126     -121
    sonoma_marin  north   37.10   38.77   -126     -122.53
    sf_bay        north   37.10   38.77   -122.53  -121
    monterey_bay  central 36.50   37.30   -126     -121
    big_sur_slo   central 34.40   36.50   -126     -119
    santa_barbara south   32.40   34.60   -122     -118.945
    los_angeles   south   32.40   34.60   -118.945 -118.113
    orange        south   33.386  34.60   -118.113 -116
    san_diego     south   32.40   33.386  -118.113 -116"),
  # "Normal" years. Annotation of dead animals only became routine around 2022.
  history_start  = as.Date("2022-01-01"),
  user_agent     = "el-nino-watch-dashboard/0.1 (R httr)",
  inat_gap       = 1,        # seconds between calls: iNaturalist asks for about 60 a minute at most,
  seen_months    = 3,        # and fewer than 10,000 a day. So the sightings of earlier months come in three at a time.
  inat_rest      = 60,       # seconds to wait when iNaturalist says we asked too often (error 429)
  inat_rests     = 5,        # after this many such waits, give up until the next run

  # Ocean: NOAA Coral Reef Watch 5 km, as served by the High Seas Explorer ----
  crw_url    = "https://s3-west.nrp-nautilus.io/public-coral-reef-watch",
  bbox       = c(xmin = -126, ymin = 32, xmax = -116.9, ymax = 42.1),
  coast_km   = 50,           # "coastal water" = ocean pixels this close to the region polygons
  map_days   = 90L,
  heat_map_days = 200L,      # days of heatwave durations kept for the map
  cpc_weekly = "https://www.cpc.ncep.noaa.gov/data/indices/wksst9120.for",

  # Spike rule (see R/signals.R) ----------------------------------------------
  min_reports = 5L, min_observers = 3L, min_ratio = 1.5,
  min_alive   = 10L,         # dead against living: at least this many living sightings, now and in the earlier years
  rare_max    = 5L,          # "rare" = at most this many earlier records in a region
  one_place_km = 10,         # "one place only" = all records of the season within this distance of each other
  stale_hours = 6
)

today_ca <- function() as.Date(format(Sys.time(), tz = "America/Los_Angeles"))   # servers run in UTC

# Taxon rules copied from the iNaturalist project (checked 24 Dec 2026).
PROJECT_TAXA <- c(48222,41736,41687,41567,41546,41479,41476,846055,41437,41434,41401,67561,
  67565,71268,41859,41775,52616,72297,57774,50863,47825,492346,151826,47491,47120,122158,68104,
  151827,47534,51508,151828,774624,47549,151831,151829,884506,151830,68235,151832,151833,47115,
  54960,63142,51280,48051,151836,151837,52319,48824,124337,211191,130868,129726,47178,797045,
  196614,85497,67566,6888,39657,52189)
PROJECT_WITHOUT <- c(47119,20978,48295,47777,448395,55278,172133,172131,54582,86975,172113,172124,
  87204,558281,87270,48587,87310,172095,172086,87549,87579,87634,87902,87994,88215,172094,121014,
  88450,172057,172049,172050,88763,61945,172168,172165,322420,62472,447442,893697,172001,89907,
  171916,62805,92785,49017,171894,90515,131834,90567,90577,171881,171850,92870,171842,171838,
  171834,91583,91589,171832,91631,171828,125670,48472,92123,171820,92234,171814,92304,171803,
  92484,119650,92763,70095,92808,171787,92877,92939,92940,26039,85552,26504,39760,797576,1666447,
  32548,372739,144128)

# Groups the project leaves out but the dashboard counts: loons, grebes, leatherback turtles.
# Once the project includes them, move their numbers to PROJECT_TAXA.
EXTRA_TAXA <- c(67562, 67563, 39675)
TAXA <- c(PROJECT_TAXA, EXTRA_TAXA)

# Freshwater and land groups that the project's rules still let through. The dashboard leaves
# them out: a carp or a garden snail says nothing about the ocean. They were found by checking
# every species recorded here against the habitat flags in GBIF (24 Dec 2026).
# Species of estuaries and beaches stay in.
NOT_MARINE <- c(
  49216,                  # minnows, carps, suckers and loaches (Cypriniformes)
  49588, 58655, 54196,    # sunfishes and black basses, North American catfishes, cichlids
  59117,                  # mosquitofishes (Gambusia)
  47783, 1072083,         # crayfishes (Astacoidea), eastern grass shrimp (Palaemon paludosus)
  122239, 85603, 48296,   # woodlice (Porcellionidae, Armadillidae, Armadillidiidae)
  47485,                  # land snails and slugs (Stylommatophora)
  551438, 83797, 64009)   # freshwater snails and clams (Hygrophila, Viviparidae, Corbicula)

# Which local area is each record in?
area_of <- function(region, lat, lon, cfg = CFG) {
  out <- rep(NA_character_, length(region)); a <- cfg$areas
  for (i in seq_len(nrow(a))) out[region %in% a$region[i] & !is.na(lat) & lat >= a$lat_min[i] & lat < a$lat_max[i] &
                                    lon >= a$lon_min[i] & lon < a$lon_max[i]] <- a$key[i]
  out
}

# Inside San Francisco Bay? NOAA's temperature data only began to resolve the bay around 2016, while
# "normal" comes from years when it was given the temperature of the ocean outside. So the bay seems
# 6 to 7 degrees C too warm every July, El Nino or not. Records there get no water temperature.
in_sf_bay <- function(lat, lon) {
  shore <- ifelse(lat < 37.70, -122.42, ifelse(lat < 37.84, -122.478, -122.55))
  !is.na(lat) & lat > 37.40 & lat < 38.30 & lon > shore & lon < -121.3
}
# Grid cells to leave out: the bay, and the sea off the Golden Gate where the false warmth is still
# above 1 degree C (July 2018-2025 against July 1996-2011, compared with the open ocean)
false_warmth <- function(lat, lon) {
  edge <- ifelse(lat < 37.5, -122.5, ifelse(lat < 37.65, -122.6, ifelse(lat < 37.75, -122.65, -122.7)))
  in_sf_bay(lat, lon) | (!is.na(lat) & lat > 37.45 & lat < 37.95 & lon > edge & lon < -122.4)
}

# Does each species belong to one of these taxa? `ancestors` is "1,2,47178,...".
under <- function(ancestors, taxa) {
  vapply(strsplit(ancestors, ",", fixed = TRUE), function(i) any(i %in% as.character(taxa)), logical(1))
}

# Reporting groups. `roots` are iNaturalist taxon ids; first match wins.
GROUPS <- list(
  birds       = c(67561, 67565, 71268, 67566, 6888, 67562, 67563),
  mammals     = c(41736, 41687, 41567, 41546, 41479, 41476, 846055, 41437, 41434, 41401, 41859, 41775),
  fishes      = c(47178, 797045, 196614, 85497, 52189),
  turtles     = c(39657, 492346, 39675),
  molluscs    = 47115,
  crustaceans = c(47120, 47825),
  echinoderms = 47549,
  jellies     = c(47534, 51508, 130868)
)
# Finer kinds of marine life, for "More and less common". Again the first match wins, so "whales" are the
# whales that are not dolphins, and "fishes" are all the fishes left over.
LIFE <- list(
  loons = 67562, grebes = 67563, auks = 71295, tubenoses = 67565, cormorants = 4262, boobies = 71268, pelicans = 4323,
  gulls = c(4342, 71367), shorebirds = 67561, ducks = 6888, herons = 67566,
  seals = 372843, otters = 41770, dolphins = 1317261, whales = 152871, turtles = GROUPS$turtles,
  sharks = 196614, rockfish = 47285, sculpins = 1303567, surfperches = 63687, damsels = 48313, wrasses = 1555654,
  blennies = c(522592, 1303725), basses = 1303566, chubs = 1303731, flatfish = 1303751, jacks = c(1303727, 1303739), fishes = GROUPS$fishes,
  slugs = 551391, snails = 47114, chitons = 47429, bivalves = 47584, octopus = 47459,
  crabs = 47186, barnacles = 144117, isopods = 144114,
  stars = 47668, urchins = 47548, brittle = 48836, cucumbers = 47720,
  anemones = 47533, jellyfish = c(48332, 51508), hydroids = 48921, squirts = 47811, salps = 51104,
  kelps = 68789, browns = 48220, reds = 57774, grass = c(52616, 72297)
)
sort_into <- function(ancestors, groups, none) {
  a <- strsplit(ancestors, ",", fixed = TRUE); id <- as.integer(unlist(a)); at <- rep(seq_along(a), lengths(a)); out <- rep(none, length(a))
  for (g in rev(names(groups))) out[at[id %in% groups[[g]]]] <- g
  out
}
group_of <- function(ancestors) sort_into(ancestors, GROUPS, "other")
life_of  <- function(ancestors) sort_into(ancestors, LIFE, NA_character_)

# The kind of a genus, a family and so on, for records without a species name. It is known only when every species below it that
# people recorded here is of one kind: "loons" are loons, but "bony fish" could be any of several kinds. `species` has ancestors and life.
life_of_wider <- function(ids, ancestors, species) {
  a <- strsplit(species$ancestors, ",", fixed = TRUE); p <- unique(data.frame(id = as.integer(unlist(a)), life = rep(species$life, lengths(a)))); k <- match(ids, p$id)
  ifelse(ids %in% p$id[duplicated(p$id)], NA_character_, ifelse(is.na(k), life_of(ancestors), p$life[k]))
}

# Large seaweeds and seagrasses: brown algae, red algae, eelgrass, surfgrass
SEAWEEDS <- c(48220, 57774, 52616, 72297)
# Microscopic algae are left out of "unusual sightings": whether they are recorded
# depends on one or two people with a microscope, not on the ocean.
is_visible_life <- function(ancestors) group_of(ancestors) != "other" | under(ancestors, SEAWEEDS)
