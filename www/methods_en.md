## What this shows

This dashboard puts iNaturalist records from the California coast next to ocean data: daily temperature, marine heatwaves, chlorophyll, upwelling and water samples. It points out animals found dead more often than usual, species turning up where they were rarely or never recorded, and marine life that people see more or less often than before. It covers the same regions and marine species as the [El Niño Watch California](https://www.inaturalist.org/projects/el-nino-watch-california-2026-2027) project, from 1 October 2026. Freshwater and land species that the project also accepts, such as carp and crayfish, are left out. Loons, grebes and leatherback turtles are not in the project, but they are counted here.

A flag here is a reason to look, not proof that El Niño is the cause.

## Regions and local areas

The iNaturalist project has three large regions: North, Central and South. Here they are also split into ten local areas, such as Monterey Bay. Every record belongs to one local area, and its rate uses the people who recorded marine life in that same area. The borders are straight lines near headlands and county lines, so a record close to a border may count for the neighbour. Boat trips off San Francisco count for Sonoma and Marin.

Whether a species is new or rare is always judged against the large region, because most local areas have too few earlier records.

## How dead animals are counted

- **Source.** iNaturalist records marked "Dead" by observers or identifiers. This is the query used by [Wildlife Mortality Watch](https://huggingface.co/spaces/diegoellissoto/wildlife-mortality-watch).
- **One report = one person, one species, one day, one place.** Someone who photographs 80 birds on one walk adds one report, not 80. This keeps one busy observer from setting off the alarm for a species along the whole coast. Every dead animal still counts in the totals and in the clusters below.
- **Compared with effort.** More people are looking every year. Reports are divided by the number of people who recorded any marine life in the same place that week. That number grew by 71% between autumn 2022 and autumn 2026. For each 1,000 weekly observers there were 80, 91, 87 and 80 reports in the four earlier autumns, so there was no trend. This autumn there are 108. Dividing by outings, or by all sightings of living species, flags the same 14 species (checked on 25 December 2026).
- **People, not photos.** Divers are adding many photos of live fish this year. Dividing by photos would make dead fish and molluscs look rarer than they are.
- **Compared with the season.** "Expected" is the rate on the same calendar dates in the four earlier years. One of them, 2023, was also an El Niño.

A species is flagged as unusual only when all of these hold:

1. at least 5 reports by at least 3 people;
2. at least 1.5 times the expected rate, with a 95% interval above 1;
3. a higher rate than in every one of the four earlier years.

## More deaths, or just more animals?

More loons along the coast also means more dead loons. So one chart under "Deaths" divides the dead by the living ones that people saw, for each kind of animal. A number above normal means that deaths rose more than sightings.

- **Dead and presumed living are counted in the same way:** one for each person, species and local area. The denominator is sightings not known to be marked dead. Each earlier period is adjusted within local areas to the current number of those sightings. This can partly account for shared recording effort, but does not control for differences in detection or reporting and is not a mortality rate, survival estimate or measure of abundance.
- **The rule** is the one used for kinds of marine life, explained further down. A kind also needs at least 10 living sightings, both now and in the earlier years.
- **With and without project members.** Members of the iNaturalist project look for dead animals on purpose. So a kind stands out only if it does so with them and without them. From 1 October to 24 December 2026, loons were at 2.1 times normal and cormorants at 1.6 times, but without the members this was too uncertain.
- **How many is normal.** In the same period, six kinds had more dead for each living one on the whole coast: chitons, sea stars, grebes, pelicans, murres and auklets, and seals and sea lions. The last two are close to the limit, so they can drop out or come back as new records arrive. In the four earlier autumns, the same rule picks out 0 to 5.
- **Fewer dead for each living one does not mean that fewer died.** People saw many more living fish this autumn, and dead fish often sink or are eaten.
- **What it cannot rule out.** Dead animals can drift in from elsewhere. News about them can make people record more of them. And some dead animals are never marked as dead, so they count as living. That makes the difference look smaller than it is.

## Clusters of dead animals

A cluster is a stretch of coast with far more dead animals than usual. A circle of 2, 5, 10 or 20 km is laid around every spot with a dead animal. The records inside are compared with the same dates in the four earlier years, after allowing for the number of people recording in that local area. This is a spatial scan ([Kulldorff 1997](https://doi.org/10.1080/03610929708831995)) with the expected number taken from earlier years ([Neill 2009](https://doi.org/10.1016/j.ijforecast.2008.12.002)).

- **Every record counts as one animal,** even when one person found them all.
- **The rule.** At least 6 dead animals, at least 2.5 times the expected number, more than in each of the four earlier years, and a scan score of 10 or more. The strongest circles are kept, and no record is used twice.
- **Birds, mammals, fish and turtles are searched as groups.** Shells and other invertebrates are searched one species at a time, because a person picking up shells records many species in one visit.
- **Tested on earlier years.** The same rule finds two to five clusters in each autumn from 2022 to 2025. This autumn it finds about 30.
- **Two warnings.** "Mostly one person" means the cluster would not stand out without its busiest observer. "Maybe the same animals" means that at least half of the records may repeat someone else's. In autumn 2024, 13 people recorded a dead guitarfish near Carpinteria, and the photos we checked show only one or two fish.
- **More people is not the reason.** About 1.5 times as many people as before recorded marine life inside these circles. On 24 December 2026 we compared the clusters with that number instead of the number for the whole local area. All 29 that could be checked stayed at least 2.5 times above normal.
- **Records with a blurred location are left out,** because their true place is unknown.
- **A cluster can cross the border between two areas.** It is listed under the area with most of its animals, and always with all of its records.

## Possible duplicates

A record is marked as a possible duplicate when the same person recorded the same species within 25 m and 5 minutes, or when another person recorded it within 100 m in the three days before. **The mark never removes a record,** because animals that die together also lie together. We compared the photos of 71 such pairs by the same person. Two clearly showed the same animal, a few were unclear, and the rest were different animals lying close together. Between different people it depends on the animal: sea lions and fish were often the same one, birds and shells mostly were not.

## Notes that tell of many dead animals

Some people add one record and write that they saw dozens. A program reads the number from the note, in English or Spanish: "at least 50 dead birds" gives 50, and "dozens" gives 24. The list shows notes that mention 10 or more, or say that there were many. The program can misread a note, so open the record to check. Photos can also show many animals at once, such as piles of gumboot chitons. Those are not counted, so the totals here are minimums.

## How living animals are counted

The charts under "Range shifts" and "More and less common" compare how many people saw living animals and seaweeds with the same dates in the four earlier years. Records marked dead are left out.

- **One count = one person, one species, one site,** however many photos they add or days they go. The sites are the ten local areas. Photos would mislead: in Monterey Bay, ten people made a third of the records, and counting photos gave a different answer for 3 species in 10.
- **Recording grows every year, in two ways.** More people take part, and each of them records more. North of Point Conception, people listed 6.3 sea-life species each this autumn, against 4.7 in autumn 2022. Dividing by people alone would make sea life there seem to rise by 8 to 10% a year.
- **So a species is compared with all sightings of the same kind of life** at the same site: birds with birds, and fish, invertebrates and seaweeds with each other. The four earlier years then stay close to normal. When some species rise a lot, the others look a little less common. For that reason newcomers are left out of the total. Fewer than 10 people saw them in the earlier years, but this autumn they made up 13% of the sea life listed in the south.
- **Mammals and turtles are compared with the number of people** who recorded any marine life, because anyone will photograph a whale. Per person, mammals showed no rise in the earlier years.
- **Site by site.** The expected number is worked out for each local area, then added up. More observers in San Diego do not make southern species look more common.
- **This is how often people see a species, not how many animals there are.** News of a rare visitor, or this campaign itself, draws people to look for southern species. Rough or murky water keeps divers away.
- **For single species, the latest weeks look a little poorer than they were.** Only records with a species name can be counted there, and fresh ones are still waiting for theirs. On 24 December 2026, 80% of the molluscs recorded in the south on 1–20 December had a species name. For the same dates in 2023 to 2025 it is 88 to 89%.

## How range shifts are found

Southern species began to arrive in July 2026, so each species seen since 1 July is compared with all iNaturalist records from the same region before that date. It is listed if it had five or fewer, or if at least three people have recorded it more often this season than in all earlier years together. **Known from farther south** means that the centre of its usual range lies south of the region where it was seen. **Farthest north on iNaturalist** means no earlier iNaturalist record of that species lies farther north along the west coast of North America. The museum and survey count comes from GBIF, with iNaturalist records left out. Surveys that looked for a species and did not find it are not counted.

**The usual range** of a species comes from all its records up to 2025 in OBIS and GBIF, in the eastern Pacific from 10° S to 62° N. Records of 2026 are left out, because El Niño itself moves animals. We count the squares of half a degree where a species was recorded, not the records, so that places with many surveys do not dominate. The centre is the middle latitude of these squares, and the grey bar holds the middle half of them. This follows the first-sightings reports for Monterey Bay and San Diego. For 46 species shown in those reports, half of our centres lie within 0.55° (61 km) of theirs, and 9 in 10 within 2°. A species with fewer than 10 squares has no usual range here. For those, "known from farther south" means that most of its earlier California records, and at least six, came from regions farther south, or that it had more records in Pacific Mexico than in all of California. The reports call a species southern only when three quarters of its range lies south of the marine ecoregion. We use the centre instead. Otherwise fishes of the Gulf of California, which reaches 31° N, would not count as southern in San Diego.

**Farther north than known** lists a species when at least one of two checks holds. Either no earlier iNaturalist record lies farther north, or it was seen at least 100 km beyond its IUCN range map. The first check works for every species. The second is an extra, because the IUCN Red List has range maps for most fishes, sharks, sea turtles and marine mammals, but for very few slugs, crabs, jellies or seaweeds. Where there is no map, the card says "No IUCN range map for this coast", and nothing else changes.

**The IUCN range map** does not depend on our records. We compare each sighting with the northern edge of the map on the open coast. The maps are drawn roughly and often end at a national border, so only a sighting at least 100 km north of the edge counts as beyond. In the Gulf of California many maps reach 31.8° N, but a fish from there has to swim around the tip of the peninsula to come here. The Gulf is therefore left out of the edge. Birds are left out as well, because their maps include places that they only cross on migration. A sighting beyond the map can be a real shift, a stray animal or a gap in the map. The centre of the IUCN map gives the same answer to "known from farther south" as our usual range in 145 of 153 cases. We keep only the latitude of the edge, because IUCN does not allow its maps to be passed on.

**"1,470 km north"** is the distance from the centre of the range to the northernmost sighting in the chosen place and period, rounded to 10 km. It tells how unusual the place is, not how far one animal swam.

**One place only** means that all confirmed records of the species in that region since 1 July lie within 10 km of each other. Otherwise it says **Several places**. One place can mean one stray animal (a vagrant), a few animals at one spot, or the first of many. The records cannot tell which. The words **possible vagrant** are added only for animals that are new or rare in the region and also known from farther south, or never recorded so far north. A bird or a whale can visit several places, so several places are not proof of several animals. The label changes by itself when others find the species elsewhere. It never removes a record or changes a count. To list the possible vagrants, type "vagrant" in the search box of the table.

iNaturalist hides some exact positions, for example of threatened species, and shows a random point in the same square of 0.2 degrees (about 20 km) instead. A hidden record counts as a second place only if its whole square is more than 10 km away.

Microscopic algae are left out, because their records depend on one or two specialists. A first iNaturalist record is not proof of a first arrival. A species can have been present before and gone unrecorded.

The charts of southern and northern species use the counts of living animals described above.

- **Southern and northern species.** In the earlier years, people on one side of Point Conception were at least three times as likely to see them as people on the other side. Species that fewer than 10 people saw in the earlier years have no known range, so they are left out of these charts.
- **Birds are shown apart from sea life.** The charts by site start with fish, invertebrates and seaweeds. Birds fly far after food and can hide what happens in the water. This autumn many common murres moved south, so with birds included, northern species do not look rarer south of Point Conception.
- **Species of the whole coast are the yardstick.** They live on both sides of Point Conception. Where they rise or fall too, the change is not special to southern or northern species. It may come from rough water, from the kind of places people went to, or from something that touches all sea life.
- **Month by month.** These charts always start in July 2026, so you can see when a change began. The newest month is compared with the same days in earlier years.
- **The rise in the north stands out.** From 1 October to 24 December 2026, southern sea life north of Point Conception was seen 2.26 times as often as normal, and species of the whole coast 1.02 times. We also treated each autumn from 2022 to 2025 as if it were this one. Southern sea life then came out at 0.96 to 1.10 times normal.
- **This campaign does not explain the rise.** The rise began before the project did, on 1 October. From July to September, southern sea life in the north was already 1.60 times normal, against 0.99 to 1.05 times in the earlier summers. Without the 207 people who had joined the project by 25 December, the figure since 1 October is 2.16 instead of 2.26. And 385 people recorded sea life at the same northern site in both autumns. They saw 2.5 times as many southern species as in 2025, but only 1.04 times as many species of the whole coast.
- **The drop in the south is less certain.** In the same weeks, northern sea life south of Point Conception was seen 0.65 times as often as normal, but species of the whole coast fell nearly as much, to 0.68 times. In the test on earlier autumns, northern sea life came out at 0.64 to 1.41 times normal. The lowest was 2023, also an El Niño year.
- **In the south, fewer outings listed tidepool life.** An outing is one person at one site on one day. This autumn, 8% of outings south of Point Conception listed three or more common tidepool species, against 11 to 22% in the earlier autumns. 48% listed a fish, against 25 to 32%. People may have gone to tidepools less and dived more, or there was less to find in the pools. These records cannot tell the two apart. The common tidepool species together were at 0.67 times normal in the south. Feather boa kelp, at 0.21 times, fell much further than that. In the north, the share of tidepool outings did not change.

## How more and less common kinds and species are found

The tab "More and less common" shows which kinds of marine life, and which species, people see more or less often than in the four earlier years.

- **Kinds of marine life.** Species are put into 49 kinds, such as loons, sea slugs or kelps, and the sightings of each kind are added up: one for each person, species and site. New arrivals count here too, so tropical fish add to the rise in fishes.
- **Records without a species name count here too,** as long as the kind is certain. A record named only "loons" counts as one more species of loon. One named only "bony fishes" counts in the total, but for no kind. Without them, a kind could seem to drop only because fewer of its records got a species name. From 1 October to 24 December 2026, 6 of 18 salp records had one, against 77 to 90% in the earlier autumns. By species names alone, salps would be at 0.06 times normal. With all records, they are at 0.11 times. The same records count in the comparison of dead with living animals.
- **The rule** is the one used for deaths, in both directions: at least 5 sightings seen or expected, at least 1.5 times above or below normal, a 95% interval that leaves out normal, and a number beyond every one of the four earlier years.
- **How many is normal.** Some kinds and species go up or down every year. So the tab also shows how many the same rule picks out in each of the four earlier years. On the whole coast, it picks out 16 of the 49 kinds from 1 October to 24 December 2026, and 2 to 4 in the earlier autumns. In a single local area chance weighs more. In Orange County it picks out 21 kinds this autumn, but also 5 to 15 in the earlier ones.
- **The last two boxes at the top of "Now"** show the kind that rose most and the kind that fell most, among those that stand out. They also give the number of sightings and the number that would be normal for this season's effort. In a small place, a large change can rest on few sightings.
- **The list of species** leaves out those that fewer than 10 people saw in the earlier years, because there is too little to compare with. New arrivals are under "Range shifts". The chart shows the species whose number of people changed most.

## Ocean temperature

Daily 5 km sea surface temperature is from NOAA Coral Reef Watch, read from the public store behind the [High Seas Explorer](https://high-seas.nrp-nautilus.io/). "Coastal water" is the average within 50 km of shore. "Normal" is NOAA's climatology for 1985–1990 and 1993, so differences include long-term warming as well as El Niño. The Niño 3.4 index is from NOAA's Climate Prediction Center and uses 1991–2020 as normal, so the two scales are not directly comparable. On the map, colours are blended between grid cells and carried to the shoreline. Each stripe at the top of the page is one whole week of coastal water in the place you chose, in the same colours as the map.

San Francisco Bay has no temperature here. NOAA's "normal" comes from years when its data did not yet separate the bay from the ocean. Newer data do, so the bay would look 6 to 7 °C too warm every July, El Niño or not. The bay and the sea up to about 15 km off the Golden Gate are left out of all averages, and records from inside the bay show no water temperature.

## Marine heatwaves

A marine heatwave is at least 5 days in a row that are warmer than 9 in 10 such days of 1985–2012, at the same spot and time of year. A break of 1 or 2 days does not end it when at least 5 more warm days follow. One hot day is never a heatwave. This is the definition of [Hobday and others 2016](https://doi.org/10.1016/j.pocean.2015.12.014), as NOAA Coral Reef Watch uses it in its [Marine Heatwave Watch](https://www.coralreefwatch.noaa.gov/product/marine_heatwave/index.php) (version 1.0.1, 5 km cells, every day).

- **Published by NOAA and used as it is:** the category of each cell and day, from 1 (moderate) to 5 (beyond extreme), the normal temperature and the limit for each day of the year, and, since 13 October 2026, the days so far.
- **Worked out here, not NOAA products:** when an event began and ended, its peak, its degree-days, the days so far before 13 October 2026, and the part of the coast in a heatwave. The peak is the warmest day compared with normal. Degree-days add up the degrees above normal over all days of the event.
- **Always one cell at a time.** Days from different places are never added up. "Typical length" is the middle value of all cells in a heatwave. The part of the coast counts only cells with data.
- **NOAA counts from the first warm day.** Its values of 1 to 4 days are warm spells that are not heatwaves yet, so they are left out here.
- **How well our part agrees.** Our lengths equal NOAA's in all 436,566 cases that can be compared (13 October to 29 December 2026). Categories worked out again from daily temperature match NOAA's in at least 99.98% of 7.8 million cases (2022 to 2025).
- **Two different normals.** Temperature against normal uses 1985–1990 and 1993, and heatwaves use 1985–2012, so the two can differ a little.
- **Long-term warming counts too.** The years that define normal stay the same. As the ocean warms, heatwave days become more common, with or without El Niño.
- **One day is missing.** NOAA's file for 29 February 2024 holds impossible values, so that day has no data here.

## Chlorophyll

Chlorophyll-a is the green pigment of plant plankton, the base of the food web. Satellites estimate it from the colour of the sea. The page shows milligrams per cubic metre (mg/m³) in 4 km cells, as composites of 7 days, from the VIIRS sensors through NOAA CoastWatch.

- **Two satellites.** Suomi NPP gives what is normal (2012–2025) and this season until it stopped, on 2 November 2026. The weeks after that come from NOAA-20, in a product that NOAA calls experimental. In 127 weeks that both saw, NOAA-20 read 3% higher on average. Single weeks can differ by 20%.
- **Compared as a ratio.** A few green patches hold many times more chlorophyll than the rest and would rule a simple average. So each cell is compared with the same weeks of 2012–2025 on a log scale, where half and double are steps of the same size. "0.6× normal" means 60% of the usual concentration.
- **Clouds are gaps, never zero.** Now and normal are compared on the same cells. A week stays blank when less than 30% of the water in a place could be seen. No product with filled gaps is used.
- **Less certain near shore.** Mud and river water can look like chlorophyll. The averages leave out San Francisco Bay and cells within 2 km of shore. The map shows the cells near shore too.
- **What it does not show.** It does not measure toxins. It does not prove that animals lack food. It is not the rate at which plankton grows.

## Upwelling

Wind along the coast pushes surface water out to sea, and deeper water rises to replace it. Two daily indices ([Jacox and others 2018](https://doi.org/10.1029/2018JC014187)) tell two things apart:

- **CUTI: how much water rises,** in cubic metres each second for every metre of coast (m²/s). Below 0, water sinks.
- **BEUTI: how much nitrate it brings,** in millimoles each second for every metre of coast (mmol/m/s). When the deep water is warm it holds little nitrate, so a lot of water can rise and still feed little plankton.

What to know about them:

- **Regional estimates.** There is one value for each degree of latitude, from the shore to 75 km out. Each place uses the bands it touches. Monterey Bay uses 37° N, which covers 36.5 to 37.5° N. Neighbouring areas can share a band and then show the same numbers.
- **Not measured directly.** Both come from ocean models and winds. Nitrate is estimated from the temperature of the rising water, and that link may be weaker in an unusual year.
- **Normal** is the middle value of the same 30 days of 1988–2025. The grey range holds 8 in 10 of those years.
- **Two to three weeks behind.** The author updates the files about once a month.

## Rain

Rain that falls on land ends up in the sea. Rivers and storm drains carry it there, with mud and bacteria. The numbers are NOAA's [monthly record for each county](https://www.ncei.noaa.gov/access/monitoring/climate-at-a-glance/county/time-series) (nClimDiv), used here from 1950 on.

- **Which land counts.** Each place uses the counties on its shore, averaged by area, with their hills and inland valleys. The whole coast is the 15 counties on the ocean, from Del Norte to San Diego. Monterey County belongs to two local areas: Monterey Bay, and Big Sur and San Luis Obispo.
- **Normal** is the average of the same month in 1991–2020.
- **Only finished months.** NOAA adds each month around the 10th of the next one. Its daily numbers come sooner, but for 1 to 27 December 2026 they were about a fifth too low when we compared them with the rain maps of the [PRISM group](https://prism.oregonstate.edu/). So they are not used here.
- **How well it agrees.** From month to month this record and PRISM rise and fall together (correlation 0.98), but this one is about 10% lower. That hardly changes the comparison with normal, because normal comes from the same record.
- **El Niño does not always bring rain.** In southern California, December to March brought 220% of normal rain in the El Niño winter of 1997–98, but only 64% in that of 2015–16.

## Month by month: water and rain

These charts show how far each month was from normal, for the water since 1985 and for rain since 1950. The water values are NOAA's monthly averages of the temperature described above.

- **Bars or calendar.** In the calendar each square is a month and each column is a year. The water has the same colours in both, from dark blue over light grey to dark red. They end at 3 °C from normal. Rain has green and brown bars, and the colours of its calendar end at a round amount that at least 95 in 100 months of that place stay within. Months beyond the end get the darkest colour. Point at a month or open the table for the exact number.
- **12-month average.** The black line averages the 12 months around each month, so that the seasons cancel out. This is why it ends half a year before the newest month.
- **El Niño and La Niña.** The strips mark the times when NOAA's [RONI index](https://www.cpc.ncep.noaa.gov/products/analysis_monitoring/enso/roni/) was 0.5 °C or more from normal for at least five three-month seasons in a row. The index compares the central Pacific with the whole tropical ocean, so long-term warming alone does not count as El Niño. It is ready a month later than the rest. Our strips agree with NOAA's own table in 921 of 922 months (1 January 2027).

## Environmental context

The details of each cluster and unusual sighting show the sea on that day and in the 7 and 30 days up to it. Nothing later than the record is used. A cluster has this for its first and its latest record.

- **Where.** Temperature and heatwave come from the nearest 5 km cell of coastal water, at most 25 km away. Chlorophyll is the average of the water within 15 km. Upwelling is a regional estimate for the latitude. When iNaturalist hides the exact place, averages of the whole local area are used, and the panel says so.
- **When.** Chlorophyll uses only composites that had ended by that day. Upwelling data arrive weeks later, so new records may have none yet. Each panel lists the dates, how much was seen, what is normal, and the source.
- **What it means.** These are conditions at the same time and place, not the cause of a death. Disease, toxins, storms, nets and ships also kill animals.

## Toxic algae

*Pseudo-nitzschia* algae can make domoic acid, a toxin that sickens and kills sea lions and seabirds.

- **Pier samples.** Scientists of the California Harmful Algal Bloom Monitoring and Alert Program (CalHABMAP) sample the water at piers about once a week. The levels to watch are 10,000 cells of the algae per litre and 0.5 ng of domoic acid per mL. These are the levels NOAA's bloom model uses. They are not limits for seafood.
- **Bloom model.** C-HARM, a NOAA CoastWatch model with 3 km cells, gives the chance each day that domoic acid is above that level, for the same day and up to three days ahead. The regular version stopped on 2 November 2026, so the map shows the experimental version 4. Under its colour scale, the map also shows the last real toxin test from a pier in the chosen place, up to the day shown.
- **How well the model does.** We compared it with samples from seven piers, June 2024 to December 2026. It gave a 69% chance of toxin on average, but only 5% of 489 samples were over the level. When it said more than 80%, 2 of 159 samples were over. The regular version gave the same picture. The model describes open water in 3 km cells, so it may do better offshore than at a pier, but we could not test that. Use the pier samples first.

## Beach bacteria tests

Counties test beaches for bacteria that come with sewage and runoff. A test counts as over the limit when one sample has more than 104 enterococcus, 400 fecal coliform or 10,000 total coliform per 100 mL, or more than 1,000 total coliform if over a tenth of it is fecal. These are California's single-sample limits (Code of Regulations, title 17, section 7958). Many labs count *E. coli* instead of fecal coliform, and it is held to the same 400.

- **The state publishes late.** Its results run about two months behind, and its latest weeks are incomplete. Santa Cruz County is read from the county's own server, which is days behind.
- **Not every county tests in winter.** In the last two years Humboldt, Mendocino, Sonoma and Marin counties reported no tests in November and December.
- **Some tests are missing.** San Diego County also uses a faster DNA test. The state's file does not include it.
- **More tests over the limit can mean more testing after rain,** or at known problem spots, not dirtier water overall.
- **This is about risk to people.** These bacteria are not a known cause of the deaths shown here.

## What to keep in mind

- **A low number is not good news by itself.** Fewer reports of dead fish does not show that fewer died. Dead fish often sink or are eaten before anyone sees them. Some effects also come late: after the 2014–16 marine heatwave, the mass die-off of red abalone in northern California came in 2017 ([Rogers-Bennett and Catton 2019](https://pmc.ncbi.nlm.nih.gov/articles/PMC6803666)).
- **One place can shape what looks normal.** In autumn 2022, 2024 and 2025, about one in six dead-fish reports came from Lake Merritt in Oakland, mostly salmon.
- **Offshore records are missed.** The iNaturalist project covers a strip along the coast.
- **A campaign can raise the count by itself.** The project asks people to photograph dead animals and identifiers to mark them. Dividing by effort does not fully remove this. Trust a signal more when it appears in one species and not in others like it. We checked this on 25 December 2026. Observers had marked 37% of the dead animals themselves, as in the earlier autumns (35 to 42%), so more marking by others is not the reason for the rise. Without the project's 207 members, 12 of the 14 flagged species would still be flagged. But all reports together would be 1.1 times normal instead of 1.3 times.
- **Recent weeks are low.** Many records are marked "Dead" days or weeks after upload.
- **Shells are common.** Dead molluscs and urchins are often empty shells that may be old.
- **Some locations are blurred.** iNaturalist hides exact places for sensitive species such as abalone. These have no county or water temperature here.
- **Many species are checked at once,** so a few flags may be chance.

## Sources

| What | Source | Unit and detail | Compared with |
|---|---|---|---|
| Animals and seaweeds | iNaturalist | Records and people, each day | Same dates of the four earlier years |
| Usual ranges | OBIS and GBIF | Latitude, squares of 0.5° | Records up to 2025 |
| Northern edge of the range map | IUCN Red List 2025 | Latitude, cells of 250 km² | Sightings of this season |
| Water temperature | NOAA Coral Reef Watch 3.1 | °C, 5 km, each day | 1985–1990 and 1993 |
| Marine heatwaves: category, days so far | NOAA Coral Reef Watch, Marine Heatwave Watch 1.0.1 | 1 to 5, days, 5 km, each day | 1985–2012, 9 in 10 days |
| Marine heatwaves: start, end, peak, degree-days | Worked out here from NOAA's daily values | °C and °C × days, one 5 km cell | 1985–2012, average |
| Chlorophyll-a | NOAA CoastWatch, VIIRS on Suomi NPP and NOAA-20 | mg/m³, 4 km, 7 days | Same weeks of 2012–2025 |
| Rising water (CUTI) | Jacox and others 2018 | m²/s, 1° of latitude, each day | Same 30 days of 1988–2025 |
| Nitrate it brings (BEUTI) | Jacox and others 2018 | mmol/m/s, 1° of latitude, each day | Same 30 days of 1988–2025 |
| Rain | NOAA, nClimDiv by county | mm, 15 counties, each month | Same month of 1991–2020 |
| Niño 3.4 | NOAA Climate Prediction Center | °C, each week | 1991–2020 |
| El Niño and La Niña periods (RONI) | NOAA Climate Prediction Center | °C, every three months | 1991–2020 |
| Toxic algae at piers | CalHABMAP and SCCOOS | Cells per litre and ng/mL, about each week | 10,000 cells per litre, 0.5 ng/mL |
| Bloom model | NOAA CoastWatch, C-HARM 4 | Chance in %, 3 km, each day | Experimental, see above |
| Beach bacteria | State Water Board, Santa Cruz County | Bacteria per 100 mL | California's single-sample limits |

iNaturalist, observers and identifiers (photos keep their own licences). NOAA Coral Reef Watch v3.1. NOAA Climate Prediction Center. NOAA National Centers for Environmental Information, [Climate at a Glance: County Time Series](https://www.ncei.noaa.gov/access/monitoring/climate-at-a-glance/county/time-series). [NOAA CoastWatch](https://coastwatch.noaa.gov/cwn/products/noaa-viirs-chlorophyll-concentration.html). [Coastal upwelling indices](https://mjacox.com/upwelling-indices/) by Michael Jacox and others. Ocean Biodiversity Information System ([OBIS](https://obis.org)). [GBIF.org](https://www.gbif.org). World Register of Marine Species ([WoRMS](https://www.marinespecies.org)). IUCN 2025, [The IUCN Red List of Threatened Species](https://www.iucnredlist.org), version 2025-2, for non-commercial use only, read on 31 December 2026 from the [public copy](https://s3-west.nrp-nautilus.io/public-iucn/iucn-ranges-2025/README.md) of the Boettiger Lab, UC Berkeley. [CalHABMAP](https://calhabmap.org) through the Southern California Coastal Ocean Observing System. [C-HARM](https://coastwatch.pfeg.noaa.gov/erddap/griddap/wvcharmV4_0day.html), NOAA CoastWatch. Beach tests: [California State Water Resources Control Board](https://data.ca.gov/dataset/surface-water-fecal-indicator-bacteria-results) and County of Santa Cruz Environmental Health. Marine protected areas and regions are from the CalCoast apps. Shoreline: U.S. Census Bureau and Natural Earth. Map backgrounds: Esri, National Geographic and their partners. Mortality method: Ellis-Soto and others, *[Global monitoring of wildlife mortality through participatory science in near-real time](https://doi.org/10.1002/fee.70087)*, Frontiers in Ecology and the Environment, 2026.
