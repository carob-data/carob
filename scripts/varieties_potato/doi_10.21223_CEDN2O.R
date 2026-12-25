# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
4 varieties recommended for release following 2 seasons of National Performance Trial evaluation

4 varieties of potato are recommended for release following 2 seasons of National Performance Trial evaluation.
"

issues <- "
	Gihonga, plots 1 to 23: the number and weight of the small tubers (< 30 mm) are copies of those of the large tubers (> 60 mm), and are included in the total weight.
	Gihonga, plot 23: the weight of the large tubers is given as both 9411 and 3411 g.
	Yields in the source are computed as weight per harvested plant x 44,444 plants/ha. They are thus higher than the yield per plot where plants were missing (up to 60% of the plants in Nyabihu).
	The plot sizes in doi:10.21223/B2TD15 (8.4 or 9.6 m2 for 40 plants) do not match the 9 m2 that the source used to compute yield.
	Bugeshi: the harvest date (2016-03-13) is before the planting date (2016-03-18).
"

notes <- "
	The same 149 plots are in doi:10.21223/B2TD15, which is the source of the coordinates, elevation, fertilizer type and the planting date for Bugeshi. Coordinates for Bugeshi are the centroid of the sector.
	yield_marketable is for tubers > 30 mm.
	Gihonga, plots 1 to 23: yield is set to missing. yield_marketable does not include the small tubers and is kept, except for plot 23.
	Gihonga, plots 2 and 18: the weight of the large tubers lost a digit (595 and 1602 g); the copied values (5985 and 16202 g) are used in yield_marketable.
	Gihonga, plot 24: the weight of the small tubers is in kg (0.838) instead of g; corrected in yield.
	Burera: the harvest date (42712) has month and day switched; it is 2016-08-12 in doi:10.21223/B2TD15.
	The source describes Bugeshi as very dry and affected by drought.
	Three plots have no harvest data; the tubers of one of them (Muhoza, plot 25) were stolen.
	MISSING: fertilizer rates, irrigation, tuber moisture, harvest dates for Bugeshi, Gihonga and Muhoza.

	NOT PROCESSED
	01-9778-Data-varieties.xlsx: number and weight of tubers by size class.
	03-9778-Data-analysis.xlsx: the same data, and variety means and statistical models.
"

	uri <- "doi:10.21223/CEDN2O"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;yield_marketable",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2024-09-10",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "01-9778-Data-varieties.xlsx"]
	r <- carobiner::read.excel(f, na="*")

	d <- data.frame(
		location = gsub("_4x|16A.", "", r$Local),
		planting_date = as.character(as.Date(r$Planting, "%d/%m/%Y")),
		harvest_date = as.character(as.Date(r$Harvest, "%d/%m/%Y")),
		variety = r$Variety,
		rep = as.integer(r$EP),
		block_id = as.character(r$BLOCK),
		plot_id = as.character(r$Plot),
		yield = r$yield * 1000,
		yield_marketable = r$yield_tons_30 * 1000
	)

	d$planting_date[d$location == "Bugeshi"] <- "2016-03-18"
	d$harvest_date[d$location == "Bugeshi"] <- NA
	d$harvest_date[d$location == "Burera"] <- "2016-08-12"

	# yield is weight per harvested plant (g) x 44,444 plants/ha
	# plot 24: 0.838 is in kg
	i <- which(d$location == "Gihonga" & r$Plot == 24)
	d$yield[i] <- (r$total_weight_g[i] - 0.838 + 838) / r$NPH[i] * 44.444
	# plots 2 and 18: weight of the large tubers lost a digit
	i <- which(d$location == "Gihonga" & r$Plot %in% c(2, 18))
	d$yield_marketable[i] <- (r$wt_of_tubers_30_60cm[i] + r$wt_of_tubers_less_30cm[i]) / r$NPH[i] * 44.444
	# plots 1-23: the weight of the large tubers was also used for the small tubers
	d$yield[d$location == "Gihonga" & r$Plot <= 23] <- NA
	d$yield_marketable[d$location == "Gihonga" & r$Plot == 23] <- NA

	geo <- data.frame(
		location = c("Bugeshi", "Burera", "Gihonga", "Muhoza", "Nyabihu"),
		adm1 = c("Iburengerazuba", "Amajyaruguru", "Iburengerazuba", "Amajyaruguru", "Iburengerazuba"),
		adm2 = c("Rubavu", "Burera", "Rubavu", "Musanze", "Nyabihu"),
		adm3 = c("Bugeshi", "Gahunga", "Busasamana", "Muhoza", "Jenda"),
		latitude = c(-1.5436, -1.4368, -1.6054, -1.5077, -1.6085),
		longitude = c(29.3743, 29.6645, 29.3517, 29.6254, 29.4515),
		geo_uncertainty = c(4704, NA, NA, NA, NA),
		geo_source = c("GADM 4.1, adm3", rep("doi:10.21223/B2TD15", 4)),
		elevation = c(NA, 2159, 2151, 1829, 2494)
	)
	d <- merge(d, geo, by="location", all.x=TRUE)

	d$trial_id <- paste0(d$location, "_2016")
	d$treatment <- d$variety
	d$variety_traits <- ifelse(d$variety %in% c("Kinigi", "Kirundo", "Kuruseke", "Peko"), "check", NA)
	d$country <- "Rwanda"
	d$geo_from_source <- FALSE
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$yield_moisture <- as.numeric(NA)
	d$yield_isfresh <- TRUE
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	d$fertilizer_used <- ifelse(d$location %in% c("Burera", "Gihonga"), TRUE, NA)
	d$fertilizer_type <- ifelse(d$location %in% c("Burera", "Gihonga"), "NPK", NA)
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- as.numeric(NA)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
