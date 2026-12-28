# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
ISFM/SOM long-term trials maize

Collecting long-term data from ISFM maize trials and modelling them with the DayCent model
"

issues <- "
	Four maize stover (MS) rows have missing OM_amount in the raw CSV.
	OM_amount is reported in kg C/ha/yr (not dry-matter kg/ha) per data_dictionary_yield.csv; kept as reported.
	Six rows have undocumented OM_type code CL4 (with OM_amount = 0), mapped to \"unknown\".
"

notes <- "
	Grain, stover, and total biomass yields are dry-matter basis per data_dictionary_yield.csv (yield_moisture = 0).
	OM_type codes mapped: CT -> none, FYM -> farmyard manure, SD -> sawdust, CC (Calliandra) and TD (Tithonia) -> foliage, MS (maize stover) -> crop residue.
	Site coordinates are from doi:10.1016/j.fcr.2022.108788.
	MISSING: planting_date and irrigated are not reported.
	NOT PROCESSED: coreYield (maize cob core dry weight; included in dmy_total).
	duplicate_in: the treatment means of the plots with manure (4 t C/ha) or without organic matter in Embu and Machanga (until 2019 and 2011) are also in doi:10.18167/DVN1/EGJXVL.
"

	uri <- "doi:10.25502/be9y-xh75/d"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)


	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ETH",
		publication = "doi:10.1016/j.fcr.2022.108788",
		project = NA,
		design = "split plot design",
		data_type = "on-farm experiment",
		treatment_vars = "OM_amount;OM_type;N_fertilizer",
		response_vars = "yield;dmy_total;dmy_residue",
		related_to = "overlaps:doi_10.18167_DVN1_EGJXVL",
		carob_contributor = "Premrose Masunungure",
		carob_LLM = "Claude Opus 5.6",
		carob_date = "2026-10-16",
		carob_completion = 90,
		carob_effort = 6
	)

	f1 <- ff[basename(ff) == "yield_data_combined.csv"]
	r1 <- read.csv(f1)

	om_raw <- trimws(r1$OM_type)
	om_raw[om_raw == "" & r1$OM_amount == 0] <- "CT"
	om_type <- ifelse(om_raw == "CT", "none",
		ifelse(om_raw == "FYM", "farmyard manure",
		ifelse(om_raw == "SD", "sawdust",
		ifelse(om_raw %in% c("CC", "TD"), "foliage",
		ifelse(om_raw == "MS", "crop residue",
		ifelse(om_raw == "CL4", "unknown", om_raw))))))

	d <- data.frame(
		plot_id = as.character(r1$Plot_NO),
		rep = as.integer(r1$Rep),
		OM_used = om_type != "none",
		OM_type = om_type,
		OM_amount = r1$OM_amount, # kg C/ha/yr per data dictionary
		yield = r1$grainYield * 1000,
		yield_moisture = 0, # DM basis per data dictionary
		dmy_total = r1$totalYield * 1000,
		dmy_residue = r1$stoverYield * 1000,
		location = r1$Site,
		K_fertilizer = r1$K_amount,
		P_fertilizer = r1$P_amount,
		N_fertilizer = r1$N_amount,
		season = ifelse(r1$season == "LRS", "long rains",
			ifelse(r1$season == "SRS", "short rains", r1$season)),
		harvest_date = format(as.Date(r1$Harvest_date, format = "%d/%m/%Y"), "%Y-%m-%d"),
		country = "Kenya"
	)

	loc <- data.frame(
		location = c("Sidada", "Aludeka", "Embu", "Machanga"),
		latitude = c(0.143, 0.574, -0.517, -0.793),
		longitude = c(34.422, 34.191, 37.459, 37.664)
	)

	d <- merge(d, loc, by = "location", all.x = TRUE, sort = FALSE)

	d$trial_id <- paste(d$location, substr(d$harvest_date, 1, 4), d$season, sep = "_")
	d$geo_from_source <- TRUE # coordinates from publication
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$fertilizer_type <- ifelse(d$N_fertilizer > 0, "CAN;TSP;KCl", "TSP;KCl")
	d$yield_part <- "grain"
	d$crop <- "maize"

	# the treatment means of these plots are in EGJXVL (Embu 2002-2019 and Machanga 2002-2011); found by comparing the mean yields for each season and treatment
	# the year in trial_id is that of the harvest; the short rains are one year earlier in EGJXVL
	year <- as.integer(substr(d$harvest_date, 1, 4)) - (d$season == "short rains")
	i <- (d$location == "Embu" & year <= 2019) | (d$location == "Machanga" & year <= 2011)
	i <- i & (d$OM_type == "none" | (d$OM_type == "farmyard manure" & d$OM_amount == 4000))
	d$duplicate_in <- ifelse(i, "doi_10.18167_DVN1_EGJXVL", NA)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}


