# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Data for: Effect of cover cropping and biosolarization on eggplant growth, soil pests, and soil nitrogen

This dataset includes raw data values used to determine the effects of cover cropping and biosolarization on subsequent eggplant growth and yield, soil pest populations, and soil nitrogen. This includes data on eggplant health, eggplant height, eggplant above-ground plant mass, eggplant fruit mass, soil total nitrogen, soil nitrate, soil ammonium, weed mass, and eggplant crown rot disease incidence.
"

issues <- "
	Soil_nitrogen.xlsx Total nitrogen header says ppm but values are 0.059-0.111 (likely % rather than ppm); verify unit from publication.
	Plot area is coded as 225 m2 (15 x 15 m), giving very low eggplant fruit yield (~86-368 kg/ha); verify plot area and unit from publication.
"

notes <- "
	Final plot-level fruit yield, biomass, disease, weed, and soil measurements (24 plots) are stored in d; weekly plant height and crop health ratings are stored in long (DAP = weeks * 7).
	Weed_density.xlsx reports weed mass in kg/ha and is mapped to weed_biomass rather than weed_density.
	Harvest date, irrigation status, yield_moisture, and N/P/K fertilizer rates are not reported in the dataset.
	NOT PROCESSED: Cumulative fruit mass over time, Final number of fruit per plot, and Mean fruit mass (kg) in Fruit_data.xlsx; summary sheets Average health and Final height (captured in weekly long series).
"

	uri <- "doi:10.5061/dryad.0gb5mkmcv"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=NA,
		data_organization = "UCD",
		publication = "doi:10.1016/j.jafr.2025.102160",
		project = NA,
		carob_date = "2026-08-11",
		design = NA,
		data_type = "experiment",
		treatment_vars = "cover_crop;biosolarized",
		response_vars = "yield;fwy_total;plant_height;crop_health;disease_incidence;weed_biomass;soil_NH4;soil_NO3;soil_N_total",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 80,
		carob_effort = 2
	)

	f1 <- ff[basename(ff) == "Crown_rot_incidence.xlsx"]
	f2 <- ff[basename(ff) == "Fruit_data.xlsx"]
	f3 <- ff[basename(ff) == "Plant_health.xlsx"]
	f4 <- ff[basename(ff) == "Plant_height.xlsx"]
	f5 <- ff[basename(ff) == "Plant_mass.xlsx"]
	f6 <- ff[basename(ff) == "Soil_nitrogen.xlsx"]
	f7 <- ff[basename(ff) == "Weed_density.xlsx"]

	r1  <- carobiner::read.excel(f1)
	r2b <- carobiner::read.excel(f2, sheet="Final count,mass, and mean mass")
	r3a <- carobiner::read.excel(f3, sheet="Heath over time")
	r4a <- carobiner::read.excel(f4, sheet="Height over time")
	r5  <- carobiner::read.excel(f5)
	r6  <- carobiner::read.excel(f6, sheet="Mineral nitrogen")
	r7  <- carobiner::read.excel(f6, sheet="Total nitrogen")
	r8  <- carobiner::read.excel(f7)

	plot_area <- 15 * 15 # m2

	d1 <- data.frame(
		treatment = r1$Treatment,
		rep = as.integer(r1$`Replicate plot`),
		disease = "crown rot",
		disease_incidence = as.character(r1$`Crown rot incidence rate (%)`)
	)

	d2b <- data.frame(
		treatment = r2b$Treatment,
		rep = as.integer(r2b$`Replicate plot`),
		plot_area = plot_area,
		yield = as.numeric(r2b$`Final cumulative fruit mass (kg)`) / plot_area * 10000
	)

	d5 <- data.frame(
		treatment = r5$Treatment,
		rep = as.integer(r5$`Replicate plot`),
		fwy_total = as.numeric(r5$`Plant mass (kg)`) / plot_area * 10000
	)

	d6 <- data.frame(
		treatment = r6$Treatment,
		rep = as.integer(r6$`Replicate plot`),
		soil_NH4 = as.numeric(r6$`NH4-N (ppm)`),
		soil_NO3 = as.numeric(r6$`NO3-N (ppm)`)
	)

	d7 <- data.frame(
		treatment = r7$Treatment,
		rep = as.integer(r7$`Replicate plot`),
		soil_N_total = as.numeric(r7$`total nitrogen (ppm)`)
	)

	d8 <- data.frame(
		treatment = r8$Treatment,
		rep = as.integer(r8$`Replicate plot`),
		weed_biomass = as.numeric(r8$`weed density (kg/hectare)`)
	)

	d <- merge(d1, d2b, by = c("treatment", "rep"), all = TRUE)
	d <- merge(d, d5, by = c("treatment", "rep"), all = TRUE)
	d <- merge(d, d6, by = c("treatment", "rep"), all = TRUE)
	d <- merge(d, d7, by = c("treatment", "rep"), all = TRUE)
	d <- merge(d, d8, by = c("treatment", "rep"), all = TRUE)
	d$record_id <- seq_len(nrow(d))

	d$cover_crop <- ifelse(grepl("B. juncea-V. villosa", d$treatment), "brown mustard;hairy vetch",
		ifelse(grepl("B. juncea monoculture", d$treatment), "brown mustard", "none"))
	d$biosolarized <- grepl("biosolarized|solarized", d$treatment)

	d$crop <- "eggplant"
	# from publication
	d$country <- "United States"
	d$adm1 <- "California"
	d$location <- "UC Davis Plant Pathology Research Farm"
	d$yield_part <- "fruit"
	d$yield_isfresh <- TRUE
	d$geo_from_source <- TRUE
	d$latitude <- 38.5194239
	d$longitude <- -121.7684936
	d$is_survey <- FALSE
	d$on_farm <- FALSE
	d$trial_id <- "1"
	d$planting_date <- "2023"

	# time-series observations -> long table
	l3 <- data.frame(
		treatment = r3a$Treatment,
		rep = as.integer(r3a$`Replicate plot`),
		DAP = as.integer(r3a$Week * 7),
		crop_health = as.character(r3a$`Health rating`)
	)
	l4 <- data.frame(
		treatment = r4a$Treatment,
		rep = as.integer(r4a$`Replicate plot`),
		DAP = as.integer(r4a$weeks * 7),
		plant_height = as.numeric(r4a$`height (m)`) * 100
	)

	dlong <- merge(l3, l4, by = c("treatment", "rep", "DAP"), all = TRUE)
	dlong <- merge(d[, c("treatment", "rep", "record_id")], dlong, by = c("treatment", "rep"))
	dlong <- dlong[, c("record_id", "DAP", "plant_height", "crop_health")]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}


