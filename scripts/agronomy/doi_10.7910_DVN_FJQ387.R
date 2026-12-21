# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# contour_banks: whether contour banks (fanya juu/chini) were installed (logical)
# cob_yield: maize cob yield excluding grain (kg/ha)

carob_script <- function(path) {

"
Biophysical and Socio-Economic Benefits of Contour Farming

Contour farming with banks stabilization using fodder crops (trees and grass) was introduced and validated by Africa RISING researchers in Kongwa and Kiteto district. The technology involves the construction of Fanya chini (bank-below-ditch) along a contour on the upper edge of the field as the first line of defense to capture run-off entering the field, and Fanya juu (bank-over-ditches) is constructed along contours within the field to intercept run-off water. Food crops are grown in the alleys between the Fanya juus. Fodder trees ( e.g. Gliricidia sepium), grass fodder (e.g. Guatemala; Tripsacum spp), and/or cover crops can be planted on the banked soil to stabilize the ridges and provide multiple benefits to farmers. The benefits of this technology include the reduction of soil erosion and the loss of nutrients to rehabilitate land for crop production. In addition, it produces fodder and fuelwood from vegetation grown on the banks to diverse production and income sources as a risk mitigation and climate adaptation strategy. This dataset contains data collected to validate this technology with farmers.
"

issues <- "
	soil_S header says SO4-S (mg/kg) while codebook says Sulphate; kept as mg S/kg without conversion.
	Farmer practice control rows lack year, landscape position, and coordinates.
"

notes <- "
	Georeferenced to Mlali ward centroid (GADM 4.1 adm3, Kongwa, Dodoma) from dataset description.
	Soil properties from soil_contourFarming.csv merged by contour/control treatment (two blank rows dropped).
	MISSING: planting_date, harvest_date, fertilizer rates, and yield moisture.
	NOT PROCESSED
	004_fodder_contourFarming.csv: byte-identical duplicate of 002_yield_cf_contourFarming-1.csv.
	kilocalories and Protein columns: fixed scalar conversions of maize grain yield.
"

	uri <- "doi:10.7910/DVN/FJQ387"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "ICRAF",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "contour_banks",
		response_vars = "yield",
		carob_contributor = "Blessing Dzuda",
		carob_date = "2026-09-24",
		carob_completion = 99,
		carob_effort = 5
	)

	f2 <- ff[basename(ff) == "002_yield_cf_contourFarming-1.csv"]
	f3 <- ff[basename(ff) == "003_yield_ff_contourFarming.csv"]
	f5 <- ff[basename(ff) == "soil_contourFarming.csv"]

	r2 <- read.csv(f2, fileEncoding = "latin1")
	r3 <- read.csv(f3, fileEncoding = "latin1")
	r5 <- read.csv(f5, fileEncoding = "latin1")
	r5 <- r5[!is.na(r5$pHw), ]

	d2 <- data.frame(
		date = as.character(r2$Year),
		landscape_position = tolower(r2$Site),
		rep = as.integer(r2$Plot),
		plot_id = as.character(r2$Plot),
		treatment = gsub("^contour([1-6])$", "contour \\1", tolower(r2$Contour.)),
		yield = r2$Grain..t.ha. * 1000,
		y_residue = r2$Stover..t.ha. * 1000,
		#cob_yield = r2$Cob..t.ha. * 1000,
		elevation = NA_real_,
		trial_id = paste0("contour_", r2$Year)
	)

	d3 <- data.frame(
		date = NA_character_,
		landscape_position = NA_character_,
		rep = NA_integer_,
		plot_id = as.character(r3$FarmerID),
		treatment = "control",
		yield = r3$Grain..t.ha. * 1000,
		y_residue = r3$Stover..t.ha. * 1000,
		#cob_yield = r3$Cob..t.ha. * 1000,
		elevation = as.numeric(r3$Elevation..m.),
		trial_id = "farmer_fields"
	)

	d <- rbind(d2, d3)

	soil <- data.frame(
		treatment = tolower(trimws(r5$Plot.ID)),
		soil_pH = r5$pHw,
		soil_N_total = r5$Total.N.... * 10000, # % to mg/kg
		soil_SOC = r5$OC....,
		soil_P = r5$Bry.1_.P..mg.kg.soil..,
		soil_S = r5$SO4...S..mg.kg.soil.., # SO4-S (mg S/kg soil)
		soil_Ca_exch = r5$Exch..Ca2...Cmolkg.1.,
		soil_Mg_exch = r5$Exch..Mg2...Cmolkg.1.,
		soil_Na_exch = r5$Exch.Na...Cmolkg.1.,
		soil_K_exch = r5$Exch..K...Cmolkg.1.,
		soil_bd = r5$Bulky.density..g.cm3.,
		soil_sand = r5$Sand,
		soil_silt = r5$Silt....,
		soil_clay = r5$Clay....,
		soil_texture = trimws(gsub("\u00A0", " ", tolower(r5$Textural.Class)))
	)

	d <- merge(d, soil, by="treatment", all.x=TRUE)

	d$country <- "Tanzania"
	d$adm1 <- "Dodoma"
	d$adm2 <- "Kongwa"
	d$adm3 <- "Mlali"
	# Coordinates for Mlali ward (GADM 4.1 adm3) from dataset metadata
	d$longitude <- 36.7439
	d$latitude <- -6.2791
	d$geo_uncertainty <- 9320
	d$geo_source <- "GADM 4.1, adm3"
	d$geo_from_source <- FALSE

	d$crop <- "maize"
	d$contour_banks <- d$treatment != "control"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	d$yield_part <- "grain"
	d$yield_isfresh <- NA

	soilmeta <- data.frame(variable = "soil_P", method = "Bray1")

	carobiner::write_files(path, meta, d, var_meta=soilmeta, issues=issues, notes=notes)
}
