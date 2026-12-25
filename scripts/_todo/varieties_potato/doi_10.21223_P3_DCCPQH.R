# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# photosynthesis: net photosynthesis rate of a leaflet (umol CO2 m-2 s-1, LI-6400XT).
# stomatal_conductance: light-saturated maximum stomatal conductance of a leaflet (mol H2O m-2 s-1, LI-6400XT).
# PRI: photochemical reflectance index.
# leaf_D13C: leaf carbon-13 isotopic discrimination (per mil).
# tuber_D13C: tuber carbon-13 isotopic discrimination (per mil).

carob_script <- function(path) {

"
Dataset for: Ecophysiological and remotely sensed measurements taken in a trial testing potential growth of the potato minicore (2017)

Field experiment to assess physiological performance of 24 different genotypes, using ecophysiologial traits (net photosynthesis, stomatal conductance, carbon isotope discrimination, fluorescence), yield and remotely sensed variables (leaf area, canopy cover, NDVI) taken by octocopter (drone - 14 multiespectral aerial images were adquired) along the growing season of the first trial of potato minicore carried out under an Augmented design during July-November 2017 at La Molina CIP experimental station (Lima-Peru)
"

issues <- "
	The paper gives fertilizer as 180-100-160 kg/ha; assumed to be N-P2O5-K2O.
	Yield is per plant and is variable (0.04 to 16.9 t/ha); average by variety before use.
"

notes <- "
	Each record is one plant; plot_id has the block, minicore code and plant number. Yield is computed from the fresh tuber weight per plant and the area per plant of 2.7 m2 (1.5 x 1.8 m).
	Planting date, spacing, fertilizer, irrigation and soil data are from the paper (Silva-Diaz et al., 2020); harvest was 121 or 141 days after planting.
	Ground cover is computed from the canopy area per plant in the drone images (LA) and the area per plant. The variable CC in the data is relative to an area of 0.78 m2.
	Canopy data are not used for the 38 plants for which the source has no canopy cover, and NDVI is not used where no canopy was seen.
	In sheet D13 some accession numbers are wrong (increasing numbers); the minicore code was used to identify the varieties.

	NOT PROCESSED
	Minicore_2017_v2.xlsx: DTW (dry weight; this is FTW x DM), D13C (isotopic composition, from which the discrimination was computed), SE (standard error of the NDVI in an image).
	MINICORE 2017 DATA SET.xls: older version of the data.
	Image_description_v2.xlsx, Images_v2.rar, Images/Minicore_NIRRG_*.tif: drone images and their description.
"

	uri <- "doi:10.21223/P3/DCCPQH"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		# not in the metadata; the paper cites this dataset
		publication = "doi:10.3390/plants9060787",
		project = NA,
		design = "augmented block design with four blocks and four checks",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;yield_moisture;ground_cover;NDVI;photosynthesis;stomatal_conductance;PRI;leaf_D13C;tuber_D13C",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "Minicore_2017_v2.xlsx"]

	# tuber weight per plant
	r1 <- carobiner::read.excel(f, sheet="YIELD", na=c("", "NA"))
	# canopy area
	r2 <- carobiner::read.excel(f, sheet="CC", na=c("", "NA"))
	r3 <- carobiner::read.excel(f, sheet="NDVI", na=c("", "NA"))
	# photosynthesis and stomatal conductance
	r4 <- carobiner::read.excel(f, sheet="A & gs_max", na=c("", "NA"))
	r5 <- carobiner::read.excel(f, sheet="PRI", na=c("", "NA"))
	# isotopic discrimination in leaves and tubers
	r6 <- carobiner::read.excel(f, sheet="D13", na=c("", "NA"))

	# Methods: 1.5 m between plants, 1.8 m between rows
	plant_area <- 1.5 * 1.8

	d <- data.frame(
		variety = r1$INSTN,
		variety_code = r1$CODE,
		block_id = as.character(r1$BLOCK),
		plot_id = paste(r1$BLOCK, r1$CODE, r1$PLANT, sep="_"),
		harvest_days = r1$DAP,
		# g/plant to kg/ha
		yield = r1$FTW / 1000 * 10000 / plant_area,
		yield_moisture = 100 - r1$DM * 100
	)

	checks <- data.frame(
		variety_code = c("A", "B", "C", "D"),
		variety_alt = c("Perricholi", "Canchan", "Serranita", "Yungay"),
		variety_traits = "check"
	)
	d <- merge(d, checks, by="variety_code", all.x=TRUE)

	d$treatment <- d$variety
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$country <- "Peru"
	d$adm1 <- "Lima Province"
	d$adm2 <- "Lima"
	d$adm3 <- "La Molina"
	d$location <- "La Molina"
	d$latitude <- -12.076289
	d$longitude <- -76.948417
	d$elevation <- 244
	d$geo_from_source <- TRUE
	d$trial_id <- "Minicore_2017"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	# from the paper (Methods)
	d$planting_date <- "2017-07-05"
	d$harvest_date <- as.character(as.Date("2017-07-05") + d$harvest_days)
	d$row_spacing <- 180
	d$plant_spacing <- 150
	d$seed_density <- 10000 / plant_area
	d$N_fertilizer <- 180
	d$N_splits <- 2L
	d$P_fertilizer <- 100 / 2.29
	d$K_fertilizer <- 160 / 1.2051
	d$irrigated <- TRUE
	d$irrigation_method <- "furrow"
	d$irrigation_interval <- 9
	d$irrigation_amount <- 497
	d$soil_texture <- "sandy loam"
	d$soil_pH <- 7.6
	d$soil_SOM <- 1.35
	d$soil_P <- 38.3
	d$soil_K <- 187.7

	d2 <- data.frame(
		plot_id = paste(r2$BLOCK, r2$CODE, r2$PLANT, sep="_"),
		DAP = as.integer(r2$DAP),
		ground_cover = ifelse(is.na(r2$CC), NA, 100 * r2$LA / plant_area)
	)
	d3 <- data.frame(
		plot_id = paste(r3$BLOCK, r3$CODE, r3$PLANT, sep="_"),
		DAP = as.integer(r3$DAP),
		NDVI = r3$NDVI
	)
	d4 <- data.frame(
		plot_id = paste(r4$BLOCK, r4$CODE, r4$PLANT, sep="_"),
		DAP = as.integer(r4$DAP),
		photosynthesis = r4$A,
		stomatal_conductance = r4$gs_max
	)
	d5 <- data.frame(
		plot_id = paste(r5$BLOCK, r5$CODE, r5$PLANT, sep="_"),
		DAP = as.integer(r5$DAP),
		PRI = r5$PRI
	)
	d6 <- data.frame(
		plot_id = paste(r6$BLOCK, r6$CODE, r6$PLANT, sep="_"),
		DAP = as.integer(r6$DAP),
		leaf_D13C = ifelse(r6$TM == "leaf", r6$D13, NA),
		tuber_D13C = ifelse(r6$TM == "tuber", r6$D13, NA)
	)
	# seven samples are missing and have no plant number
	d6 <- d6[!is.na(r6$D13), ]

	d23 <- merge(d2, d3, by=c("plot_id", "DAP"), all=TRUE)
	d23$NDVI[is.na(d23$ground_cover) | (d23$ground_cover == 0)] <- NA
	dlong <- merge(d23, d4, by=c("plot_id", "DAP"), all=TRUE)
	dlong <- merge(dlong, d5, by=c("plot_id", "DAP"), all=TRUE)
	dlong <- merge(dlong, d6, by=c("plot_id", "DAP"), all=TRUE)
	dlong <- dlong[rowSums(!is.na(dlong[, -c(1:2)])) > 0, ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
