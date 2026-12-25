# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# yield_subplot: grain yield estimated from a sample of 1 m2 within the plot, kg/ha (yield is for the entire plot)
# hill_density: number of harvested rice hills per ha

carob_script <- function(path) {

"
Upland Rice Multi-Environment Trials in Madagascar (Field and Pedigree Data)

This dataset contains data from multi-environment upland rice variety trials conducted in Madagascar between 2022 and 2025 as part of the DINAAMICC and MAKIS projects. The trials were carried out across multiple locations and farmer fields and include data on grain yield, flowering time, and farmers’ varietal appreciation.
The R code used for data processing, analysis, and visualization is available in the associated CIRAD GitLab repository: https://gitlab.cirad.fr/agap/giv/MET-Madagascar.
"

issues <- "
	The README has \"dry grain weight\". It is assumed that this is air-dried (fresh weight) and not oven-dried.
	Two very high mineral fertilizer rates were kept: 1250 (BON-CEF-3/23-24) and 1875 kg/ha (VAK-GSDM-4/23-24).
	Maturity is 1 to 26 days after harvest for 30 plots; kept as reported.
	The README mentions trials at research stations, but these are not identified; all records have a farmer.
"

notes <- "
	There is one record for each plot. trial_id is the combination of farm and season (ENV_ID).
	85 trials only have farmer rankings. These have one record for each variety, without plot, yield or phenology data.
	The farmer rankings for seven traits are in the long data. 1 is the best; 4 is for varieties that were not in the top three.
	The visual score (1 is worst, 9 is best) was reversed to match \"aspect\" (1 is best). A single 0 was set to NA.
	In trial VAK-DIN-8/23-24 the plots were labelled as those of VAK-DIN-11/23-24; the trial number was corrected.
	Three other plot names that are used twice within a trial got the suffix \"b\".
	Harvest and maturity of a plot in HM-CEF-14/24-25 were changed from 2025-02-04 to 2025-04-02 (day and month swapped).
	N, P and K are 0 if no mineral fertilizer was used; otherwise the product is not known. Neither is the type of organic fertilizer.
	Coordinates are from GPS or approximated from the village, with random noise (< 1 km). Elevation is from a raster.
	Year of birth (used to compute age) has random noise (at most two years); farm area has some noise too.
	adm1 is the former province (GADM); the regions are adm2.
	MISSING: yield_moisture
	NOT PROCESSED
	A.csv (relationship matrix, computed from the pedigrees); grain weights (yield is computed from these).
	Number of hills in the 1 m2 sample.
"

	uri <- "doi:10.18167/DVN1/XKQ9SX"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD;FOFIFA;CEFFEL;BIOV",
		publication = NA,
		project = "DINAAMICC;MAKIS",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety",
		response_vars = "yield;yield_subplot;hill_density;flowering_days;maturity_days;aspect;rank_score",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "data.csv"]
	f2 <- ff[basename(ff) == "cov.csv"]
	f3 <- ff[basename(ff) == "eval.csv"]
	f4 <- ff[basename(ff) == "pedigree.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2, na.strings=c("NA", ""))
	r3 <- read.csv(f3)
	r4 <- read.csv(f4, fileEncoding="UTF-8-BOM", na.strings=c("NA", ""))

	# dates are month/day/year
	fdate <- function(x) as.character(as.Date(x, "%m/%d/%Y"))

	d1 <- data.frame(
		trial_id = r1$ENV_ID,
		plot_id = r1$PLOT,
		plot_row = r1$ROW,
		plot_columns = r1$COL,
		rep = r1$REP,
		variety_code = r1$GEN,
		flowering_date = fdate(r1$FLO_DATE),
		maturity_date = fdate(r1$MAT_DATE),
		harvest_date = fdate(r1$HARVEST_DATE),
		flowering_days = as.numeric(r1$DTF),
		maturity_days = as.numeric(r1$DTM),
		harvest_days = as.numeric(r1$DTH),
		# t/ha to kg/ha
		yield = r1$GY * 1000,
		yield_subplot = r1$GY_m2 * 1000,
		hills = r1$PSH,
		# from 9 is best to 1 is best
		aspect = 10 - ifelse(r1$EVAL == 0, NA, r1$EVAL)
	)

	# wrong trial number in the plot names
	i <- d1$trial_id == "VAK-DIN-8/23-24"
	d1$plot_id[i] <- sub("VAK-DIN-11-", "VAK-DIN-8-", d1$plot_id[i])
	i <- duplicated(d1$plot_id)
	d1$plot_id[i] <- paste0(d1$plot_id[i], "b")

	# day and month swapped; the other plots in this trial were harvested on 8 and 12 April, planted on 2 December 2024
	i <- which(d1$trial_id == "HM-CEF-14/24-25" & d1$harvest_date == "2025-02-04")
	d1$harvest_date[i] <- d1$maturity_date[i] <- "2025-04-02"
	d1$harvest_days[i] <- d1$maturity_days[i] <- 121

	d3 <- data.frame(
		trial_id = r3$ENV_ID,
		variety_code = r3$GEN,
		rank_variable = c(General="overall", Earliness="earliness", Diseases="disease resistance", Height="plant height",
			Lodging="lodging resistance", Grain="grain quality", Production="yield")[r3$TRAIT],
		rank_score = r3$RANK
	)

	d3$variety_code[d3$variety_code == "Primavera"] <- "PRIMAVERA"

	# trials with rankings only
	x <- unique(d3[!(d3$trial_id %in% d1$trial_id), c("trial_id", "variety_code")])
	d <- carobiner::bindr(d1, x)

	fer <- r2$FERT_MIN_DOSE
	no_fer <- ifelse(!is.na(fer) & fer == 0, 0, NA)

	d2 <- data.frame(
		trial_id = r2$ENV_ID,
		adm2 = r2$REGION,
		adm3 = r2$DISTRICT,
		location = r2$COMMUNE,
		longitude = r2$LONG,
		latitude = r2$LAT,
		elevation = r2$ELE,
		planting_date = fdate(r2$SOWING_DATE),
		plot_area = r2$PLOT_SIZE,
		previous_crop = tolower(trimws(r2$PRECEDENT)),
		# t/ha to kg/ha
		OM_amount = r2$FERT_ORG_DOSE * 1000,
		OM_used = r2$FERT_ORG_DOSE > 0,
		fertilizer_amount = fer,
		fertilizer_used = fer > 0,
		N_fertilizer = no_fer,
		P_fertilizer = no_fer,
		K_fertilizer = no_fer,
		# tanety is rainfed upland, baiboho is poorly irrigated (README)
		irrigated = c("Tanety"=FALSE, "Baiboho"=TRUE, "Paddy Field"=TRUE)[r2$FIELD_TYPE],
		landscape_position = c("Tanety"="upland (tanety)", "Baiboho"="alluvial (baiboho)", "Paddy Field"="paddy field")[r2$FIELD_TYPE],
		soil_color = tolower(r2$SOIL_COLOR),
		# soil fertility according to the farmer
		soil_quality = tolower(r2$SOIL_FERTILITY),
		farmer_gender = c(M="male", W="female")[r2$GENDER],
		age = as.numeric(substr(fdate(r2$SOWING_DATE), 1, 4)) - r2$YEAR_OF_BIRTH,
		farmland = r2$FARM_AREA
	)

	prev <- matrix(c(
		"fallow", "none",
		"beans", "common bean",
		"peanut", "groundnut",
		"soy", "soybean",
		"peas", "pea",
		"sweet potato", "sweetpotato",
		"maize + legumes", "maize;legume",
		"mais + mucuna", "maize;velvet bean",
		"raigrass", "rye grass",
		"ray grass", "rye grass",
		"tomate", "tomato",
		"vegetables", "vegetable",
		# probably sweet or chili pepper; not black pepper
		"pepper", "vegetable"
	), ncol=2, byrow=TRUE)
	d2$previous_crop <- carobiner::replace_values(d2$previous_crop, prev[,1], prev[,2])

	d <- merge(d, d2, by="trial_id", all.x=TRUE)

	d$hill_density <- d$hills / d$plot_area * 10000
	d$hills <- NULL

	# parents are named with their code
	r4 <- merge(r4, data.frame(dame = r4$name, dame_name = r4$long_name), by="dame", all.x=TRUE)
	r4 <- merge(r4, data.frame(sire = r4$name, sire_name = r4$long_name), by="sire", all.x=TRUE)
	d4 <- data.frame(
		variety_code = r4$name,
		variety = r4$long_name,
		variety_pedigree = ifelse(is.na(r4$dame), NA, paste(r4$dame_name, "x", r4$sire_name)),
		variety_release_year = r4$year_of_registration
	)
	d4 <- d4[r4$tested == "Y", ]

	# README, section 9
	d5 <- data.frame(
		variety_code = c("CHH", "F172", "F173", "F181", "F186", "F200", "F201"),
		variety_alt = c("Tsipolitra", "Mavokely", "Volamena", "Vary Spida", "Vohirana", "Sambatra", "Soary")
	)
	d4 <- merge(d4, d5, by="variety_code", all.x=TRUE)
	d4$variety_traits <- "FOFIFA-CIRAD highland variety"
	d4$variety_traits[d4$variety_code %in% c("F182", "F185")] <- "FOFIFA-CIRAD mid-west variety"
	d4$variety_traits[grepl("^SD", d4$variety_code)] <- "FOFIFA-CIRAD highland breeding line"
	d4$variety_traits[grepl("^N", d4$variety_code)] <- "NERICA"
	d4$variety_origin <- "Madagascar"
	d4$variety_origin[d4$variety_code == "CHH"] <- "Nepal"
	d4$variety_traits[d4$variety_code == "CHH"] <- NA
	i <- d4$variety_code %in% c("PRIMAVERA", "S410")
	d4$variety_origin[i] <- "Brazil"
	d4$variety_traits[i] <- NA
	d4$variety_origin[grepl("^N", d4$variety_code)] <- NA

	d <- merge(d, d4, by="variety_code", all.x=TRUE)
	d$treatment <- d$variety

	dlong <- merge(d3, d4[, c("variety_code", "variety")], by="variety_code", all.x=TRUE)
	dlong$variety_code <- NULL

	d$country <- "Madagascar"
	# former provinces
	d$adm1 <- ifelse(d$adm2 %in% c("Amoron'i Mania", "Haute Matsiatra"), "Fianarantsoa", "Antananarivo")
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 2000
	d$geo_source <- "GPS or village location, with random noise"

	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
