# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# visual_score: EVAL visual assessment, 1 (worst) to 9 (best); 0 kept as recorded.

carob_script <- function(path) {

"
Upland Rice Multi-Environment Trials in Madagascar (Field and Pedigree Data)

This dataset contains data from multi-environment upland rice variety trials conducted in Madagascar between 2022 and 2025 as part of the DINAAMICC and MAKIS projects. The trials were carried out across multiple locations and farmer fields and include data on grain yield, flowering time, and farmers’ varietal appreciation.
The R code used for data processing, analysis, and visualization is available in the associated CIRAD GitLab repository: https://gitlab.cirad.fr/agap/giv/MET-Madagascar.
"

	issues <- "
	Mineral fertilizer is product mass (kg/ha) with unknown grade, so N/P/K left NA; fertilizer_amount used.
	Organic fertilizer is product mass (t/ha) without product type (OM_type NA).
	PRECEDENT_CATEGORY \"Other\" not mapped to previous_crop. Soil fertility class and farm area not mapped.
	fertilizer_amount reaches 1875 kg/ha (above terminag max 1000); kept as reported.
	on_farm=TRUE for all rows (farmer gender present); README also mentions research stations.
	"

	notes <- "
	Plot grain yield, flowering, and maturity from Field/data.csv, joined to Field/cov.csv and Pedigree/pedigree.csv.
	GY is t/ha dry grain (README: GW dry grain weight; GY derived), stored as kg/ha with yield_moisture 0.
	Farmer rank is General trait only (1-3; 4 = not in top 3), joined by ENV_ID and GEN.
	Coordinates in cov.csv; some village approximations; all released coords jittered <1 km (geo_uncertainty 1000).
	ELE is raster elevation at the recorded coordinates (README), not an independent field measurement.
	Field type: Tanety = rainfed upland; Baiboho / Paddy Field = irrigated (README).
	Not processed: Pedigree/A.csv relationship matrix. Farmer preference traits other than General.
	Not processed: GY_m2, GW_m2, PSH, PSH_m2 (1 m2 sample / harvested hills; not plant density).
	Not processed: SOIL_FERTILITY (subjective Low/Medium/High). YEAR_OF_BIRTH. FARM_AREA. PRECEDENT free text.
	"

	uri <- "doi:10.18167/DVN1/XKQ9SX"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD; FOFIFA; CEFFEL; BIOV",
		publication = NA,
		project = "DINAAMICC; MAKIS",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety",
		response_vars = "yield;flowering_days;maturity_days;rank_score;visual_score",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 80,
		carob_effort = 0
	)

	mdy <- function(x) {
		x <- sub(" .*", "", trimws(as.character(x)))
		x[x %in% c("", "NA")] <- NA
		# README: dates are MM/DD/YYYY
		as.character(as.Date(x, "%m/%d/%Y"))
	}

	f1 <- ff[basename(ff) == "data.csv"]
	f2 <- ff[basename(ff) == "cov.csv"]
	f3 <- ff[basename(ff) == "eval.csv"]
	f4 <- ff[basename(ff) == "pedigree.csv"]

	r <- read.csv(f1)
	r1 <- read.csv(f2)
	r2 <- read.csv(f3)
	r3 <- read.csv(f4)

	rank <- r2[r2$TRAIT == "General", c("ENV_ID", "GEN", "RANK")]
	rank <- rank[!duplicated(rank[c("ENV_ID", "GEN")]), ]
	names(rank)[names(rank) == "RANK"] <- "rank_score"

	ped <- data.frame(
		name = r3$name,
		variety = trimws(r3$long_name),
		dame = trimws(r3$dame),
		sire = trimws(r3$sire),
		variety_release_year = as.integer(trimws(as.character(r3$year_of_registration))),
		stringsAsFactors = FALSE
	)
	blank <- is.na(ped$variety) | ped$variety == ""
	ped$variety[blank] <- ped$name[blank]
	dame <- ped$dame
	sire <- ped$sire
	dame[is.na(dame)] <- ""
	sire[is.na(sire)] <- ""
	ped$variety_pedigree <- ifelse(dame != "" & sire != "", paste(dame, "x", sire), NA_character_)
	# Breeding/origin groups from README catalogue
	vgroup <- c(
		CHH = "imported Nepal highland",
		F161 = "FOFIFA-CIRAD highland", F171 = "FOFIFA-CIRAD highland", F172 = "FOFIFA-CIRAD highland",
		F173 = "FOFIFA-CIRAD highland", F180 = "FOFIFA-CIRAD highland", F181 = "FOFIFA-CIRAD highland",
		F186 = "FOFIFA-CIRAD highland", F193 = "FOFIFA-CIRAD highland", F200 = "FOFIFA-CIRAD highland",
		F201 = "FOFIFA-CIRAD highland",
		F182 = "FOFIFA-CIRAD mid-west", F185 = "FOFIFA-CIRAD mid-west",
		N4 = "NERICA", N10 = "NERICA", N14 = "NERICA",
		PRIMAVERA = "Brazilian introduction", S410 = "Brazilian introduction",
		`SD396-108` = "FOFIFA-CIRAD highland developing", `SD433-52` = "FOFIFA-CIRAD highland developing",
		`SD434-40` = "FOFIFA-CIRAD highland developing", `SD448-5` = "FOFIFA-CIRAD highland developing",
		`SD449-19` = "FOFIFA-CIRAD highland developing"
	)
	ped$variety_traits <- unname(vgroup[ped$name])
	ped <- ped[, c("name", "variety", "variety_pedigree", "variety_release_year", "variety_traits")]

	keep <- c("ENV_ID", "REGION", "DISTRICT", "COMMUNE", "LONG", "LAT", "ELE", "SOWING_DATE",
		"PRECEDENT_CATEGORY", "FERT_ORG_DOSE", "FERT_MIN_DOSE", "FIELD_TYPE", "GENDER",
		"PLOT_SIZE", "SOIL_COLOR")
	cov <- r1[, keep]

	x <- merge(r, cov, by = "ENV_ID", all.x = TRUE)
	x <- merge(x, rank, by = c("ENV_ID", "GEN"), all.x = TRUE)
	x <- merge(x, ped, by.x = "GEN", by.y = "name", all.x = TRUE)
	x$variety[is.na(x$variety)] <- x$GEN[is.na(x$variety)]

	pc <- c(
		"Fallow" = "none",
		"Legumes" = "legume",
		"Cassava" = "cassava",
		"Potato" = "potato",
		"Vegetables" = "vegetable",
		"Sweet Potato" = "sweetpotato",
		"Rice" = "rice",
		"Maize" = "maize",
		"Maize + Legumes" = "maize;legume"
	)
	prev <- unname(pc[trimws(x$PRECEDENT_CATEGORY)])

	# README: Tanety = rainfed upland; Baiboho = poorly irrigated; Paddy Field = irrigated.
	ft <- trimws(x$FIELD_TYPE)
	ft[ft == ""] <- NA
	irr <- rep(NA, nrow(x))
	irr[ft == "Tanety"] <- FALSE
	irr[ft %in% c("Baiboho", "Paddy Field")] <- TRUE

	g <- trimws(x$GENDER)
	farmer <- rep(NA_character_, nrow(x))
	farmer[g == "M"] <- "man"
	farmer[g == "W"] <- "woman"

	plot_area <- as.numeric(x$PLOT_SIZE)
	# Three environments have PLOT_SIZE 0
	plot_area[plot_area == 0] <- NA_real_

	soilc <- tolower(trimws(x$SOIL_COLOR))
	soilc[soilc %in% c("", "na")] <- NA_character_

	d <- data.frame(
		trial_id = x$ENV_ID,
		crop = "rice",
		variety = x$variety,
		variety_code = x$GEN,
		variety_pedigree = x$variety_pedigree,
		variety_release_year = x$variety_release_year,
		variety_traits = x$variety_traits,
		treatment = x$variety,
		rep = as.integer(x$REP),
		plot_id = as.character(x$PLOT),
		plot_area = plot_area,
		country = "Madagascar",
		adm1 = carobiner::fix_name(trimws(x$REGION), "title"),
		adm2 = carobiner::fix_name(trimws(x$DISTRICT), "title"),
		location = carobiner::fix_name(trimws(x$COMMUNE), "title"),
		latitude = as.numeric(x$LAT),
		longitude = as.numeric(x$LONG),
		elevation = as.numeric(x$ELE),
		geo_from_source = TRUE,
		geo_uncertainty = 1000,
		geo_source = "dataset cov.csv (GPS or village; jittered <1 km)",
		planting_date = mdy(x$SOWING_DATE),
		flowering_date = mdy(x$FLO_DATE),
		maturity_date = mdy(x$MAT_DATE),
		harvest_date = mdy(x$HARVEST_DATE),
		flowering_days = as.numeric(x$DTF),
		maturity_days = as.numeric(x$DTM),
		yield = as.numeric(x$GY) * 1000,
		yield_part = "grain",
		yield_moisture = 0,
		previous_crop = prev,
		OM_amount = as.numeric(x$FERT_ORG_DOSE) * 1000,
		fertilizer_amount = as.numeric(x$FERT_MIN_DOSE),
		soil_color = soilc,
		irrigated = as.logical(irr),
		visual_score = as.numeric(x$EVAL),
		rank_score = as.integer(x$rank_score),
		farmer_gender = farmer,
		on_farm = TRUE,
		is_survey = FALSE
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
