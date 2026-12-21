# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Optimizing maize yield in West and Central Africa

A study was conducted in four different environments of Ghana. The aim was to optimize maize by developing maize hybrids tolerant of high plant density. The hybrids were evaluated under three plant densities, namely, high (88,888 plants/ha), medium (66,666 plants/ha), and low (53,333 plants/ha). The experimental design was 8 x 6 alpha lattice with split plot. The experiment was replicated two times in each of the four environments. Data on different phenotypic traits were collected either by measuring or counting.
"

notes <- "
	Yield unit (t/ha -> kg/ha) and stem diameter (mm -> cm) confirmed from README.md; 2018 trial year, station sites, seasons, and Legon_off irrigation confirmed from Ygzaw et al. 2025 (doi:10.1002/pei3.70046).
	Legon_Mi and Legon_off share location Legon and are distinguished by trial_id and season (minor vs dry).
	RL and SL (% lodging) are mapped to root_lodging and stalk_lodging as percentage strings.
	Exact planting/harvest dates, N/P/K fertilizer rates, and yield_moisture are not reported in the dataset.
	NOT PROCESSED: BP, EL, FEL, ED, RPE, KPR, KPE, YPP, ULN, LA, PH/EH, TBN, TL, TBL, TS, and transformed columns (BP_tr, RL_tr, SL_tr).
"

	uri <- "doi:10.5061/dryad.sbcc2frj9"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=6, minor=NA,
		data_organization = "MAK; UGHA; IARI; MEKU; CSIR-CRI; CSIR-SARI",
		publication = "doi:10.1002/pei3.70046",
		project = NA,
		design = "8 x 6 alpha lattice with split plot",
		data_type = "experiment",
		treatment_vars = "plant_density;variety",
		response_vars = "yield;seed_weight;ears_plant;shelling_percentage;anthesis_days;silking_days;asi;maturity_days;SPAD;ear_height;plant_height;stem_diameter;root_lodging;stalk_lodging",
		carob_contributor = "Premrose Masunungure",
		carob_date = "2026-09-17",
		carob_completion = 90,
		carob_effort = 5
	)

	f1 <- ff[basename(ff) == "Optimizing_maize_yield_in_West_and_Central_Africa.xlsx"]

	r1a <- carobiner::read.excel(f1, sheet="Harvest & After Harvest", na="n/a")
	r1b <- carobiner::read.excel(f1, sheet="Before Harvest", na="n/a")

	pd_map <- c(Low = 53333, Medium = 66666, High = 88888)

	d1 <- data.frame(
		rep = as.integer(r1a$Rep),
		block_id = as.character(r1a$Block),
		variety = r1a$Genotype,
		trial_id = r1a$Environment,
		plant_density = unname(pd_map[r1a$PD]),
		ears_plant = as.numeric(r1a$EPP),
		shelling_percentage = as.numeric(r1a$SP),
		seed_weight = as.numeric(r1a$HKW) * 10, # 100-kernel wt (g) -> 1000-kernel wt (g)
		yield = as.numeric(r1a$Yield) * 1000    # t/ha -> kg/ha (README)
	)

	d2 <- data.frame(
		rep = as.integer(r1b$Rep),
		block_id = as.character(r1b$Block),
		trial_id = r1b$Environment,
		variety = r1b$Genotype,
		plant_density = unname(pd_map[r1b$PD]),
		anthesis_days = as.numeric(r1b$DA),
		silking_days = as.numeric(r1b$DS),
		asi = as.numeric(r1b$ASI),
		maturity_days = as.numeric(r1b$DM),
		SPAD = as.numeric(r1b$CHC),
		ear_height = as.numeric(r1b$EH),
		plant_height = as.numeric(r1b$PH),
		stem_diameter = as.numeric(r1b$SD) / 10, # mm -> cm (README)
		root_lodging = ifelse(is.na(r1b$RL), NA_character_, paste0(round(as.numeric(r1b$RL), 2), "%")),
		stalk_lodging = ifelse(is.na(r1b$SL), NA_character_, paste0(round(as.numeric(r1b$SL), 2), "%"))
	)

	d <- merge(d1, d2, by = c("rep", "block_id", "trial_id", "variety", "plant_density"), all = TRUE)

	# Coordinates, seasons, and irrigation from Ygzaw et al. 2025 (doi:10.1002/pei3.70046)
	loc <- data.frame(
		trial_id = c("Fumesua", "Legon_off", "Legon_Mi", "Nyankpala"),
		location = c("Fumesua", "Legon", "Legon", "Nyankpala"),
		adm1 = c("Ashanti", "Greater Accra", "Greater Accra", "Northern"),
		season = c("major", "dry", "minor", "wet"),
		irrigated = c(FALSE, TRUE, FALSE, FALSE),
		latitude = c(6.7147, 5.660, 5.660, 9.391),
		longitude = c(-1.5397, -0.191, -0.191, -1.008),
		geo_from_source = TRUE
	)

	d <- merge(d, loc, by = "trial_id", all.x = TRUE)

	d$country <- "Ghana"
	d$planting_date <- "2018"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$crop <- "maize"
	d$variety_type <- "hybrid"
	d$yield_part <- "grain"
	d$yield_isfresh <- NA

	carobiner::write_files(path, meta, d, notes=notes)
}
