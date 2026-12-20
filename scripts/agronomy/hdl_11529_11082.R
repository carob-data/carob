# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Developing crop and resource management practices for sustainable future cereal based cropping systems
"

issues <- "
	Raw sowing/harvest dates in YEAR 2010-11 Rabi, 2011 Summer, and 2011-2012 Kharif repeat 2011-12/2014 dates; reduced to YEAR (harvest_date = NA).
	FNGCDE_2 contains unexplained numeric entries (1, 3) in 2015 Mung and Maize; set to NA.
"

notes <- "
	On-station trial at ICAR-RCER Patna (MetaData_RP1: Trial_type = OnStation); rep-wise coordinates and plot areas (1000/2000 m2) from MetaData_RP1.
	P_BASAL (P2O5) and K_BASAL/K_SPLIT_1 (K2O) converted to elemental P (/2.29) and K (/1.2051); IRRIG_VOL (kL/ha) converted to mm (*0.1).
	Slash dates parsed as MM/DD/YY; 2015-16 Rabi Mustard DSOW 12-Oct-16 fixed to 2015-10-12.
	Crop typos fixed: 2014 Kharif CROP = Rabi (Arize-6444/6129) -> rice; 2012-13 S4 Rep 3 CROP = Maize (Kufri Ashoka, CT-bed) -> potato.
	Cowpea is vegetable cowpea (fresh green pods, yield_part = pod), explaining yields up to 5600 kg/ha and 36-38 day summer crop duration.
	Summer fallow rows (CEST = Fallow) dropped; FNGCDE_3 = Rogor (dimethoate) moved to insecticide_product.
	Missing: yield_moisture (not reported).
	Not processed: ZnSO4 and M_NTRNT (hydrate/composition unstated), pesticide product weights (*_AMT, active-ingredient % unstated), ENERGY_USED.
"

	uri <- "hdl:11529/11082"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT;IRRI",
		publication = NA,
		project = "CSISA",
		data_type = "experiment",
		treatment_vars = "land_prep_method;planting_method",
		response_vars = "yield",
		carob_completion = 90,
		carob_contributor = "Blessing Dzuda",
		carob_effort = NA,
		carob_date = "2026-04-01",
		design = NA
	)

	f <- ff[basename(ff) == "RawData_RP1.csv"]
	r <- read.csv(f, na.strings = c("", "NA"))
	# drop summer fallow rows with no crop or measurements
	r <- r[tolower(trimws(r$CEST)) != "fallow", ]

	# parse mixed d-b-y and m/d/y date strings in DSOW/DHARV
	parse_dates_rp1 <- function(x) {
		x <- trimws(as.character(x))
		out <- as.Date(x, format = "%d-%b-%y")
		i <- is.na(out) & !is.na(x)
		out[i] <- as.Date(x[i], format = "%m/%d/%y")
		as.character(out)
	}

	# join and standardize multi-column pesticide names
	join_chem <- function(mat, map) {
		apply(mat, 1, function(x) {
			x <- tolower(trimws(x[!is.na(x) & x != ""]))
			if (length(x) == 0) return(NA_character_)
			parts <- trimws(unlist(strsplit(x, "\\+")))
			parts <- ifelse(parts %in% names(map), unname(map[parts]), parts)
			parts <- trimws(unlist(strsplit(parts, ";")))
			parts <- unique(parts[parts != "" & !is.na(parts)])
			if (length(parts) == 0) NA_character_ else paste(parts, collapse = ";")
		})
	}

	pdate <- parse_dates_rp1(r$DSOW)
	hdate <- parse_dates_rp1(r$DHARV)
	# fix 2015-16 Rabi Mustard sowing year typo (12-Oct-16 -> 2015-10-12, harvested 12-Feb-16)
	pdate[r$YEAR == "2015-16" & r$CROP == "Mustard" & pdate == "2016-10-12"] <- "2015-10-12"

	# raw dates for 2010-11 Rabi, 2011 Summer, and 2011/2012 Kharif copy later years (2011-12 / 2014)
	yr_start <- as.integer(substr(r$YEAR, 1, 4))
	p_yr <- as.integer(substr(pdate, 1, 4))
	bad_yr <- !is.na(p_yr) & (p_yr != yr_start)
	pdate[bad_yr] <- as.character(yr_start[bad_yr])
	hdate[bad_yr] <- NA_character_

	# crop cleaning and typo fixes
	crop <- tolower(trimws(r$CROP))
	crop[crop == "rabi"] <- "rice" # 2014 Kharif hybrid rice (Arize-6444/6129)
	crop[trimws(r$VAR) == "Kufri Ashoka"] <- "potato" # 2012-13 S4 Rep 3 mislabelled Maize
	crop <- carobiner::replace_values(crop, c("mung", "mungbean"), c("mung bean", "mung bean"))

	# N, P, K (MetaData_RP1: P_BASAL is P2O5, K_BASAL/K_SPLIT_1 are K2O)
	n_all_na <- is.na(r$N_BASAL) & is.na(r$N_SPLIT_1) & is.na(r$N_SPLIT_2)
	k_all_na <- is.na(r$K_BASAL) & is.na(r$K_SPLIT_1)

	d <- data.frame(
		country = "India",
		adm1 = "Bihar",
		adm2 = "Patna",
		adm3 = "Khagaul",
		adm4 = "Sabajpura",
		location = "Research Complex for Eastern India Research Farm",
		trial_id = paste(r$YEAR, r$SEASON, sep = "_"),
		rep = as.integer(r$REP),
		treatment = r$SCENARIO,
		season = tolower(trimws(r$SEASON)),
		crop = crop,
		variety = trimws(r$VAR),
		land_prep_method = ifelse(r$TILL == "CT", "conventional", ifelse(r$TILL == "ZT", "none", NA_character_)),
		planting_method = tolower(trimws(r$CEST)),
		planting_date = pdate,
		harvest_date = hdate,
		seed_rate = as.numeric(r$SRATE),
		N_fertilizer = ifelse(n_all_na, NA_real_, rowSums(r[, c("N_BASAL", "N_SPLIT_1", "N_SPLIT_2")], na.rm = TRUE)),
		P_fertilizer = as.numeric(r$P_BASAL) / 2.29,
		K_fertilizer = ifelse(k_all_na, NA_real_, rowSums(r[, c("K_BASAL", "K_SPLIT_1")], na.rm = TRUE) / 1.2051),
		irrigation_amount = as.numeric(r$IRRIG_VOL) * 0.1, # kL/ha -> mm
		seed_treatment = trimws(r$SEED_CHEM),
		yield = as.numeric(r$YIELD) * 1000, # MT/ha -> kg/ha
		variable_cost = as.numeric(r$COST_CROP),
		crop_value = as.numeric(r$GROSS_RETURN),
		net_benefit = as.numeric(r$NET_RETURN),
		currency = "USD"
	)

	# replication-wise GPS coordinates from MetaData_RP1.csv
	geo <- data.frame(
		key = c("S1_1", "S1_2", "S1_3", "S2_1", "S2_2", "S2_3", "S3_1", "S3_2", "S3_3", "S4_1", "S4_2", "S4_3"),
		latitude = c(25.58325, 25.58325, 25.58236, 25.58325, 25.58325, 25.58229, 25.58325, 25.58325, 25.58231, 25.58325, 25.58325, 25.58233),
		longitude = c(85.05943, 85.06036, 85.05865, 85.05900, 85.06000, 85.05928, 85.05967, 85.06019, 85.05907, 85.05923, 85.05986, 85.05887)
	)
	gidx <- match(paste(r$SCENARIO, r$REP, sep = "_"), geo$key)
	d$latitude <- geo$latitude[gidx]
	d$longitude <- geo$longitude[gidx]
	d$geo_from_source <- TRUE

	# S1 was split into two 1000 m2 subplots from 2013-14 onwards; all other plots are 2000 m2 (MetaData_RP1)
	d$plot_area <- ifelse(r$SCENARIO == "S1" & yr_start >= 2013 & !(r$YEAR == "2013"), 1000, 2000)

	# S4 Rabi 2009-10 to 2012-13 was potato + maize intercrop
	is_pm <- r$SCENARIO == "S4" & d$season == "rabi" & yr_start <= 2012
	d$intercropped <- is_pm
	d$intercrops <- ifelse(is_pm & d$crop == "potato", "maize", ifelse(is_pm & d$crop == "maize", "potato", "none"))

	# herbicide, insecticide, fungicide active ingredients
	herb_map <- c(
		"glyphosat" = "glyphosate",
		"pendimethaline" = "pendimethalin",
		"bispyribac" = "bispyribac-sodium",
		"clodinofop" = "clodinafop",
		"turgasuper" = "quizalofop-ethyl"
	)
	d$herbicide_product <- join_chem(cbind(r$PRE_PLNT_CHEM, r$PRE_EMRG_CHEM_1, r$POST_EMRG_CHEM_1, r$POST_EMRG_CHEM_2), herb_map)
	d$herbicide_used <- !is.na(d$herbicide_product)

	# FNGCDE_3 = Rogor in 2015 Mung is dimethoate (insecticide)
	rogor_f3 <- ifelse(tolower(trimws(r$FNGCDE_3)) == "rogor", "rogor", NA_character_)
	ins_map <- c(
		"acetamipride" = "acetamiprid",
		"cartap hydrochlorid" = "cartab",
		"rogor" = "dimethoate"
	)
	d$insecticide_product <- join_chem(cbind(r$INSTCDE_1, r$INSTCDE_2, rogor_f3), ins_map)
	d$insecticide_used <- !is.na(d$insecticide_product)

	fng3 <- ifelse(tolower(trimws(r$FNGCDE_3)) == "rogor", NA_character_, r$FNGCDE_3)
	fng2 <- ifelse(trimws(r$FNGCDE_2) %in% c("1", "3"), NA_character_, r$FNGCDE_2)
	fng_map <- c(
		"metalaxil" = "metalaxyl",
		"dithen m-45" = "mancozeb",
		"cm-75" = "carbendazim;mancozeb",
		"taqat" = "captan;hexaconazole"
	)
	d$fungicide_product <- join_chem(cbind(r$FNGCDE_1, fng2, fng3), fng_map)
	d$fungicide_used <- !is.na(d$fungicide_product)

	# scenario treatment descriptions by experimental phase (2009-10..2012-13 vs 2013-14..2016-17)
	p1 <- c(
		S1 = "Farmer practice: Conventional broadcast wheat (Rabi)- Fallow (Summer)- Puddled random manual transplanted rice (Kharif)",
		S2 = "Zero tillage wheat- Conventional broadcast mungbean- Conventional till unpuddled manual transplanted rice",
		S3 = "Zero tillage wheat- Zero tillage vegetable cowpea- Zero tillage direct seeded rice",
		S4 = "Conventional tillage bed planted potato+maize (manual dibbling in ridges)- Conventional till vegetable cowpea- Conventional tillage direct seeded rice"
	)
	p2_rest <- c(
		S2 = "Zero tillage wheat- Zero tillage mungbean- Conventional dry till unpuddled mechanical transplanted rice",
		S3 = "Zero tillage wheat- Zero tillage mungbean- Zero tillage direct seeded rice",
		S4 = "Zero Tillage mustard - Zero tillage maize- Conventional tillage direct seeded rice"
	)
	p2_random <- "1 (Random)- Farmer practice: Conventional broadcast wheat (Rabi) - Fallow (Summer)- Puddled random manual transplanted rice (Kharif)"
	p2_line <- "1 (Line)- Conventional till seed-cum-fertiliser drill wheat- Fallow- Farmer best practice (Puddled line transplanted rice)"

	phase1 <- r$YEAR %in% c("2009-10", "2010", "2010-11", "2011", "2011-12", "2012", "2012-13", "2013")
	d$treatment[phase1] <- unname(p1[r$SCENARIO[phase1]])
	d$treatment[!phase1 & r$SCENARIO %in% c("S2", "S3", "S4")] <- unname(p2_rest[r$SCENARIO[!phase1 & r$SCENARIO %in% c("S2", "S3", "S4")]])
	d$treatment[!phase1 & r$SCENARIO == "S1" & d$planting_method %in% c("random tpr", "broadcast")] <- p2_random
	d$treatment[!phase1 & r$SCENARIO == "S1" & d$planting_method %in% c("line tpr", "drill")] <- p2_line

	# standardize planting methods
	pm_map <- c(
		"broadcast"  = "broadcasting",
		"drill"      = "drilling",
		"ct-bed"     = "line sowing",
		"dibbling"   = "dibbling",
		"random tpr" = "transplanting",
		"line tpr"   = "transplanting",
		"mtr"        = "transplanting;mechanized",
		"dsr"        = "direct seeding"
	)
	d$planting_method <- unname(pm_map[d$planting_method])

	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	d$yield_part <- ifelse(d$crop == "potato", "tubers", ifelse(d$crop == "cowpea", "pod", "grain"))
	d$yield_isfresh <- ifelse(d$crop %in% c("potato", "cowpea"), TRUE, NA)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}

