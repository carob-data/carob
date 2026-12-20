# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# commune_code: numeric commune code without text legend (checked adm3, location)
# village_code: numeric village code without text legend (checked adm4, location)
# soil_depth_class: perceived field soil depth class (shallow, medium, deep) (checked soil_depth, soil_quality)
# conservation_method: field soil and water conservation practice reported in field_m.csv (checked land_prep_method, mulch_type)
# field_distance_time: walking time from residence to field, min (checked field_distance, market_timeto)

carob_script <- function(path) {

"Baseline data for the CSAT project-Mali

The West African Sahel and dry savannahs cover a large northern sector of the sub-region from Nigeria through Benin, Niger, Burkina Faso, Mali, to Senegal where natural resource limitations, especially water scarcity and land degradation, are expected to be exacerbated by climate change. The main goal of the proposed project is to introduce climate smart agricultural technologies and innovations in the Sahel and dry savannah regions of Mali and Niger that will improve rural livelihoods and food security. In the first of the two components of the project, we will use innovation platforms (IPs) to scale out exisitng technologies along the value  chain of key commodities. In Niger the delivery mechanisms that the current Norwegian project (RED/SAACC-Niger) is applying will also be adopted. In the second project component  we  will conduct research  to develop and adapt additional technological options to expand the pool from which farmers and other value chain actors get to choose from.
"

	issues <- "
	Elemental N/P/K rates set only where NPK compound is 0 (NPK grade unstated); fertilizer_amount and fertilizer_type recorded for all plots.
	78 plots report field_size = 0 (per-ha yield/input rates left NA); 65 plots with \"Other, specify\" crop omitted.
	529 of 4,191 plots do not match field_m.csv on (HOUSEHOLD, FieldID); field-level soil/irrigation variables are NA on unmatched rows.
	Extreme values kept as reported: fertilizer_amount up to 4,900 kg/ha, sorghum yield 50 t/ha, and polygamous hh_size above terminag max 50.
	hhSize == 99 replaced by male+female when those disagree (99 treated as a cap/sentinel); ~300 missing/corrupt/DMS GPS use GADM v4.1 adm2 centroids.
	pests_and_diseases_m.csv and climate_smart_training_m.csv have broken download URLs in the repository and are ignored.
	"

	notes <- "
	CSAT baseline household survey in Mali (2,217 households, 4,191 plots across 4 regions and 10 cercles); 2018 cropping season interviewed mainly Jul-Nov 2019.
	Questionnaire PDF confirms harvest (fresh/dry) in kg/plot, plot area in ha/acre, and costs in XOF (CFA); fertilizer/seed/manure quantities are kg/plot (verified from prices ~240 XOF/kg).
	REGION (1-4) and CERCLE (101-403) decoded 1-to-1 against GADM v4.1 Mali using household GPS (PDF region numbering differs from CSV coding).
	Mixed homeGPS formats (LAT/LNG/ALT, LONG:/LONGITUDE:, French 'O/'N, decimals, slash-separated, lon/lat swaps) parsed via numeric-token extraction; DMS and mega-integer strings left NA.
	Household herd counts from livestock_assets_m.csv stored in long (summing duplicate Donkeys rows and Sheep + Ram).
	Missing: Exact planting and harvest dates, yield_moisture, variety names, NPK compound grade, and village/commune names are unavailable.
	Not processed: Socioeconomic, food-security, dietary-diversity, nonfood-expense, asset, shock, migration, market-access, group-formation, and perception modules.
	Not processed: Adoption-awareness tables (adoption_of_improved_practices_m.csv, improved_crop_storage_technology_m.csv, other_improved_practices_m.csv).
	Not processed: production_consumption_demand.csv, utilization_of_crop_revenue.csv, and empty household_income_m.csv.
	Not processed: csat_iita_baseline_questionnaire_mali_niger.pdf: survey instrument used to verify units and codes.
	"

	uri <- "doi:10.25502/d4eh-s362/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, ignore=c("pests_and_diseases_m.csv", "climate_smart_training_m.csv"))

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "CSAT",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 45,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "plot.csv"]
	f2 <- ff[basename(ff) == "field_m.csv"]
	f3 <- ff[basename(ff) == "general_details_m.csv"]
	f4 <- ff[basename(ff) == "livestock_assets_m.csv"]

	# Plot-level crop production and input table (4,191 plots)
	r1 <- utils::read.csv(f1, check.names=FALSE, na.strings=c("", "NA"))
	# Field-level soil, tenure, conservation, and irrigation table (2,694 fields)
	r2 <- utils::read.csv(f2, check.names=FALSE, na.strings=c("", "NA"))
	# Household-level demographics, GPS, and farm overview (2,217 households)
	r3 <- utils::read.csv(f3, check.names=FALSE, na.strings=c("", "NA"))
	# Household livestock counts (12 rows per household; 26,604 rows)
	r4 <- utils::read.csv(f4, check.names=FALSE, na.strings=c("", "NA"))

	# Explicit parser for the documented homeGPS formats in general_details_m.csv
	# Extract only signed decimal tokens so as.numeric() never warns on labels
	num_toks <- function(v) {
		m <- gregexpr("[-+]?[0-9]+(?:\\.[0-9]+)?", v, perl=TRUE)[[1]]
		if (length(m) == 1L && m[1] == -1L) return(numeric())
		as.numeric(regmatches(v, list(m))[[1]])
	}
	parse_gps <- function(x) {
		s <- iconv(as.character(x), from="latin1", to="UTF-8", sub="")
		s <- trimws(s)
		n <- length(s)
		lat <- lon <- elev <- rep(NA_real_, n)
		for (i in seq_len(n)) {
			v <- s[i]
			if (is.na(v) || v == "") next
			# One corrupt entry with no decimals ("55738471357782/436680049/11272398")
			if (v == "55738471357782/436680049/11272398") next
			# Strip French cardinal markers (e.g. "5.59169'O 13.14609'N 328.0") before DMS check
			v <- gsub("'[Oo0Nn]", " ", v)
			# Degree/minute DMS strings (e.g. "LONGITUDE 05° 59 53 LATITUDE 13° 12' 15") cannot be recovered reliably
			if (grepl("\u00b0|'|`", v)) next
			# Normalize separators before extracting numbers
			v <- gsub(";", " ", v, fixed=TRUE)
			v <- gsub(",", ".", v, fixed=TRUE)
			v <- gsub("322\\.O$", "322.0", v)
			tok <- num_toks(v)
			if (length(tok) < 2) next
			# Drop concatenated mega-integers with missing decimals (e.g. LONG57167...)
			tok <- tok[abs(tok) < 1e5]
			if (length(tok) < 2) next
			# LONG:/LONGITUDE: formats store lon first; LAT:/LATITUDE: store lat first
			lon_first <- grepl("LONG", s[i], ignore.case=TRUE) && !grepl("^\\s*LAT", s[i], ignore.case=TRUE)
			if (lon_first) {
				a <- abs(tok[2]); b <- -abs(tok[1]); c3 <- if (length(tok) >= 3) tok[3] else NA_real_
			} else {
				a <- tok[1]; b <- tok[2]; c3 <- if (length(tok) >= 3) tok[3] else NA_real_
			}
			if (is.na(a) || is.na(b) || abs(a) > 90 || abs(b) > 180) next
			# Study cercles span 10-16 N, 4.5-12 W; swap lon/lat when order is reversed
			if (abs(a) < 10 && abs(b) >= 10 && abs(b) <= 17) {
				tmp <- a; a <- abs(b); b <- -abs(tmp)
			} else if (a >= 10 && a <= 17 && b > 4 && b < 13) {
				b <- -b
			} else if (a >= 10 && a <= 17 && b >= -13 && b <= -4) {
				# already lat, negative lon
			} else if (a >= 10 && a <= 17 && b < -13) {
				next
			}
			if (a >= 10 && a <= 17 && b >= -13 && b <= -4) {
				lat[i] <- a
				lon[i] <- b
				if (!is.na(c3) && c3 > 0 && c3 < 1500) elev[i] <- c3
			}
		}
		data.frame(latitude=lat, longitude=lon, elevation=elev)
	}

	# Household-level table from r3
	# REGION and CERCLE mappings verified 1-to-1 against GADM v4.1 Mali using GPS points
	adm1_map <- c("1"="Koulikoro", "2"="Sikasso", "3"="Ségou", "4"="Kayes")
	adm2_map <- c(
		"101"="Koulikoro", "102"="Banamba",
		"201"="Kadiolo", "202"="Sikasso",
		"301"="Bla", "302"="Ségou", "303"="Barouéli",
		"401"="Yélimané", "402"="Nioro", "403"="Diéma"
	)

	edu_raw <- trimws(iconv(as.character(r3$eduLvl), from="latin1", to="UTF-8", sub=""))
	edu_map <- c(
		"None" = "none",
		"Alphabétisation" = "informal (literate)",
		"Koranic Studies / Franco-Arab / Medersa" = "koranic",
		"Primary level" = "elementary",
		"Secondary studies" = "secondary",
		"Formation professionnelle" = "vocational",
		"Higher studies" = "college"
	)

	mstat_map <- c(
		"Married Monogamous" = "married (monogamous)",
		"Married polygamous" = "married (polygamous)",
		"Single" = "single",
		"Widowed" = "widowed",
		"Other" = "other"
	)

	occ_map <- c(
		"Agriculture (crop + livestock)" = "agriculture",
		"Casual worker on the farm" = "casual farm worker",
		"Commerce" = "commerce",
		"Crafts" = "crafts",
		"Fishing" = "fishing",
		"Herd" = "herding",
		"Processing" = "processing",
		"Salaried employment" = "salaried employment",
		"Unemployed (None)" = "unemployed",
		"Other (specify)" = "other"
	)

	irrs_map <- c(
		"channel" = "canal",
		"drilling" = "groundwater",
		"traditional well" = "groundwater",
		"well with large diameter" = "groundwater",
		"river" = "river",
		"small retaining dam" = "small reservoir",
		"other to be specified" = "unknown"
	)

	irrm_map <- c(
		"drip irrigation" = "drip",
		"gravity irrigation" = "surface",
		"manual watering" = "manual",
		"sprinkler irrigation" = "sprinkler",
		"other to specify" = "unknown"
	)

	idate <- format(as.Date(sub(" .*", "", as.character(r3$startTime)), format="%d/%m/%Y"), "%Y-%m-%d")
	gps_df <- parse_gps(r3$homeGPS)
	hh_sz <- as.numeric(r3$hhSize)
	hh_sz[!is.na(hh_sz) & hh_sz == 0] <- NA_real_
	# hhSize == 99 is often a capped/sentinel value; prefer male+female when they disagree
	hh_mf <- as.numeric(r3$numhhMale) + as.numeric(r3$numhhFemale)
	cap99 <- !is.na(hh_sz) & hh_sz == 99 & !is.na(hh_mf) & hh_mf != 99
	hh_sz[cap99] <- hh_mf[cap99]

	d_hh <- data.frame(
		hhid = as.character(r3$HOUSEHOLD),
		country = "Mali",
		adm1 = unname(adm1_map[as.character(r3$REGION)]),
		adm2 = unname(adm2_map[as.character(r3$CERCLE)]),
		commune_code = as.character(r3$COMMUNE),
		village_code = as.character(r3$VILLAGE),
		latitude = gps_df$latitude,
		longitude = gps_df$longitude,
		elevation = gps_df$elevation,
		geo_from_source = !is.na(gps_df$latitude) & !is.na(gps_df$longitude),
		geo_source = ifelse(!is.na(gps_df$latitude) & !is.na(gps_df$longitude), "GPS", NA_character_),
		geo_uncertainty = NA_real_,
		interview_date = idate,
		survey_year = as.integer(substr(idate, 1, 4)),
		is_head = ifelse(r3$respHHhead == "Yes", TRUE, ifelse(r3$respHHhead == "No", FALSE, NA)),
		sex = tolower(trimws(as.character(r3$hhHead_gnder))),
		age = as.numeric(r3$hhHead_age),
		civil_status = unname(mstat_map[trimws(as.character(r3$hhHead_mstatus))]),
		education = unname(edu_map[edu_raw]),
		# numYrs_educ is the cleaned years-of-education column (0-18 yr)
		education_years = as.numeric(r3$numYrs_educ),
		occupation = unname(occ_map[trimws(as.character(r3$hhHead_Occptn))]),
		hh_size = hh_sz,
		farmland = as.numeric(r3$totFarmSize),
		cropland_used = as.numeric(r3$numCultvtdLnd),
		credit_access = ifelse(r3$accesCrdt == "Yes", TRUE, ifelse(r3$accesCrdt == "No", FALSE, NA)),
		irrigation_source = unname(irrs_map[trimws(as.character(r3$irrigtnSource))]),
		irrigation_method = unname(irrm_map[trimws(as.character(r3$irrigatnMethd))])
	)
	stopifnot(!anyDuplicated(d_hh$hhid))

	# Fallback GADM v4.1 adm2 centroids for the 271 households with missing/corrupt GPS
	geo_adm2 <- data.frame(
		adm2 = c("Koulikoro", "Banamba", "Kadiolo", "Sikasso", "Bla", "Ségou", "Barouéli", "Yélimané", "Nioro", "Diéma"),
		lon_c = c(-7.3646, -7.3120, -5.8511, -5.8908, -5.8155, -6.2252, -6.6333, -10.6517, -9.7843, -9.2684),
		lat_c = c(13.2365, 13.8683, 10.6120, 11.5302, 12.9175, 13.7869, 13.0385, 15.0289, 15.1499, 14.6756),
		unc_c = c(76680, 95664, 57191, 84078, 77560, 126488, 67078, 80015, 119796, 128348)
	)
	d_hh <- merge(d_hh, geo_adm2, by="adm2", all.x=TRUE, sort=FALSE)
	miss_xy <- is.na(d_hh$latitude) | is.na(d_hh$longitude)
	d_hh$latitude[miss_xy] <- d_hh$lat_c[miss_xy]
	d_hh$longitude[miss_xy] <- d_hh$lon_c[miss_xy]
	d_hh$geo_uncertainty[miss_xy] <- d_hh$unc_c[miss_xy]
	d_hh$geo_source[miss_xy] <- "GADM 4.1, adm2"
	d_hh$lon_c <- d_hh$lat_c <- d_hh$unc_c <- NULL

	# Field-level table from r2
	slope_map <- c("Gentle slope (flat)"="flat", "Medium slope"="medium slope", "Steep slope"="steep slope")
	scol <- tolower(trimws(as.character(r2$soilColor)))
	scol[scol == "other, specify"] <- NA_character_
	cmeth <- tolower(trimws(as.character(r2$conservatnMethd)))
	cmeth[cmeth == "other, specify"] <- NA_character_

	d_fld <- data.frame(
		hhid = as.character(r2$HOUSEHOLD),
		field_id = as.character(r2$FieldID),
		land_tenure = tolower(trimws(as.character(r2$ownrship))),
		soil_quality = tolower(trimws(as.character(r2$soilFert))),
		land_form = unname(slope_map[trimws(as.character(r2$slope))]),
		soil_depth_class = tolower(trimws(as.character(r2$soilDepth))),
		soil_color = scol,
		conservation_method = cmeth,
		land_prep_method = ifelse(cmeth == "no tillage", "none", ifelse(cmeth == "minimum tillage", "minimum tillage", NA_character_)),
		lime_used = ifelse(cmeth == "liming", TRUE, NA),
		irrigated = ifelse(r2$useIrrigatn == "Yes", TRUE, ifelse(r2$useIrrigatn == "No", FALSE, NA)),
		field_distance_time = as.numeric(r2$dstnceFrmRsdnce)
	)
	stopifnot(!anyDuplicated(d_fld[, c("hhid", "field_id")]))

	# Plot-level table from r1
	crop_map <- c(
		"millet" = "pearl millet",
		"maize" = "maize",
		"sorghum" = "sorghum",
		"groundnut" = "groundnut",
		"cowpea" = "cowpea",
		"rice" = "rice",
		"sesame" = "sesame",
		"vegetables" = "vegetable",
		"sweet potato" = "sweetpotato",
		"yam" = "yam",
		"soybean" = "soybean",
		"irish potato" = "potato",
		"cassava" = "cassava"
	)
	yp_map <- c(
		"pearl millet" = "grain",
		"maize" = "grain",
		"sorghum" = "grain",
		"groundnut" = "seed",
		"cowpea" = "seed",
		"rice" = "grain",
		"sesame" = "seed",
		"vegetable" = NA_character_,
		"sweetpotato" = "roots",
		"yam" = "tubers",
		"soybean" = "seed",
		"potato" = "tubers",
		"cassava" = "roots"
	)

	crp <- unname(crop_map[tolower(trimws(as.character(r1$plot1_cropCultvtd)))])

	unit <- trimws(as.character(r1$plot1_szUnit))
	fsize <- as.numeric(r1$Plot1_size)
	fsize[unit == "Acre"] <- fsize[unit == "Acre"] * 0.4046863
	fsize[!(unit %in% c("Hectare", "Acre"))] <- NA_real_
	ha_ok <- !is.na(fsize) & fsize > 0

	# Questionnaire Section E: dry and fresh harvest are kg per plot; prefer dry when > 0
	dry_kg <- as.numeric(r1$plot1_dryHrvst)
	fresh_kg <- as.numeric(r1$plot1_freshHrvst)
	yld <- rep(NA_real_, nrow(r1))
	has_dry <- ha_ok & !is.na(dry_kg) & dry_kg > 0
	has_fresh <- ha_ok & !has_dry & !is.na(fresh_kg) & fresh_kg > 0
	is_zero <- ha_ok & !has_dry & !has_fresh & !is.na(dry_kg) & dry_kg == 0 & !is.na(fresh_kg) & fresh_kg == 0
	yld[has_dry] <- dry_kg[has_dry] / fsize[has_dry]
	yld[has_fresh] <- fresh_kg[has_fresh] / fsize[has_fresh]
	yld[is_zero] <- 0
	yld_fresh <- ifelse(has_dry, FALSE, ifelse(has_fresh, TRUE, ifelse(is_zero, FALSE, NA)))

	# Intercrops from plot1_InterCrops1..14
	ic_cols <- paste0("plot1_InterCrops", 1:14)
	ic_mat <- sapply(ic_cols, function(cc) unname(crop_map[tolower(trimws(as.character(r1[[cc]])))]))
	intercrops <- apply(ic_mat, 1, function(z) {
		z <- unique(z[!is.na(z)])
		if (length(z) == 0) NA_character_ else paste(z, collapse=";")
	})

	# Variety type from plot1_variety0 (Local) and plot1_variety1 (Improved)
	v0 <- !is.na(r1$plot1_variety0)
	v1 <- !is.na(r1$plot1_variety1)
	vtype <- ifelse(v0 & v1, "local; improved", ifelse(v1, "improved", ifelse(v0, "local", NA_character_)))

	# Fertilizers and manure (kg per plot, verified from questionnaire and ~240 XOF/kg prices)
	q_npk <- as.numeric(r1$plot1_qtyNPK)
	q_urea <- as.numeric(r1$plot1_qtyUrea)
	q_dap <- as.numeric(r1$plot1_qtyDAP)
	q_man <- as.numeric(r1$plot1_qtyManure)
	q_fert <- q_npk + q_urea + q_dap
	fert_amt <- ifelse(ha_ok, q_fert / fsize, NA_real_)
	om_amt <- ifelse(ha_ok, q_man / fsize, NA_real_)

	# Exact elemental N/P/K only when NPK compound is 0 (NPK formula unstated)
	no_npk <- ha_ok & !is.na(q_npk) & q_npk == 0
	n_fert <- ifelse(no_npk, (q_urea * 0.46 + q_dap * 0.18) / fsize, NA_real_)
	p_fert <- ifelse(no_npk, (q_dap * 0.201) / fsize, NA_real_)
	k_fert <- ifelse(no_npk, 0, NA_real_)

	ftype <- vapply(seq_len(nrow(r1)), function(i) {
		ft <- c(
			if (!is.na(q_npk[i]) && q_npk[i] > 0) "NPK",
			if (!is.na(q_urea[i]) && q_urea[i] > 0) "urea",
			if (!is.na(q_dap[i]) && q_dap[i] > 0) "DAP"
		)
		if (length(ft) == 0) "none" else paste(ft, collapse="; ")
	}, character(1))

	# Labour (person-days on plot) across 6 operations x 4 worker groups
	lab_cols <- c(
		"plot1_lndPrepMale", "plot1_lndPrepFem", "plot1_lndPrepMaleChild", "plot1_lndPrepFemaleChild",
		"plot1_plantnMale", "plot1_plantnFem", "plot1_plantnMaleChild", "plot1_plantnFemaleChild",
		"plot1_fertAppMale", "plot1_fertAppFem", "plot1_fertAppMaleChild", "plot1_fertAppFemaleChild",
		"plot1_weednMale", "plot1_weednFem", "plot1_weednMaleChild", "plot1_weednFemaleChild",
		"plot1_hrvstnMale", "plot1_hrvstnFem", "plot1_hrvstMaleChild", "plot1_hrvstFemaleChild",
		"plot1_trnsptMale", "plot1_trnsptFem", "plot1_trnsptMaleChild", "plot1_trnsptFemaleChild"
	)
	weed_cols <- c("plot1_weednMale", "plot1_weednFem", "plot1_weednMaleChild", "plot1_weednFemaleChild")
	fert_lab_cols <- c("plot1_fertAppMale", "plot1_fertAppFem", "plot1_fertAppMaleChild", "plot1_fertAppFemaleChild")
	tot_lab <- rowSums(r1[, lab_cols], na.rm=TRUE)
	weed_lab <- ifelse(ha_ok, rowSums(r1[, weed_cols], na.rm=TRUE) / fsize, NA_real_)
	fert_lab <- ifelse(ha_ok, rowSums(r1[, fert_lab_cols], na.rm=TRUE) / fsize, NA_real_)

	sev_clean <- function(x) {
		z <- tolower(trimws(as.character(x)))
		z[z %in% c("not a problem", "not experienced")] <- "none"
		z
	}

	d_plot <- data.frame(
		hhid = as.character(r1$HOUSEHOLD),
		field_id = as.character(r1$FieldID),
		plot_id = as.character(r1$ID),
		trial_id = as.character(r1$ID),
		# Last cropping season prior to 2019 baseline survey (Module F1: Jul 2018-Jun 2019)
		planting_date = "2018",
		crop = crp,
		yield_part = unname(yp_map[crp]),
		field_size = fsize,
		yield = yld,
		yield_isfresh = yld_fresh,
		intercropped = ifelse(r1$plot1_intcrop == "Yes", TRUE, ifelse(r1$plot1_intcrop == "No", FALSE, NA)),
		intercrops = intercrops,
		intercrop_fraction = as.numeric(r1$plot1_prcntMnCrop) / 100,
		variety_type = vtype,
		residue_prevcrop_used = ifelse(r1$plot1_cropResdue == "Yes", TRUE, ifelse(r1$plot1_cropResdue == "No", FALSE, NA)),
		planting_method = ifelse(r1$plot1_rowPlantn == "Yes", "line sowing", NA_character_),
		seed_rate = ifelse(ha_ok, as.numeric(r1$plot1_qtySeedUsd) / fsize, NA_real_),
		fertilizer_used = ifelse(!is.na(q_fert), q_fert > 0, NA),
		fertilizer_type = ftype,
		fertilizer_amount = fert_amt,
		N_fertilizer = n_fert,
		P_fertilizer = p_fert,
		K_fertilizer = k_fert,
		OM_used = ifelse(!is.na(q_man), q_man > 0, NA),
		OM_type = ifelse(!is.na(q_man) & q_man > 0, "farmyard manure", NA_character_),
		OM_amount = om_amt,
		fertilizer_cost = ifelse(ha_ok, as.numeric(r1$plot1_totFertCost) / fsize, NA_real_),
		seed_cost = ifelse(ha_ok, as.numeric(r1$plot1_totCostSeed) / fsize, NA_real_),
		herbicide_cost = ifelse(ha_ok, as.numeric(r1$plot1_totCostHerbcdeUsd) / fsize, NA_real_),
		biocide_cost = ifelse(ha_ok, as.numeric(r1$plot1_totCostPestcdeUsd) / fsize, NA_real_),
		currency = "XOF",
		weeding_times = as.integer(r1$plot1_weednFreq),
		plot_labour = tot_lab,
		weeding_labour = weed_lab,
		fertilizer_labour = fert_lab,
		pest_severity = sev_clean(r1$plot1_insectSevrty),
		disease_severity = sev_clean(r1$plot1_diseaseSevrty),
		drought_stress = sev_clean(r1$plot1_drghtSevrty),
		flood_stress = sev_clean(r1$plot1_wtrloggnSevrty)
	)
	# Drop 65 rows where crop is "Other, specify"
	d_plot <- d_plot[!is.na(d_plot$crop), ]
	rownames(d_plot) <- NULL
	stopifnot(!anyDuplicated(d_plot$plot_id), !anyDuplicated(d_plot$trial_id))

	# Livestock long table from r4 (questionnaire lists Donkeys twice; combine Sheep + Ram)
	anim_map <- c(
		"Cattle" = "cattle",
		"Donkeys" = "donkey",
		"Horses" = "horse",
		"Goats" = "goat",
		"Sheep" = "sheep",
		"Ram" = "sheep",
		"Rabbits" = "rabbit",
		"Poultry (Chicken, Guinea fowl, Ducks)" = "poultry",
		"Doves/pigeons" = "pigeon",
		"Pigs" = "pig"
	)
	d_liv <- data.frame(
		hhid = as.character(r4$HOUSEHOLD),
		animal = unname(anim_map[trimws(as.character(r4$LIVESTOCK_ASSETS))]),
		heads = as.numeric(r4$qtyLvstck)
	)
	d_liv <- d_liv[!is.na(d_liv$animal) & !is.na(d_liv$heads), ]
	dlong <- stats::aggregate(heads ~ hhid + animal, data=d_liv, FUN=sum)
	dlong <- dlong[dlong$hhid %in% d_plot$hhid, ]
	rownames(dlong) <- NULL
	stopifnot(!anyDuplicated(dlong[, c("hhid", "animal")]))

	# Assemble final d
	d <- merge(d_plot, d_fld, by=c("hhid", "field_id"), all.x=TRUE, sort=FALSE)
	d <- merge(d, d_hh, by="hhid", all.x=TRUE, sort=FALSE)
	stopifnot(nrow(d) == nrow(d_plot), !anyNA(d$latitude))
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
