# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Datasets from the Area-Based Farm Household Survey in 11 provinces from the Mekong Delta River in Vietnam. The Metrics and Indicators for Tracking in GRiSP (MISTIG) main objective is to collect quantitative data from rice farm households in South and South East Asia for the purpose of monitoring progress towards Global Rice Science Partnership (GRiSP) intermediate development outcomes (IDOs). Other objectives: To provide insight into constraints to adoption, adoption, technology targeting, evaluation, and impact assessment. To make data available for scientists at social sciences and other departments of IRRI for research and publication purposes (2024-07-02)"

issues <- "
	Fertilizer (G1.2) and pesticide (G2.2/G3.2) quantities are recorded per household x season; NPK rates are divided by total household cultivated area for that season, and rows with unspecified NPK/complete grades have NA for unknown elements.
	A small share of D2&D3 records use 'Others (specify)' production units (41 rows) or zero area and have NA yield.
"

notes <- "
	Plot-by-season records from D2&D3 are preserved (instead of collapsing to one row per household) so crop, field_size, yield, seed_rate, variety, and season are plot-specific.
	14 Vietnam households lacking GPS coordinates are filled from same-village (adm4) or same-commune (adm3) mean coordinates (geo_from_source = FALSE).
	NPK elemental rates convert P2O5 (/2.29) and K2O (/1.2051) from G1.2 nutrient percentages and kg quantities.
	NOT PROCESSED: Assets/tools (C1-C4), variety preference/adoption modules (D4, E1-E4, F3.2, F7, F8, G8, G9), fungicide/molluscicide/rodenticide/other chemical modules (G4-G7), marketing/consumption/income/credit/shocks/gender modules (H-U).
"

	uri <- "doi:10.7910/DVN/6LSM9X"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI;IITA",
		publication = NA,
		project = "GRiSP",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_completion = 55,
		carob_contributor = "Blessing Dzuda",
		carob_date = "2026-05-22",
		carob_effort = NA,
		design = NA
	)

	f1 <- ff[basename(ff) == "A1toA3-Household_information_VN_final-non sensitive data.dta"]
	f2 <- ff[basename(ff) == "A4-GPS_VN_final.dta"]
	f3 <- ff[basename(ff) == "B-Household_characteristics_VN_final-non sensitive data.dta"]
	f5 <- ff[basename(ff) == "D1-Landholding_information_VN_final.dta"]
	f6 <- ff[basename(ff) == "D2&D3-Plot_list_&_Rice_varieties_and_seeds_VN_final.dta"]
	f9 <- ff[basename(ff) == "F1-Seedbed_establishment_VN_final.dta"]
	f10 <- ff[basename(ff) == "F2-Land_preparation_VN_final.dta"]
	f14 <- ff[basename(ff) == "G1.2-Fertilizer_use_VN_final.dta"]
	f16 <- ff[basename(ff) == "G2.2-Insecticide_use_VN_final.dta"]
	f18 <- ff[basename(ff) == "G3.2-Herbicide_use_VN_final.dta"]

	r1 <- carobiner::read.dta(f1, FALSE)
	r2 <- carobiner::read.dta(f2, FALSE)
	r3 <- carobiner::read.dta(f3, FALSE)
	r5 <- carobiner::read.dta(f5, FALSE)
	r6 <- carobiner::read.dta(f6, FALSE)
	r9 <- carobiner::read.dta(f9, FALSE)
	r10 <- carobiner::read.dta(f10, FALSE)
	r14 <- carobiner::read.dta(f14, FALSE)
	r16 <- carobiner::read.dta(f16, FALSE)
	r18 <- carobiner::read.dta(f18, FALSE)

	# A1toA3 + A4: household geography and interview date
	country_labels <- c("1" = "Philippines", "2" = "Vietnam", "3" = "India", "4" = "Bangladesh", "5" = "Myanmar")
	adm1_labels <- c(
		"1" = "Kien Giang", "2" = "An Giang", "3" = "Long An", "4" = "Dong Thap",
		"5" = "Soc Trang", "6" = "Tien Giang", "7" = "Can Tho", "8" = "Tra Vinh",
		"9" = "Hau Giang", "10" = "Vinh Long", "11" = "Bac Lieu", "12" = "Ca Mau", "13" = "Ben Tre"
	)
	d1 <- data.frame(
		hhid = as.character(r1$HHID),
		country = unname(country_labels[as.character(r1$country_)]),
		adm1 = unname(adm1_labels[as.character(r1$vietnam_state)]),
		adm2 = tools::toTitleCase(tolower(trimws(as.character(r1$vietnam_District)))),
		adm3 = tools::toTitleCase(tolower(trimws(as.character(r1$vietnam_commune)))),
		adm4 = tools::toTitleCase(tolower(trimws(as.character(r1$vietnam_village)))),
		interview_date = as.character(as.Date(substr(as.character(r1$Interview_Date), 1, 10), format = "%d/%m/%Y"))
	)
	d2 <- data.frame(
		hhid = as.character(r2$HHID),
		longitude = as.numeric(r2$Longitude),
		latitude = as.numeric(r2$Latitude)
	)
	d2 <- d2[!duplicated(d2$hhid), ]
	d1 <- merge(d1, d2, by = "hhid", all.x = TRUE)

	# Fill 14 missing GPS coordinates from village (adm4) then commune (adm3) means
	fill_geo <- function(x, grp) {
		key <- do.call(paste, c(x[grp], sep = "|"))
		mlon <- tapply(x$longitude, key, mean, na.rm = TRUE)
		mlat <- tapply(x$latitude, key, mean, na.rm = TRUE)
		j <- is.na(x$longitude); x$longitude[j] <- as.vector(mlon[key[j]])
		j <- is.na(x$latitude); x$latitude[j] <- as.vector(mlat[key[j]])
		x$longitude[is.nan(x$longitude)] <- NA
		x$latitude[is.nan(x$latitude)] <- NA
		x
	}
	miss <- is.na(d1$longitude) | is.na(d1$latitude)
	d1 <- fill_geo(d1, c("country", "adm1", "adm2", "adm3", "adm4"))
	d1 <- fill_geo(d1, c("country", "adm1", "adm2", "adm3"))
	d1$geo_from_source <- !miss

	# B: household literacy (household head / respondent)
	edu_labels <- c("1" = "Cannot read & write", "2" = "Can sign only", "3" = "Can read only", "4" = "Can read and write")
	d3 <- data.frame(
		hhid = as.character(r3$HHID),
		education = unname(edu_labels[as.character(r3$Literacy)])
	)
	d3 <- aggregate(education ~ hhid, data = d3, FUN = function(x) {
		x <- unique(na.omit(x))
		if (length(x) == 0) NA_character_ else paste(x, collapse = ";")
	})

	# D1: landholding ownership & soil texture
	unit_to_ha <- c("1" = 1, "2" = 0.404686, "3" = 0.0001, "4" = 0.250838, "5" = 0.031354, "6" = 0.004047, "7" = 0.012641, "8" = 0.050586)
	soil_labels <- c("1" = "sand", "2" = "clay", "3" = "loam", "4" = "clay loam", "5" = "sandy loam", "6" = "silt")
	area_ha <- as.numeric(r5$Area_) * unname(unit_to_ha[as.character(r5$Area_unit)])
	d5 <- data.frame(
		hhid = as.character(r5$HHID),
		farmland_owned = ifelse(r5$Ownership_status == 1, area_ha, NA_real_),
		farmland_rentedin = ifelse(r5$Ownership_status %in% c(2, 3, 6), area_ha, NA_real_),
		farmland_rentedout = ifelse(r5$Ownership_status %in% c(4, 5, 7), area_ha, NA_real_),
		soil_texture = unname(soil_labels[as.character(r5$Soil_type)])
	)
	d5_num <- aggregate(cbind(farmland_owned, farmland_rentedin, farmland_rentedout) ~ hhid, data = d5,
		FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE), na.action = stats::na.pass)
	d5_soil <- aggregate(soil_texture ~ hhid, data = d5, FUN = function(x) {
		x <- unique(na.omit(x))
		if (length(x) == 0) NA_character_ else paste(x, collapse = ";")
	}, na.action = stats::na.pass)
	d5 <- merge(d5_num, d5_soil, by = "hhid", all = TRUE)

	# D2&D3: plot x season crop, area, yield, seed_rate, variety, planting_method
	est_labels <- c("1" = "transplanting", "2" = "broadcasting", "3" = "broadcasting", "4" = "line sowing", "5" = "line sowing", "6" = "unknown")
	crop_labels <- c("1" = "rice", "2" = NA, "3" = "wheat", "4" = "maize", "5" = "legume", "6" = "vegetable", "7" = "unknown", "8" = "unknown")
	season_labels <- c("1" = "summer", "2" = "winter")
	plot_ha <- as.numeric(r6$Area) / 10000
	plot_ha[!is.na(plot_ha) & plot_ha <= 0] <- NA
	# unit_production == 1 is kg
	prod_kg <- ifelse(r6$unit_production == 1, as.numeric(r6$Quantity_), NA_real_)
	d6 <- data.frame(
		hhid = as.character(r6$HHID),
		plot_id = as.character(r6$Plot_ID),
		season_plot = as.character(r6$season_plot),
		season = unname(season_labels[as.character(r6$season_plot)]),
		crop = unname(crop_labels[as.character(r6$Name_Crop)]),
		variety = trimws(as.character(r6$Variety_Name)),
		planting_method = unname(est_labels[as.character(r6$method_crop_est)]),
		field_size = plot_ha,
		yield = ifelse(!is.na(plot_ha) & !is.na(prod_kg), prod_kg / plot_ha, NA_real_),
		seed_rate = ifelse(!is.na(plot_ha) & !is.na(r6$Seed_rate), as.numeric(r6$Seed_rate) / plot_ha, NA_real_),
		crop_price = as.numeric(r6$Farm_Gate_Price) * 1000 # thousand VND/kg -> VND/kg
	)
	d6$variety[d6$variety == ""] <- NA
	# Total household area per season for converting household-season fertilizer totals to kg/ha
	hh_season_area <- aggregate(field_size ~ hhid + season_plot, data = d6, FUN = function(x) sum(x, na.rm = TRUE))
	names(hh_season_area)[3] <- "season_area_ha"

	# F1: hired seedbed labour days
	d9 <- data.frame(
		hhid = as.character(r9$hhid),
		season_plot = as.character(r9$season_plot),
		plot_labour_hired = as.numeric(r9$hired_day)
	)
	d9 <- aggregate(plot_labour_hired ~ hhid + season_plot, data = d9,
		FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE), na.action = stats::na.pass)

	# F2: land preparation implement
	tool_labels <- c(
		"1" = "manual", "2" = "animal", "3" = "2 wheel tractor", "4" = "4 wheel tractor",
		"5" = "floating tiller", "6" = "transplanter", "7" = "drum seeder", "8" = "reaper",
		"11" = "combine"
	)
	d10 <- data.frame(
		hhid = as.character(r10$HHID),
		season_plot = as.character(r10$season_plot),
		land_prep_implement = unname(tool_labels[as.character(r10$land_prep_power_used)])
	)
	d10 <- aggregate(land_prep_implement ~ hhid + season_plot, data = d10, FUN = function(x) {
		x <- unique(na.omit(x))
		if (length(x) == 0) NA_character_ else paste(x, collapse = ";")
	}, na.action = stats::na.pass)

	# G1.2: fertilizer quantities (kg) x nutrient percentages -> elemental kg per hh x season -> kg/ha
	f_qty <- ifelse(r14$fertilizer_use_unit_fertilizer == 1, as.numeric(r14$fertilizer_use_quantity), NA_real_)
	d14 <- data.frame(
		hhid = as.character(r14$HHID),
		season_plot = as.character(r14$season_plot),
		fert_kg = f_qty,
		N_kg = f_qty * as.numeric(r14$N) / 100,
		P_kg = f_qty * (as.numeric(r14$P) / 100) / 2.29,
		K_kg = f_qty * (as.numeric(r14$K) / 100) / 1.2051
	)
	sum_strict <- function(x) if (any(is.na(x))) NA_real_ else sum(x)
	d14_f <- aggregate(fert_kg ~ hhid + season_plot, data = d14, FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE), na.action = stats::na.pass)
	d14_npk <- aggregate(cbind(N_kg, P_kg, K_kg) ~ hhid + season_plot, data = d14, FUN = sum_strict, na.action = stats::na.pass)
	d14 <- merge(d14_f, d14_npk, by = c("hhid", "season_plot"), all = TRUE)
	d14 <- merge(d14, hh_season_area, by = c("hhid", "season_plot"), all.x = TRUE)
	ok_sa <- !is.na(d14$season_area_ha) & d14$season_area_ha > 0
	d14$fertilizer_amount <- ifelse(ok_sa, d14$fert_kg / d14$season_area_ha, NA_real_)
	d14$N_fertilizer <- ifelse(ok_sa, d14$N_kg / d14$season_area_ha, NA_real_)
	d14$P_fertilizer <- ifelse(ok_sa, d14$P_kg / d14$season_area_ha, NA_real_)
	d14$K_fertilizer <- ifelse(ok_sa, d14$K_kg / d14$season_area_ha, NA_real_)
	d14 <- d14[, c("hhid", "season_plot", "fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer")]

	# G2.2: insecticides
	insctcde_labels <- c(
		"REGENT" = "fipronil", "GERENT" = "fipronil", "CAGENT" = "fipronil", "CAGENT 3G" = "fipronil",
		"ACTARA" = "thiamethoxam", "KARATE" = "lambda-cyhalothrin", "SHERPA" = "cypermethrin",
		"PREVATHON" = "chlorantraniliprole", "REVATHON" = "chlorantraniliprole", "REVARTHON" = "chlorantraniliprole",
		"PADAN" = "cartab", "BADAN" = "cartab", "BADANG" = "cartab",
		"BASUDIN" = "diazinon", "BUSUDIN" = "diazinon", "DIAZAN" = "diazinon",
		"ABAMECTIN" = "abamectin", "AMAMECTIN" = "emamectin benzoate", "EMAMECTIN" = "emamectin benzoate",
		"TIK ABAMEC" = "abamectin", "AGBAMEC" = "abamectin", "VIBAMEC" = "abamectin",
		"ABA SUPER" = "abamectin", "ABACOL" = "abamectin", "AMECTINAIC" = "abamectin",
		"EMAPLANT" = "emamectin benzoate", "EMAK" = "emamectin benzoate", "TUNGMECTIN" = "abamectin",
		"CHESS 50WG" = "pymetrozine", "NEWCHESS" = "pymetrozine", "CHEES" = "pymetrozine", "SIEU CHESS" = "pymetrozine",
		"INDO SUPER" = "indoxacarb", "INDOXACARB" = "indoxacarb",
		"OSHIN" = "dinotefuran", "OSIN" = "dinotefuran", "APPLAUD" = "buprofezin",
		"DIOPHOS" = "chlorpyrifos", "DIAPHOS" = "chlorpyrifos",
		"CYPER ALPHA" = "cypermethrin;alpha-cypermethrin", "CYPERAN" = "cypermethrin",
		"SITEXALPHA" = "alpha-cypermethrin", "MOCAP" = "ethoprop", "DANITOL" = "fenpropathrin",
		"VIRTAKO" = "chlorantraniliprole;thiamethoxam", "VIRTAKO 40WG" = "chlorantraniliprole;thiamethoxam",
		"VOLIAM" = "chlorantraniliprole;thiamethoxam", "ADMIRE O-TED" = "imidacloprid"
	)
	d16 <- data.frame(
		hhid = as.character(r16$HHID),
		season_plot = as.character(r16$season_plot),
		insecticide_product = unname(insctcde_labels[trimws(as.character(r16$insecticides_use_applied))])
	)
	d16 <- aggregate(insecticide_product ~ hhid + season_plot, data = d16, FUN = function(x) {
		x <- unique(unlist(strsplit(na.omit(x), ";")))
		if (length(x) == 0) NA_character_ else paste(x, collapse = ";")
	}, na.action = stats::na.pass)

	# G3.2: herbicides
	herb_labels <- c(
		"GLYPHOSAN" = "glyphosate", "KAPHOSAT" = "glyphosate",
		"CLINCHER" = "cyhalofop-butyl", "CLIPER" = "cyhalofop-butyl", "LINCHOR" = "cyhalofop-butyl", "CYBU" = "cyhalofop-butyl",
		"SOFIT" = "pretilachlor", "sofit" = "pretilachlor", "CANTACHLOR" = "pretilachlor", "SONATO" = "pretilachlor",
		"2,4 D AMINE" = "2,4-D", "CO 2.4 D" = "2,4-D",
		"FACET" = "quinclorac", "PHACET" = "quinclorac",
		"TOPSHOT" = "oxyfluorfen", "STAMP" = "propanil", "DUAL" = "metolachlor",
		"SUNRICE" = "penoxsulam", "WHIP'S" = "fenoxaprop-p-ethyl", "ROCKET" = "oxadiazon",
		"GRAMOXONE" = "paraquat dichloride", "GFAXONE" = "paraquat dichloride"
	)
	d18 <- data.frame(
		hhid = as.character(r18$HHID),
		season_plot = as.character(r18$season_plot),
		herbicide_product = unname(herb_labels[trimws(as.character(r18$herbicide_use_applied))])
	)
	d18 <- aggregate(herbicide_product ~ hhid + season_plot, data = d18, FUN = function(x) {
		x <- unique(na.omit(x))
		if (length(x) == 0) NA_character_ else paste(x, collapse = ";")
	}, na.action = stats::na.pass)

	# Assemble final plot x season table
	d <- merge(d6, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d3, by = "hhid", all.x = TRUE)
	d <- merge(d, d5, by = "hhid", all.x = TRUE)
	d <- merge(d, d9, by = c("hhid", "season_plot"), all.x = TRUE)
	d <- merge(d, d10, by = c("hhid", "season_plot"), all.x = TRUE)
	d <- merge(d, d14, by = c("hhid", "season_plot"), all.x = TRUE)
	d <- merge(d, d16, by = c("hhid", "season_plot"), all.x = TRUE)
	d <- merge(d, d18, by = c("hhid", "season_plot"), all.x = TRUE)
	d$season_plot <- NULL

	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$currency <- "VND"
	d$yield_isfresh <- TRUE
	d$yield_part <- ifelse(d$crop %in% c("rice", "maize", "wheat"), "grain",
	                ifelse(d$crop == "legume", "seed",
	                ifelse(d$crop == "vegetable", "leaves", "none")))
	d$trial_id <- paste(d$hhid, d$plot_id, seq_len(nrow(d)), sep = "_")

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
