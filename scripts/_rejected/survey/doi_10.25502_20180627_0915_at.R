# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Only 220 of 3,600 records have an area and a harvest in standard units; the harvest is what the farmer expected.
# The coordinates were moved by about 10 degrees, and the states are codes without a key, so the location is not known.

carob_script <- function(path) {

"
The Cassava Monitoring Survey (CMS) in Nigeria household and plot level data

The Cassava Monitoring Survey (CMS) in Nigeria household and plot level data.
"

issues <- "
	REJECT CANDIDATE: all 2,487 coordinates in gps_data_offset.csv carry an undocumented ~+10 deg privacy offset outside Nigeria, and ZoneID/StateID/LgaID lack a codebook.
	Most area and harvest records use unstandardizable local units (plot, pickup, wheelbarrow, basin, igba); left NA for field_size and expected_yield.
	Some expected_yield values reach 4e6 kg/ha (e.g. 5 m2 with 40 bags or 0.5 ha with 8000 bags); kept as recorded.
	Yield moisture and fresh/dry basis are not stated in the metadata; yield_isfresh left NA.
	No publication DOI in the deposit.
"

notes <- "
	Cassava Monitoring Survey (CMS), Nigeria (2015, n = 2,483 households across 16 states).
	Merges 9 modules (variety/plot, GPS/dates, traits/fertilizer, PPI, household roster, land categories, institutions, associations, livestock).
	Variety-level harvest asks \"how much cassava root will you harvest\", so standardized estimates map to expected_yield.
	Only standardized area (Hectare, Acre, Meter square) and harvest (Bag 50kg, Bag 100kg) units are converted.
	Livestock herd counts are stored in the auxiliary long table (hhid, animal, heads).
	Corrupt GPS altitudes (<= 0 m or > 2500 m; Nigeria max is 2419 m) are set to NA.
	Missing: latitude, longitude (offset outside Nigeria), adm1, adm2 (unlabeled numeric codes).
	Not processed: Unstandardizable local area/harvest units (plot, football field, igba, chain, rope, pickup, wheelbarrow, basin, basket, caster, headpan, truck).
	Not processed: Unlabeled numeric location codes (ZoneID, StateID, LgaID, LocalityID, EnumerationID).
	Not processed: dna.csv (leaf DNA adoption samples), farmer_preference1-4_all-regions.csv (trait ranking scores).
	Not processed: household_assets_all-regions.csv, production_asset_all-regions.csv, processing_machines_all-regions.csv (asset inventories).
	Not processed: metadata_*.csv and keys_land_category_all_region.csv: codebooks used for column mapping.
"

	uri <- "doi:10.25502/20180627/0915/at"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "CMS",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "expected_yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 55
	)

	f1 <- ff[basename(ff) == "cassava_variety_all-regions.csv"]
	f2 <- ff[basename(ff) == "gps_data_offset.csv"]
	f3 <- ff[basename(ff) == "cassava_traits-preference_all-regions.csv"]
	f4 <- ff[basename(ff) == "cassava_ppi_all-regions.csv"]
	f5 <- ff[basename(ff) == "household_composition_all-regions.csv"]
	f6 <- ff[basename(ff) == "land_category_all-regions.csv"]
	f7 <- ff[basename(ff) == "institution_variable_all-regions.csv"]
	f8 <- ff[basename(ff) == "association_all-regions.csv"]
	f9 <- ff[basename(ff) == "livestock_owned_all-regions.csv"]

	na_str <- c("", "NA", "N/A")
	# Household x variety cassava production module
	r1 <- read.csv(f1, na.strings = na_str)
	# Survey dates, elevation, and privacy-offset GPS (coordinates omitted)
	r2 <- read.csv(f2, na.strings = na_str)
	# Household cassava fertilizer use and trait preferences
	r3 <- read.csv(f3, na.strings = na_str)
	# Poverty probability index module (housing, water, sanitation)
	r4 <- read.csv(f4, na.strings = na_str)
	# Household member demographic roster
	r5 <- read.csv(f5, na.strings = na_str)
	# Household land holding categories
	r6 <- read.csv(f6, na.strings = na_str)
	# Institutional contact and credit access module
	r7 <- read.csv(f7, na.strings = na_str)
	# Farmer association and cooperative membership module
	r8 <- read.csv(f8, na.strings = na_str)
	# Household livestock ownership module
	r9 <- read.csv(f9, na.strings = na_str)

	# 1. Cassava variety rows (only varieties cultivated or with area/harvest reported)
	keep_v <- !is.na(r1$HouseID) & (
		!is.na(r1$Area_cass_pltd) | !is.na(r1$cassv_root_harvest) |
		(!is.na(r1$cultv_last_seasn) & r1$cultv_last_seasn == "Yes") |
		(!is.na(r1$plant_this_year) & r1$plant_this_year == "Yes")
	)
	u1 <- trimws(r1$Unit_Area_cass_pltd[keep_v])
	a1 <- as.numeric(r1$Area_cass_pltd[keep_v])
	fsize <- ifelse(u1 == "Hectare", a1,
		ifelse(u1 == "Acre", a1 * 0.4046863,
		ifelse(u1 == "Meter square", a1 / 10000, NA_real_)))
	fsize[!is.na(fsize) & fsize <= 0] <- NA_real_
	hu1 <- trimws(r1$cassv_root_harvstUnit[keep_v])
	hq1 <- as.numeric(r1$cassv_root_harvest[keep_v])
	hkg <- ifelse(hu1 == "Bag(50kg)", hq1 * 50,
		ifelse(hu1 == "Bag(100kg)", hq1 * 100, NA_real_))
	d1 <- data.frame(
		hhid = as.character(r1$HouseID[keep_v]),
		variety = trimws(r1$Imp_cassv_var_name[keep_v]),
		seed_source = tolower(trimws(r1$first_stem_cuttn_source[keep_v])),
		field_size = fsize,
		expected_yield = ifelse(!is.na(fsize) & !is.na(hkg), hkg / fsize, NA_real_)
	)

	# 2. Survey dates and elevation per household (offset GPS coordinates omitted)
	k2 <- !is.na(r2$HouseID) & !duplicated(r2$HouseID)
	elev <- as.numeric(r2$Altitude[k2])
	# Nigeria max elevation is 2419 m; values <= 0 or > 2500 m are GPS errors
	elev[!is.na(elev) & (elev <= 0 | elev > 2500)] <- NA_real_
	d2 <- data.frame(
		hhid = as.character(r2$HouseID[k2]),
		interview_date = as.character(as.Date(r2$Start_date[k2], format = "%d/%m/%Y")),
		survey_year = 2015L,
		elevation = elev
	)

	# 3. Household cassava fertilizer use
	k3 <- !is.na(r3$HouseID) & !duplicated(r3$HouseID)
	d3 <- data.frame(
		hhid = as.character(r3$HouseID[k3]),
		fertilizer_used = ifelse(r3$hhd_apply_fert[k3] == "Yes", TRUE,
			ifelse(r3$hhd_apply_fert[k3] == "No", FALSE, NA))
	)

	# 4. Housing, drinking water, and sanitation from PPI module
	k4 <- !is.na(r4$HouseID) & !duplicated(r4$HouseID)
	fl <- tolower(trimws(r4$Main_floorn_material[k4]))
	rf <- tolower(trimws(r4$Main_roofn_material[k4]))
	hq <- ifelse(!is.na(fl) & !is.na(rf), paste0("floor: ", fl, "; roof: ", rf),
		ifelse(!is.na(fl), paste0("floor: ", fl), ifelse(!is.na(rf), paste0("roof: ", rf), NA_character_)))
	d4 <- data.frame(
		hhid = as.character(r4$HouseID[k4]),
		housing_quality = hq,
		water_source = tolower(trimws(r4$drinkn_water_sourc[k4])),
		sanitation = tolower(trimws(r4$Sanitation_type[k4]))
	)

	# 5. Household head demographics and member counts
	k5 <- !is.na(r5$HouseID)
	d5_mem <- data.frame(
		hhid = as.character(r5$HouseID[k5]),
		n = 1L,
		aw = as.integer(!is.na(r5$Sex[k5]) & r5$Sex[k5] == "Female" & !is.na(r5$Age[k5]) & r5$Age[k5] >= 18),
		am = as.integer(!is.na(r5$Sex[k5]) & r5$Sex[k5] == "Male" & !is.na(r5$Age[k5]) & r5$Age[k5] >= 18),
		c5 = as.integer(!is.na(r5$Age[k5]) & r5$Age[k5] < 5),
		c18 = as.integer(!is.na(r5$Age[k5]) & r5$Age[k5] < 18),
		eld = as.integer(!is.na(r5$Age[k5]) & r5$Age[k5] > 65)
	)
	d5a <- aggregate(cbind(n, aw, am, c5, c18, eld) ~ hhid, d5_mem, sum)
	names(d5a) <- c("hhid", "hh_size", "hh_adult_women", "hh_adult_men", "hh_child_5", "hh_child_18", "hh_elders")

	k5h <- k5 & !is.na(r5$hhd_Relation) & r5$hhd_Relation == "Household head"
	d5b <- data.frame(
		hhid = as.character(r5$HouseID[k5h]),
		sex = tolower(trimws(r5$Sex[k5h])),
		age = as.numeric(r5$Age[k5h]),
		civil_status = tolower(trimws(r5$Marital_status[k5h])),
		education_years = as.numeric(r5$Edu_years[k5h]),
		occupation = tolower(trimws(r5$Main_occupation[k5h]))
	)
	d5b <- d5b[!duplicated(d5b$hhid), ]
	d5b$civil_status[d5b$civil_status == "divorced or seperated"] <- "divorced/separated"
	d5 <- merge(d5a, d5b, by = "hhid", all = TRUE)

	# 6. Standardized household land holdings (Hectare, Acre, Meter square only)
	k6 <- !is.na(r6$HouseID)
	lu6 <- trimws(r6$Land_unit[k6])
	lh6 <- as.numeric(r6$Land_holdng[k6])
	lha <- ifelse(lu6 == "Hectare", lh6,
		ifelse(lu6 == "Acre", lh6 * 0.4046863,
		ifelse(lu6 == "Meter square", lh6 / 10000, NA_real_)))
	lha[!is.na(lha) & lha < 0] <- NA_real_
	d6_all <- data.frame(hhid = as.character(r6$HouseID[k6]), cat = trimws(r6$Land_category[k6]), ha = lha)
	d6_own <- d6_all[d6_all$cat == "Total owned land", c("hhid", "ha")]
	d6_own <- d6_own[!duplicated(d6_own$hhid), ]
	names(d6_own)[2] <- "farmland_owned"
	d6_op <- d6_all[d6_all$cat == "Total operated land", c("hhid", "ha")]
	d6_op <- d6_op[!duplicated(d6_op$hhid), ]
	names(d6_op)[2] <- "farmland"
	d6_ri <- d6_all[d6_all$cat == "Rented in land", c("hhid", "ha")]
	d6_ri <- d6_ri[!duplicated(d6_ri$hhid), ]
	names(d6_ri)[2] <- "farmland_rentedin"
	d6_ro <- d6_all[d6_all$cat == "Rented out land", c("hhid", "ha")]
	d6_ro <- d6_ro[!duplicated(d6_ro$hhid), ]
	names(d6_ro)[2] <- "farmland_rentedout"
	d6 <- Reduce(function(x, y) merge(x, y, by = "hhid", all = TRUE), list(d6_own, d6_op, d6_ri, d6_ro))

	# 7. Credit access per household
	k7 <- !is.na(r7$HouseID) & !is.na(r7$credit_access)
	d7 <- aggregate(credit_access ~ HouseID, r7[k7, ], function(z) any(z == "Yes"))
	names(d7) <- c("hhid", "credit_access")
	d7$hhid <- as.character(d7$hhid)

	# 8. Cooperative membership per household
	k8 <- !is.na(r8$HouseID) & !is.na(r8$Association) & r8$Association == "Cooperative"
	d8 <- data.frame(
		hhid = as.character(r8$HouseID[k8]),
		cooperative_member = ifelse(r8$H01_Ass_member[k8] == "Yes", TRUE,
			ifelse(r8$H01_Ass_member[k8] == "No", FALSE, NA))
	)
	d8 <- d8[!duplicated(d8$hhid), ]

	# 9. Livestock counts in long format (hhid, animal, heads)
	anim_map <- c(
		"Cattle" = "cattle",
		"Donkey" = "donkey",
		"Doves/pigeons" = "pigeon",
		"Goats" = "goat",
		"Horses" = "horse",
		"Pigs" = "pig",
		"Poultry(Chicken, Guinea)" = "poultry",
		"Rabbits" = "rabbit",
		"Sheep(ram)" = "sheep"
	)
	k9 <- !is.na(r9$HouseID) & r9$Livestock_owned %in% names(anim_map)
	dlong <- data.frame(
		hhid = as.character(r9$HouseID[k9]),
		animal = unname(anim_map[r9$Livestock_owned[k9]]),
		heads = as.numeric(r9$Total_Number_of_livestk_owned[k9])
	)
	dlong <- dlong[!is.na(dlong$heads) & dlong$heads > 0, ]

	# Assemble household table and merge with variety rows (retain households without variety rows)
	d_hh <- Reduce(function(x, y) merge(x, y, by = "hhid", all = TRUE),
		list(d2, d3, d4, d5, d6, d7, d8))
	d <- merge(d_hh, d1, by = "hhid", all = TRUE)
	d$country <- "Nigeria"
	d$crop <- "cassava"
	d$yield_part <- "roots"
	d$yield_isfresh <- as.logical(NA)
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$trial_id <- as.character(seq_len(nrow(d)))

	dlong <- dlong[dlong$hhid %in% d$hhid, ]
	rownames(dlong) <- NULL

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
