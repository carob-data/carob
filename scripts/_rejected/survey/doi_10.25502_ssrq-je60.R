# R script for "carob"
# license: GPL (>=3)

## REJECTED
# There are no yields: production_field_kg is empty for all 1081 legume fields.
# What is left is some management of the fields; most fertilizer amounts are zero.

## NEW VARIABLES
# None (all retained columns and categorical values match terminag).

carob_script <- function(path) {

"N2Africa use survey - Ghana, Malawi, 2010 - 2011

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	production_field_kg is entirely empty, so no yield observations are available in this dataset.
	Eleven fields with 0 < area < 10 have ambiguous units and are left NA for field_size, seed_rate, and fertilizer_amount.
	Six Chereponi GPS readings had latitudes 10.8-11.0 (in Togo) and were replaced by the Chereponi GADM centroid.
	No associated publication DOI is given in the deposit.
"

notes <- "
	Fifteen farm sizes above 500 ha (516 to 646744, all in Malawi) are errors and were set to NA.
	N2Africa use survey in Ghana and Malawi (2010-2011 seasons; interviews mostly 2012).
	Field area has no codebook unit but values (mode 150, 1225, 100, 2450, 4900) and seed/fertilizer rates prove m2.
	Eleven fields with 0 < area < 10 (likely acres/ha) have NA field_size to avoid 10000x conversion errors.
	Source GPS (46 farms) had latitude/longitude swapped and unsigned west/south signs; corrected and checked against GADM.
	Remaining 448 households without GPS use GADM 4.1 district centroids (adm2 in Ghana, adm1 in Malawi).
	Three households coded as Kenya (districts Wa East and Dowa) are corrected to Ghana and Malawi.
	Missing: yield, yield_part, yield_moisture, harvest_date, irrigated
	Not processed: awareness.csv: farmer knowledge of nodules, inoculant storage, and brand names (non-plot module).
	Not processed: inputs_received.csv: binary checklist of N2Africa inputs received across three seasons.
	Not processed: reasons_adoptation_a.csv, reasons_adoptation_b.csv: qualitative constraints and reasons for adoption.
	Not processed: general.csv: sector_ward (mixes Ghana regions and Malawi EPAs), organisation_diss_n2africa_tech, farmer_role_previous_season.
	Not processed: legumes_area_and_management.csv: perc_legume_versus_non_legume (mostly blank), inoculant_source, other_n2africa_tech_applied.
"

	uri <- "doi:10.25502/ssrq-je60"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 65
	)

	f1 <- ff[basename(ff) == "general.csv"]
	f2 <- ff[basename(ff) == "legumes_area_and_management.csv"]

	# Household location, GPS, demographics, farm size, and survey dates
	r1 <- read.csv(f1, stringsAsFactors=FALSE)
	# Legume field area, varieties, intercropping, seed, fertilizer, and inoculation
	r2 <- read.csv(f2, stringsAsFactors=FALSE)

	# --- d1: Location, demographics, and dates ---
	dist_raw <- tolower(trimws(r1$district_lga))
	dist_key <- dist_raw
	dist_key[dist_raw %in% c("wa east", "wast east")] <- "wa east"
	dist_key[dist_raw %in% c("bawku west", "b/w")] <- "bawku west"
	dist_key[dist_raw %in% c("chereponi", "cherepponi")] <- "chereponi"
	dist_key[dist_raw %in% c("kn/e", "k/n/e")] <- "kasena nankana east"
	dist_key[dist_raw == "nadowli"] <- "nadowli-kaleo"

	ctry <- trimws(r1$country)
	# Three Kenya entries have Ghana (Wa East) and Malawi (Dowa) farm IDs and districts
	ctry[ctry == "Kenya" & dist_key == "wa east"] <- "Ghana"
	ctry[ctry == "Kenya" & dist_key == "dowa"] <- "Malawi"

	# GADM 4.1 hierarchy and district centroids (adm2 in Ghana, adm1 in Malawi)
	geo <- data.frame(
		dist_key = c("chereponi", "karaga", "bawku west", "kasena nankana east",
			"nadowli-kaleo", "wa east", "dedza", "dowa", "lilongwe", "ntcheu", "salima"),
		adm1 = c("North East", "Northern", "Upper East", "Upper East",
			"Upper West", "Upper West", "Dedza", "Dowa", "Lilongwe", "Ntcheu", "Salima"),
		adm2 = c("Chereponi", "Karaga", "Bawku West", "Kasena Nankana East",
			"Nadowli-Kaleo", "Wa East", NA, NA, NA, NA, NA),
		g_lon = c(0.2321, -0.4805, -0.4655, -1.0436,
			-2.6309, -2.0362, 34.3664, 33.7874, 33.6843, 34.7143, 34.4306),
		g_lat = c(10.1704, 9.9834, 10.8298, 10.7599,
			10.2887, 10.0494, -14.1580, -13.5693, -14.0184, -14.8106, -13.7057),
		g_unc = c(25000, 35000, 25000, 20000,
			35000, 40000, 35000, 30000, 45000, 35000, 30000),
		g_src = c(rep("GADM 4.1 adm2 centroid", 6), rep("GADM 4.1 adm1 centroid", 5))
	)

	# Source GPS has latitude and longitude swapped and omits minus signs for W/S
	lon_src <- as.numeric(r1$gps_latitude)
	lat_src <- as.numeric(r1$gps_longitude)
	lat_c <- ifelse(ctry == "Malawi", -abs(lat_src), abs(lat_src))
	lon_c <- ifelse(ctry == "Ghana" & dist_key != "chereponi", -abs(lon_src), abs(lon_src))
	# Drop 1 Ghana longitude typo (9.5) and 6 Chereponi latitudes (10.8-11.0, in Togo)
	bad_gps <- (ctry == "Ghana" & !is.na(lon_src) & lon_src > 4) |
		(dist_key == "chereponi" & !is.na(lat_c) & lat_c > 10.5)
	lat_c[bad_gps] <- NA_real_
	lon_c[bad_gps] <- NA_real_

	elev <- as.numeric(r1$gps_altitude)
	# Drop 0 and corrupt readings (e.g. UTM northing 8486519 entered as altitude)
	elev[!is.na(elev) & (elev <= 0 | elev > 3000)] <- NA_real_

	sex <- tolower(trimws(r1$farmer_sex))
	sex[sex == "f"] <- "female"
	sex[sex == "m"] <- "male"
	sex[!sex %in% c("female", "male")] <- NA_character_

	age <- as.numeric(r1$farmer_age)
	# 0 is missing sentinel; 158 is an impossible age entry
	age[!is.na(age) & (age <= 0 | age > 110)] <- NA_real_

	farmland <- as.numeric(r1$farm_size_ha)
	farmland[which(farmland <= 0 | farmland > 500)] <- NA

	season <- trimws(as.character(r1$season))
	plant_date <- ifelse(season %in% c("2010", "2011"), season, NA_character_)

	yy <- as.integer(r1$date_survey_yyyy)
	mm <- as.integer(r1$date_survey_mm)
	dd <- as.integer(r1$date_survey_dd)
	idate <- rep(NA_character_, nrow(r1))
	ok_full <- !is.na(yy) & yy >= 2000 & !is.na(mm) & mm >= 1 & mm <= 12 & !is.na(dd) & dd >= 1 & dd <= 31
	ok_yr <- !ok_full & !is.na(yy) & yy >= 2000
	idate[ok_full] <- sprintf("%04d-%02d-%02d", yy[ok_full], mm[ok_full], dd[ok_full])
	idate[ok_yr] <- sprintf("%04d", yy[ok_yr])

	d1 <- data.frame(
		hhid = trimws(as.character(r1$farm_id)),
		country = ctry,
		dist_key = dist_key,
		location = carobiner::fix_name(trimws(r1$village), "title"),
		longitude = lon_c,
		latitude = lat_c,
		elevation = elev,
		sex = sex,
		age = age,
		farmland = farmland,
		planting_date = plant_date,
		interview_date = idate
	)
	d1$location[d1$location == ""] <- NA_character_
	d1 <- merge(d1, geo, by="dist_key", all.x=TRUE, sort=FALSE)
	d1$geo_from_source <- !is.na(d1$longitude) & !is.na(d1$latitude)
	d1$geo_uncertainty <- ifelse(d1$geo_from_source, 11000, d1$g_unc)
	d1$geo_source <- ifelse(d1$geo_from_source, NA, d1$g_src)
	miss_xy <- !d1$geo_from_source
	d1$longitude[miss_xy] <- d1$g_lon[miss_xy]
	d1$latitude[miss_xy] <- d1$g_lat[miss_xy]
	d1$dist_key <- d1$g_lon <- d1$g_lat <- d1$g_unc <- d1$g_src <- NULL
	d1 <- d1[!duplicated(d1$hhid), ]

	# --- d2: Legume field management ---
	leg <- tolower(trimws(as.character(r2$type_legume_variety)))
	crop <- rep(NA_character_, length(leg))
	crop[grepl("jenguma|soy", leg)] <- "soybean"
	crop[grepl("bush bean|climbing bean|common bean", leg)] <- "common bean"
	crop[grepl("bambara", leg)] <- "bambara groundnut"
	crop[grepl("groundnut", leg) & is.na(crop)] <- "groundnut"
	crop[grepl("cowpea", leg)] <- "cowpea"
	crop[grepl("pigeon", leg)] <- "pigeon pea"

	variety <- rep(NA_character_, nrow(r2))
	variety[grepl("jenguma", leg)] <- "Jenguma"
	vtype <- rep(NA_character_, nrow(r2))
	vtype[grepl("bush bean", leg)] <- "bush"
	vtype[grepl("climbing bean", leg)] <- "climbing"

	# Extract variety names entered into with_which_crops
	wwc_low <- tolower(trimws(as.character(r2$with_which_crops)))
	variety[is.na(variety) & wwc_low == "songutura"] <- "Songutura"
	variety[is.na(variety) & wwc_low == "chinese"] <- "Chinese"
	variety[is.na(variety) & wwc_low == "jenguma"] <- "Jenguma"
	variety[is.na(variety) & wwc_low == "jenguma and anidaso"] <- "Jenguma;Anidaso"

	map_inter_token <- function(p) {
		p <- gsub("^with\\s+", "", trimws(p))
		if (!nzchar(p) || p %in% c("na", "n/a", "n2africa", "chinese", "songutura", "jenguma", "anidaso")) return(NA_character_)
		if (grepl("soy", p)) return("soybean")
		if (grepl("bambara", p)) return("bambara groundnut")
		if (grepl("groundnut", p)) return("groundnut")
		if (grepl("cowpea", p)) return("cowpea")
		if (grepl("pigeon", p)) return("pigeon pea")
		if (grepl("millet", p)) return("pearl millet")
		if (grepl("sorghum", p)) return("sorghum")
		if (grepl("common ?bean|commo bean|beans?", p)) return("common bean")
		if (grepl("maize", p)) return("maize")
		if (grepl("tobacco", p)) return("tobacco")
		if (grepl("cotton", p)) return("cotton")
		if (grepl("^peas?$", p)) return("pea")
		p
	}

	int_raw <- toupper(trimws(r2$intercropped))
	intercropped <- ifelse(int_raw == "Y", TRUE, ifelse(int_raw == "N", FALSE, NA))
	intercrops <- rep(NA_character_, nrow(r2))
	ok_i <- !is.na(wwc_low) & nzchar(wwc_low) & intercropped %in% TRUE
	intercrops[ok_i] <- vapply(wwc_low[ok_i], function(s) {
		parts <- trimws(unlist(strsplit(s, ",|;| and ")))
		lab <- unique(unlist(lapply(parts, map_inter_token)))
		lab <- lab[!is.na(lab) & nzchar(lab)]
		if (length(lab)) paste(lab, collapse=";") else NA_character_
	}, character(1))
	# Rows where with_which_crops only held a variety name (not another crop)
	intercropped[wwc_low %in% c("chinese", "jenguma and anidaso")] <- FALSE

	# Area is in m2 (modes 150, 1225, 100, 2450, 4900); 11 values in (0, 10) have ambiguous units
	area_m2 <- as.numeric(r2$area)
	field_size <- ifelse(!is.na(area_m2) & area_m2 >= 10, area_m2 / 10000, NA_real_)

	seed_kg <- as.numeric(r2$seed_used_kg)
	seed_rate <- ifelse(!is.na(field_size) & field_size > 0 & !is.na(seed_kg) & seed_kg > 0, seed_kg / field_size, NA_real_)

	# Mineral fertilizer types and rates (kg/ha)
	app_raw <- toupper(trimws(r2$synthetic_fert_applied))
	fert_used <- ifelse(app_raw == "Y", TRUE, ifelse(app_raw == "N", FALSE, NA))

	ft_raw <- trimws(as.character(r2$synthetic_fert_types))
	fert_type <- rep(NA_character_, nrow(r2))
	for (i in seq_len(nrow(r2))) {
		if (isFALSE(fert_used[i])) {
			fert_type[i] <- "none"
			next
		}
		s <- tolower(ft_raw[i])
		if (is.na(s) || !nzchar(s) || s %in% c("farmers own source", "market", "plant spacing (75*5cm)")) next
		if (s %in% c("n", "no")) {
			fert_type[i] <- "none"
			fert_used[i] <- FALSE
			next
		}
		labs <- character()
		if (grepl("23[:.]21[:.][0o]", s)) labs <- c(labs, "NPKS")
		if (grepl("15-15-15|npk|n\\.p\\.k", s)) labs <- c(labs, "NPK")
		if (grepl("urea", s)) labs <- c(labs, "urea")
		if (grepl("dap", s)) labs <- c(labs, "DAP")
		if (grepl("\\btsp\\b", s)) labs <- c(labs, "TSP")
		if (grepl("\\bcan\\b", s)) labs <- c(labs, "CAN")
		if (grepl("\\bmop\\b", s)) labs <- c(labs, "KCl")
		if (grepl("sympal", s)) labs <- c(labs, "sympal")
		if (grepl("d[- ]?comp|super[- ]?d", s)) labs <- c(labs, "D-compound")
		if (grepl("sulphate.*ammon", s)) labs <- c(labs, "DAS")
		if (grepl("nitrogen fertilizer", s)) labs <- c(labs, "unknown")
		if (length(labs)) fert_type[i] <- paste(unique(labs), collapse=";")
	}

	fert_kg <- as.numeric(r2$amount_fert_kg)
	fert_amt <- ifelse(fert_used %in% FALSE, 0,
		ifelse(!is.na(field_size) & field_size > 0 & !is.na(fert_kg) & fert_kg > 0, fert_kg / field_size, NA_real_))

	# Elemental N, P, K, S (kg/ha) for single known products using terminag nutrient fractions
	N_fert <- P_fert <- K_fert <- S_fert <- ifelse(fert_used %in% FALSE, 0, NA_real_)
	ok_f <- !is.na(fert_amt) & fert_amt > 0 & !is.na(fert_type) & !grepl(";", fert_type, fixed=TRUE)
	# Elemental nutrient fractions (converting P2O5 / 2.29 and K2O / 1.2051)
	frac <- data.frame(
		ft = c("TSP", "urea", "CAN", "NPKS", "D-compound", "sympal", "DAS"),
		N  = c(0.00, 0.46, 0.26, 0.23, 0.10, 0.00, 0.21),
		P  = c(0.1923, 0.00, 0.00, 0.21 / 2.29, 0.20 / 2.29, 0.23 / 2.29, 0.00),
		K  = c(0.00, 0.00, 0.00, 0.00, 0.10 / 1.2051, 0.15 / 1.2051, 0.00),
		S  = c(0.02, 0.00, 0.00, 0.04, 0.09, 0.04, 0.24)
	)
	mi <- match(fert_type[ok_f], frac$ft)
	has_m <- !is.na(mi)
	idx_f <- which(ok_f)[has_m]
	mi <- mi[has_m]
	N_fert[idx_f] <- fert_amt[idx_f] * frac$N[mi]
	P_fert[idx_f] <- fert_amt[idx_f] * frac$P[mi]
	K_fert[idx_f] <- fert_amt[idx_f] * frac$K[mi]
	S_fert[idx_f] <- fert_amt[idx_f] * frac$S[mi]

	om_raw <- toupper(trimws(r2$organic_fert_applied))
	om_used <- ifelse(om_raw == "Y", TRUE, ifelse(om_raw == "N", FALSE, NA))
	ino_raw <- toupper(trimws(r2$inoculant_applied))
	inoculated <- ifelse(ino_raw == "Y", TRUE, ifelse(ino_raw == "N", FALSE, NA))

	d2 <- data.frame(
		hhid = trimws(as.character(r2$farm_id)),
		field_id = as.character(r2$field),
		crop = crop,
		variety = variety,
		variety_type = vtype,
		intercropped = intercropped,
		intercrops = intercrops,
		field_size = field_size,
		seed_rate = seed_rate,
		fertilizer_used = fert_used,
		fertilizer_type = fert_type,
		fertilizer_amount = fert_amt,
		N_fertilizer = N_fert,
		P_fertilizer = P_fert,
		K_fertilizer = K_fert,
		S_fertilizer = S_fert,
		OM_used = om_used,
		inoculated = inoculated
	)

	# --- Assemble final d ---
	d <- merge(d2, d1, by="hhid", all.x=TRUE, sort=FALSE)
	d <- d[!is.na(d$crop) & !is.na(d$hhid) & !is.na(d$country), ]
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	# the household is the unit of the survey
	d$trial_id <- d$hhid

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
