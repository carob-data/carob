# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# None (all retained columns and categorical values match terminag).

carob_script <- function(path) {

"N2Africa Baseline Survey - Ethiopia, 2014

'N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project. 

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.'
"

	issues <- "
	Multi-crop fields (intercrops/sub-plots) report one combined field harvest rather than separate per-crop yields.
	Source GPS (0.1 deg) places some border households in adjacent woredas; one altitude reading (5709 m) is set to NA.
	Non-standard local harvest units (donkey cart, donkey back, chinet, zirba) cannot be converted to kg; yields are NA.
	organic_input_applied and inoculant_applied contain non-Y/N letters (l, e, c, d, B) treated as NA.
	No associated publication DOI is given in the deposit.
	"

	notes <- "
	N2Africa baseline survey in four Ethiopian woredas (Boricha, Enemay, Pawe, Sinana), mostly 2014.
	157 harvests marked 99999.99 in harvest_amount_kg are recovered from harvest_amount_local_unit (kg or quintal = 100 kg).
	One field size of 75 ha (7500 m2, 3 timad) is corrected to 0.75 ha; 10 zero size_ha rows use size_m2 / 10000.
	123 households lacking GPS use GADM 4.1 adm3 woreda centroids; 277 source GPS readings have 0.1-degree precision.
	Household demographics, farmland, and livestock herd counts (in long) are merged on hhid.
	Missing: planting_date, harvest_date, yield_moisture, N_fertilizer, P_fertilizer, K_fertilizer, irrigated
	Not processed: f_crop_production_1.csv: size_timad, size_m2, size_acres (redundant with size_ha), walking_distance_min (unconverted time), field_managed_by, harvest_sale_decided_by.
	Not processed: a_b_general_3.csv, a_b_general_4.csv: income source shares and household assets.
	Not processed: c_livestock_feed_avail_score.csv, c_livestock_last_year.csv, c_livestock_nutrition_score.csv: monthly feed scores.
	Not processed: d_labour_1.csv, d_labour_2.csv: qualitative labour constraints; e_land_use_2.csv: free-text field rotations.
	Not processed: f_crop_production_2.csv, g_legume_utilisation_1..3.csv: free-text constraints, farm-level sales, and residue shares.
	Not processed: h_labour_saving_tools_1..2.csv, i_information_access_1..3.csv, j_nutrition_1..3.csv: tools, extension, and diet modules.
	"

	uri <- "doi:10.25502/a1qc-3b87/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA; ICRAF; WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 70,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "a_b_general_1.csv"]
	f2 <- ff[basename(ff) == "a_b_general_2.csv"]
	f3 <- ff[basename(ff) == "c_livestock_composition.csv"]
	f4 <- ff[basename(ff) == "e_land_use_1.csv"]
	f5 <- ff[basename(ff) == "f_crop_production_1.csv"]

	# Household location, GPS, and interview date
	r1 <- read.csv(f1, stringsAsFactors=FALSE)
	# Household demographics and respondent characteristics
	r2 <- read.csv(f2, stringsAsFactors=FALSE)
	# Household livestock herd counts
	r3 <- read.csv(f3, stringsAsFactors=FALSE)
	# Farm-level total land area
	r4 <- read.csv(f4, stringsAsFactors=FALSE)
	# Field-level crop production, inputs, and harvests
	r5 <- read.csv(f5, stringsAsFactors=FALSE)

	# --- d1: Location and interview date ---
	woreda_key <- tolower(sub("\\s*\\(.*", "", trimws(r1$action_site)))

	# GADM 4.1 Ethiopia admin hierarchy and woreda centroids for the 4 action sites
	gadm_eth <- data.frame(
		woreda_key = c("enemay", "pawe", "sinana", "boricha"),
		adm1 = c("Amhara", "Benshangul-Gumaz", "Oromia", "Southern Nations, Nationalities"),
		adm2 = c("Misraq Gojjam", "Metekel", "Bale", "Sidama"),
		adm3 = c("Enemay", "Pawe Special", "Sinana", "Boricha"),
		g_lon = c(38.1744, 36.4194, 40.1309, 38.2308),
		g_lat = c(10.5010, 11.3020, 7.1159, 6.8922),
		g_unc = c(25000, 25000, 35000, 25000)
	)

	lon <- as.numeric(r1$gps_longitude_dec)
	lat <- as.numeric(r1$gps_latitude_dec)
	lon[lon == 0] <- NA_real_
	lat[lat == 0] <- NA_real_
	elev <- as.numeric(r1$gps_altitude_dec)
	# -9999 is missing sentinel; values > 4500 m exceed Ethiopia's highest point
	elev[!is.na(elev) & (elev < -100 | elev > 4500)] <- NA_real_

	yy <- as.integer(r1$date_interview_yyyy)
	mm <- as.integer(r1$date_interview_mm)
	dd <- as.integer(r1$date_interview_dd)
	idate <- rep(NA_character_, nrow(r1))
	ok_full <- !is.na(yy) & yy >= 2000 & !is.na(mm) & mm >= 1 & mm <= 12 & !is.na(dd) & dd >= 1 & dd <= 31
	ok_yr <- !ok_full & !is.na(yy) & yy >= 2000
	idate[ok_full] <- sprintf("%04d-%02d-%02d", yy[ok_full], mm[ok_full], dd[ok_full])
	idate[ok_yr] <- sprintf("%04d", yy[ok_yr])

	d1 <- data.frame(
		hhid = trimws(as.character(r1$farm_id)),
		country = "Ethiopia",
		woreda_key = woreda_key,
		location = carobiner::fix_name(trimws(r1$village), "title"),
		longitude = lon,
		latitude = lat,
		elevation = elev,
		interview_date = idate
	)
	d1$location[d1$location == ""] <- NA_character_
	d1 <- merge(d1, gadm_eth, by="woreda_key", all.x=TRUE, sort=FALSE)
	d1$geo_from_source <- !is.na(d1$longitude) & !is.na(d1$latitude)
	d1$geo_uncertainty <- ifelse(d1$geo_from_source, 11000, d1$g_unc)
	d1$geo_source <- ifelse(d1$geo_from_source, "source GPS (0.1 deg)", "GADM 4.1 adm3 centroid")
	miss_xy <- !d1$geo_from_source
	d1$longitude[miss_xy] <- d1$g_lon[miss_xy]
	d1$latitude[miss_xy] <- d1$g_lat[miss_xy]
	d1$woreda_key <- d1$g_lon <- d1$g_lat <- d1$g_unc <- NULL
	d1 <- d1[!duplicated(d1$hhid), ]

	# --- d2: Household demographics ---
	sex <- tolower(trimws(r2$sex_farmer))
	sex[sex == "f"] <- "female"
	sex[sex == "m"] <- "male"
	sex[!sex %in% c("female", "male")] <- NA_character_

	head_raw <- tolower(trimws(r2$farmer_head_hh))
	is_head <- ifelse(head_raw == "y", TRUE, ifelse(head_raw == "n", FALSE, NA))

	age <- as.numeric(r2$age_farmer)
	age[age <= 0] <- NA_real_
	hh_size <- as.numeric(r2$total_number_hh)
	hh_size[hh_size <= 0] <- NA_real_

	edu <- tolower(trimws(r2$highest_education_hh))
	edu[edu == ""] <- NA_character_

	# Half of records split 0-16 by sex instead of filling children_0_16
	ch16 <- as.numeric(r2$children_0_16)
	ch_split <- as.numeric(r2$females_0_16) + as.numeric(r2$males_0_16)
	ch16[ch16 == 0 & !is.na(ch_split) & ch_split > 0] <- ch_split[ch16 == 0 & !is.na(ch_split) & ch_split > 0]

	d2 <- data.frame(
		hhid = trimws(as.character(r2$farm_id)),
		sex = sex,
		age = age,
		is_head = is_head,
		hh_size = hh_size,
		# Survey age brackets are 0-16, 17-35, 36-60, >60
		hh_child_18 = ch16,
		hh_adult_women = as.numeric(r2$females_17_35) + as.numeric(r2$females_36_60),
		hh_adult_men = as.numeric(r2$males_17_35) + as.numeric(r2$males_36_60),
		hh_elder_women = as.numeric(r2$females_over_60),
		hh_elder_men = as.numeric(r2$males_over_60),
		hh_elders = as.numeric(r2$females_over_60) + as.numeric(r2$males_over_60),
		education = edu
	)
	d2 <- d2[!duplicated(d2$hhid), ]

	# --- d3: Farm-level total land area ---
	farmland <- as.numeric(r4$total_area_ha)
	farmland[farmland <= 0] <- NA_real_
	d3 <- data.frame(
		hhid = trimws(as.character(r4$farm_id)),
		farmland = farmland
	)
	d3 <- d3[!duplicated(d3$hhid), ]

	# --- d4: Field-level crop production ---
	map_crop_tokens <- function(s) {
		s <- tolower(trimws(as.character(s)))
		if (is.na(s) || !nzchar(s)) return(character())
		# Remove area/timad/m2 annotations and cropping-system labels
		s <- gsub("[0-9]+(\\.[0-9]+)?\\s*(m2|t[ei]mad)", " ", s)
		s <- gsub("\\b(solo|relay|crop+ing|crop|mehir|belg|rented in land|rented in|local|bh540|others?|n|tree|trees|fallow ?land|grazing ?land|grazing|grass ?land|forage grass)\\b", " ", s)
		s <- gsub("[()]", " ", s)
		parts <- trimws(unlist(strsplit(s, ",|;|\\+|&| and |-|_")))
		parts <- parts[nzchar(parts)]
		out <- character()
		for (z in parts) {
			z <- gsub("\\s+", " ", z)
			if (!nzchar(z) || grepl("^[0-9.]+$", z)) next
			if (grepl("sweet ?potato|sweat potato", z)) out <- c(out, "sweetpotato")
			else if (grepl("^potato", z)) out <- c(out, "potato")
			else if (grepl("soy", z)) out <- c(out, "soybean")
			else if (grepl("ground ?nut|grounnut", z)) out <- c(out, "groundnut")
			else if (grepl("faba|fava", z)) out <- c(out, "faba bean")
			else if (grepl("common bean|^beans?$|haricot|haircot|haicot|harcot|^hb$|^hr$|^cb$", z)) out <- c(out, "common bean")
			else if (grepl("grass ?pea|grasspe", z)) out <- c(out, "grass pea")
			else if (grepl("chick ?pea|chicp", z)) out <- c(out, "chickpea")
			else if (grepl("lentil|lentel", z)) out <- c(out, "lentil")
			else if (grepl("field ?pea|^peas?$", z)) out <- c(out, "pea")
			else if (grepl("finger m|dagusa", z)) out <- c(out, "finger millet")
			else if (grepl("maize|mazie", z)) out <- c(out, "maize")
			else if (grepl("sorg|gumsor", z)) out <- c(out, "sorghum")
			else if (grepl("^tef", z)) out <- c(out, "teff")
			else if (grepl("durum wheat", z)) out <- c(out, "durum wheat")
			else if (grepl("wheat|weat", z)) out <- c(out, "wheat")
			else if (grepl("barl|bariey|barely", z)) out <- c(out, "barley")
			else if (grepl("enset", z)) out <- c(out, "enset")
			else if (grepl("sesame", z)) out <- c(out, "sesame")
			else if (grepl("^coff", z)) out <- c(out, "coffee")
			else if (grepl("^k?hat$|^chatt?$", z)) out <- c(out, "khat")
			else if (grepl("^rice$", z)) out <- c(out, "rice")
			else if (grepl("^abish$|^absh$", z)) out <- c(out, "fenugreek")
			else if (grepl("niger|noug", z)) out <- c(out, "noug")
			else if (grepl("linseed|flax", z)) out <- c(out, "flax")
			else if (grepl("peper|pepper|paper", z)) out <- c(out, "chili pepper")
			else if (grepl("sugar ?cane|sugare|suger", z)) out <- c(out, "sugarcane")
			else if (grepl("annanas", z)) out <- c(out, "pineapple")
			else if (z %in% c("avocado", "banana", "cabbage", "garlic", "mango", "papaya", "eucalyptus")) out <- c(out, z)
		}
		unique(out)
	}

	n_f <- nrow(r5)
	crop_main <- rep(NA_character_, n_f)
	intercrops <- rep(NA_character_, n_f)
	intercropped <- rep(FALSE, n_f)
	for (i in seq_len(n_f)) {
		c_all <- unique(c(
			map_crop_tokens(r5$crop_1[i]),
			map_crop_tokens(r5$crop_2[i]),
			map_crop_tokens(r5$crop_3[i]),
			map_crop_tokens(r5$crop_4[i])
		))
		if (length(c_all) >= 1) {
			crop_main[i] <- c_all[1]
			if (length(c_all) > 1) {
				intercropped[i] <- TRUE
				intercrops[i] <- paste(c_all[-1], collapse=";")
			}
		}
	}

	# Crop 1 relative share: some rows recorded as 0-1 fraction, others as 0-100 %
	share1 <- as.numeric(r5$crop_1_rel_share)
	share1[!is.na(share1) & share1 > 1] <- share1[!is.na(share1) & share1 > 1] / 100
	share1[!intercropped] <- NA_real_

	# Field size: fix 75 ha typo (7500 m2 = 3 timad = 0.75 ha) and fall back to size_m2/10000
	size_ha <- as.numeric(r5$size_ha)
	size_m2 <- as.numeric(r5$size_m2)
	size_ha[!is.na(size_ha) & size_ha == 75 & !is.na(size_m2) & size_m2 == 7500] <- 0.75
	use_m2 <- (is.na(size_ha) | size_ha <= 0) & !is.na(size_m2) & size_m2 > 0
	size_ha[use_m2] <- size_m2[use_m2] / 10000
	size_ha[size_ha <= 0] <- NA_real_

	# Harvest in kg: 99999.99 is missing sentinel; recover kg and quintal (100 kg) from local unit
	harv <- as.numeric(r5$harvest_amount_kg)
	miss_h <- is.na(harv) | harv >= 99999
	harv[miss_h] <- NA_real_
	wu <- tolower(trimws(r5$weight_unit))
	lu <- trimws(as.character(r5$harvest_amount_local_unit))
	is_num_lu <- !is.na(lu) & grepl("^[0-9]+(\\.[0-9]+)?$", lu)
	rec_kg <- miss_h & wu == "kg" & is_num_lu
	harv[rec_kg] <- as.numeric(lu[rec_kg])
	rec_q <- miss_h & wu %in% c("quintal", "quntal", "kuntal") & is_num_lu
	harv[rec_q] <- as.numeric(lu[rec_q]) * 100

	yield <- ifelse(!is.na(size_ha) & size_ha > 0, harv / size_ha, NA_real_)

	# Mineral fertilizer types: all strings are DAP, urea, none, local, or yes
	mf_raw <- tolower(trimws(as.character(r5$min_fert_type)))
	fert_type <- rep(NA_character_, n_f)
	fert_used <- rep(NA, n_f)
	for (i in seq_len(n_f)) {
		s <- mf_raw[i]
		if (is.na(s) || !nzchar(s) || s == "kg") next
		if (s %in% c("no", "non", "0", "n")) {
			fert_type[i] <- "none"
			fert_used[i] <- FALSE
		} else if (s == "local") {
			fert_type[i] <- "unknown"
			fert_used[i] <- TRUE
		} else if (s == "yes") {
			fert_used[i] <- TRUE
		} else {
			labs <- character()
			if (grepl("dap", s)) labs <- c(labs, "DAP")
			if (grepl("urea|uera|uerea|ura", s)) labs <- c(labs, "urea")
			if (length(labs)) {
				fert_type[i] <- paste(labs, collapse=";")
				fert_used[i] <- TRUE
			}
		}
	}

	om_raw <- toupper(trimws(r5$organic_input_applied))
	om_used <- ifelse(om_raw == "Y", TRUE, ifelse(om_raw == "N", FALSE, NA))
	ino_raw <- toupper(trimws(r5$inoculant_applied))
	inoculated <- ifelse(ino_raw == "Y", TRUE, ifelse(ino_raw == "N", FALSE, NA))

	var_raw <- trimws(as.character(r5$varieties))
	var_raw[var_raw %in% c("", "NA", "N/A", "no", "N", "No")] <- NA_character_

	yield_part_map <- c(
		maize = "grain", wheat = "grain", "durum wheat" = "grain", teff = "grain",
		sorghum = "grain", "finger millet" = "grain", barley = "grain", rice = "grain",
		soybean = "seed", "common bean" = "seed", groundnut = "seed", chickpea = "seed",
		"faba bean" = "seed", "grass pea" = "seed", pea = "seed", sesame = "seed",
		lentil = "seed", fenugreek = "seed", flax = "seed", noug = "seed", coffee = "seed",
		enset = "rhizome", khat = "leaves", cabbage = "leaves",
		sweetpotato = "roots", potato = "tubers", garlic = "bulbs",
		sugarcane = "stems", "chili pepper" = "fruit", avocado = "fruit",
		banana = "fruit", mango = "fruit", papaya = "fruit", pineapple = "fruit",
		eucalyptus = "wood"
	)

	d4 <- data.frame(
		hhid = trimws(as.character(r5$farm_id)),
		field_id = as.character(r5$field),
		plot_id = as.character(r5$field),
		crop = crop_main,
		intercropped = intercropped,
		intercrops = intercrops,
		intercrop_fraction = share1,
		variety = var_raw,
		field_size = size_ha,
		yield = yield,
		yield_part = unname(yield_part_map[crop_main]),
		yield_isfresh = NA,
		fertilizer_type = fert_type,
		fertilizer_used = fert_used,
		OM_used = om_used,
		inoculated = inoculated
	)
	d4 <- d4[!is.na(d4$crop) & !is.na(d4$hhid), ]

	# --- dlong: Household livestock herd counts ---
	anim_raw <- tolower(trimws(r3$livestock_type))
	anim <- rep(NA_character_, length(anim_raw))
	# "tija" is Amharic for calf
	anim[grepl("bull|calf|calv|cattle|heifer|hefier|hiefer|cow|oxen|tija", anim_raw)] <- "cattle"
	anim[anim_raw == "chicken"] <- "chicken"
	anim[grepl("donk|dounk", anim_raw)] <- "donkey"
	anim[anim_raw == "goats"] <- "goat"
	anim[grepl("hors|hourse", anim_raw)] <- "horse"
	anim[anim_raw == "mule"] <- "mule"
	anim[anim_raw == "pigs"] <- "pig"
	anim[anim_raw == "sheep"] <- "sheep"

	dlong_raw <- data.frame(
		hhid = trimws(as.character(r3$farm_id)),
		animal = anim,
		heads = as.numeric(r3$livestock_number)
	)
	dlong_raw <- dlong_raw[!is.na(dlong_raw$animal) & !is.na(dlong_raw$heads) & dlong_raw$heads > 0, ]
	dlong <- stats::aggregate(heads ~ hhid + animal, data=dlong_raw, FUN=sum)

	# --- Assemble final d ---
	d <- merge(d4, d1, by="hhid", all.x=TRUE, sort=FALSE)
	d <- merge(d, d2, by="hhid", all.x=TRUE, sort=FALSE)
	d <- merge(d, d3, by="hhid", all.x=TRUE, sort=FALSE)

	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$record_id <- seq_len(nrow(d))
	d$trial_id <- paste0(d$hhid, "_", d$field_id)

	dlong <- dlong[dlong$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
