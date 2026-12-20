# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# None (all retained columns and categorical values match terminag).

carob_script <- function(path) {

"N2Africa impact survey - Ghana, 2013

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

	issues <- "
	Deposit title/metadata say Ghana, whereas microdata are Sud-Kivu, DRC; confirm deposit was not swapped.
	Coarse 0.1-degree source GPS places 29 border households (Mumosho, Nyangezi, Birava) slightly inside Rwanda/Burundi.
	Two farmland values are extreme (80.9 and 2175 ha); kept as reported.
	Thirty slash-harvest rows have mismatched crop and harvest counts; their yields are set to NA.
	No associated publication DOI is given in the deposit.
	"

	notes <- "
	Deposit title says Ghana, but all 300 households are in Sud-Kivu, DRC (two mislabeled Rwanda).
	Intercropped fields with slash-separated crops and harvests are split into one row per crop.
	Sixteen positive Sud-Kivu latitudes (2.2-2.8) are sign-flipped to negative; 40 missing/corrupt GPS use site centroids.
	Elevations come from gps_altitude (gps_altitude_dec is empty); source GPS has 0.1-degree precision (~11 km).
	Household demographics, farmland, crop rotations, and livestock counts (in long) are merged on hhid.
	Missing: planting_date, harvest_date, yield_moisture, N_fertilizer, P_fertilizer, K_fertilizer, irrigated
	Not processed: c_land_holding_management_2.csv: min_fert_amount (unit missing from codebook), size_m2 and size_acres (redundant with size_ha).
	Not processed: a_general_3.csv: household income source rankings; b_inputs_1.csv, b_inputs_2.csv: N2Africa inputs received by season.
	Not processed: c_land_holding_management.csv: fallow flag/duration and input procurement sources (non-plot management).
	Not processed: d_crop_production_use.csv: farm-level aggregate production and sales (parallel to plot harvests).
	Not processed: e_changes_*.csv, e_legumes_produced_4_years_ago.csv: four-year recall of land/yield changes and processing.
	Not processed: f_nutrition_1.csv to f_nutrition_4.csv: monthly food availability, dish frequencies, and ingredients.
	"

	uri <- "doi:10.25502/8pgw-td42"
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

	f1 <- ff[basename(ff) == "a_general_1.csv"]
	f2 <- ff[basename(ff) == "a_general_2.csv"]
	f3 <- ff[basename(ff) == "a_general_4.csv"]
	f4 <- ff[basename(ff) == "c_land_holding_management.csv"]
	f5 <- ff[basename(ff) == "c_land_holding_management_2.csv"]

	# Household location, GPS, and interview date
	r1 <- read.csv(f1, stringsAsFactors=FALSE)
	# Household demographics and respondent characteristics
	r2 <- read.csv(f2, stringsAsFactors=FALSE)
	# Household livestock ownership
	r3 <- read.csv(f3, stringsAsFactors=FALSE)
	# Farm-level land size, crop rotations, and inoculant type
	r4 <- read.csv(f4, stringsAsFactors=FALSE)
	# Field-level crop production, inputs, and harvests
	r5 <- read.csv(f5, stringsAsFactors=FALSE)

	# --- d1: Location and interview date ---
	d1 <- data.frame(
		hhid = trimws(as.character(r1$farm_id)),
		country = "Democratic Republic of the Congo",
		adm1 = "Sud-Kivu",
		location = carobiner::fix_name(trimws(r1$village), "title"),
		longitude = as.numeric(r1$gps_longitude_dec),
		latitude = as.numeric(r1$gps_latitude_dec),
		elevation = as.numeric(r1$gps_altitude)
	)
	d1$location[d1$location == ""] <- NA_character_

	site_key <- tolower(trimws(r1$action_site))
	site_key <- sub("/$", "", site_key)
	site_key <- sub("\\)$", "", site_key)
	site_key[site_key %in% c("bughore", "bugore", "bugare")] <- "bugorhe"
	site_key[site_key == "burinyi"] <- "burhinyi"
	site_key[site_key %in% c("biremebe", "bwiremebe", "bwibembe", "bigobegobe", "igobegobe", "cishozi")] <- "bwirembe"
	site_key[site_key %in% c("mulanba", "mmushinga", "mushinga")] <- "mulamba"
	site_key[site_key %in% c("mosho", "south")] <- "mumosho"
	site_key[site_key == "south murhesa"] <- "murhesa"
	site_key[site_key == "south (cagombe)"] <- "cagombe"
	site_key[site_key %in% c("nord", "north", "luhihi", "lwege", "chigazi", "chireja", "kakungo", "lwangoma")] <- "kalehe"
	site_key[site_key %in% c("bugesha", "cibumbu", "ikoma", "kashimbi", "mudibi")] <- "walungu"

	adm2_map <- c(
		birava = "Kabare", bugorhe = "Kabare", bwirembe = "Kabare",
		mumosho = "Kabare", murhesa = "Kabare",
		kalehe = "Kalehe",
		burhinyi = "Walungu", cagombe = "Walungu", karhongo = "Walungu",
		mulamba = "Walungu", nyangezi = "Walungu", walungu = "Walungu"
	)
	d1$adm2 <- unname(adm2_map[site_key])

	# Zero and out-of-region GPS values (lat 0.2, lon >= 29.3) are missing/corrupt
	bad_gps <- is.na(d1$longitude) | d1$longitude == 0 | d1$longitude > 29.1 |
		is.na(d1$latitude) | d1$latitude == 0 | abs(d1$latitude) < 1
	d1$longitude[bad_gps] <- NA_real_
	d1$latitude[bad_gps] <- NA_real_
	# Sixteen Sud-Kivu latitudes were entered without the minus sign
	flip <- !is.na(d1$latitude) & d1$latitude > 0
	d1$latitude[flip] <- -d1$latitude[flip]

	d1$geo_from_source <- !is.na(d1$longitude) & !is.na(d1$latitude)
	d1$geo_uncertainty <- ifelse(d1$geo_from_source, 11000, NA_real_)
	d1$geo_source <- ifelse(d1$geo_from_source, "source GPS (0.1 deg)", NA_character_)

	# Verified Sud-Kivu site coordinates for the 40 households with missing/corrupt GPS
	geo <- data.frame(
		site_key = c("birava", "bugorhe", "burhinyi", "bwirembe", "cagombe", "kalehe",
			"karhongo", "mulamba", "mumosho", "murhesa", "nyangezi", "walungu", ""),
		g_lon = c(28.88, 28.80, 28.65, 28.80, 28.72, 28.85,
			28.83, 28.62, 28.85, 28.82, 28.85, 28.67, 28.67),
		g_lat = c(-2.33, -2.30, -2.80, -2.40, -2.60, -2.10,
			-2.63, -2.72, -2.58, -2.40, -2.63, -2.62, -2.62),
		g_unc = c(10000, 10000, 15000, 10000, 10000, 25000,
			10000, 15000, 10000, 10000, 10000, 25000, 50000)
	)
	d1$site_key <- ifelse(site_key %in% geo$site_key, site_key, "")
	d1 <- merge(d1, geo, by="site_key", all.x=TRUE, sort=FALSE)
	miss_xy <- !d1$geo_from_source
	d1$longitude[miss_xy] <- d1$g_lon[miss_xy]
	d1$latitude[miss_xy] <- d1$g_lat[miss_xy]
	d1$geo_uncertainty[miss_xy] <- d1$g_unc[miss_xy]
	d1$geo_source[miss_xy] <- "action site / GADM 4.1 adm2 centroid"
	d1$site_key <- d1$g_lon <- d1$g_lat <- d1$g_unc <- NULL

	yy <- as.integer(r1$date_interview_yyyy)
	mm <- as.integer(r1$date_interview_mm)
	dd_raw <- trimws(as.character(r1$date_interview_dd))
	# One row has a farm ID ("DRC074") entered in the interview day column
	dd_raw[dd_raw == "DRC074"] <- NA_character_
	dd <- as.integer(dd_raw)
	okd <- !is.na(yy) & yy >= 2000 & !is.na(mm) & mm >= 1 & mm <= 12 & !is.na(dd) & dd >= 1 & dd <= 31
	d1$interview_date <- NA_character_
	d1$interview_date[okd] <- sprintf("%04d-%02d-%02d", yy[okd], mm[okd], dd[okd])
	d1 <- d1[!duplicated(d1$hhid), ]

	# --- d2: Household demographics ---
	sex <- tolower(trimws(r2$sex_farmer))
	sex[sex == "f"] <- "female"
	sex[sex == "m"] <- "male"
	sex[!sex %in% c("female", "male")] <- NA_character_

	head_raw <- tolower(trimws(r2$farmer_head_hh))
	# "o" is French "oui" (yes) in this Sud-Kivu survey
	is_head <- ifelse(head_raw %in% c("y", "o"), TRUE, ifelse(head_raw == "n", FALSE, NA))

	edu_raw <- tolower(trimws(r2$highest_education_hh))
	edu <- rep(NA_character_, length(edu_raw))
	edu[edu_raw %in% c("none", "0", "level 0")] <- "none"
	edu[grepl("prim|pimary", edu_raw)] <- "primary"
	edu[grepl("sec|seondary|1th co", edu_raw)] <- "secondary"
	edu[grepl("univ|bachelor|graduate|bac\\+5|g3", edu_raw)] <- "university"
	edu[edu_raw == "diploma"] <- "diploma"

	age <- as.numeric(r2$age_farmer)
	age[age <= 0] <- NA_real_
	hh_size <- as.numeric(r2$total_number_hh)
	hh_size[hh_size <= 0] <- NA_real_

	d2 <- data.frame(
		hhid = trimws(as.character(r2$farm_id)),
		sex = sex,
		age = age,
		is_head = is_head,
		hh_size = hh_size,
		# Survey age brackets are 0-16, 17-35, 36-65, >65
		hh_child_18 = as.numeric(r2$children_0_16),
		hh_adult_women = as.numeric(r2$females_17_35) + as.numeric(r2$females_36_65),
		hh_adult_men = as.numeric(r2$males_17_35) + as.numeric(r2$males_36_65),
		hh_elder_women = as.numeric(r2$females_over_65),
		hh_elder_men = as.numeric(r2$males_over_65),
		hh_elders = as.numeric(r2$females_over_65) + as.numeric(r2$males_over_65),
		education = edu
	)
	d2 <- d2[!duplicated(d2$hhid), ]

	# --- Helper for crop name standardization ---
	map_crop_token <- function(z) {
		z <- tolower(gsub("\\s+", " ", trimws(z)))
		z <- gsub("\\([^)]*\\)", " ", z)
		z <- gsub("[0-9]+([.,][0-9]+)?\\s*%", " ", z)
		z <- gsub("[:]+$", "", trimws(z))
		z <- sub("\\s+[0-9]+$", "", z)
		if (!nzchar(z) || z %in% c("na", "n/a", "other", "others", "cinchona", "quinquina", "trees", "forest", "reforestation")) return(NA_character_)
		if (z %in% c("fallow", "fallow land", "jachere")) return("none")
		if (grepl("sweet|seet|s weet|patate douce", z)) return("sweetpotato")
		if (grepl("patato|patoto|potato|spud|seed-patato", z)) return("potato")
		if (grepl("soy|soya|soja|sobean", z)) return("soybean")
		if (grepl("ground ?nut|goundnut|groungnut|groundnuta|peanut", z)) return("groundnut")
		if (grepl("bean|beant|bens|haricot", z)) return("common bean")
		if (grepl("cassava|assava|cassa|manioc|caassava|casssava|cassva", z)) return("cassava")
		if (grepl("maize|mais|maise|mayz|corn", z)) return("maize")
		if (grepl("banana", z)) return("banana")
		if (grepl("coffee", z)) return("coffee")
		if (grepl("sorgh", z)) return("sorghum")
		if (grepl("wheat", z)) return("wheat")
		if (grepl("amaranth|armaranth|amarhanth", z)) return("amaranth")
		if (grepl("sugar ?can", z)) return("sugarcane")
		if (grepl("coloc|colcase|taro", z)) return("taro")
		if (grepl("aubergine|eggplant", z)) return("eggplant")
		if (grepl("cabb|cobbage", z)) return("cabbage")
		if (grepl("tomato", z)) return("tomato")
		if (grepl("onion", z)) return("onion")
		if (grepl("cucumber", z)) return("cucumber")
		if (grepl("carrot", z)) return("carrot")
		if (grepl("pineapple", z)) return("pineapple")
		if (grepl("^yam$", z)) return("yam")
		if (grepl("green pea", z)) return("pea")
		if (grepl("eucal", z)) return("eucalyptus")
		if (z == "garden of vegetables") return("vegetable")
		if (z == "legumes") return("legume")
		z
	}

	# --- d3: Farm size and crop rotation ---
	format_rot_step <- function(x) {
		x <- trimws(as.character(x))
		out <- rep(NA_character_, length(x))
		ok <- !is.na(x) & nzchar(x)
		out[ok] <- vapply(x[ok], function(s) {
			parts <- unlist(strsplit(s, "/|,|\\+| and | ans ", perl=TRUE))
			mapped <- unique(unlist(lapply(parts, map_crop_token)))
			mapped <- mapped[!is.na(mapped)]
			if (length(mapped)) paste(mapped, collapse="_") else NA_character_
		}, character(1))
		out
	}

	rot1_mat <- cbind(
		format_rot_step(r4$crop_rotation_1_season_1),
		format_rot_step(r4$crop_rotation_1_season_2),
		format_rot_step(r4$crop_rotation_1_season_3),
		format_rot_step(r4$crop_rotation_1_season_4)
	)
	rot2_mat <- cbind(
		format_rot_step(r4$crop_rotation_2_season_1),
		format_rot_step(r4$crop_rotation_2_season_2),
		format_rot_step(r4$crop_rotation_2_season_3),
		format_rot_step(r4$crop_rotation_2_season_4)
	)
	collapse_seq <- function(m) {
		apply(m, 1, function(v) {
			v <- v[!is.na(v)]
			if (length(v) >= 2) paste(v, collapse=";") else NA_character_
		})
	}
	rot1 <- collapse_seq(rot1_mat)
	rot2 <- collapse_seq(rot2_mat)
	crop_rot <- ifelse(!is.na(rot1) & !is.na(rot2), paste(rot1, rot2, sep="#"),
		ifelse(!is.na(rot1), rot1, rot2))

	farmland <- as.numeric(r4$farm_size_ha)
	farmland[farmland <= 0] <- NA_real_

	d3 <- data.frame(
		hhid = trimws(as.character(r4$farm_id)),
		farmland = farmland,
		crop_rotation = crop_rot
	)
	d3 <- d3[!duplicated(d3$hhid), ]

	# --- d4: Field-level crop production (splitting intercrops per component) ---
	clean_fert <- function(x) {
		x <- trimws(as.character(x))
		x[x %in% c("", "NA", "-88")] <- NA_character_
		out <- rep(NA_character_, length(x))
		for (i in which(!is.na(x))) {
			s <- tolower(x[i])
			labs <- character()
			if (grepl("npk", s)) labs <- c(labs, "NPK")
			if (grepl("dap", s)) labs <- c(labs, "DAP")
			if (grepl("urea", s)) labs <- c(labs, "urea")
			if (s == "local") labs <- c(labs, "unknown")
			if (length(labs)) out[i] <- paste(unique(labs), collapse=";")
		}
		out
	}

	yield_part_map <- c(
		maize = "grain", sorghum = "grain", wheat = "grain",
		soybean = "seed", "common bean" = "seed", groundnut = "seed",
		coffee = "seed", pea = "seed", legume = "seed",
		cassava = "roots", sweetpotato = "roots", taro = "roots",
		potato = "tubers", yam = "tubers",
		banana = "fruit", tomato = "fruit", eggplant = "fruit", cucumber = "fruit",
		amaranth = "leaves", cabbage = "leaves", vegetable = "leaves",
		onion = "bulbs", sugarcane = "stems", eucalyptus = "wood"
	)

	fert_type <- clean_fert(r5$min_fert_type)
	fert_used <- ifelse(!is.na(fert_type) & fert_type != "none", TRUE,
		ifelse(!is.na(r5$min_fert_amount) & r5$min_fert_amount == 0, FALSE, NA))
	om_raw <- toupper(trimws(r5$organic_input_applied))
	om_used <- ifelse(om_raw == "Y", TRUE, ifelse(om_raw == "N", FALSE, NA))
	ino_raw <- toupper(trimws(r5$inoculant_applied))
	inoculated <- ifelse(ino_raw == "Y", TRUE, ifelse(ino_raw == "N", FALSE, NA))
	var_raw <- trimws(as.character(r5$varieties))
	var_raw[var_raw %in% c("", "NA", "N/A", "-88")] <- NA_character_
	size_ha <- as.numeric(r5$size_ha)
	size_ha[size_ha <= 0] <- NA_real_
	unit_kg <- tolower(trimws(r5$weight_unit)) %in% c("kg", "kgs")

	# Parse slash-separated component crops, percentages, and harvests
	rows <- vector("list", nrow(r5))
	for (i in seq_len(nrow(r5))) {
		cg <- trimws(as.character(r5$crops_grown[i]))
		if (is.na(cg) || !nzchar(cg)) next
		sep_re <- if (grepl("/", cg)) "/" else ",|;|\\+| and "
		raw_parts <- trimws(unlist(strsplit(cg, sep_re, perl=TRUE)))
		raw_parts <- raw_parts[nzchar(raw_parts)]
		crops <- vapply(raw_parts, map_crop_token, character(1), USE.NAMES=FALSE)

		# Extract percentage shares when reported (e.g. "50% bean" or "cassava 30%")
		pcts <- vapply(raw_parts, function(p) {
			m <- regexpr("[0-9]+([.,][0-9]+)?\\s*%", p)
			if (m[1] == -1) return(NA_real_)
			val <- regmatches(p, m)
			as.numeric(sub(",", ".", sub("\\s*%$", "", val))) / 100
		}, numeric(1), USE.NAMES=FALSE)

		# Parse component harvest amounts (kg); Excel-corrupted dates (>=1900) set to NA
		ha_str <- trimws(as.character(r5$harvest_amount[i]))
		harv_vals <- rep(NA_real_, length(crops))
		if (unit_kg[i] && !is.na(ha_str) && nzchar(ha_str) && !ha_str %in% c("-88", "-99")) {
			ha_parts <- trimws(unlist(strsplit(ha_str, "/|\\s+and\\s+|\\s+et\\s+", perl=TRUE)))
			ha_parts <- sub(",", ".", ha_parts, fixed=TRUE)
			if (length(ha_parts) == length(crops)) {
				for (k in seq_along(ha_parts)) {
					pk <- ha_parts[k]
					if (nzchar(pk) && !tolower(pk) %in% c("unknow", "unknown", "na")) {
						val <- as.numeric(pk)
						if (!is.na(val) && val < 1900) harv_vals[k] <- val
					}
				}
			}
		}

		keep_k <- !is.na(crops) & crops != "none"
		if (!any(keep_k)) next
		crops_k <- crops[keep_k]
		pcts_k <- pcts[keep_k]
		harv_k <- harv_vals[keep_k]
		# Collapse duplicate crop names within the same field
		uc <- unique(crops_k)
		n_c <- length(uc)
		comp_pct <- vapply(uc, function(cn) {
			v <- pcts_k[crops_k == cn]
			if (all(is.na(v))) NA_real_ else sum(v, na.rm=TRUE)
		}, numeric(1), USE.NAMES=FALSE)
		comp_harv <- vapply(uc, function(cn) {
			v <- harv_k[crops_k == cn]
			if (all(is.na(v))) NA_real_ else sum(v, na.rm=TRUE)
		}, numeric(1), USE.NAMES=FALSE)
		inter_vec <- if (n_c > 1) {
			vapply(seq_len(n_c), function(k) paste(uc[-k], collapse=";"), character(1))
		} else {
			NA_character_
		}

		rows[[i]] <- data.frame(
			hhid = trimws(as.character(r5$farm_id[i])),
			field_id = as.character(r5$field[i]),
			plot_id = as.character(r5$field[i]),
			crop = uc,
			intercropped = n_c > 1,
			intercrops = inter_vec,
			intercrop_fraction = if (n_c > 1) comp_pct else NA_real_,
			variety = if (n_c == 1) var_raw[i] else NA_character_,
			field_size = size_ha[i],
			yield = ifelse(!is.na(size_ha[i]) & size_ha[i] > 0, comp_harv / size_ha[i], NA_real_),
			yield_part = unname(yield_part_map[uc]),
			yield_isfresh = NA,
			fertilizer_type = fert_type[i],
			fertilizer_used = fert_used[i],
			OM_used = om_used[i],
			inoculated = inoculated[i]
		)
	}
	d4 <- do.call(rbind, rows)
	d4$intercrop_fraction[!is.na(d4$intercrop_fraction) & d4$intercrop_fraction > 1] <- NA_real_

	# --- dlong: Household livestock herd counts ---
	anim_raw <- tolower(trimws(r3$livestock_type))
	anim <- rep(NA_character_, length(anim_raw))
	anim[anim_raw == "cattle"] <- "cattle"
	anim[anim_raw == "goats"] <- "goat"
	anim[anim_raw == "pigs"] <- "pig"
	anim[anim_raw == "sheep"] <- "sheep"
	anim[grepl("chiken|hen|poules", anim_raw)] <- "chicken"
	anim[grepl("guine|cobaye|cobbaye|cavy", anim_raw)] <- "guinea pig"
	anim[anim_raw == "duck"] <- "duck"
	anim[grepl("rabbit", anim_raw)] <- "rabbit"
	anim[anim_raw == "dinde"] <- "turkey"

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
