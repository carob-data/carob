# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"N2Africa impact survey - Mozambique, 2013

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

notes <- "
	Livestock counts from a_general_4.csv are stored in the long table (hhid, animal, heads).
	Missing GPS coordinates (~177 households) were filled from village means or lookup centroids (geo_from_source = FALSE).
	Corrupt GPS entries (IS_MOZ041 lat -1.7; IS_MOZ270 lat -52.0, alt 5464 m) were replaced (geo_from_source = FALSE).
	Yields are computed from field harvest divided by field size (ha); multi-crop compound harvest strings are left NA.
	Not processed: a_general_3.csv, b_inputs_1.csv, b_inputs_2.csv, e_changes_area_in_last_4_years.csv, e_changes_legume_grain_process.csv, e_changes_production_use.csv, e_changes_production_use_2.csv, e_legumes_produced_4_years_ago.csv, f_nutrition_1-4.csv (household assets, input perceptions, 4-year recall, and nutrition).
"

	uri <- "doi:10.25502/r6mn-jn95"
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
		carob_contributor = "Mitchelle Njukuya",
		carob_date = "2026-07-09",
		carob_completion = 100,
		carob_effort = 5
	)

	f1 <- ff[basename(ff) == "a_general_1.csv"]
	f2 <- ff[basename(ff) == "a_general_2.csv"]
	f3 <- ff[basename(ff) == "a_general_4.csv"]
	f4 <- ff[basename(ff) == "c_land_holding_management.csv"]
	f5 <- ff[basename(ff) == "c_land_holding_management_2.csv"]
	f6 <- ff[basename(ff) == "d_crop_production_use.csv"]
	f7 <- ff[basename(ff) == "e_changes_legume_haulm_process.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	r3 <- read.csv(f3)
	r4 <- read.csv(f4)
	r5 <- read.csv(f5)
	r6 <- read.csv(f6)
	r7 <- read.csv(f7)

	# Standardize crop tokens across rotation, field, production, and haulm tables
	clean_crop_token <- function(x) {
		x <- trimws(tolower(x))
		x <- gsub("[0-9.]+\\s*%", "", x)
		x <- gsub("\\s+", " ", trimws(x))
		x <- carobiner::replace_values(x,
			c("commun bean", "commun beans", "common beans", "commonbean", "common bens", "commom beans", "commun bea", "common", "coomon bean", "beans", "bean",
			  "soyabean", "soybena", "sybean", "soybeans", "csoybean", "soya bean", "soy bean",
			  "cow pea", "cowpeas",
			  "pigeonpea", "pegeon pea", "pigoen pea", "pigeon peas",
			  "goundnut", "grundnut", "ground nut", "gruoundnut", "amendoim", "groundnuts",
			  "sesam", "sesamee", "gergelim",
			  "sunflouwer", "sunflour",
			  "shorgum", "shorghum", "sogrhum", "sogghum",
			  "potatoe", "potatoes",
			  "tobaco", "snuff",
			  "milho", "mize",
			  "butter beans", "butter bean", "butterbean", "butter",
			  "garden cabbage", "spring cabbage",
			  "manihot", "tomatoes", "coton", "boer bean", "onions"),
			c(rep("common bean", 11), rep("soybean", 7), rep("cowpea", 2), rep("pigeon pea", 4),
			  rep("groundnut", 6), rep("sesame", 3), rep("sunflower", 2), rep("sorghum", 4),
			  rep("potato", 2), rep("tobacco", 2), rep("maize", 2), rep("lima bean", 4),
			  rep("cabbage", 2), "cassava", "tomato", "cotton", "faba bean", "onion"),
			must_have = FALSE
		)
		x[x %in% c("", "n", "na")] <- NA_character_
		x
	}

	# Split a compound crop string into cleaned unique terminag crop tokens
	split_crops <- function(s) {
		if (is.na(s) || !nzchar(trimws(s))) return(character(0))
		s <- tolower(trimws(s))
		s <- gsub("[0-9.]+\\s*%", "", s)
		s <- gsub("\\s+(and|ana|e)\\s+", ";", s)
		s <- gsub("\\+|/|,", ";", s)
		s <- gsub("\\s-\\s", ";", s)
		s <- gsub("soybeancowpea", "soybean;cowpea", s)
		s <- gsub("maize\\s+soybean", "maize;soybean", s)
		s <- gsub("maize\\s+cowpea", "maize;cowpea", s)
		toks <- unlist(strsplit(s, ";"))
		toks <- clean_crop_token(toks)
		unique(toks[!is.na(toks)])
	}

	# Standardize fertilizer_type strings
	clean_fert <- function(x) {
		x <- trimws(x)
		x[x %in% c("", "Cypremethrine", "cypremethrine", "N", "n", "none", "None")] <- NA_character_
		x <- gsub("\\s+and\\s+", ";", x, ignore.case = TRUE)
		x <- gsub("\\s*[,/]\\s*", ";", x)
		sapply(x, function(s) {
			if (is.na(s)) return(NA_character_)
			toks <- trimws(unlist(strsplit(s, ";")))
			toks <- toks[nzchar(toks)]
			out <- sapply(toks, function(t) {
				tl <- tolower(t)
				if (tl %in% c("npk", "np k")) return("NPK")
				if (tl %in% c("ssp", "superphosphato simple", "superphosphato", "super phosphorus", "superphosphate")) return("SSP")
				if (tl %in% c("ureia", "urea")) return("urea")
				if (tl == "cal") return("lime")
				if (tl %in% c("phosphorium", "phosphorus", "p")) return("unknown")
				if (grepl("inocul", tl)) return(NA_character_)
				t
			}, USE.NAMES = FALSE)
			out <- unique(out[!is.na(out) & nzchar(out)])
			if (length(out) == 0) NA_character_ else paste(out, collapse = ";")
		}, USE.NAMES = FALSE)
	}

	d1 <- data.frame(
		hhid = as.character(r1$farm_id),
		interview_date = ifelse(
			!is.na(r1$date_interview_yyyy) & !is.na(r1$date_interview_mm) & !is.na(r1$date_interview_dd),
			sprintf("%04d-%02d-%02d", r1$date_interview_yyyy, r1$date_interview_mm, r1$date_interview_dd),
			as.character(r1$date_interview_yyyy)
		),
		survey_year = as.integer(r1$date_interview_yyyy),
		country = "Mozambique",
		adm1 = trimws(r1$sector_state),
		adm2 = trimws(r1$action_site),
		location = trimws(r1$village),
		longitude = as.numeric(r1$gps_longitude_dec),
		latitude = as.numeric(r1$gps_latitude_dec),
		elevation = as.numeric(r1$gps_altitude)
	)
	d1$adm1[d1$adm1 == ""] <- NA_character_
	d1$adm2[d1$adm2 == ""] <- NA_character_
	d1$location[d1$location == ""] <- NA_character_

	# Fix administrative and village spelling variants
	d1$adm1 <- carobiner::replace_values(d1$adm1,
		c("zambezia", "nampula", "Nmpula"),
		c("Zambezia", "Nampula", "Nampula"),
		must_have = FALSE
	)
	d1$adm2 <- carobiner::replace_values(d1$adm2,
		c("gurue", "mogovolas", "Angonnia"),
		c("Gurue", "Mogovolas", "Angonia"),
		must_have = FALSE
	)
	loc_fix <- c(
		"murimo" = "Murrimo", "murrimu" = "Murrimo", "Murimo" = "Murrimo",
		"PISSI-1" = "Pissi-1", "Pissi - 1" = "Pissi-1", "pissi-1" = "Pissi-1",
		"chideque" = "Chindeque", "Chideque" = "Chindeque", "Xindeque" = "Chindeque",
		"Niza" = "Nisa", "NITA" = "Nita", "matanda" = "Matanda", "ruace" = "Ruace",
		"sodoma" = "Sodoma", "sede nova" = "Sede Nova", "calio" = "Calio",
		"Boa vista" = "Boa Vista", "Boa  Vista" = "Boa Vista",
		"Mankhoma - Fonte Boa" = "Mankhoma"
	)
	i <- d1$location %in% names(loc_fix)
	d1$location[i] <- loc_fix[d1$location[i]]
	# Mankhoma row with village entered in adm2
	d1$adm2[d1$location == "Mankhoma" & d1$adm2 == "Chindeque"] <- "Tsangano"

	d1$geo_from_source <- !is.na(d1$longitude) & !is.na(d1$latitude)
	# Fix two clearly corrupt GPS records in Mozambique
	i_vorra <- d1$hhid == "IS_MOZ041"
	d1$latitude[i_vorra] <- -15.7
	d1$geo_from_source[i_vorra] <- FALSE
	i_chik <- d1$hhid == "IS_MOZ270"
	d1$latitude[i_chik] <- -19.3
	d1$longitude[i_chik] <- 33.3
	d1$elevation[i_chik] <- NA_real_
	d1$geo_from_source[i_chik] <- FALSE
	d1$elevation[!is.na(d1$elevation) & d1$elevation > 5000] <- NA_real_

	# Fill missing coordinates from means of same location in source GPS, then lookup table
	fill_geo <- function(x, grp) {
		key <- do.call(paste, c(x[grp], sep = "|"))
		mlon <- tapply(x$longitude, key, mean, na.rm = TRUE)
		mlat <- tapply(x$latitude, key, mean, na.rm = TRUE)
		j <- is.na(x$longitude)
		x$longitude[j] <- as.vector(mlon[key[j]])
		j <- is.na(x$latitude)
		x$latitude[j] <- as.vector(mlat[key[j]])
		x$longitude[is.nan(x$longitude)] <- NA_real_
		x$latitude[is.nan(x$latitude)] <- NA_real_
		x
	}
	d1 <- fill_geo(d1, c("country", "adm1", "adm2", "location"))
	d1 <- fill_geo(d1, c("country", "adm1", "location"))

	geo_loc <- data.frame(
		location = c(
			"Namurequele", "Chimbuwa", "Chimbua", "Nhamukunga", "Chicilua",
			"Dhimbontory", "Chiquiso", "Chikuzo", "Chiquizo", "Chindeque",
			"chilombo", "amba amba", "Nita", "Murrimo", "Muripa", "Nampawa",
			"Mahuwa", "Muiane", "Muiwane", "Kokwe", "Muhuwa",
			"Pissi-1", "Pissi", "Pini", "Pissone", "Metovola", "pedeniva",
			"Sodoma", "Sopoma", "Sede Nova", "Ruace", "Ruace - sede",
			"Mangigi", "Mecutamala", "Chikuizo"
		),
		lon_lu = c(
			36.7861, 33.4, 33.4, 33.4, 33.4,
			33.9, 33.9, 33.9, 33.9, 34.4,
			34.1, 34.1, 39.7, 36.7947, 36.8225, 39.4667,
			39.2, 39.2, 39.2, 39.2, 39.2,
			36.82, 36.82, 36.82, 36.82, 36.82, 36.82,
			36.8, 36.8, 36.9911, 36.675, 36.675,
			36.9508, 39.5, 33.3
		),
		lat_lu = c(
			-15.3492, -19.5, -19.5, -19.5, -19.5,
			-19.6, -19.6, -19.6, -19.6, -14.7,
			-14.5, -14.5, -15.9, -15.3508, -15.3492, -15.6667,
			-15.6, -15.6, -15.6, -15.6, -15.6,
			-15.1289, -15.1289, -15.1289, -15.1289, -15.1289, -15.1289,
			-15.3, -15.3, -15.4878, -15.2217, -15.2217,
			-15.5219, -15.7, -19.3
		)
	)
	m <- match(d1$location, geo_loc$location)
	miss <- (is.na(d1$longitude) | is.na(d1$latitude)) & !is.na(m)
	d1$longitude[miss] <- geo_loc$lon_lu[m[miss]]
	d1$latitude[miss] <- geo_loc$lat_lu[m[miss]]

	geo_adm2 <- data.frame(
		adm2 = c("Angonia", "Gondola", "Tsangano"),
		lon_a2 = c(34.4, 33.4, 34.4),
		lat_a2 = c(-14.8, -19.3, -14.8)
	)
	m2 <- match(d1$adm2, geo_adm2$adm2)
	miss2 <- (is.na(d1$longitude) | is.na(d1$latitude)) & !is.na(m2)
	d1$longitude[miss2] <- geo_adm2$lon_a2[m2[miss2]]
	d1$latitude[miss2] <- geo_adm2$lat_a2[m2[miss2]]
	d1$location <- carobiner::fix_name(d1$location, "title")

	d2 <- data.frame(
		hhid = as.character(r2$farm_id),
		sex = trimws(tolower(r2$sex_farmer)),
		age = as.numeric(r2$age_farmer),
		is_head = trimws(r2$farmer_head_hh) == "Y",
		hh_size = as.numeric(r2$total_number_hh),
		hh_child_18 = as.numeric(r2$children_0_16),
		hh_adult_women = as.numeric(r2$females_17_35) + as.numeric(r2$females_36_65),
		hh_elder_women = as.numeric(r2$females_over_65),
		hh_adult_men = as.numeric(r2$males_17_35) + as.numeric(r2$males_36_65),
		hh_elder_men = as.numeric(r2$males_over_65)
	)
	d2$sex[d2$sex == ""] <- NA_character_

	# Livestock herd counts in long table (avoids multiplying crop rows)
	dlong <- data.frame(
		hhid = as.character(r3$farm_id),
		animal = trimws(tolower(r3$livestock_type)),
		heads = as.numeric(r3$livestock_number)
	)
	dlong$animal <- carobiner::replace_values(dlong$animal,
		c("goats", "chickens", "pigeons", "ducks", "pigs", "rabit"),
		c("goat", "chicken", "pigeon", "duck", "pig", "rabbit"),
		must_have = FALSE
	)
	dlong <- dlong[!is.na(dlong$animal) & nzchar(dlong$animal), ]

	# Farm-level land holding and crop rotation
	rot_cols <- c(
		"crop_rotation_1_season_1", "crop_rotation_1_season_2",
		"crop_rotation_1_season_3", "crop_rotation_1_season_4",
		"crop_rotation_2_season_1", "crop_rotation_2_season_2",
		"crop_rotation_2_season_3", "crop_rotation_2_season_4"
	)
	crop_rot <- apply(r4[, rot_cols], 1, function(row) {
		toks <- unique(unlist(lapply(row, split_crops)))
		if (length(toks) == 0) NA_character_ else paste(toks, collapse = ";")
	})

	inoc <- trimws(r4$inoculant_type)
	inoc[inoc %in% c("", "N", "n")] <- NA_character_

	fert_farm_raw <- apply(r4[, c("p_based_fert_type", "other_min_fert_type")], 1, function(x) {
		x <- trimws(x)
		x <- x[!is.na(x) & nzchar(x)]
		if (length(x) == 0) NA_character_ else paste(x, collapse = ";")
	})

	d4 <- data.frame(
		hhid = as.character(r4$farm_id),
		farmland = ifelse(!is.na(r4$farm_size_ha) & r4$farm_size_ha > 0, r4$farm_size_ha, NA_real_),
		crop_rotation = crop_rot,
		inoculant = inoc,
		farm_inoculated = trimws(r4$inoculant_obtained) == "Y",
		farm_fert_used = trimws(r4$p_based_fert_obtained) == "Y" | trimws(r4$other_min_fert_obtained) == "Y",
		farm_fert_type = clean_fert(fert_farm_raw)
	)

	# Field-level crop production (c_land_holding_management_2.csv)
	crop_list <- lapply(r5$crops_grown, split_crops)
	primary_crop <- sapply(crop_list, function(x) if (length(x) >= 1) x[1] else NA_character_)
	inter_crop <- sapply(crop_list, function(x) if (length(x) > 1) paste(x[-1], collapse = ";") else NA_character_)

	# Parse clean single-number harvest_amount strings; multi-crop compound strings remain NA
	h_raw <- trimws(as.character(r5$harvest_amount))
	h_num <- ifelse(grepl("^[0-9]+(\\.[0-9]+)?$", h_raw), h_raw, NA_character_)
	harvest_kg <- as.numeric(h_num)
	fsize <- ifelse(!is.na(r5$size_ha) & r5$size_ha > 0, as.numeric(r5$size_ha), NA_real_)
	fert_kg <- ifelse(!is.na(r5$min_fert_amount) & r5$min_fert_amount >= 0, as.numeric(r5$min_fert_amount), NA_real_)
	fert_kg[!is.na(fert_kg) & fert_kg == 0 & trimws(r5$min_fert_type) == ""] <- NA_real_

	d5 <- data.frame(
		hhid = as.character(r5$farm_id),
		field_id = as.character(r5$field),
		field_size = fsize,
		crop = primary_crop,
		intercrops = inter_crop,
		variety = ifelse(nzchar(trimws(r5$varieties)), trimws(r5$varieties), NA_character_),
		fertilizer_type = clean_fert(r5$min_fert_type),
		fertilizer_amount = ifelse(!is.na(fert_kg) & !is.na(fsize), fert_kg / fsize, NA_real_),
		OM_used = trimws(r5$organic_input_applied) == "Y",
		inoculated = trimws(r5$inoculant_applied) == "Y",
		yield = ifelse(!is.na(harvest_kg) & !is.na(fsize) & is.na(inter_crop), harvest_kg / fsize, NA_real_)
	)
	d5$fertilizer_used <- !is.na(d5$fertilizer_type) | (!is.na(d5$fertilizer_amount) & d5$fertilizer_amount > 0)

	# Farm-level crop production and sales (d_crop_production_use.csv)
	sale_raw <- trimws(as.character(r6$amount_for_sale))
	sale_num <- ifelse(grepl("^[0-9]+(\\.[0-9]+)?$", sale_raw), sale_raw, NA_character_)
	d6 <- data.frame(
		hhid = as.character(r6$farm_id),
		crop = sapply(r6$crop, function(s) {
			toks <- split_crops(s)
			if (length(toks) >= 1) toks[1] else NA_character_
		}, USE.NAMES = FALSE),
		crop_amount_sold = as.numeric(sale_num),
		total_prod_kg = as.numeric(r6$total_production_farm)
	)
	d6 <- d6[!is.na(d6$crop), ]
	d6 <- aggregate(
		cbind(crop_amount_sold, total_prod_kg) ~ hhid + crop,
		data = d6,
		FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE),
		na.action = na.pass
	)

	# Haulm / residue management per household x crop
	haulm_crop <- gsub("\\s*(haulms|hulms|the haulms)$", "", trimws(tolower(r7$legume_haulm_type)))
	haulm_crop <- sapply(haulm_crop, function(s) {
		toks <- split_crops(s)
		if (length(toks) >= 1) toks[1] else NA_character_
	}, USE.NAMES = FALSE)
	h_use <- trimws(tolower(r7$haulm_use_now))
	res_mgmt <- rep(NA_character_, length(h_use))
	res_mgmt[grepl("incorporat|incorp|fertil|adubat|composed|organic|imput|waste|keep on farm", h_use)] <- "incorporated"
	res_mgmt[grepl("animal|feed|cattle", h_use)] <- "fed to livestock"
	res_mgmt[grepl("sale", h_use)] <- "sold"
	res_mgmt[grepl("animal|feed", h_use) & grepl("fertil|incorporat", h_use)] <- "fed to livestock; incorporated"

	d7 <- data.frame(
		hhid = as.character(r7$farm_id),
		crop = haulm_crop,
		previous_crop_residue_management = res_mgmt
	)
	d7 <- d7[!is.na(d7$crop) & !is.na(d7$previous_crop_residue_management), ]
	d7 <- aggregate(
		previous_crop_residue_management ~ hhid + crop,
		data = d7,
		FUN = function(x) paste(unique(x), collapse = "; ")
	)

	# Assemble field-level table with household and crop-level attributes
	d <- merge(d5, d1, by = "hhid", all = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, d4, by = "hhid", all.x = TRUE)
	d <- merge(d, d6, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d7, by = c("hhid", "crop"), all.x = TRUE)

	# Fall back to farm-level fertilizer_type only where field-level is missing and fertilizer was used
	miss_ft <- is.na(d$fertilizer_type) & d$fertilizer_used & !is.na(d$farm_fert_type)
	d$fertilizer_type[miss_ft] <- d$farm_fert_type[miss_ft]
	d$farm_inoculated <- d$farm_fert_used <- d$farm_fert_type <- NULL

	# Compute yield_marketable (kg/ha) using total household area for that crop
	crop_area <- aggregate(field_size ~ hhid + crop, data = d, FUN = sum, na.rm = TRUE)
	names(crop_area)[3] <- "crop_area_ha"
	d <- merge(d, crop_area, by = c("hhid", "crop"), all.x = TRUE)
	d$yield_marketable <- ifelse(!is.na(d$crop_amount_sold) & !is.na(d$crop_area_ha) & d$crop_area_ha > 0,
		d$crop_amount_sold / d$crop_area_ha, NA_real_)
	# For single-crop rows missing field harvest_amount, fall back to farm total_prod_kg / crop_area_ha
	fb <- is.na(d$yield) & is.na(d$intercrops) & !is.na(d$total_prod_kg) & !is.na(d$crop_area_ha) & d$crop_area_ha > 0
	d$yield[fb] <- d$total_prod_kg[fb] / d$crop_area_ha[fb]
	d$crop_area_ha <- d$total_prod_kg <- NULL

	d$trial_id <- ifelse(!is.na(d$field_id), paste0(d$hhid, "_", d$field_id), d$hhid)
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "sorghum", "rice")] <- "grain"
	d$yield_part[d$crop %in% c("common bean", "soybean", "faba bean", "groundnut", "sesame", "cowpea", "pigeon pea", "sunflower", "lima bean", "cotton")] <- "seed"
	d$yield_part[d$crop == "cassava"] <- "roots"
	d$yield_part[d$crop == "potato"] <- "tubers"
	d$yield_part[d$crop == "tomato"] <- "fruit"
	d$yield_part[d$crop %in% c("lettuce", "cabbage", "tobacco")] <- "leaves"
	d$yield_part[d$crop %in% c("onion", "garlic")] <- "bulbs"
	d$yield_isfresh <- NA

	d <- unique(d)

	carobiner::write_files(path, meta, d, long = dlong, notes = notes)
}
