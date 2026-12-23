# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project. This dataset covers the Uganda baseline survey conducted in 2014 across even action sites: Kabale, Kanungu, Kapchorwa, Kibuku, Kole, Oyam, and Palisa.
"

issues <- "
	Fertilizer amounts are not reported in f_crop_production_1.csv, so elemental NPK rates cannot be computed.
	Unrecognized fertilizer trade code 'BK' (1 row) is mapped to 'unknown'; verify its composition.
"

notes <- "
	Source GPS coordinates are available only for 25 Kanungu households (geo_from_source = TRUE); remaining households are assigned action-site district centroids (geo_from_source = FALSE).
	Field area uses size_ha where >0, else size_acres * 0.4046863 (749 of 750 plots), else size_m2 / 10000; yields are harvest_amount_kg / field_size with g_legume_utilisation_1.csv fallback.
	Livestock counts from c_livestock_composition.csv are stored in the long table (hhid, animal, heads).
	NOT PROCESSED: a_b_general_4.csv, c_livestock_feed_avail_score/last_year/nutrition_score.csv, d_labour_*.csv, f_crop_production_2.csv, g_legume_utilisation_2.csv, h_labour_saving_tools_*.csv, i_information_access_*.csv, j_nutrition_*.csv.
"

	uri <- "doi:10.25502/RMSE-1711/D"
	group <- "survey"

	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group,
		major = NA, minor = NA,
		data_organization = "IITA",
		publication = NA,
		project = "N2Africa",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_completion = 65,
		carob_contributor = "Mitchelle Njukuya",
		carob_date = "2026-06-22",
		carob_effort = 6,
		design = NA
	)

	f1 <- ff[basename(ff) == "a_b_general_1.csv"]
	f2 <- ff[basename(ff) == "a_b_general_2.csv"]
	f3 <- ff[basename(ff) == "a_b_general_3.csv"]
	f4 <- ff[basename(ff) == "c_livestock_composition.csv"]
	f5 <- ff[basename(ff) == "e_land_use_1.csv"]
	f6 <- ff[basename(ff) == "e_land_use_2.csv"]
	f7 <- ff[basename(ff) == "f_crop_production_1.csv"]
	f8 <- ff[basename(ff) == "g_legume_utilisation_1.csv"]
	f9 <- ff[basename(ff) == "g_legume_utilisation_3.csv"]

	r1 <- read.csv(f1, na = "")
	r2 <- read.csv(f2, na = "")
	r3 <- read.csv(f3, na = "")
	r4 <- read.csv(f4, na = "")
	r5 <- read.csv(f5, na = "")
	r6 <- read.csv(f6, na = "")
	r7 <- read.csv(f7, na = "")
	r8 <- read.csv(f8, na = "")
	r9 <- read.csv(f9, na = "")

	# Shared crop standardization across rotation, crop production, and legume utilisation
	standardise_crop_name <- function(x) {
		x <- trimws(tolower(x))
		x <- gsub("\n", ";", x)
		x[grepl("^maize", x)] <- "maize"
		x[grepl("sorghum", x)] <- "sorghum"
		x[grepl("millet", x)] <- "millet"
		x[grepl("rice", x)] <- "rice"
		x[grepl("cassava", x)] <- "cassava"
		x[grepl("sweet potato|sweetpotato", x)] <- "sweetpotato"
		x[grepl("irish potato|irish potatoes", x)] <- "potato"
		x[grepl("banana", x)] <- "banana"
		x[grepl("plantain", x)] <- "plantain"
		x[grepl("climbing bean|climing bean|common bean|bush bean|beans", x)] <- "common bean"
		x[grepl("soybean|soybeans|soy beans", x)] <- "soybean"
		x[grepl("groundnut|ground nut", x)] <- "groundnut"
		x[grepl("^peas$|^pea$", x)] <- "pea"
		x[grepl("sunflower", x)] <- "sunflower"
		x[grepl("simsim|sesame", x)] <- "sesame"
		x[grepl("coffee", x)] <- "coffee"
		x[grepl("cotton", x)] <- "cotton"
		x[grepl("cabbage", x)] <- "cabbage"
		x[grepl("tomato", x)] <- "tomato"
		x[grepl("onion", x)] <- "onion"
		x[grepl("pumpkin", x)] <- "pumpkin"
		x[grepl("yam", x)] <- "yam"
		x[grepl("sukuma|kale", x)] <- "kale"
		x[grepl("egg plants?", x)] <- "eggplant"
		x[grepl("passion fruits?", x)] <- "passion fruit"
		x[x %in% c("", "dodo", "fruits", "grass", "trees", "vegetables")] <- NA
		x
	}

	# a_b_general_1.csv
	site_coords <- data.frame(
		location = c("Kabale", "Kanungu", "Kapchorwa", "Kibuku", "Kole", "Oyam", "Palisa"),
		lat_est = c(-1.250, -0.958, 1.393, 1.042, 2.404, 2.234, 1.145),
		lon_est = c(29.985, 29.800, 34.452, 33.767, 32.770, 32.332, 33.716),
		elev_est = c(1869, 1858, 1544, 1100, 978, 990, 1085)
	)
	has_gps <- !is.na(r1$gps_latitude) & !is.na(r1$gps_longitude)
	d1 <- data.frame(
		hhid = as.character(r1$farm_id),
		country = trimws(r1$country),
		adm1 = carobiner::fix_name(trimws(r1$sector_state), "title"),
		adm2 = carobiner::fix_name(trimws(r1$action_site), "title"),
		adm3 = carobiner::fix_name(trimws(r1$village), "title"),
		location = carobiner::fix_name(trimws(r1$action_site), "title"),
		latitude = as.numeric(r1$gps_latitude),
		longitude = as.numeric(r1$gps_longitude),
		elevation = as.numeric(r1$gps_altitude),
		geo_from_source = has_gps,
		survey_year = as.integer(r1$date_interview_yyyy),
		interview_date = ifelse(
			!is.na(r1$date_interview_yyyy) & !is.na(r1$date_interview_mm) & !is.na(r1$date_interview_dd),
			sprintf("%04d-%02d-%02d", as.integer(r1$date_interview_yyyy), as.integer(r1$date_interview_mm), as.integer(r1$date_interview_dd)),
			ifelse(!is.na(r1$date_interview_yyyy), as.character(as.integer(r1$date_interview_yyyy)), NA_character_)
		)
	)
	d1$survey_year[is.na(d1$survey_year)] <- 2014L
	d1 <- merge(d1, site_coords, by = "location", all.x = TRUE)
	d1$latitude[!d1$geo_from_source] <- d1$lat_est[!d1$geo_from_source]
	d1$longitude[!d1$geo_from_source] <- d1$lon_est[!d1$geo_from_source]
	d1$elevation[is.na(d1$elevation)] <- d1$elev_est[is.na(d1$elevation)]
	d1$lat_est <- d1$lon_est <- d1$elev_est <- NULL

	# a_b_general_2.csv
	d2 <- data.frame(
		hhid = as.character(r2$farm_id),
		sex = carobiner::replace_values(trimws(toupper(r2$sex_farmer)), c("M", "F"), c("male", "female"), must_have = FALSE),
		age = as.numeric(r2$age_farmer),
		is_head = trimws(toupper(r2$farmer_head_hh)) == "Y",
		hh_size = as.numeric(r2$total_number_hh),
		hh_adult_women = as.numeric(r2$females_17_35) + as.numeric(r2$females_36_60),
		hh_adult_men = as.numeric(r2$males_17_35) + as.numeric(r2$males_36_60),
		hh_child_18 = as.numeric(r2$children_0_16),
		hh_elders = as.numeric(r2$females_over_60) + as.numeric(r2$males_over_60),
		education = tolower(trimws(r2$highest_education_hh))
	)
	d2$education[d2$education %in% c("", "none")] <- NA
	d2$hh_size[d2$hh_size > 50 | d2$hh_size < 0] <- NA
	d2$age[d2$age > 100 | d2$age < 12] <- NA

	# a_b_general_3.csv: primary income source
	r3_main <- r3[trimws(toupper(r3$main_source_income_hh)) == "Y", ]
	d3 <- data.frame(
		hhid = as.character(r3_main$farm_id),
		hh_income_source = tolower(trimws(r3_main$importance_agriculture_hh))
	)
	d3 <- d3[!is.na(d3$hh_income_source) & !duplicated(d3$hhid), ]

	# c_livestock_composition.csv -> long table
	d4 <- data.frame(
		hhid = as.character(r4$farm_id),
		animal = tolower(trimws(r4$livestock_type)),
		heads = as.numeric(r4$livestock_number)
	)
	d4$animal <- carobiner::replace_values(
		d4$animal,
		c("goats", "pigs", "ducks", "rabbits", "pigeons", "turkies",
		  "improved dairy cows", "local dairy cows", "fattening cattle", "draught cattle"),
		c("goat", "pig", "duck", "rabbit", "pigeon", "turkey",
		  "cattle", "cattle", "cattle", "cattle"),
		must_have = FALSE
	)
	dlong <- d4[!is.na(d4$animal) & !is.na(d4$heads), ]
	dlong <- aggregate(heads ~ hhid + animal, data = dlong, FUN = sum)

	# e_land_use_1.csv
	d5 <- data.frame(
		hhid = as.character(r5$farm_id),
		farmland = ifelse(!is.na(r5$total_area_ha) & r5$total_area_ha > 0, as.numeric(r5$total_area_ha),
		           ifelse(!is.na(r5$total_area_acre) & r5$total_area_acre > 0, as.numeric(r5$total_area_acre) * 0.4046863, NA_real_))
	)

	# e_land_use_2.csv: newline separates intercrops within a season ("_"), seasons joined with ";", fields with "#"
	rot_field <- apply(r6[, c("season_1", "season_2", "season_3", "season_4")], 1, function(row) {
		steps <- vapply(row, function(cell) {
			if (is.na(cell) || trimws(cell) == "") return(NA_character_)
			v <- unique(na.omit(standardise_crop_name(unlist(strsplit(cell, "\n")))))
			if (length(v) == 0) NA_character_ else paste(v, collapse = "_")
		}, character(1))
		steps <- steps[!is.na(steps)]
		if (length(steps) == 0) NA_character_ else paste(steps, collapse = ";")
	})
	d6 <- data.frame(
		hhid = as.character(r6$farm_id),
		crop_rotation = rot_field
	)
	d6 <- d6[!is.na(d6$crop_rotation), ]
	d6 <- aggregate(crop_rotation ~ hhid, data = d6, FUN = function(x) paste(unique(x), collapse = "#"))

	# f_crop_production_1.csv
	d7_list <- lapply(seq_len(nrow(r7)), function(i) {
		row <- r7[i, ]
		s_ha <- as.numeric(row$size_ha)
		s_ac <- as.numeric(row$size_acres)
		s_m2 <- as.numeric(row$size_m2)
		size <- if (!is.na(s_ha) && s_ha > 0) s_ha else if (!is.na(s_ac) && s_ac > 0) s_ac * 0.4046863 else if (!is.na(s_m2) && s_m2 > 0) s_m2 / 10000 else NA_real_

		crops <- character(0)
		shares <- numeric(0)
		for (j in 1:8) {
			cn <- trimws(as.character(row[[paste0("crop_", j)]]))
			sh_raw <- trimws(as.character(row[[paste0("crop_", j, "_rel_share")]]))
			sh <- if (is.na(sh_raw) || sh_raw %in% c("", "Maize")) NA_real_ else as.numeric(sh_raw)
			if (!is.na(cn) && cn != "") {
				crops <- c(crops, cn)
				shares <- c(shares, ifelse(is.na(sh), 0, sh))
			}
		}
		if (length(crops) == 0) return(NULL)
		primary_idx <- which.max(shares)
		primary_crop <- standardise_crop_name(crops[primary_idx])
		others <- if (length(crops) > 1) unique(na.omit(standardise_crop_name(crops[-primary_idx]))) else character(0)
		others <- setdiff(others, primary_crop)
		intercrops <- if (length(others) > 0) paste(others, collapse = ";") else NA_character_

		yield_total <- as.numeric(row$harvest_amount_kg)
		yield_ha <- if (!is.na(yield_total) && !is.na(size) && size > 0) yield_total / size else NA_real_

		var_clean <- trimws(gsub("\n+", "; ", as.character(row$varieties)))
		if (is.na(var_clean) || var_clean == "") var_clean <- NA_character_

		data.frame(
			hhid = as.character(row$farm_id),
			field_id = as.character(row$field),
			crop = primary_crop,
			intercropped = length(crops) > 1,
			intercrops = intercrops,
			variety = var_clean,
			field_size = size,
			yield = yield_ha,
			field_distance = as.numeric(row$walking_distance_min),
			fertilizer_type = trimws(as.character(row$min_fert_type)),
			OM_used = trimws(toupper(as.character(row$organic_input_applied))) == "Y",
			inoculated = trimws(toupper(as.character(row$inoculant_applied))) == "Y"
		)
	})
	d7 <- do.call(rbind, d7_list)

	# Standardize fertilizer_type (comma-separated entries; remove variety names 'Small red'/'Improved')
	ft <- tolower(trimws(d7$fertilizer_type))
	ft[ft %in% c("", "n", "no", "small red", "improved")] <- NA
	ft <- vapply(strsplit(ft, ",\\s*"), function(parts) {
		if (length(parts) == 1 && is.na(parts)) return(NA_character_)
		parts <- trimws(parts)
		parts[parts == "urea"] <- "urea"
		parts[parts %in% c("dap", "dak")] <- "DAP"
		parts[parts %in% c("npk", "npk 17:17:17")] <- "NPK"
		parts[parts == "can"] <- "CAN"
		parts[parts == "super grow"] <- "Super Grow"
		parts[parts == "bk"] <- "unknown"
		parts <- unique(parts[!is.na(parts) & parts != ""])
		if (length(parts) == 0) NA_character_ else paste(parts, collapse = ";")
	}, character(1))
	d7$fertilizer_type <- ft

	# g_legume_utilisation_1.csv (kg total; converted to kg/ha using field_size after merge)
	d8 <- data.frame(
		hhid = as.character(r8$farm_id),
		crop = standardise_crop_name(r8$crop),
		prod_g1 = as.numeric(r8$total_production_farm),
		sold_g1 = as.numeric(r8$amount_for_sale)
	)
	d8 <- d8[!is.na(d8$crop), ]
	d8$prod_g1[!is.na(d8$prod_g1) & d8$prod_g1 <= 0] <- NA
	d8 <- aggregate(cbind(prod_g1, sold_g1) ~ hhid + crop, data = d8, FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE), na.action = stats::na.pass)

	# g_legume_utilisation_3.csv
	res_cols <- c("perc_fed_to_livestock", "perc_mulched", "perc_burnt", "perc_sold", "perc_other")
	res_labels <- c("fed to livestock", "mulched", "burned", "sold", "other")
	res_mat <- sapply(r9[, res_cols], as.numeric)
	dom_res <- apply(res_mat, 1, function(v) {
		if (all(is.na(v)) || all(v == 0, na.rm = TRUE)) NA_character_ else res_labels[which.max(v)]
	})
	d9 <- data.frame(
		hhid = as.character(r9$farm_id),
		crop = standardise_crop_name(r9$legume),
		previous_crop_residue_management = dom_res
	)
	d9 <- d9[!is.na(d9$crop) & !is.na(d9$previous_crop_residue_management), ]
	d9 <- d9[!duplicated(paste(d9$hhid, d9$crop)), ]

	# Merge plot/crop tables, then household tables
	d <- merge(d7, d8, by = c("hhid", "crop"), all.x = TRUE)
	i <- is.na(d$yield) & !is.na(d$prod_g1) & !is.na(d$field_size) & d$field_size > 0
	d$yield[i] <- d$prod_g1[i] / d$field_size[i]
	d$yield_marketable <- ifelse(!is.na(d$sold_g1) & !is.na(d$field_size) & d$field_size > 0, d$sold_g1 / d$field_size, NA_real_)
	d$prod_g1 <- d$sold_g1 <- NULL

	d <- merge(d, d9, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d1, d, by = "hhid", all = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, d3, by = "hhid", all.x = TRUE)
	d <- merge(d, d5, by = "hhid", all.x = TRUE)
	d <- merge(d, d6, by = "hhid", all.x = TRUE)

	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- TRUE

	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "sorghum", "millet", "rice")] <- "grain"
	d$yield_part[d$crop %in% c("common bean", "soybean", "groundnut", "pea", "coffee", "cotton", "sesame", "sunflower")] <- "seed"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato")] <- "roots"
	d$yield_part[d$crop %in% c("potato", "yam")] <- "tubers"
	d$yield_part[d$crop %in% c("tomato", "pumpkin", "eggplant", "banana", "plantain", "passion fruit")] <- "fruit"
	d$yield_part[d$crop %in% c("cabbage", "kale")] <- "leaves"
	d$yield_part[d$crop == "onion"] <- "bulbs"

	char_cols <- sapply(d, is.character)
	d[char_cols] <- lapply(d[char_cols], trimws)

	d <- unique(d)
	d$trial_id <- as.character(seq_len(nrow(d)))

	dlong <- dlong[dlong$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
