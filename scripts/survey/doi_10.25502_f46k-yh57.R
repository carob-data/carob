# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project. This dataset covers an N2Africa diagnostic trial (control/PK/NPK/SYMPAL fertilizer treatments on common bean) in northern Tanzania (Lushoto and Moshi Rural districts), 2014 season II, together with household demographics, livestock composition, and farm production context.
"

notes <- "
	Combines N2Africa common bean diagnostic trial plots (experiment.csv, is_survey = FALSE) with farmers' main crops (land_crops_and_livestock.csv, is_survey = TRUE) and household demographics (general.csv).
	Livestock counts from land_crops_and_livestock.csv are stored in the long table (hhid, animal, heads); dogs are excluded.
	Per-plot fertilizer, organic manure, and biomass weights in experiment.csv are converted to kg/ha using harvested plot area; PK treatment mapped to fertilizer_type 'SSP;KCl' (or 'unknown' where grade is unstated; PK kept as 'unknown').
	Districts Lushoto and Moshi/Moshi Rural assigned to Tanga and Kilimanjaro regions (adm1).
	Not processed: production.csv (farmer non-trial field rotations and fertility perceptions lacking a 1-to-1 plot key with experiment.csv).
"

	uri <- "doi:10.25502/f46k-yh57"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group,
		major = NA, minor = NA,
		data_organization = "IITA",
		publication = NA,
		project = "N2Africa",
		data_type = "survey",
		treatment_vars = "fertilizer_used;fertilizer_amount",
		response_vars = "yield",
		carob_completion = 100,
		carob_contributor = "Mitchelle Njukuya",
		carob_date = "2026-07-14",
		carob_effort = 3,
		design = NA
	)

	f1 <- ff[basename(ff) == "general.csv"]
	f2 <- ff[basename(ff) == "land_crops_and_livestock.csv"]
	f3 <- ff[basename(ff) == "experiment.csv"]

	r1 <- read.csv(f1, check.names = FALSE, stringsAsFactors = FALSE)
	r2 <- read.csv(f2, check.names = FALSE, stringsAsFactors = FALSE)
	r3 <- read.csv(f3, check.names = FALSE, stringsAsFactors = FALSE)

	yn <- function(x) tolower(trimws(as.character(x))) %in% "y"
	chr <- function(x) { x <- trimws(as.character(x)); x[x %in% c("", "NA")] <- NA_character_; x }

	build_date <- function(dd, mm, yyyy) {
		dd <- trimws(as.character(dd))
		mm <- tolower(trimws(as.character(mm)))
		mm <- gsub("january", "01", mm)
		mm <- gsub("february", "02", mm)
		mm <- gsub("november", "11", mm)
		mm <- gsub("december|desember", "12", mm)
		yyyy <- trimws(as.character(yyyy))
		mm_num <- suppressWarnings(as.numeric(mm))
		miss_m <- is.na(mm_num) & !is.na(mm) & nzchar(mm)
		mm_num[miss_m] <- match(mm[miss_m], tolower(month.name))
		dd_num <- as.numeric(ifelse(dd == "", NA, dd))
		yyyy_num <- as.numeric(ifelse(yyyy == "", NA, yyyy))
		ifelse(is.na(dd_num) | is.na(mm_num) | is.na(yyyy_num), NA_character_,
			sprintf("%04d-%02d-%02d", yyyy_num, mm_num, dd_num))
	}

	standardise_crop <- function(x) {
		x <- trimws(tolower(as.character(x)))
		x[grepl("^bean$|^beans$|^bush bean$|^bush beans$|^climbing bean$|^climbing beans$", x)] <- "common bean"
		x[grepl("^carrots?$", x)] <- "carrot"
		x[grepl("^groundnuts?$", x)] <- "groundnut"
		x[grepl("^vegetables?$", x)] <- "vegetable"
		x[grepl("^fruits?$", x)] <- "fruit"
		x[grepl("^pigeonpea$|^pigeon pea$", x)] <- "pigeon pea"
		x[grepl("^potatoes?$", x)] <- "potato"
		x[x %in% c("", "na")] <- NA_character_
		x
	}

	find_col <- function(df, prefix_regex, crop, plot) {
		suffix_regex <- paste0("crop_", crop, "_plot_", plot, "($|\\$)")
		hits <- grep(prefix_regex, names(df), value = TRUE)
		hits <- grep(suffix_regex, hits, value = TRUE)
		if (length(hits) == 0) return(NA_character_)
		hits[1]
	}

	# Household location, GPS, interview/harvest dates, and demographics (general.csv)
	dist <- carobiner::fix_name(tolower(trimws(as.character(r1$district))), "title")
	dist[dist == ""] <- NA_character_
	dist[dist == "Moshi"] <- "Moshi Rural"
	adm1 <- ifelse(dist == "Lushoto", "Tanga", ifelse(dist == "Moshi Rural", "Kilimanjaro", NA_character_))
	adm3 <- carobiner::fix_name(tolower(trimws(as.character(r1$sector_ward))), "title")
	adm3[adm3 == ""] <- NA_character_
	loc <- carobiner::fix_name(tolower(trimws(as.character(r1$village))), "title")
	loc[loc == ""] <- NA_character_

	lat_field <- as.numeric(r1$gps_latitude_field)
	lon_field <- as.numeric(r1$gps_longitude_field)
	elv_field <- as.numeric(r1[["gps_altitude_field$m"]])
	lat_hh <- as.numeric(r1[["gps_latitude_hh$decimal_degrees"]])
	lon_hh <- as.numeric(r1[["gps_longitude_hh$decimal_degrees"]])
	elv_hh <- as.numeric(r1[["gps_altitude_hh$m"]])

	hd1 <- build_date(r1$date_harvest_dd_technician_1, r1$date_harvest_mm_technician_1, r1$date_harvest_yyyy_technician_1)
	hd2 <- build_date(r1$date_harvest_dd_technician_2, r1$date_harvest_mm_technician_2, r1$date_harvest_yyyy_technician_2)
	hd3 <- build_date(r1$date_harvest_dd_technician_3, r1$date_harvest_mm_technician_3, r1$date_harvest_yyyy_technician_3)

	sex <- tolower(trimws(as.character(r1$gender_of_farmer)))
	sex[sex == "m"] <- "male"
	sex[sex == "f"] <- "female"
	sex[!(sex %in% c("male", "female"))] <- NA_character_

	hh_aw <- as.numeric(r1$no_females_17_35_yrs) + as.numeric(r1$no_females_36_60_yrs)
	hh_am <- as.numeric(r1$no_males_17_35_yrs) + as.numeric(r1$no_males_36_60_yrs)
	hh_ch <- as.numeric(r1$no_females_0_16_yrs) + as.numeric(r1$no_males_0_16_yrs)
	hh_el <- as.numeric(r1$no_females_over_60_yrs) + as.numeric(r1$no_males_over_60_yrs)

	edu_levels <- c("primary", "secondary", "post_secondary", "university", "other")
	edu_cols <- c("education_hh_head_yrs_primary", "education_hh_head_yrs_secondary",
		"education_hh_head_yrs_post_secundary", "education_hh_head_yrs_university",
		"education_hh_head_yrs_other")
	edu_mat <- sapply(edu_cols, function(cn) as.numeric(r1[[cn]]))
	edu_mat[is.na(edu_mat)] <- 0
	edu <- apply(edu_mat, 1, function(row) {
		hit <- which(row > 0)
		if (length(hit) == 0) NA_character_ else edu_levels[max(hit)]
	})

	d1 <- data.frame(
		hhid = as.character(r1$farm_id),
		country = "Tanzania",
		adm1 = adm1,
		adm2 = dist,
		adm3 = adm3,
		location = loc,
		latitude = -abs(ifelse(!is.na(lat_field), lat_field, lat_hh)),
		longitude = ifelse(!is.na(lon_field), lon_field, lon_hh),
		elevation = ifelse(!is.na(elv_field), elv_field, elv_hh),
		geo_from_source = TRUE,
		interview_date = build_date(r1[["date_hhsurvey_dd$days"]], r1[["date_hhsurvey_mm$months"]], r1[["date_hhsurvey_yyyy$years"]]),
		harvest_date = ifelse(!is.na(hd1), hd1, ifelse(!is.na(hd2), hd2, hd3)),
		sex = sex,
		age = as.numeric(r1[["age_of_farmer$years"]]),
		is_head = trimws(as.character(r1$farmer_hh_head)) == "Y",
		hh_adult_women = as.integer(hh_aw),
		hh_adult_men = as.integer(hh_am),
		hh_child_18 = as.integer(hh_ch),
		hh_elders = as.integer(hh_el),
		hh_size = as.integer(rowSums(cbind(hh_aw, hh_am, hh_ch, hh_el), na.rm = TRUE)),
		education = edu,
		stringsAsFactors = FALSE
	)
	d1 <- d1[!duplicated(d1$hhid), ]

	# Livestock ownership in long table (land_crops_and_livestock.csv)
	livestock_cols <- list(cattle = "no_cattle", sheep = "no_sheep", goat = "no_goats",
		pig = "no_pigs", poultry = "no_poutry")
	dlong_list <- lapply(names(livestock_cols), function(a) {
		data.frame(hhid = as.character(r2$farm_id), animal = a, heads = as.numeric(r2[[livestock_cols[[a]]]]), stringsAsFactors = FALSE)
	})
	other1 <- data.frame(hhid = as.character(r2$farm_id), animal = tolower(trimws(as.character(r2$spec_livestock_other1))),
		heads = as.numeric(r2$no_livestock_other1), stringsAsFactors = FALSE)
	other2 <- data.frame(hhid = as.character(r2$farm_id), animal = tolower(trimws(as.character(r2$spec_livestock_other2))),
		heads = as.numeric(r2$no_livestock_other2), stringsAsFactors = FALSE)
	dlong <- do.call(rbind, c(dlong_list, list(other1, other2)))
	dlong$animal[dlong$animal == "ducks"] <- "duck"
	dlong$animal[dlong$animal %in% c("", "dogs")] <- NA_character_
	dlong <- dlong[!is.na(dlong$animal) & !is.na(dlong$heads), ]

	# Household main crops (land_crops_and_livestock.csv)
	crop_cols <- list(
		list(name = "main_crop_1", yield = "yield_main_crop_1", area = "area_main_crop_1", area_unit = "area_main_crop_1_unit$ha"),
		list(name = "main_crop_2", yield = "yield_main_crop_2", area = "area_main_crop_2", area_unit = "area_main_crop_2_unit$ha"),
		list(name = "main_crop_3", yield = "yield_main_crop_3", area = "area_main_crop_3", area_unit = "area_main_crop_3_unit$ha")
	)
	d4 <- do.call(rbind, lapply(crop_cols, function(cc) {
		yield_kg <- as.numeric(r2[[cc$yield]])
		area_raw <- as.numeric(r2[[cc$area]])
		area_unit <- tolower(trimws(as.character(r2[[cc$area_unit]])))
		area_ha <- ifelse(grepl("^acres?$", area_unit), area_raw * 0.404686, area_raw)
		data.frame(
			hhid = as.character(r2$farm_id),
			crop = standardise_crop(r2[[cc$name]]),
			field_size = ifelse(!is.na(area_ha) & area_ha > 0, area_ha, NA_real_),
			yield = ifelse(!is.na(yield_kg) & !is.na(area_ha) & area_ha > 0, yield_kg / area_ha, NA_real_),
			is_survey = TRUE,
			on_farm = TRUE,
			stringsAsFactors = FALSE
		)
	}))
	d4 <- d4[!is.na(d4$crop), ]

	# Diagnostic trial plots (experiment.csv; convert per-plot kg to kg/ha)
	d5 <- do.call(rbind, lapply(1:8, function(p) {
		col_width <- find_col(r3, "^width_of_harvested_plot", 1, p)
		col_depth <- find_col(r3, "^depth_of_harvested_plot", 1, p)
		col_grain <- find_col(r3, "^grain_weight", 1, p)
		col_bio <- find_col(r3, "^above_ground_biomass", 1, p)

		plot_width <- as.numeric(r3[[col_width]])
		plot_depth <- as.numeric(r3[[col_depth]])
		plot_area_m2 <- plot_width * plot_depth
		ok_pa <- !is.na(plot_area_m2) & plot_area_m2 > 0
		grain_kg <- as.numeric(r3[[col_grain]])
		bio_kg <- as.numeric(r3[[col_bio]])

		f_mat <- cbind(
			as.numeric(r3[[paste0("fert_1_kg_plot_plot_", p, "$kg_per_plot")]]),
			as.numeric(r3[[paste0("fert_2_kg_plot_plot_", p, "$kg_per_plot")]]),
			as.numeric(r3[[paste0("fert_3_kg_plot_plot_", p, "$kg_per_plot")]])
		)
		f_kg <- ifelse(rowSums(!is.na(f_mat)) == 0, NA_real_, rowSums(f_mat, na.rm = TRUE))
		om_kg <- as.numeric(r3[[paste0("manure_kg_plot_plot_", p, "$kg_per_plot")]])

		t_lbl <- tolower(chr(r3[[paste0("name_treatment_", p)]]))
		ft <- carobiner::replace_values(t_lbl,
			c("control", "npk", "sympal", "pk"),
			c("none", "NPK", "sympal", "unknown"),
			must_have = FALSE
		)
		t_name <- tolower(trimws(as.character(r3$experiment_id)))
		t_name[t_name == "bean diagnostic"] <- "diagnostic trial"
		t_name[t_name == ""] <- NA_character_

		data.frame(
			hhid = as.character(r3$farm_id),
			trial_name = t_name,
			plot_id = as.character(p),
			crop = "common bean",
			treatment = ifelse(!is.na(chr(r3[[paste0("description_treatment_", p)]])),
				chr(r3[[paste0("description_treatment_", p)]]), t_lbl),
			fertilizer_used = ifelse(is.na(t_lbl), NA, t_lbl != "control"),
			fertilizer_type = ft,
			germination_class = chr(r3[[paste0("germination_crop_1_treatment_", p)]]),
			plot_area = ifelse(ok_pa, plot_area_m2, NA_real_),
			plot_width = plot_width,
			yield = ifelse(ok_pa & !is.na(grain_kg), grain_kg / plot_area_m2 * 10000, NA_real_),
			fwy_total = ifelse(ok_pa & !is.na(bio_kg), bio_kg / plot_area_m2 * 10000, NA_real_),
			fertilizer_amount = ifelse(ok_pa & !is.na(f_kg), f_kg / plot_area_m2 * 10000, NA_real_),
			OM_amount = ifelse(ok_pa & !is.na(om_kg), om_kg / plot_area_m2 * 10000, NA_real_),
			inoculated = yn(r3[[paste0("inoculant_y_n_plot_", p)]]),
			plant_density = as.numeric(r3[[paste0("density_1_plot_", p)]]),
			crop_1_y_n = yn(r3[[paste0("crop_1_y_n_plot_", p)]]),
			is_survey = FALSE,
			on_farm = TRUE,
			stringsAsFactors = FALSE
		)
	}))
	d5 <- d5[d5$crop_1_y_n | (!is.na(d5$treatment) & nzchar(d5$treatment)), ]
	d5$crop_1_y_n <- NULL

	d_obs <- carobiner::bindr(d4, d5)
	d <- merge(d_obs, d1, by = "hhid", all.x = TRUE)
	dlong <- dlong[dlong$hhid %in% d$hhid, ]

	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("common bean", "groundnut", "pigeon pea", "sunflower")] <- "seed"
	d$yield_part[d$crop == "maize"] <- "grain"
	d$yield_part[d$crop %in% c("cassava", "carrot")] <- "roots"
	d$yield_part[d$crop == "potato"] <- "tubers"
	d$yield_part[d$crop %in% c("cabbage", "vegetable")] <- "leaves"
	d$yield_part[d$crop == "fruit"] <- "fruit"
	d$yield_part[is.na(d$yield_part)] <- "none"

	d$survey_year <- 2014L
	d$trial_id <- ifelse(!is.na(d$plot_id), paste(d$hhid, "trial", d$plot_id, sep = "_"), paste(d$hhid, d$crop, sep = "_"))
	d <- unique(d)

	carobiner::write_files(path, meta, d, long = dlong, notes = notes)
}
