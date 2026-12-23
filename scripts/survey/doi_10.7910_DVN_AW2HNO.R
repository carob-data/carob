# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Understanding Smallholder Private Irrigation in Abaji, Federal Capital Territory, Nigeria

Understanding the nature of small-scale private irrigation systems in countries like Nigeria is important. This survey provides relevant information from farmers using irrigation to cultivate four major crops, rice, maize, pepper, and okra. The survey focuses on two villages in Abaji Area Council within the Federal Capital Territory because the area has seen the growths of private irrigation recently, but relative to the drier northern Nigeria, these irrigation systems in the more humid areas in Central Nigeria have been understudied. The survey was conducted in late May 2017.

The dataset consist of 178 farmers who irrigated at least one of their plots in 2017 season for growing either rice, maize, pepper or okra. It also includes information on various irrigation activities from the largest irrigated plot for each farm household. The information collected covers plot information, irrigation equipment / sources, inputs uses and outputs, irrigation adoption history, and household characteristics.
"

issues <- "
	NPK fertilizer grade is unstated; N/P/K_fertilizer are computed only for urea-only and no-fertilizer plots.
	Some very small GPS plot areas paired with large reported bag harvests give extreme per-ha yields (maize up to 221 t/ha, rice 43 t/ha, pepper 40 t/ha); kept as reported.
	Harvests reported in 'other' unstandardized units are left NA.
"

notes <- "
	GPS plot area (plotarea_GPS2, in ha) is mapped to field_size; harvest bag weights (25/50/75/100 kg) are parsed from unit labels to compute yield (kg/ha) and crop_price (NGN/kg).
	Missing GPS coordinates in Bauchi and Katsina villages are filled with village centroids (geo_from_source = FALSE); two rows lacking both coordinates and location are omitted.
	season 'both seasons' is mapped to 'dry; wet'.
"

	uri <- "doi:10.7910/DVN/AW2HNO"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IFPRI",
		publication = "http://ebrary.ifpri.org/cdm/ref/collection/p15738coll2/id/131437",
		project = NA,
		carob_date = "2026-03-26",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 95
	)

	f2 <- ff[basename(ff) == "003_dataset.dta"]
	r2 <- carobiner::read.dta(f2)

	bag_kg <- function(unit) {
		u <- tolower(trimws(as.character(unit)))
		ifelse(grepl("^100", u), 100,
		ifelse(grepl("^75", u), 75,
		ifelse(grepl("^50", u), 50,
		ifelse(grepl("^25", u), 25,
		ifelse(u == "kg", 1, NA_real_)))))
	}
	fert_kg <- function(qty, unit) {
		ifelse(grepl("50kg", unit), as.numeric(qty) * 50, as.numeric(qty))
	}

	lat <- ifelse(!is.na(r2$q_3_14a_1), r2$q_3_14a_1, ifelse(!is.na(r2$q_3_14a_2), r2$q_3_14a_2, r2$q_3_14a_3))
	lon <- ifelse(!is.na(r2$q_3_14b_1), r2$q_3_14b_1, ifelse(!is.na(r2$q_3_14b_2), r2$q_3_14b_2, r2$q_3_14b_3))

	d1 <- data.frame(
		hhid = as.character(r2$nigeria_irrig_17_id),
		field_size = as.numeric(r2$plotarea_GPS2),
		land_tenure = tolower(trimws(as.character(r2$q_2_1))),
		latitude = as.numeric(lat),
		longitude = as.numeric(lon),
		location = carobiner::fix_name(trimws(as.character(r2$q_6_2b)), "title"),
		age = as.numeric(r2$q_7_1),
		farmer_gender = tolower(trimws(as.character(r2$q_7_2))),
		education = trimws(as.character(r2$q_7_3)),
		irrigated_rice = grepl("yes", tolower(r2$q_2_4)),
		irrigated_maize = grepl("yes", tolower(r2$q_2_8)),
		irrigated_pepper = grepl("yes", tolower(r2$q_2_12)),
		irrigated_okra = grepl("yes", tolower(r2$q_2_16)),
		season_rice = as.character(r2$q_2_5),
		season_maize = as.character(r2$q_2_9),
		season_pepper = as.character(r2$q_2_13),
		season_okra = as.character(r2$q_2_17),
		crop_rice = as.character(r2$q_4_0_1),
		crop_maize = as.character(r2$q_4_0_2),
		crop_pepper = as.character(r2$q_4_0_3),
		crop_okra = as.character(r2$q_4_0_4),
		fertilizer_time_rice = as.integer(r2$q_4_90r_1),
		fertilizer_time_maize = as.integer(r2$q_4_90r_2),
		fertilizer_time_pepper = as.integer(r2$q_4_90r_3),
		fertilizer_time_okra = as.integer(r2$q_4_90r_4),
		herbicide_time_rice = as.integer(r2$q_4_91r_1),
		herbicide_time_maize = as.integer(r2$q_4_91r_2),
		herbicide_time_pepper = as.integer(r2$q_4_91r_3),
		herbicide_time_okra = as.integer(r2$q_4_91r_4),
		insecticide_time_rice = as.integer(r2$q_4_92r_1),
		insecticide_time_maize = as.integer(r2$q_4_92r_2),
		insecticide_time_pepper = as.integer(r2$q_4_92r_3),
		insecticide_time_okra = as.integer(r2$q_4_92r_4),
		npk_kg_rice = fert_kg(r2$q_4_95ra_1, r2$q_4_95rb_1),
		npk_kg_maize = fert_kg(r2$q_4_95ra_2, r2$q_4_95rb_2),
		npk_kg_pepper = fert_kg(r2$q_4_95ra_3, r2$q_4_95rb_3),
		npk_kg_okra = fert_kg(r2$q_4_95ra_4, r2$q_4_95rb_4),
		urea_kg_rice = fert_kg(r2$q_4_94ra_1, r2$q_4_94rb_1),
		urea_kg_maize = fert_kg(r2$q_4_94ra_2, r2$q_4_94rb_2),
		urea_kg_pepper = fert_kg(r2$q_4_94ra_3, r2$q_4_94rb_3),
		urea_kg_okra = fert_kg(r2$q_4_94ra_4, r2$q_4_94rb_4),
		herb_val_rice = as.numeric(r2$q_4_97r_1),
		herb_val_maize = as.numeric(r2$q_4_97r_2),
		herb_val_pepper = as.numeric(r2$q_4_97r_3),
		herb_val_okra = as.numeric(r2$q_4_97r_4),
		harv_kg_rice = as.numeric(r2$q_5_4ra_1) * bag_kg(r2$q_5_4rb_1),
		harv_kg_maize = as.numeric(r2$q_5_4ra_2) * bag_kg(r2$q_5_4rb_2),
		harv_kg_pepper = as.numeric(r2$q_5_4ra_3) * bag_kg(r2$q_5_4rb_3),
		harv_kg_okra = as.numeric(r2$q_5_4ra_4) * bag_kg(r2$q_5_4rb_4),
		prev_res_rice = as.numeric(r2$q_5_10r_1),
		prev_res_maize = as.numeric(r2$q_5_10r_2),
		prev_res_pepper = as.numeric(r2$q_5_10r_3),
		prev_res_okra = as.numeric(r2$q_5_10r_4),
		sales_val_rice = as.numeric(r2$q_5_11r_1),
		sales_val_maize = as.numeric(r2$q_5_11r_2),
		sales_val_pepper = as.numeric(r2$q_5_11r_3),
		sales_val_okra = as.numeric(r2$q_5_11r_4)
	)

	d <- reshape(
		d1,
		varying = list(
			c("irrigated_rice", "irrigated_maize", "irrigated_pepper", "irrigated_okra"),
			c("season_rice", "season_maize", "season_pepper", "season_okra"),
			c("crop_rice", "crop_maize", "crop_pepper", "crop_okra"),
			c("fertilizer_time_rice", "fertilizer_time_maize", "fertilizer_time_pepper", "fertilizer_time_okra"),
			c("herbicide_time_rice", "herbicide_time_maize", "herbicide_time_pepper", "herbicide_time_okra"),
			c("insecticide_time_rice", "insecticide_time_maize", "insecticide_time_pepper", "insecticide_time_okra"),
			c("npk_kg_rice", "npk_kg_maize", "npk_kg_pepper", "npk_kg_okra"),
			c("urea_kg_rice", "urea_kg_maize", "urea_kg_pepper", "urea_kg_okra"),
			c("herb_val_rice", "herb_val_maize", "herb_val_pepper", "herb_val_okra"),
			c("harv_kg_rice", "harv_kg_maize", "harv_kg_pepper", "harv_kg_okra"),
			c("prev_res_rice", "prev_res_maize", "prev_res_pepper", "prev_res_okra"),
			c("sales_val_rice", "sales_val_maize", "sales_val_pepper", "sales_val_okra")
		),
		v.names = c("irrigated", "season", "crop", "fertilizer_times", "herbicide_times", "insecticide_times",
			"npk_kg", "urea_kg", "herb_val", "harv_kg", "previous_crop_residue_perc", "sales_val"),
		direction = "long"
	)
	d$id <- d$time <- NULL
	d[d == ""] <- NA
	d <- d[!is.na(d$crop), ]
	d$crop <- tolower(trimws(d$crop))

	has_npk <- !is.na(d$npk_kg) & d$npk_kg > 0
	has_urea <- !is.na(d$urea_kg) & d$urea_kg > 0
	d$fertilizer_type <- ifelse(has_npk & has_urea, "NPK;urea",
	                     ifelse(has_npk, "NPK",
	                     ifelse(has_urea, "urea", "none")))
	ok_area <- !is.na(d$field_size) & d$field_size > 0
	tot_fert <- ifelse(is.na(d$npk_kg) & is.na(d$urea_kg), NA_real_, rowSums(cbind(d$npk_kg, d$urea_kg), na.rm = TRUE))
	d$fertilizer_amount <- ifelse(ok_area, tot_fert / d$field_size, NA_real_)
	d$N_fertilizer <- ifelse(ok_area & !has_npk, ifelse(has_urea, d$urea_kg * 0.46 / d$field_size, 0), NA_real_)
	d$P_fertilizer <- ifelse(ok_area & !has_npk, 0, NA_real_)
	d$K_fertilizer <- ifelse(ok_area & !has_npk, 0, NA_real_)
	d$herbicide_cost <- ifelse(ok_area, d$herb_val / d$field_size, NA_real_)
	d$yield <- ifelse(ok_area, d$harv_kg / d$field_size, NA_real_)
	d$crop_price <- ifelse(!is.na(d$sales_val) & !is.na(d$harv_kg) & d$harv_kg > 0 & d$sales_val > 0, d$sales_val / d$harv_kg, NA_real_)
	d$npk_kg <- d$urea_kg <- d$herb_val <- d$harv_kg <- d$sales_val <- NULL

	d$geo_from_source <- !is.na(d$longitude) & !is.na(d$latitude)
	i <- grepl("Bauchi", d$location) & !d$geo_from_source
	d$longitude[i] <- 6.79414
	d$latitude[i] <- 8.656800
	i <- grepl("Katsina", d$location) & !d$geo_from_source
	d$longitude[i] <- 6.80592
	d$latitude[i] <- 8.711180
	d <- d[!is.na(d$longitude) & !is.na(d$latitude), ]

	d$season <- carobiner::replace_values(
		tolower(trimws(d$season)),
		c("dry season only", "rainy season only", "both seasons"),
		c("dry", "wet", "dry; wet"),
		must_have = FALSE
	)

	d$country <- "Nigeria"
	d$adm1 <- "Federal Capital Territory"
	d$adm2 <- "Abaji"
	d$currency <- "NGN"
	d$survey_year <- 2017L
	d$planting_date <- "2017"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_part <- ifelse(d$crop %in% c("rice", "maize"), "grain", "fruit")
	d$yield_isfresh <- TRUE
	d$trial_id <- paste(d$location, d$hhid, d$crop, sep = "-")

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
