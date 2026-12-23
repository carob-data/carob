# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Tanzania Africa Research in Sustainable Intensification for the Next Generation (Africa RISING) Follow-up Survey

Tanzania Africa RISING follow-up evaluation survey was implemented in 2022. The survey data were collected from the same households that were interviewed as part of the Tanzania baseline evaluation survey. Please refer to 'A User Guide to Tanzania Africa Research in Sustainable Intensification for the Next Generation (Africa RISING) Baseline Evaluation Survey Data' data paper for details about survey coverage and design. The Tanzania follow-up survey was implemented using structured questionnaires that were highly comparable with the questionnaires used in the Tanzania baseline evaluation survey.
"

issues <- "
	Local harvest/input units without documented kg equivalents (Ox-Cart, Trailer, Basket, Headload, Lorry, Liter) are left NA.
	Some plots have very small reported areas paired with large harvests, producing extreme per-ha yields; kept as reported.
	Exact nutrient grades for unspecified NPK, Yara, and Minjingu fertilizers are not reported, so elemental NPK rates are omitted.
"

notes <- "
	Ward centroid coordinates were assigned externally (geo_from_source = FALSE) because household GPS coordinates are redacted.
	Parcel slope categories (e15) are stored in landscape_position; irrigation_source categories are mapped to terminag values.
	Seed, manure, fertilizer, harvest, and marketable quantities are converted to kg using standard Tanzania bag/tin weights (Maxibag 90 kg, Minibag 50 kg, Bucket/Tin 16.5 kg).
	NOT PROCESSED: Community modules and Household socio-economic modules (Sections C, E0, G3, I-U).
"

	uri <- "doi:10.7910/DVN/CBYBOU"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "IFPRI",
		publication = NA,
		project = "Africa RISING",
		carob_date = "2026-04-13",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 70
	)

	f1 <- ff[basename(ff) == "Interview.dta"]
	f2 <- ff[basename(ff) == "Section_B.dta"]
	f3 <- ff[basename(ff) == "Section_E.dta"]
	f4 <- ff[basename(ff) == "Section_F.dta"]
	f5 <- ff[basename(ff) == "Section_G1.dta"]
	f6 <- ff[basename(ff) == "Section_G2.dta"]
	f7 <- ff[basename(ff) == "Section_H.dta"]

	r1 <- carobiner::read.dta(f1)
	r2 <- carobiner::read.dta(f2)
	r3 <- carobiner::read.dta(f3)
	r4 <- carobiner::read.dta(f4)
	r5 <- carobiner::read.dta(f5)
	r6 <- carobiner::read.dta(f6)
	r7 <- carobiner::read.dta(f7)

	# Helper to convert Tanzania local weight units to kg (returns NA for unconvertible volume/load units)
	to_kg <- function(qty, unit) {
		u <- as.character(unit)
		ifelse(grepl("Kilogram", u), qty,
		ifelse(grepl("Gram", u), qty / 1000,
		ifelse(grepl("Maxibag \\(90kg", u), qty * 90,
		ifelse(grepl("Minibag \\(50 ?kg", u), qty * 50,
		ifelse(grepl("Bucket/Tin", u), qty * 16.5, NA_real_)))))
	}

	# Interview.dta: geography
	d1 <- data.frame(
		hhid = as.character(r1$hhid),
		adm1 = trimws(as.character(r1$a1)),
		adm2 = trimws(as.character(r1$a2)),
		location = trimws(as.character(r1$a3)),
		survey_year = 2022L
	)

	# Section_B.dta: household head demographics (one row per household)
	d2 <- data.frame(
		hhid = as.character(r2$hhid),
		farmer_gender = tolower(trimws(as.character(r2$b3))),
		age = as.numeric(r2$b4a),
		education = trimws(as.character(r2$b6)),
		civil_status = tolower(trimws(as.character(r2$b10)))
	)
	d2 <- d2[!duplicated(d2$hhid), ]

	# Section_E.dta: parcel-level characteristics
	parcel_ha <- ifelse(grepl("Acre", r3$e2b), r3$e2a * 0.4046863,
	             ifelse(grepl("Meter square", r3$e2b), r3$e2a / 10000, r3$e2a))
	irr_src <- carobiner::replace_values(
		trimws(as.character(r3$e10)),
		c("Pond diversion", "River diversion", "Shallow well", "Deep well", "Surface irrigation", "Other"),
		c("pond", "river", "groundwater", "groundwater", "surface water", "unknown"),
		must_have = FALSE
	)
	d3 <- data.frame(
		hhid = as.character(r3$hhid),
		field_id = as.character(r3$parcelid),
		farmland_owned = ifelse(grepl("Yes", r3$e3), parcel_ha, NA_real_),
		irrigated = ifelse(is.na(r3$e9), NA, grepl("Irrigation|combination", r3$e9)),
		irrigation_source = irr_src,
		soil_texture = carobiner::replace_values(tolower(trimws(as.character(r3$e12))), c("sand/loam", "other"), c("sandy loam", "unknown"), must_have = FALSE),
		soil_color = tolower(trimws(as.character(r3$e14))),
		landscape_position = tolower(trimws(as.character(r3$e15)))
	)

	# Section_F.dta: plot-level organic matter
	om_fym <- to_kg(r4$f9a, r4$f9b)
	om_oth <- to_kg(r4$f12b, r4$f12c)
	has_fym <- !is.na(r4$f9a) & r4$f9a > 0
	oth_type <- carobiner::replace_values(
		trimws(as.character(r4$f12a)),
		c("Mulch/compost", "None", "Crop residue from this farm", "Crop residue from other farms",
		  "A combination of organic inputs", "Household waste", "Other"),
		c("compost", "none", "crop residue", "crop residue", "unknown", "unknown", "unknown"),
		must_have = FALSE
	)
	has_oth <- !is.na(oth_type) & oth_type != "none"
	om_type <- ifelse(has_fym & has_oth, paste("farmyard manure", oth_type, sep = ";"),
	           ifelse(has_fym, "farmyard manure",
	           ifelse(has_oth, oth_type,
	           ifelse(!is.na(r4$f9a) & r4$f9a == 0 & oth_type == "none", "none", NA_character_))))
	om_kg <- ifelse(is.na(om_fym) & is.na(om_oth), NA_real_, rowSums(cbind(om_fym, om_oth), na.rm = TRUE))
	d4 <- data.frame(
		hhid = as.character(r4$hhid),
		field_id = as.character(r4$f2a),
		plot_id = as.character(r4$plotid),
		OM_used = ifelse(is.na(om_type), NA, om_type != "none"),
		OM_type = om_type,
		OM_kg = om_kg
	)
	d4 <- d4[!duplicated(paste(d4$hhid, d4$field_id, d4$plot_id)), ]

	# Section_G1.dta: plot x crop area and harvest (Oct 2020 - Sep 2021)
	d5 <- data.frame(
		hhid = as.character(r5$hhid),
		field_id = as.character(r5$g1_2),
		plot_id = as.character(r5$g1_3),
		crop = tolower(trimws(as.character(r5$g1_4))),
		field_size = ifelse(grepl("Acre", r5$g1_6b), r5$g1_6a * 0.4046863,
		             ifelse(grepl("Meter square", r5$g1_6b), r5$g1_6a / 10000, r5$g1_6a)),
		harv_kg = to_kg(r5$g1_7a, r5$g1_7b)
	)
	d5$field_size[!is.na(d5$field_size) & d5$field_size <= 0] <- NA
	d5 <- aggregate(cbind(field_size, harv_kg) ~ hhid + field_id + plot_id + crop, data = d5,
		FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE), na.action = stats::na.pass)

	# Section_G2.dta: plot x crop seed and fertilizer inputs
	ft_raw <- ifelse(is.na(r6$g2_11) | grepl("Other \\(specify\\)", r6$g2_11), trimws(as.character(r6$g2_11_other)), trimws(as.character(r6$g2_11)))
	ft_raw[ft_raw == ""] <- NA
	ft_clean <- ft_raw
	ft_clean[grepl("dap", tolower(ft_clean))] <- "DAP"
	ft_clean[grepl("^booster$", tolower(ft_clean))] <- "foliar"
	ft_clean <- carobiner::replace_values(
		ft_clean,
		c("D. Compound", "Urea", "A combination", "Other (specify)", "Super D", "Yara", "None"),
		c("D-compound", "urea", "unknown", "unknown", "DSP", "YaraMila Star", "none"),
		must_have = FALSE
	)
	seed_kg <- to_kg(r6$g2_5a, r6$g2_5b)
	seed_purch_kg <- to_kg(r6$g2_7a, r6$g2_7b)
	fert_kg <- to_kg(r6$g2_13a, r6$g2_13b)
	d6 <- data.frame(
		hhid = as.character(r6$hhid),
		field_id = as.character(r6$g2_2),
		plot_id = as.character(r6$g2_3),
		crop = tolower(trimws(as.character(r6$g2_4))),
		seed_kg = seed_kg,
		seed_price = ifelse(!is.na(r6$g2_7c) & !is.na(seed_purch_kg) & seed_purch_kg > 0, r6$g2_7c / seed_purch_kg, NA_real_),
		fertilizer_type = ft_clean,
		fert_kg = fert_kg,
		fertilizer_price = ifelse(!is.na(r6$g2_13c) & !is.na(fert_kg) & fert_kg > 0, r6$g2_13c / fert_kg, NA_real_)
	)
	d6 <- d6[!duplicated(paste(d6$hhid, d6$field_id, d6$plot_id, d6$crop)), ]

	# Section_H.dta: household x crop sales
	sold_kg <- to_kg(r7$h13a, r7$h13b)
	d7 <- data.frame(
		hhid = as.character(r7$hhid),
		crop = tolower(trimws(as.character(r7$h2))),
		sold_kg = sold_kg,
		crop_price = ifelse(!is.na(r7$h14) & !is.na(sold_kg) & sold_kg > 0, as.numeric(r7$h14), NA_real_),
		market_type = trimws(as.character(r7$h15))
	)
	d7 <- d7[!is.na(d7$sold_kg) | !is.na(d7$market_type), ]
	d7 <- d7[!duplicated(paste(d7$hhid, d7$crop)), ]

	# Merge plot x crop tables, then parcel, then household
	d <- merge(d5, d6, by = c("hhid", "field_id", "plot_id", "crop"), all = TRUE)
	d <- merge(d, d4, by = c("hhid", "field_id", "plot_id"), all.x = TRUE)
	d <- merge(d, d3, by = c("hhid", "field_id"), all.x = TRUE)
	d <- merge(d, d7, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)

	# Convert plot totals to per-ha rates using planted crop area (field_size in ha)
	ok_area <- !is.na(d$field_size) & d$field_size > 0
	d$yield <- ifelse(ok_area, d$harv_kg / d$field_size, NA_real_)
	d$seed_rate <- ifelse(ok_area, d$seed_kg / d$field_size, NA_real_)
	d$fertilizer_amount <- ifelse(ok_area, d$fert_kg / d$field_size, NA_real_)
	d$OM_amount <- ifelse(ok_area, d$OM_kg / d$field_size, NA_real_)
	d$yield_marketable <- ifelse(ok_area, d$sold_kg / d$field_size, NA_real_)
	d$harv_kg <- d$seed_kg <- d$fert_kg <- d$OM_kg <- d$sold_kg <- NULL

	# Ward centroids (Tanzania)
	geo <- data.frame(
		location = c("Bashnet", "Dabil", "Dareda", "Arri", "Gidas", "Madunga", "Gallapo", "Magugu", "Mwada", "Chitego", "Mlali", "Chiwe", "Ugogoni", "Sagara", "Makawa", "Njoge", "Dosidos", "Njoro", "Makame"),
		longitude = c(35.4153, 35.4666, 35.5306, 35.6058, 35.6754, 35.4167, 35.8520, 35.7733, 35.9342, 36.313, 36.7499, 36.709, 36.4368, 36.5339, 36.5414, 36.688, 36.4176, 36.501, 36.727),
		latitude = c(-4.233, -4.265, -4.2406, -4.226, -4.4198, -4.1488, -4.284, -4.0260, -3.8760, -5.6060, -6.282, -6.1815, -6.1379, -6.2455, -5.7523, -5.9434, -5.62008, -5.2485, -4.6387)
	)
	d <- merge(d, geo, by = "location", all.x = TRUE)
	d <- d[!is.na(d$location), ]

	# Standardize crop names
	d$crop <- carobiner::replace_values(
		d$crop,
		c("bambara nuts", "bean", "chick-peas", "cow-peas", "irish potato", "peas", "pigeonpea", "tomatoes", "other crops"),
		c("bambara groundnut", "common bean", "chickpea", "cowpea", "potato", "pea", "pigeon pea", "tomato", "unknown"),
		must_have = FALSE
	)

	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "sorghum", "rice", "millet", "finger millet", "pearl millet", "wheat", "barley")] <- "grain"
	d$yield_part[d$crop %in% c("common bean", "pigeon pea", "cowpea", "chickpea", "groundnut", "bambara groundnut", "pea", "soybean", "sunflower", "sesame", "lablab", "green gram", "black gram")] <- "seed"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato")] <- "roots"
	d$yield_part[d$crop %in% c("potato")] <- "tubers"
	d$yield_part[d$crop %in% c("tomato", "pumpkin", "watermelon", "banana", "papaya", "mango", "orange", "avocado", "eggplant", "okra", "pepper")] <- "fruit"
	d$yield_part[d$crop %in% c("onion", "garlic")] <- "bulbs"
	d$yield_part[d$crop %in% c("cabbage", "spinach", "amaranth", "kale")] <- "leaves"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_part[is.na(d$yield_part) & !is.na(d$crop)] <- "none"

	d$country <- "Tanzania"
	d$currency <- "TZS"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$yield_isfresh <- TRUE
	d$planting_date <- "2020"

	d <- unique(d)
	d$trial_id <- paste(d$location, d$hhid, seq_len(nrow(d)), sep = "-")

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
