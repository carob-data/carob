# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# slope_class: slope of the parcel as a class (flat, gentle slope, moderate slope, steep slope, terraced, depression)

carob_script <- function(path) {

"
Tanzania Africa Research in Sustainable Intensification for the Next Generation (Africa RISING) Follow-up Survey

Tanzania Africa RISING follow-up evaluation survey was implemented in 2022. The survey data were collected from the same households that were interviewed as part of the Tanzania baseline evaluation survey. Please refer to 'A User Guide to Tanzania Africa Research in Sustainable Intensification for the Next Generation (Africa RISING) Baseline Evaluation Survey Data' data paper for details about survey coverage and design. The Tanzania follow-up survey was implemented using structured questionnaires that were highly comparable with the questionnaires used in the Tanzania baseline evaluation survey.
"

issues <- "
	Harvest, seed, fertilizer, manure and sales amounts are only converted to kg if the unit is kilogram, gram, 90 kg bag or 50 kg bag, and for maize also 'Bucket/Tin', taken as a 20 litre tin of 18.5 kg (Mkenda and Van Campenhout, 2011: a 20 litre tin of maize weighs 18 to 19 kg). 39% of the harvests are in Bucket/Tin; for crops other than maize there is no documented weight and the yield is NA. The old version of this script used 16.5 kg for all crops, without a source.
	Other local units (ox-cart, trailer, basket, headload, lorry, heap, bale, liter, piece) are not converted.
	Crop areas larger than 20 ha (2 records, up to 595 acres) were set to NA.
	Some plots have very small areas and large harvests, which gives extreme yields; kept as reported.
	The grades of NPK, Yara and Minjingu fertilizers and of 'booster' are not reported, so N_fertilizer, P_fertilizer and K_fertilizer are only computed for urea, DAP, CAN and no fertilizer.
	The amounts sold are reported for the household and crop, not for a plot. yield_marketable is only given if the household grew the crop on one plot. The old version divided the household total by the area of each plot, and used the price per sale unit (h14) as a price per kg.
	The date of the interview is not in the data. survey_year is 2022 because the metadata of the dataset give April 2022 as the time of data collection; the crop data are for October 2020 to September 2021.
	The amounts of organic matter are reported for the plot and not for the crop. OM_amount are NA for plots with more than one crop record, because the area they were applied to is not known; the old version of this script divided the plot total by the area of each crop.
	No published weight of a bucket or tin was found for crops other than maize.
"

notes <- "
	One record for each household, parcel, plot and crop (section G1), joined with the inputs (G2) by the same key, with the plot data (F) by household, parcel and plot, with the parcel data (E) by household and parcel, and with the sales (H) by household and crop.
	field_size is the area planted with the crop (ha). farmland_owned is the sum of the parcels that belong to the household.
	The coordinates are ward centroids that were added by the first contributor; their source was not recorded (geo_from_source = FALSE).
	seed_rate includes saved and purchased seed. crop_price is the price per sale unit divided by the weight of that unit.
	farmer_gender, age and education are those of the household head.
	Not processed: the community modules and the household socio-economic modules (sections C, E0, G3, I to U).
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
		carob_completion = 70,
		carob_LLM = "Claude Opus 5.6"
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

	# kg per unit; units without a documented weight are not used
	kg <- c(Kilogram = 1, Gram = 0.001, `Maxibag (90kg bag)` = 90, `Minibag (50 kg bag)` = 50, `Maxibag (90kg)` = 90, `Minibag (50kg)` = 50)
	ha <- c(Acre = 0.404686, Hectare = 1, `Meter square` = 0.0001)
	# a 20 litre tin of maize
	tin_maize <- 18.5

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
	d2 <- d2[which(r2$b2 == "Head"), ]
	d2 <- d2[!duplicated(d2$hhid), ]

	# Section_E.dta: parcel-level characteristics
	parcel_ha <- r3$e2a * ha[as.character(r3$e2b)]
	irr_src <- carobiner::replace_values(
		trimws(as.character(r3$e10)),
		c("Pond diversion", "River diversion", "Shallow well", "Deep well", "Surface irrigation", "Other"),
		c("pond", "river", "groundwater", "groundwater", "surface water", "unknown"),
		must_have = FALSE
	)
	d3 <- data.frame(
		hhid = as.character(r3$hhid),
		field_id = as.character(r3$parcelid),
		irrigated = ifelse(is.na(r3$e9), NA, grepl("Irrigation|combination", r3$e9)),
		irrigation_source = irr_src,
		soil_texture = carobiner::replace_values(tolower(trimws(as.character(r3$e12))), c("sand/loam", "other"), c("sandy loam", "unknown"), must_have = FALSE),
		soil_color = tolower(trimws(as.character(r3$e14))),
		slope_class = tolower(trimws(as.character(r3$e15)))
	)
	d3 <- d3[!duplicated(d3[, c("hhid", "field_id")]), ]
	own <- aggregate(ifelse(grepl("Yes", r3$e3), parcel_ha, 0), list(hhid = as.character(r3$hhid)), sum)
	names(own)[2] <- "farmland_owned"

	# Section_F.dta: plot-level organic matter
	om_fym <- r4$f9a * kg[as.character(r4$f9b)]
	om_oth <- r4$f12b * kg[as.character(r4$f12c)]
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
		field_size = r5$g1_6a * ha[as.character(r5$g1_6b)],
		harv_kg = r5$g1_7a * kg[as.character(r5$g1_7b)]
	)
	i <- which(r5$g1_7b == "Bucket/Tin" & d5$crop == "maize")
	d5$harv_kg[i] <- r5$g1_7a[i] * tin_maize
	d5$field_size[which(d5$field_size > 20)] <- NA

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
	crop2 <- tolower(trimws(as.character(r6$g2_4)))
	# saved seed and purchased seed
	saved <- r6$g2_5a * kg[as.character(r6$g2_5b)]
	i <- which(r6$g2_5b == "Bucket/Tin" & crop2 == "maize")
	saved[i] <- r6$g2_5a[i] * tin_maize
	saved[which(is.na(r6$g2_5a) | r6$g2_5a == 0)] <- 0
	bought <- r6$g2_7a * kg[as.character(r6$g2_7b)]
	i <- which(r6$g2_7b == "Bucket/Tin" & crop2 == "maize")
	bought[i] <- r6$g2_7a[i] * tin_maize
	seed_price <- r6$g2_7c / bought
	seed_price[which(bought == 0)] <- NA
	bought[which(is.na(r6$g2_7a) | r6$g2_7a == 0)] <- 0
	seed_kg <- saved + bought
	seed_kg[which(seed_kg == 0)] <- NA
	fert_kg <- r6$g2_13a * kg[as.character(r6$g2_13b)]
	fert_kg[which(ft_clean == "none")] <- 0
	fertilizer_price <- r6$g2_13c / fert_kg
	fertilizer_price[which(fert_kg == 0)] <- NA
	d6 <- data.frame(
		hhid = as.character(r6$hhid),
		field_id = as.character(r6$g2_2),
		plot_id = as.character(r6$g2_3),
		crop = crop2,
		seed_kg = seed_kg,
		seed_price = seed_price,
		fertilizer_type = ft_clean,
		fert_kg = fert_kg,
		fertilizer_price = fertilizer_price
	)
	d6 <- d6[!duplicated(paste(d6$hhid, d6$field_id, d6$plot_id, d6$crop)), ]

	# Section_H.dta: household x crop sales
	sale_unit <- kg[as.character(r7$h13b)]
	d7 <- data.frame(
		hhid = as.character(r7$hhid),
		crop = tolower(trimws(as.character(r7$h2))),
		sold_kg = r7$h13a * sale_unit,
		crop_price = r7$h14 / sale_unit,
		market_type = trimws(as.character(r7$h15))
	)
	i <- which(r7$h13b == "Bucket/Tin" & d7$crop == "maize")
	d7$sold_kg[i] <- r7$h13a[i] * tin_maize
	d7$crop_price[i] <- r7$h14[i] / tin_maize
	d7 <- d7[!is.na(d7$sold_kg) | !is.na(d7$market_type), ]
	d7 <- d7[!duplicated(paste(d7$hhid, d7$crop)), ]

	# Merge plot x crop tables, then parcel, then household
	d <- merge(d5, d6, by = c("hhid", "field_id", "plot_id", "crop"), all.x = TRUE)
	d <- merge(d, d4, by = c("hhid", "field_id", "plot_id"), all.x = TRUE)
	d <- merge(d, d3, by = c("hhid", "field_id"), all.x = TRUE)
	d <- merge(d, d7, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, own, by = "hhid", all.x = TRUE)
	# the household sales can only be used if there is one plot with the crop
	k <- paste(d$hhid, d$crop)
	d$sold_kg[k %in% k[duplicated(k)]] <- NA

	# organic matter are reported for the plot; the rate per ha is not known if the plot has more than one crop record
	k <- paste(d$hhid, d$field_id, d$plot_id)
	shared <- k %in% k[duplicated(k)]
	d$OM_kg[shared] <- NA
	# per ha, with the area planted with the crop
	d$yield <- d$harv_kg / d$field_size
	d$seed_rate <- d$seed_kg / d$field_size
	d$fertilizer_amount <- d$fert_kg / d$field_size
	d$OM_amount <- d$OM_kg / d$field_size
	d$yield_marketable <- d$sold_kg / d$field_size
	Ncontent <- c(urea = 0.46, DAP = 0.18, CAN = 0.26, none = 0)
	Pcontent <- c(urea = 0, DAP = 0.201, CAN = 0, none = 0)
	d$N_fertilizer <- d$fertilizer_amount * Ncontent[d$fertilizer_type]
	d$P_fertilizer <- d$fertilizer_amount * Pcontent[d$fertilizer_type]
	d$K_fertilizer <- ifelse(is.na(d$N_fertilizer), NA, 0)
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
	d$geo_source <- "ward centroid added by the first contributor; source not recorded"
	d$yield_isfresh <- TRUE
	d$planting_date <- "2020"

	d$plot_id <- paste(d$field_id, d$plot_id, sep = "-")
	d$field_id <- NULL
	d$trial_id <- "1"

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
