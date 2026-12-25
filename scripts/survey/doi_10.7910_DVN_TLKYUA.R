# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Ghana Africa Research in Sustainable Intensification for the Next Generation (Africa RISING) Follow-up Survey

Ghana Africa RISING follow-up evaluation survey was implemented in 2020. The survey data were collected from the same households that were interviewed as part of the Ghana baseline evaluation survey. Please refer to 'A User Guide to Ghana Africa Research in Sustainable Intensification for the Next Generation (Africa RISING) Baseline Evaluation Survey Data' data paper for details about survey coverage and design. The Ghana follow-up survey was implemented using structured questionnaires that were highly comparable with the questionnaires used in the Ghana baseline evaluation survey.
"

issues <- "
	Some crop records have small reported areas paired with large harvests, producing high per-ha yields (e.g. red pepper, garden eggs, pigeon pea).
	Local volume/count units (bowl, piece, basket, bucket, headload, bunch, cup, heap) lack kg conversion weights in the dataset and are left NA for kg-based rates and prices.
	The community file (Section CH2.dta) has a variable for the weight of local units (ch4d), but it is empty in the published data, so local units could not be converted.
"

notes <- "
	GPS coordinates were redacted ('PII Removed') in source files; community and district coordinates were added by the first contributor and their source was not recorded (geo_from_source = FALSE).
	survey_year (2020) is from the metadata of the dataset (collected in November and December 2020); planting_date is set to 2020 and was not checked.
	Seed and sales are reported for the household and crop. seed_rate and yield_marketable use the total area of the crop of the household; crop_amount_sold is only given if the household grew the crop on one plot.
	Harvest, seed, fertilizer, manure, and sales quantities use unit codes from Community/Data/Section CH2.dta (1=1 kg, 2=0.001 kg, 7=120 kg maxibag, 8=100 kg maxibag, 9=50 kg minibag); non-weight units are left NA.
	Non-crop land uses (fallow, natural/planted trees, other uses) in Section G1 are excluded.
	Not processed: Community/ files (except Section CH2 unit code definitions), Household Section C-D (education/anthropometry), Section G3 (labor days), and Section I-R2 (livestock, assets, income, consumption, shocks).
"

	uri <- "doi:10.7910/DVN/TLKYUA"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IFPRI",
		publication = NA,
		project = "Africa RISING",
		carob_date = "2026-04-14",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 70
	)

	f1 <- grep("Household/Data/Section B\\.dta$", ff, value = TRUE)
	f2 <- grep("Household/Data/Section E\\.dta$", ff, value = TRUE)
	f3 <- grep("Household/Data/Section F\\.dta$", ff, value = TRUE)
	f4 <- grep("Household/Data/Section G1\\.dta$", ff, value = TRUE)
	f5 <- grep("Household/Data/Section G2\\.dta$", ff, value = TRUE)
	f6 <- grep("Household/Data/Section H\\.dta$", ff, value = TRUE)

	r1 <- carobiner::read.dta(f1)
	r2 <- carobiner::read.dta(f2)
	r3 <- carobiner::read.dta(f3)
	r4 <- carobiner::read.dta(f4)
	r5 <- carobiner::read.dta(f5)
	r6 <- carobiner::read.dta(f6)

	# Standard weight unit codes (kg per unit) from Community/Data/Section CH2.dta
	unit_kg <- c("1" = 1, "2" = 0.001, "7" = 120, "8" = 100, "9" = 50)
	to_kg <- function(qty, code) {
		q <- as.numeric(qty)
		q[!is.na(q) & q < 0] <- NA_real_
		u <- trimws(as.character(code))
		w <- unname(unit_kg[u])
		ifelse(!is.na(q) & !is.na(w), q * w, NA_real_)
	}
	to_ha <- function(val, unit) {
		v <- as.numeric(val)
		v[!is.na(v) & v <= 0] <- NA_real_
		u <- as.character(unit)
		ifelse(grepl("Acre", u), v * 0.404686,
		ifelse(grepl("Hectare", u), v,
		ifelse(grepl("Square meters|Meter squared", u), v / 10000, NA_real_)))
	}
	clean_crop <- function(x) {
		x <- trimws(tolower(as.character(x)))
		x <- carobiner::replace_values(x,
			c("bambara nuts", "bean", "garden eggs", "ayoyo", "bitter leaves",
			  "green pepper", "red pepper", "other cereals", "other vegetable",
			  "pasture/grazing", "pigeonpea", "sweet potato", "tomatoes",
			  "other crops", "other perennia"),
			c("bambara groundnut", "common bean", "african eggplant", "jute mallow", "bitter leaf",
			  "pepper", "pepper", "cereal", "vegetable",
			  "pasture", "pigeon pea", "sweetpotato", "tomato",
			  "unknown", "unknown"),
			must_have = FALSE
		)
		x[x %in% c("", "fallow", "natural trees", "planted trees", "other uses")] <- NA_character_
		x
	}

	# Household head demographics and household size (Section B)
	hh_n <- aggregate(memid ~ hhid, data = r1, FUN = length)
	names(hh_n) <- c("hhid", "hh_size")
	hh_n$hhid <- as.character(hh_n$hhid)

	r1_head <- r1[!is.na(r1$b2_recoded) & trimws(as.character(r1$b2_recoded)) == "Head", ]
	r1_head <- r1_head[!duplicated(r1_head$hhid), ]
	d1 <- data.frame(
		hhid = as.character(r1_head$hhid),
		adm1 = trimws(as.character(r1_head$a1)),
		adm2 = trimws(as.character(r1_head$a2)),
		location = trimws(as.character(r1_head$a3)),
		sex = tolower(trimws(as.character(r1_head$b3))),
		is_head = TRUE,
		age = as.numeric(r1_head$b4a),
		civil_status = tolower(trimws(as.character(r1_head$b6))),
		education = tolower(trimws(as.character(r1_head$b7)))
	)
	d1$age[!is.na(d1$age) & d1$age < 12] <- NA_real_
	d1 <- merge(d1, hh_n, by = "hhid", all.x = TRUE)

	# Parcel-level characteristics (Section E)
	p_area <- to_ha(r2$e3a, r2$e3b)
	p_owned <- ifelse(grepl("Yes", as.character(r2$e4)), p_area, 0)
	fl_tot <- aggregate(cbind(farmland = p_area, farmland_owned = p_owned) ~ hhid,
		data = data.frame(hhid = as.character(r2$hhid), p_area = p_area, p_owned = p_owned),
		FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE),
		na.action = na.pass
	)
	names(fl_tot)[2:3] <- c("farmland", "farmland_owned")

	e9 <- as.character(r2$e9)
	e10 <- as.character(r2$e10)
	e11 <- as.character(r2$e11)

	irrig_src <- carobiner::replace_values(e10,
		c("Ground water", "Deep well", "Shallow well", "River diversion", "Pond diversion",
		  "Water harvesting", "Water cans", "Drip irrigation", "Other"),
		c("groundwater", "groundwater", "groundwater", "river", "pond",
		  "harvested rainwater", NA_character_, NA_character_, "unknown"),
		must_have = FALSE
	)
	irrig_src[is.na(irrig_src) & grepl("Groundwater", e9)] <- "groundwater"
	irrig_src[is.na(irrig_src) & grepl("Surface", e9)] <- "surface water"

	irrig_mth <- ifelse(e10 == "Drip irrigation", "drip",
		ifelse(e10 == "Water cans", "manual",
		ifelse(grepl("Surface", e9), "surface",
		ifelse(grepl("Rain", e9) & !grepl("combination", e9), "none",
		ifelse(grepl("irrigation|combination", e9), "unknown", NA_character_)))))

	irrig_lift <- carobiner::replace_values(e11,
		c("Electric pump", "Diesel/fuel pump", "Gravity", "Threaded pumps", "Other"),
		c("electric pump", "diesel pump", "gravity", "treadle pump", "unknown"),
		must_have = FALSE
	)

	d2 <- data.frame(
		hhid = as.character(r2$hhid),
		field_id = as.character(r2$PID),
		irrigated = grepl("irrigation", e9),
		irrigation_source = irrig_src,
		irrigation_method = irrig_mth,
		irrigation_lifting = irrig_lift,
		soil_texture = carobiner::replace_values(tolower(trimws(as.character(r2$e12))),
			c("sand/loam", "other"), c("sandy loam", "unknown"), must_have = FALSE),
		soil_color = tolower(trimws(as.character(r2$e14))),
		land_form = tolower(gsub("Gentile", "Gentle", trimws(as.character(r2$e15))))
	)
	d2 <- d2[!duplicated(d2[, c("hhid", "field_id")]), ]

	# Plot-level management, fertilizer, manure, tillage, and residue (Section F)
	f6a <- as.character(r3$f6a)
	lp_method <- carobiner::replace_values(f6a,
		c("Hand hoe", "Animal, mouldboard plough", "Animal, disc plough",
		  "Tractor, mouldboard plough", "Tractor, disc plough", "Ridge tillage",
		  "Tied Ridge tillage", "Planting pits", "Zero/minimum tillage",
		  "Strip/zonal tillage", "Ripping", "Mixed method", "Other"),
		c("hoeing", "ploughing", "ploughing",
		  "ploughing", "ploughing", "ridge tillage",
		  "tied ridges", "basins", "minimum tillage",
		  "strip tillage", "ripping", "unknown", "unknown"),
		must_have = FALSE
	)
	lp_impl <- carobiner::replace_values(f6a,
		c("Hand hoe", "Animal, mouldboard plough", "Animal, disc plough",
		  "Tractor, mouldboard plough", "Tractor, disc plough", "Ripping"),
		c("hoe", "mouldboard plough", "disc plough",
		  "mouldboard plough", "disc plough", "ripper"),
		must_have = FALSE
	)
	lp_impl[!lp_impl %in% c("hoe", "mouldboard plough", "disc plough", "ripper")] <- NA_character_
	lp_trac <- ifelse(f6a == "Hand hoe", "manual",
		ifelse(grepl("^Animal", f6a), "animal",
		ifelse(grepl("^Tractor", f6a), "tractor", NA_character_)))

	clean_fert_code <- function(x, opt8 = NULL) {
		s <- as.character(x)
		out <- carobiner::replace_values(s,
			c("NONE", "Diammonium Phosphate (DAP)", "UREA", "NPK",
			  "Calcium Ammonium nitrate (CAN)", "Mono Ammonium Phosphate (MAP)",
			  "Triple Super phosphate (TSP)", "Single superphosphate (SSP)", "Other (Specify)"),
			c(NA_character_, "DAP", "urea", "NPK", "CAN", "MAP", "TSP", "SSP", "unknown"),
			must_have = FALSE
		)
		if (!is.null(opt8)) {
			o8 <- tolower(trimws(as.character(opt8)))
			out[!is.na(out) & out == "unknown" & grepl("yara|23/10", o8)] <- "NPK"
		}
		out
	}
	ft1 <- clean_fert_code(r3$f23a, r3$f23a_option8)
	ft2 <- clean_fert_code(r3$f24a)
	ft_all <- ifelse(!is.na(ft1) & !is.na(ft2) & ft1 != ft2, paste(ft1, ft2, sep = ";"),
		ifelse(!is.na(ft1), ft1, ft2))

	f_kg1 <- to_kg(r3$f23b, r3$f23c)
	f_kg2 <- to_kg(r3$f24b, r3$f24c)
	fert_kg <- ifelse(is.na(f_kg1) & is.na(f_kg2), NA_real_, rowSums(cbind(f_kg1, f_kg2), na.rm = TRUE))
	f_v1 <- as.numeric(r3$f23d); f_v1[!is.na(f_v1) & f_v1 < 0] <- NA_real_
	f_v2 <- as.numeric(r3$f24d); f_v2[!is.na(f_v2) & f_v2 < 0] <- NA_real_
	fert_val <- ifelse(is.na(f_v1) & is.na(f_v2), NA_real_, rowSums(cbind(f_v1, f_v2), na.rm = TRUE))

	om_type <- carobiner::replace_values(as.character(r3$f9c),
		c("Livestock", "Compost", "Don't know"),
		c("farmyard manure", "compost", "unknown"),
		must_have = FALSE
	)
	om_kg <- to_kg(r3$f9a, r3$f9b)

	res_mgmt <- carobiner::replace_values(as.character(r3$f11),
		c("Compost", "Ashes/ burn for pest management", "Firewood", "Livestock feed",
		  "Left on the plot-burned", "Left on the plot-not burned", "Other"),
		c("composted", "burned", "removed", "fed to livestock",
		  "burned", "retained", "unknown"),
		must_have = FALSE
	)

	d3 <- data.frame(
		hhid = as.character(r3$hhid),
		field_id = as.character(r3$parcid),
		plot_id = as.character(r3$plotid),
		plot_ha = to_ha(r3$f19a, r3$f19b),
		land_prep_method = lp_method,
		land_prep_implement = lp_impl,
		land_prep_traction = lp_trac,
		previous_crop_residue_management = res_mgmt,
		OM_used = as.character(r3$f9) == "Yes",
		OM_type = om_type,
		om_kg = om_kg,
		fertilizer_used = as.character(r3$f22) == "Yes",
		fertilizer_type = ft_all,
		fert_kg = fert_kg,
		fert_val = fert_val,
		inoculated = as.character(r3$f26) == "Yes",
		lime_used = as.character(r3$f27) == "Yes",
		biocide_used = as.character(r3$f28) == "Yes"
	)
	d3$fertilizer_amount <- ifelse(!is.na(d3$fert_kg) & !is.na(d3$plot_ha) & d3$plot_ha > 0, d3$fert_kg / d3$plot_ha, NA_real_)
	d3$fertilizer_price <- ifelse(!is.na(d3$fert_val) & !is.na(d3$fert_kg) & d3$fert_kg > 0, d3$fert_val / d3$fert_kg, NA_real_)
	d3$OM_amount <- ifelse(!is.na(d3$om_kg) & !is.na(d3$plot_ha) & d3$plot_ha > 0, d3$om_kg / d3$plot_ha, NA_real_)
	d3$plot_ha <- d3$fert_kg <- d3$fert_val <- d3$om_kg <- NULL
	d3 <- d3[!duplicated(d3[, c("hhid", "field_id", "plot_id")]), ]

	# Crop harvest by parcel x plot (Section G1, 2019 cropping season)
	h_mon <- match(toupper(trimws(as.character(r4$g1_7c))),
		c("JANUARY", "FEBRUARY", "MARCH", "APRIL", "MAY", "JUNE", "JULY", "AUGUST", "SEPTEMBER", "OCTOBER", "NOVEMBER", "DECEMBER"))
	d4 <- data.frame(
		hhid = as.character(r4$hhid),
		field_id = trimws(as.character(r4$g1_1)),
		plot_id = trimws(as.character(r4$g1_2)),
		crop = clean_crop(r4$cropid),
		variety_type = carobiner::replace_values(as.character(r4$g1_5), c("Yes", "No"), c("improved", "local"), must_have = FALSE),
		field_size = to_ha(r4$g1_6a, r4$g1_6b),
		harv_kg = to_kg(r4$g1_7a, r4$g1_7b),
		harvest_date = ifelse(!is.na(h_mon), sprintf("2019-%02d", h_mon), NA_character_)
	)
	d4$field_id[d4$field_id == ""] <- NA_character_
	d4$plot_id[d4$plot_id == ""] <- NA_character_
	d4 <- d4[!is.na(d4$crop), ]

	# Aggregate occasional duplicate (hhid, field_id, plot_id, crop) entries by summing area and harvest kg
	sum_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
	first_na <- function(x) { x <- x[!is.na(x)]; if (length(x) == 0) NA_character_ else x[1] }
	g1_keys <- paste(d4$hhid, d4$field_id, d4$plot_id, d4$crop, sep = "|")
	if (anyDuplicated(g1_keys)) {
		sp <- split(d4, g1_keys)
		d4 <- do.call(rbind, lapply(sp, function(x) {
			data.frame(
				hhid = x$hhid[1],
				field_id = x$field_id[1],
				plot_id = x$plot_id[1],
				crop = x$crop[1],
				variety_type = first_na(x$variety_type),
				field_size = sum_na(x$field_size),
				harv_kg = sum_na(x$harv_kg),
				harvest_date = first_na(x$harvest_date)
			)
		}))
		rownames(d4) <- NULL
	}
	d4$yield <- ifelse(!is.na(d4$harv_kg) & !is.na(d4$field_size) & d4$field_size > 0, d4$harv_kg / d4$field_size, NA_real_)
	d4$harv_kg <- NULL

	# Household total planted area per crop (for converting household-level seed and sales kg to per-ha)
	crop_ha <- aggregate(field_size ~ hhid + crop, data = d4, FUN = sum_na, na.action = na.pass)
	names(crop_ha)[3] <- "crop_ha"

	# Seed quantities and purchased seed value (Section G2, household x crop)
	s_val <- as.numeric(r5$g2_3c)
	s_val[!is.na(s_val) & s_val < 0] <- NA_real_
	d5 <- data.frame(
		hhid = as.character(r5$hhid),
		crop = clean_crop(r5$g2_1),
		seed_kg = to_kg(r5$g2_2a, r5$g2_2b),
		seed_pur_kg = to_kg(r5$g2_3a, r5$g2_3b),
		seed_val = s_val
	)
	d5 <- d5[!is.na(d5$crop), ]
	d5 <- d5[!duplicated(d5[, c("hhid", "crop")]), ]

	# Crop sales and unit price (Section H, household x crop)
	h_price <- as.numeric(r6$h16)
	h_price[!is.na(h_price) & h_price <= 0] <- NA_real_
	h_uwt <- unname(unit_kg[trimws(as.character(r6$h15b))])
	d6 <- data.frame(
		hhid = as.character(r6$hhid),
		crop = clean_crop(r6$g1_4),
		crop_amount_sold = to_kg(r6$h15a, r6$h15b),
		crop_price = ifelse(!is.na(h_price) & !is.na(h_uwt), h_price / h_uwt, NA_real_),
		market_type = tolower(trimws(as.character(r6$h17)))
	)
	d6 <- d6[!is.na(d6$crop), ]
	d6 <- d6[!duplicated(d6[, c("hhid", "crop")]), ]

	# Merge all tables onto plot x crop records
	d <- merge(d4, d3, by = c("hhid", "field_id", "plot_id"), all.x = TRUE)
	d <- merge(d, d2, by = c("hhid", "field_id"), all.x = TRUE)
	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, fl_tot, by = "hhid", all.x = TRUE)
	d <- merge(d, crop_ha, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d5, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d6, by = c("hhid", "crop"), all.x = TRUE)

	ok_ch <- !is.na(d$crop_ha) & d$crop_ha > 0
	d$seed_rate <- ifelse(!is.na(d$seed_kg) & ok_ch, d$seed_kg / d$crop_ha, NA_real_)
	d$seed_price <- ifelse(!is.na(d$seed_val) & !is.na(d$seed_pur_kg) & d$seed_pur_kg > 0, d$seed_val / d$seed_pur_kg, NA_real_)
	d$yield_marketable <- ifelse(!is.na(d$crop_amount_sold) & ok_ch, d$crop_amount_sold / d$crop_ha, NA_real_)
	d$crop_ha <- d$seed_kg <- d$seed_pur_kg <- d$seed_val <- NULL
	# the amount sold is for the household and crop; only given if there is one plot with the crop
	k <- paste(d$hhid, d$crop)
	d$crop_amount_sold[k %in% k[duplicated(k)]] <- NA

	# Community and district coordinates in Northern, Upper East, and Upper West Ghana (geo_from_source = FALSE)
	geo <- data.frame(
		location = c(
			"Disiga", "Duko", "Gushie", "Jana", "Kadia", "Kukobila", "Nabogu", "Pigu", "Tibali", "Tindan",
			"Cheyohi No. 2", "Gbanjon", "Tingoli", "Arigu", "Kukua", "Nasia", "Gia", "Nyangua", "Shia",
			"Fian", "Goli", "Goriyiri", "Issa", "Naro", "Papu", "Sa Gie", "Tabiase", "Wogu",
			"Goripi", "Nyagli", "Pase", "Tanina"
		),
		longitude = c(
			-0.8060, -0.9486, -0.8602, -0.8063, -0.8568, -0.8062, -0.8232, -0.8269, -0.8761, -0.9032,
			-0.9840, -1.1020, -1.0460, -0.8740, -0.8182, -0.8035, -1.1160, -1.1067, -0.7760,
			-2.4670, -2.6335, -2.6190, -2.3343, -2.4629, -2.5790, -2.3540, -2.3418, -2.3867,
			-2.2711, -2.4004, -2.7117, -2.4820
		),
		latitude = c(
			10.1243, 9.5600, 9.8080, 9.4780, 9.9060, 10.1240, 9.7477, 9.9760, 9.6634, 9.6692,
			9.4426, 9.4517, 9.3344, 10.5768, 10.3040, 10.1600, 10.8800, 10.8800, 10.6760,
			10.3881, 10.2951, 10.3258, 10.3890, 10.3264, 10.2354, 10.2590, 10.3860, 10.4250,
			9.9737, 10.1305, 10.0375, 9.8064
		)
	)
	d <- merge(d, geo, by = "location", all.x = TRUE)

	geo1 <- data.frame(
		adm2 = c("West Maprusi", "Kassena Nankana East", "Tolon/Kumbungu", "Nadowli", "Wa West", "Wa East", "Bongo", "Talensi-Nabdam", "Salvelugu"),
		lon = c(-0.8895, -1.1251, -1.0665, -2.6648, -2.6629, -2.0900, -0.8077, -0.7761, -0.8240),
		lat = c(10.4251, 10.6659, 9.4320, 10.3672, 9.9834, 10.1662, 10.9090, 10.6135, 9.6163)
	)
	d <- merge(d, geo1, by = "adm2", all.x = TRUE)
	d$longitude[is.na(d$longitude)] <- d$lon[is.na(d$longitude)]
	d$latitude[is.na(d$latitude)] <- d$lat[is.na(d$latitude)]
	d$lon <- d$lat <- NULL

	# Standardize admin names
	d$adm1 <- carobiner::replace_values(d$adm1,
		c("Northern Region", "Upper East region", "Upper West region"),
		c("Northern", "Upper East", "Upper West"),
		must_have = FALSE
	)
	d$adm2 <- carobiner::replace_values(d$adm2,
		c("Salvelugu", "West Maprusi"),
		c("Savelugu", "West Mamprusi"),
		must_have = FALSE
	)

	# Map yield_part by crop
	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "rice", "sorghum", "pearl millet", "finger millet", "cereal")] <- "grain"
	d$yield_part[d$crop %in% c("groundnut", "common bean", "soybean", "bambara groundnut", "cowpea", "pigeon pea", "shea nut")] <- "seed"
	d$yield_part[d$crop %in% c("yam", "tiger nut")] <- "tubers"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato")] <- "roots"
	d$yield_part[d$crop == "onion"] <- "bulbs"
	d$yield_part[d$crop %in% c("pepper", "okra", "tomato", "african eggplant", "watermelon", "mango", "oil palm")] <- "fruit"
	d$yield_part[d$crop %in% c("cabbage", "jute mallow", "bitter leaf", "tobacco", "vegetable")] <- "leaves"
	d$yield_part[d$crop == "pasture"] <- "aboveground biomass"
	d$yield_part[is.na(d$yield_part)] <- "none"

	d$country <- "Ghana"
	d$currency <- "GHS"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$survey_year <- 2020L
	d$geo_from_source <- FALSE
	d$geo_source <- "community and district coordinates added by the first contributor; source not recorded"
	d$yield_isfresh <- TRUE
	d$plot_id <- paste(d$field_id, d$plot_id, sep = "-")
	d$field_id <- NULL
	d$trial_id <- "1"
	d$planting_date <- "2020"

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
