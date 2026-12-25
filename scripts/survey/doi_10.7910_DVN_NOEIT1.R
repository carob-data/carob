# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Mali Africa Research in Sustainable Intensification for the Next Generation (Africa RISING) Follow-up Survey

Mali Africa RISING follow-up evaluation survey was implemented in 2022. The survey data were collected from the same households that were interviewed as part of the Mali baseline evaluation survey. Please refer to 'A user guide to Mali Africa Research in Sustainable Intensification for the Next Generation (Africa RISING) Baseline Evaluation Survey' data paper for details about survey coverage and design. The Mali follow-up survey was implemented using structured questionnaires that were highly comparable with the questionnaires used in the Mali baseline evaluation survey.
"

issues <- "
	38 plots labeled 'Metres Carres' with values 0.25-70 have harvests indicating mislabeled ha or ares; field_size and per-ha rates set NA.
	Cotton row (hhid 21620344, plot 3) reports 1500 x 100 kg sacks on 1 ha (150,000 kg/ha), likely kg mislabeled as sacks; yield set NA.
	Non-metric harvest, seed, manure, and fertilizer units (e.g. Cart, Heap, Cup, Unit or Piece) lack conversion factors and are left NA. Manure is mostly reported in carts (999 of 2352 plots), so OM_amount is NA for these.
	The type of fertilizer (f10a) and of other organic inputs (f12) are stored as codes that are not explained in the data or in the questionnaire; fertilizer_type is not given and N, P and K could not be computed.
	The amounts of fertilizer and organic matter are reported for the plot and not for the crop. fertilizer_amount and OM_amount are NA for plots with more than one crop record, because the area they were applied to is not known; the old version of this script divided the plot total by the area of each crop.
"

notes <- "
	Only household head demographics, agricultural land, crop inputs, crop production, input costs, and crop sales modules are processed.
	Commune coordinates were added by the first contributor because the GPS fields are redacted in the source data; their source was not recorded (geo_from_source = FALSE).
	survey_year (2022) is from the metadata of the dataset (collected in January 2022); planting_date is set to 2021, the season before the survey, and was not checked.
	crop_amount_sold is the amount sold by the household; it is only given if the household grew the crop on one plot. yield_marketable is the amount sold divided by the total area of the crop of the household.
	Soil texture 'Clay AND rocky soil' is mapped to 'clay' (terminag has no rocky-clay class).
	Not processed: Community/, Market/, and Household/ anthropometry, labor, livestock, credit, assets, food security, and consumption modules.
"

	uri <- "doi:10.7910/DVN/NOEIT1"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IFPRI",
		publication = NA,
		project = "Africa RISING",
		carob_date = "2026-04-09",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 70
	)

	f1 <- ff[basename(ff) == "Section_B1_HouseholdMembers.dta"]
	f2 <- ff[basename(ff) == "Section_E_AgriculturalLand.dta"]
	f3 <- ff[basename(ff) == "Section_F_CropInputs.dta"]
	f4 <- ff[basename(ff) == "Section_G1_CropProduction.dta"]
	f5 <- ff[basename(ff) == "Section_G2_CropInputs_Costs.dta"]
	f6 <- ff[basename(ff) == "Section_H_CropSales_Quantities.dta"]

	r1 <- carobiner::read.dta(f1)
	r2 <- carobiner::read.dta(f2)
	r3 <- carobiner::read.dta(f3)
	r4 <- carobiner::read.dta(f4)
	r5 <- carobiner::read.dta(f5)
	r6 <- carobiner::read.dta(f6)

	# Convert exact metric mass units only; leave unconvertible local units NA
	to_kg <- function(qty, unit) {
		qty <- as.numeric(qty)
		qty[qty %in% c(-99, -96) | qty < 0] <- NA_real_
		u <- as.character(unit)
		ifelse(grepl("200 Kilo", u), qty * 200,
		ifelse(grepl("100 Kilo", u), qty * 100,
		ifelse(grepl("75 Kilo", u), qty * 75,
		ifelse(grepl("50 Kilo", u), qty * 50,
		ifelse(grepl("25 Kilo", u), qty * 25,
		ifelse(grepl("Gram", u), qty / 1000,
		ifelse(grepl("^Kilo$", trimws(u)), qty, NA_real_)))))))
	}

	# Standardize crop names to terminag vocabulary
	clean_crop <- function(x) {
		x <- tolower(trimws(as.character(x)))
		carobiner::replace_values(x,
			c("bambara nut", "baobab", "corn", "cow pea", "manioc",
			  "natural trees", "other perennial", "other plants", "other uses",
			  "other cereals", "other vegetables", "other pulses and nuts", "other roots, tubers",
			  "pepper (hot)", "green or red pepper", "sweet potato", "sumbala",
			  "planted trees", "fallow", "pasture/grazing", "planted fodder",
			  "hibiscus", "squash/zucchini", "beets", "sugar cane", "chick pea", "pigeon pea",
			  "european eggplant", "coco", "palm-oil"),
			c("bambara groundnut", "unknown", "maize", "cowpea", "cassava",
			  "unknown", "unknown", "unknown", "unknown",
			  "cereal", "vegetable", "pulse", "root",
			  "chili pepper", "bell pepper", "sweetpotato", "unknown",
			  "timber", "none", "pasture", "forage crop",
			  "roselle", "squash", "beetroot", "sugarcane", "chickpea", "pigeon pea",
			  "eggplant", "coconut", "oil palm"),
			must_have = FALSE
		)
	}

	# Household size and household head demographics (1 row per household)
	hh_sz <- aggregate(b4 ~ a4, data = r1, FUN = length)
	names(hh_sz) <- c("hhid", "hh_size")
	hh_sz$hhid <- as.character(hh_sz$hhid)

	r1_head <- r1[grepl("Head of the household", as.character(r1$b2)), ]
	r1_head <- r1_head[!duplicated(r1_head$a4), ]
	d1 <- data.frame(
		hhid = as.character(r1_head$a4),
		sex = tolower(trimws(as.character(r1_head$b3))),
		is_head = TRUE,
		age = as.numeric(r1_head$b4),
		civil_status = tolower(trimws(as.character(r1_head$b6))),
		education = tolower(trimws(as.character(r1_head$b7)))
	)
	d1 <- merge(hh_sz, d1, by = "hhid", all.x = TRUE)

	# Parcel characteristics (Section E)
	e3a <- as.numeric(r2$e3a)
	e3b <- as.character(r2$e3b)
	# Treat Metres Carres < 100 as ambiguous unit-entry errors (likely ha/ares)
	parcel_ha <- ifelse(grepl("Hectare", e3b), e3a,
	             ifelse(grepl("Metres", e3b) & !is.na(e3a) & e3a >= 100, e3a / 10000, NA_real_))
	wsrc <- as.character(r2$e9)
	irrig <- ifelse(is.na(wsrc), NA, !grepl("^Rain$", wsrc))
	isrc <- carobiner::replace_values(tolower(trimws(as.character(r2$e10))),
		c("deep well", "shallow well", "ground water", "river diversion", "pond diversion", "water harvesting", "other"),
		c("groundwater", "groundwater", "groundwater", "river", "pond", "harvested rainwater", "unknown"),
		must_have = FALSE
	)
	isrc[is.na(isrc) & !is.na(irrig) & !irrig] <- "none"

	stex <- carobiner::replace_values(tolower(trimws(as.character(r2$e12))),
		c("sand/loam", "clay and rocky soil", "rocky soil", "other", "sand and clay"),
		c("sandy loam", "clay", "coarse", "unknown", "sandy clay"),
		must_have = FALSE
	)
	lform <- gsub("gentile slope", "gentle slope", tolower(trimws(as.character(r2$e15))))

	d2 <- data.frame(
		hhid = as.character(r2$a4),
		field_id = trimws(as.character(r2$parcel_id)),
		parcel_ha = parcel_ha,
		irrigated = irrig,
		irrigation_source = isrc,
		soil_texture = stex,
		soil_color = tolower(trimws(as.character(r2$e14))),
		land_form = lform
	)
	d2$field_id[d2$field_id == ""] <- NA_character_
	fl_tot <- aggregate(parcel_ha ~ hhid, data = d2, FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE), na.action = na.pass)
	names(fl_tot)[2] <- "farmland"
	d2 <- d2[!is.na(d2$field_id) & !duplicated(d2[, c("hhid", "field_id")]), c("hhid", "field_id", "irrigated", "irrigation_source", "soil_texture", "soil_color", "land_form")]

	# Plot-level inputs (Section F)
	om1 <- to_kg(r3$f7a, r3$f7b)
	om2 <- to_kg(r3$f13a, r3$f13b)
	om_kg <- ifelse(is.na(om1) & is.na(om2), NA_real_, rowSums(cbind(om1, om2), na.rm = TRUE))
	fert_kg <- to_kg(r3$f11a, r3$f11b)
	fert_val <- as.numeric(r3$f11c)
	fert_val[fert_val %in% c(-99, -96) | fert_val < 0] <- NA_real_

	# manure and other organic inputs; NA if neither amount was reported
	manure <- !is.na(r3$f7a) & r3$f7a > 0
	other_om <- !is.na(r3$f13a) & r3$f13a > 0
	manure[is.na(r3$f7a) & is.na(r3$f13a)] <- NA
	other_om[is.na(r3$f7a) & is.na(r3$f13a)] <- NA
	d3 <- data.frame(
		hhid = as.character(r3$a4),
		field_id = trimws(as.character(r3$parcel_id)),
		plot_id = trimws(as.character(r3$plot_id)),
		OM_used = manure | other_om,
		# the type of the other organic inputs (f12) is coded, and the codes are not documented
		OM_type = ifelse(manure & other_om, "farmyard manure;unknown", ifelse(manure, "farmyard manure", ifelse(other_om, "unknown", "none"))),
		OM_kg = om_kg,
		fertilizer_used = !is.na(r3$f11a) & r3$f11a > 0,
		fert_kg = fert_kg,
		fertilizer_price = ifelse(!is.na(fert_val) & !is.na(fert_kg) & fert_kg > 0, fert_val / fert_kg, NA_real_)
	)
	d3$field_id[d3$field_id == ""] <- NA_character_
	d3$plot_id[d3$plot_id == ""] <- NA_character_
	d3 <- d3[!is.na(d3$field_id) & !is.na(d3$plot_id), ]
	d3 <- d3[!duplicated(d3[, c("hhid", "field_id", "plot_id")]), ]

	# Plot-level crop production (Section G1)
	g4a <- as.numeric(r4$g1_4a)
	g4b <- as.character(r4$g1_4b)
	# Metres Carres rows all have values 0.25-70 with harvests of 100-3000 kg (mislabeled ha/ares) -> NA
	fsize <- ifelse(grepl("Hectare", g4b) & !is.na(g4a) & g4a > 0, g4a, NA_real_)
	pmeth <- ifelse(grepl("Broadcasting", as.character(r4$g1_3c)), "broadcasting",
	         ifelse(grepl("Row planting", as.character(r4$g1_3c)), "line sowing",
	         ifelse(!is.na(r4$g1_3c), "unknown", NA_character_)))

	d4 <- data.frame(
		adm1 = as.character(r4$a1),
		location = as.character(r4$a2),
		village_id = as.character(r4$a3),
		hhid = as.character(r4$a4),
		field_id = trimws(as.character(r4$parcel_id)),
		plot_id = trimws(as.character(r4$plot_id)),
		crop = clean_crop(r4$g1_3),
		variety_type = ifelse(grepl("Yes", as.character(r4$g1_3a)), "improved",
		               ifelse(grepl("No", as.character(r4$g1_3a)), "local",
		               ifelse(grepl("Don't know", as.character(r4$g1_3a)), "unknown", NA_character_))),
		planting_method = pmeth,
		field_size = fsize,
		harv_kg = to_kg(r4$g1_6a, r4$g1_6b)
	)
	d4$field_id[d4$field_id == ""] <- NA_character_
	d4$plot_id[d4$plot_id == ""] <- NA_character_
	d4 <- d4[!is.na(d4$crop), ]

	# Plot-level seed quantity and value (Section G2)
	s_val <- as.numeric(r5$g2_x3)
	s_val[s_val %in% c(-99, -96) | s_val < 0] <- NA_real_
	s_kg <- to_kg(r5$g2_x1, r5$g2_x2)
	d5 <- data.frame(
		hhid = as.character(r5$a4),
		field_id = trimws(as.character(r5$parcel_id)),
		plot_id = trimws(as.character(r5$plot_id)),
		crop = clean_crop(r5$g2_1),
		seed_kg = s_kg,
		seed_price = ifelse(!is.na(s_val) & !is.na(s_kg) & s_kg > 0, s_val / s_kg, NA_real_)
	)
	d5 <- d5[!is.na(d5$crop), ]
	d5 <- d5[!duplicated(d5[, c("hhid", "field_id", "plot_id", "crop")]), ]

	# Household-level crop sales and unit price (Section H)
	h14a <- as.numeric(r6$h14a)
	h14a[h14a %in% c(-99, -96) | h14a <= 0] <- NA_real_
	h14b <- as.character(r6$h14b)
	cprice <- ifelse(grepl("200 Kilo", h14b), h14a / 200,
	          ifelse(grepl("100 Kilo", h14b), h14a / 100,
	          ifelse(grepl("75 Kilo", h14b), h14a / 75,
	          ifelse(grepl("50 Kilo", h14b), h14a / 50,
	          ifelse(grepl("25 Kilo", h14b), h14a / 25,
	          ifelse(grepl("^Kilo$", trimws(h14b)), h14a, NA_real_))))))

	d6 <- data.frame(
		hhid = as.character(r6$a4),
		crop = clean_crop(r6$crop_id),
		crop_amount_sold = to_kg(r6$h13a, r6$h13b),
		crop_price = cprice
	)
	d6 <- d6[!is.na(d6$crop), ]
	d6 <- d6[!duplicated(d6[, c("hhid", "crop")]), ]

	# Assemble plot-crop table
	d <- merge(d4, d5, by = c("hhid", "field_id", "plot_id", "crop"), all.x = TRUE)
	d <- merge(d, d3, by = c("hhid", "field_id", "plot_id"), all.x = TRUE)
	d <- merge(d, d2, by = c("hhid", "field_id"), all.x = TRUE)
	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, fl_tot, by = "hhid", all.x = TRUE)
	d <- merge(d, d6, by = c("hhid", "crop"), all.x = TRUE)

	# Commune coordinates (geo_from_source = FALSE)
	geo <- data.frame(
		location = c("Danou", "Faradiele", "Faragouaran", "Keleya", "Kouroulamni", "Sido", "Syentoula", "Fakolo", "Gouadji-kao", "Konina", "Konseguela", "M'Pessoba", "Sincina", "Songua", "Zanfigue", "Gouanan", "Wasselou- Balle", "N'golonianasso"),
		longitude = c(-8.0189, -7.6331, -7.77698, -7.7917, -7.7313, -7.6027, -8.04124, -5.56547, -5.158839, -6.1592, -5.88073, -5.71746, -5.3960, -4.658, -5.0177, -8.10804, -8.13156, -5.6824),
		latitude = c(11.4579, 11.34874, 11.3118, 11.82923, 11.3871, 11.6677, 11.6481, 12.6101, 12.5328, 12.51682, 12.4066, 12.6666, 12.3550, 12.217, 12.523, 10.9341, 11.2266, 12.42302)
	)
	d <- merge(d, geo, by = "location", all.x = TRUE)

	# Compute per-ha rates
	# fertilizer and organic matter are reported for the plot; the rate per ha is not known if the plot has more than one crop record
	k <- paste(d$hhid, d$field_id, d$plot_id)
	shared <- k %in% k[duplicated(k)]
	d$fert_kg[shared] <- NA
	d$OM_kg[shared] <- NA
	ok_a <- !is.na(d$field_size) & d$field_size > 0
	d$yield <- ifelse(ok_a & !is.na(d$harv_kg), d$harv_kg / d$field_size, NA_real_)
	# Cotton record (hhid 21620344, plot 3) has 1500 x 100 kg sacks on 1 ha (likely 1500 kg mislabeled as sacks)
	d$yield[d$crop == "cotton" & !is.na(d$yield) & d$yield > 20000] <- NA_real_
	d$seed_rate <- ifelse(ok_a & !is.na(d$seed_kg), d$seed_kg / d$field_size, NA_real_)
	d$fertilizer_amount <- ifelse(ok_a & !is.na(d$fert_kg), d$fert_kg / d$field_size, NA_real_)
	d$OM_amount <- ifelse(ok_a & !is.na(d$OM_kg), d$OM_kg / d$field_size, NA_real_)
	crop_ha <- aggregate(field_size ~ hhid + crop, data = d, FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE), na.action = na.pass)
	names(crop_ha)[3] <- "crop_ha"
	d <- merge(d, crop_ha, by = c("hhid", "crop"), all.x = TRUE)
	d$yield_marketable <- ifelse(!is.na(d$crop_amount_sold) & !is.na(d$crop_ha) & d$crop_ha > 0,
		d$crop_amount_sold / d$crop_ha, NA_real_)
	d$harv_kg <- d$seed_kg <- d$fert_kg <- d$OM_kg <- d$crop_ha <- NULL
	# the amount sold is for the household and crop; only given if there is one plot with the crop
	k <- paste(d$hhid, d$crop)
	d$crop_amount_sold[k %in% k[duplicated(k)]] <- NA

	d$country <- "Mali"
	d$currency <- "XOF"
	d$survey_year <- 2022L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$geo_source <- "commune coordinates added by the first contributor; source not recorded"
	d$plot_id <- paste(d$field_id, d$plot_id, sep = "-")
	d$field_id <- NULL
	d$trial_id <- "1"
	d$planting_date <- "2021"
	d$village_id <- NULL

	d$yield_part <- "none"
	d$yield_part[d$crop %in% c("maize", "sorghum", "millet", "rice", "fonio", "wheat", "cereal")] <- "grain"
	d$yield_part[d$crop %in% c("groundnut", "cowpea", "bambara groundnut", "soybean", "pigeon pea", "chickpea", "cotton", "shea nut", "coconut", "oil palm", "pulse")] <- "seed"
	d$yield_part[d$crop == "green bean"] <- "pod"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato", "carrot", "beetroot", "root")] <- "roots"
	d$yield_part[d$crop %in% c("potato", "yam")] <- "tubers"
	d$yield_part[d$crop %in% c("onion", "shallot", "garlic")] <- "bulbs"
	d$yield_part[d$crop %in% c("cabbage", "amaranth", "sorrel", "roselle", "tobacco", "tea")] <- "leaves"
	d$yield_part[d$crop %in% c("tomato", "okra", "chili pepper", "bell pepper", "eggplant", "african eggplant", "squash", "mango", "banana", "orange", "papaya", "avocado")] <- "fruit"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_part[d$crop %in% c("pasture", "forage crop")] <- "aboveground biomass"
	d$yield_part[d$crop == "timber"] <- "wood"
	d$yield_isfresh <- TRUE

	d <- unique(d)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
