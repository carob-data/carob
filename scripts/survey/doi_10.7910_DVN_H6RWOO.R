# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# residue_left: crop residue of this crop that was left on the field and not burned (kg/ha)
# soil_conservation: soil erosion control practices reported on the plot (e.g. stone terraces, grass strips)

## NEW VARIABLES
# erosion_control: measures to control soil erosion on the plot (text, separated by "; ")

## NEW VALUES
# season: belg, meher

carob_script <- function(path) {

"
Ethiopia Africa Research in Sustainable Intensification for the Next Generation (Africa RISING) Baseline Evaluation Survey

As part of the US government's Feed the Future initiative that aims to address global hunger and food security issues in sub-Saharan Africa, the US Agency for International Development is supporting multi-stakeholder agricultural research projects under Africa Research In Sustainable Intensification for the Next Generation (Africa RISING - AR) program. The overall aim of the program is to transform agricultural systems through sustainable intensification projects in Ghana, Ethiopia, Tanzania, Malawi, Mali, and (potentially) Zambia. In Ethiopia, the project, led by the International Livestock Research Institute (ILRI), will be supporting crop-livestock farming systems. Multiple participatory and adaptive agricultural interventions are currently taking place in eight kebeles (Goshe Bado, Gudo Beret, Salka, Ilu-Sanbitu, Jawe, Upper Gana, Emba Hasti and Tsibet) in four regions (Amhara, Oromia, Southern Nations Nationalities and Peoples (SNNP), and Tigray) in Ethiopia, led by researchers from the ILRI. Experts from ILRI have supported or introduced intercropping, new crop varieties, water conservation practices, and integrated tree cropping.  The International Food Policy Research Institute (IFPRI) leads the monitoring and evaluation (M&E) activities of the AR program. As part of the M&E activities in Ethiopia, IFPRI contracted BDS Center for Development Research to conduct baseline household and community surveys in Amhara, Oromia, SNNP, and Tigray regions. The main objective of this survey is to collect high-quality baseline household data to support the M&E activities of the AR Program in Ethiopia. More specifically, the survey aims to collect detailed information on the composition of the household, employment, health, agriculture, income and expenditures, credit, assets, subjective welfare and food security, shocks, and the anthropometric status of children and women.
"

issues <- "
	Harvest, seed, fertilizer and manure amounts are only converted to kg if the unit is quintal, kilogram or gram. Local units (madaberia, chinet, shekim, shembel, birchiko, akmada, piece) have no documented weight and are left NA.
	Areas: timad is 0.25 ha (the community file gives 0.25 ha, or 4 per ha, in all six communities that report it). Gemed (North Shewa) and medeb (South Tigray) are also 0.25 ha according to the community file (SectionCI2.dta); one community reports 25 for medeb, which was read as 0.25. 'Boy' (272 crop records in Hadiya) has one value only (32 per ha in Upper Gana) and 'other' (357 records in Bale) has none; areas in these units are NA.
	The old version of this script only converted areas for households in the eight communities of the community file, and used the reciprocal of every value above 1; a third of the areas were NA.
	Some plots have very small areas and large harvests, which gives extreme yields (up to 260 t/ha for wheat); kept as reported.
	The amounts of urea and DAP are not separated if both were used ('Urea and DAP'), so N_fertilizer and P_fertilizer are only computed for urea alone, DAP alone and no fertilizer.
	The date of the interview is not in the data. survey_year (2014) is from the metadata of the dataset (collected in June and July 2014); planting_date is set to 2013 for both seasons and was not checked.
	The coordinates of the community Upper Gana were wrong in SectionCA.dta and were replaced (geo_from_source = FALSE).
	The amounts of fertilizer and organic matter are reported for the plot and not for the crop. For plots with more than one crop record, fertilizer_amount and OM_amount are the plot total divided by the area of the plot, that is the average rate over the whole plot. The area of the plot is computed from the area of each crop and the percentage of the plot it covers; if that percentage is missing they are NA. The old version of this script divided the plot total by the area of each crop.
	The amount of crop residue left on the field was stored in residue_prevcrop by the old version of this script. That variable is for the residue of the previous crop; the amount is now in the new variable residue_left.
"

notes <- "
	One record for each household, season (belg or meher), parcel, plot and crop (section G1), joined with seed (G2), plot inputs (F), parcel data (E), varieties (G4) and sales (H).
	field_size is the area planted with the crop (ha). farmland and farmland_owned are sums of the parcels of the household.
	Sales and residues are reported for the household and crop; they were divided by the total area of the crop of the household.
	The coordinates are those of the community (SectionCA.dta).
	Not processed: 006_HH_visit.dta, 007_SectionB.dta-009_SectionD.dta, 014_SectionG3.dta, 017_SectionI.dta-040_Filter.dta, 042_SectionCB.dta-sectionCI1.dta (demographics, anthropometry, labor, livestock, consumption, assets, and community modules).
"

	uri <- "doi:10.7910/DVN/H6RWOO"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=5,
		data_organization = "IFPRI",
		publication = NA,
		project = "Africa RISING",
		carob_date = "2026-02-23",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 70
	)

	f1 <- ff[basename(ff) == "005_Interview.dta"]
	f2 <- ff[basename(ff) == "010_SectionE.dta"]
	f3 <- ff[basename(ff) == "011_SectionF.dta"]
	f4 <- ff[basename(ff) == "012_SectionG1.dta"]
	f5 <- ff[basename(ff) == "013_SectionG2.dta"]
	f6 <- ff[basename(ff) == "015_SectionG4.dta"]
	f7 <- ff[basename(ff) == "016_SectionH.dta"]
	f8 <- ff[basename(ff) == "041_SectionCA.dta"]

	r1 <- carobiner::read.dta(f1)
	r2 <- carobiner::read.dta(f2)
	r3 <- carobiner::read.dta(f3)
	r4 <- carobiner::read.dta(f4)
	r5 <- carobiner::read.dta(f5)
	r6 <- carobiner::read.dta(f6)
	r7 <- carobiner::read.dta(f7)
	r8 <- carobiner::read.dta(f8)

	# Convert metric mass units only; leave unconvertible local units as NA
	to_kg <- function(qty, unit) {
		qty <- as.numeric(qty)
		qty[qty %in% c(-99, 99, -198, -9900) | qty < 0] <- NA_real_
		u <- tolower(trimws(as.character(unit)))
		ifelse(grepl("quintal", u), qty * 100,
		ifelse(grepl("kilogram", u), qty,
		ifelse(grepl("^gram", u), qty / 1000, NA_real_)))
	}

	# Standardize crop names to terminag vocabulary
	clean_crop <- function(x) {
		x <- tolower(trimws(as.character(x)))
		x <- carobiner::replace_values(x,
			c("abishe", "cabbage/tikel gomen", "chick-peas", "cow-pea (ater)", "ensosela",
			  "fallow", "ginge", "green pepper", "greens/gomen", "horricot beans/boleke",
			  "horse/faba beans", "khat/chat", "lentils", "linseed/telba", "niger seed/neug",
			  "pasture/grazing", "planted fodder", "planted trees", "red/chili pepper",
			  "sesame/selit", "sugar cane", "sun flower/suf", "teff-black/mixed", "teff-white",
			  "other grains", "other vegetables", "other pulses and nuts", "other roots and tuber",
			  "other permanent crops", "other uses"),
			c("fenugreek", "cabbage", "chickpea", "cowpea", "balsam",
			  "none", "ginger", "bell pepper", "gomenzer", "common bean",
			  "faba bean", "khat", "lentil", "flax", "niger",
			  "pasture", "forage crop", "timber", "chili pepper",
			  "sesame", "sugarcane", "sunflower", "teff", "teff",
			  "cereal", "vegetable", "pulse", "root",
			  "unknown", "unknown"),
			must_have = FALSE
		)
		x
	}

	# ha per unit of area; see issues
	ha <- c(timad = 0.25, hectar = 1, hectare = 1, `square meter` = 0.0001, gemed = 0.25, medeb = 0.25)

	# Household cover
	d1 <- data.frame(
		hhid = as.character(r1$hhid),
		adm1 = carobiner::fix_name(r1$a1, "Title"),
		adm2 = as.character(r1$a2),
		adm3 = as.character(r1$a3),
		location = as.character(r1$a4),
		religion = as.character(r1$a19)
	)

	# Parcel characteristics (Section E)
	wsrc <- ifelse(is.na(r2$e10a), as.character(r2$e10b), as.character(r2$e10a))
	irrig <- ifelse(is.na(wsrc), NA, !grepl("^Rain$", wsrc))
	imeth <- ifelse(grepl("^Rain$", wsrc), "none",
	         ifelse(grepl("Surface", wsrc), "surface", NA_character_))
	isrc_raw <- tolower(trimws(as.character(r2$e11)))
	isrc <- carobiner::replace_values(isrc_raw,
		c("pond diversion", "river diversion", "ground water", "shallow well", "other"),
		c("pond", "river", "groundwater", "groundwater", "unknown"),
		must_have = FALSE
	)
	isrc[is.na(isrc) & !is.na(irrig) & !irrig] <- "none"

	lform <- tolower(trimws(as.character(r2$e16)))
	lform <- gsub("gentile slope", "gentle slope", lform)

	stex <- tolower(trimws(as.character(r2$e13)))
	stex[stex == "other"] <- "unknown"

	d2 <- data.frame(
		hhid = as.character(r2$hhid),
		adm1 = carobiner::fix_name(r2$a1, "Title"),
		adm2 = as.character(r2$a2),
		adm3 = as.character(r2$a3),
		location = as.character(r2$a4),
		field_id = as.character(r2$id),
		parcel_area_raw = as.numeric(r2$e3a),
		unit_area = tolower(trimws(as.character(r2$e3b))),
		parcel_owned = grepl("Yes", as.character(r2$e4)),
		irrigated = irrig,
		irrigation_method = imeth,
		irrigation_source = isrc,
		soil_texture = stex,
		soil_color = tolower(trimws(as.character(r2$e15))),
		land_form = lform
	)
	d2$parcel_area_raw[d2$parcel_area_raw %in% c(-99, 99) | d2$parcel_area_raw <= 0] <- NA_real_
	d2$parcel_ha <- d2$parcel_area_raw * ha[d2$unit_area]
	# Household total farmland and owned farmland (ha)
	fl_tot <- aggregate(parcel_ha ~ hhid, data = d2, FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE), na.action = na.pass)
	names(fl_tot)[2] <- "farmland"
	d2_own <- d2[!is.na(d2$parcel_owned) & d2$parcel_owned, ]
	fl_own <- aggregate(parcel_ha ~ hhid, data = d2_own, FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE), na.action = na.pass)
	names(fl_own)[2] <- "farmland_owned"
	d2 <- d2[, c("hhid", "field_id", "irrigated", "irrigation_method", "irrigation_source", "soil_texture", "soil_color", "land_form")]

	# Plot inputs and soil conservation (Section F)
	om1 <- to_kg(r3$f12a, r3$f12b)
	om2 <- to_kg(r3$f15a, r3$f15b)
	om_kg <- ifelse(is.na(om1) & is.na(om2), NA_real_, rowSums(cbind(om1, om2), na.rm = TRUE))
	fert_kg <- to_kg(r3$f18a, r3$f18b)
	fert_val <- as.numeric(r3$f18c)
	fert_val[fert_val %in% c(-99, 99) | fert_val < 0] <- NA_real_

	sc <- apply(r3[, c("f26a", "f26b", "f26c")], 1, function(x) {
		x <- trimws(as.character(x))
		x <- unique(x[!is.na(x) & nzchar(x)])
		if (length(x) == 0) NA_character_ else paste(x, collapse = "; ")
	})

	ftype <- carobiner::replace_values(trimws(as.character(r3$f16)),
		c("Urea and DAP", "Urea", "None"),
		c("urea;DAP", "urea", "none"),
		must_have = FALSE
	)
	omtype <- carobiner::replace_values(trimws(as.character(r3$f14)),
		c("A combination of organic inputs", "Other", "Crop residue from this farm",
		  "Crop residue from other farms", "Household waste", "Mulch/compost", "None"),
		c("unknown", "unknown", "crop residue", "crop residue", "unknown", "compost", "none"),
		must_have = FALSE
	)

	d3 <- data.frame(
		hhid = as.character(r3$hhid),
		field_id = as.character(r3$f1a),
		plot_id = as.character(r3$f2),
		crop_rotation = ifelse(is.na(r3$f7), NA_character_, ifelse(grepl("YES", as.character(r3$f7), ignore.case = TRUE), "unknown", "none")),
		OM_kg = om_kg,
		OM_type = omtype,
		fertilizer_type = ftype,
		fert_kg = fert_kg,
		fertilizer_price = ifelse(!is.na(fert_val) & !is.na(fert_kg) & fert_kg > 0, fert_val / fert_kg, NA_real_),
		erosion_control = sc
	)

	# Plot crop production (Section G1)
	d4 <- data.frame(
		hhid = as.character(r4$hhid),
		adm1 = carobiner::fix_name(r4$a1, "Title"),
		adm2 = as.character(r4$a2),
		adm3 = as.character(r4$a3),
		location = as.character(r4$a4),
		season = tolower(trimws(as.character(r4$g1_1))),
		field_id = as.character(r4$g1_2),
		plot_id = as.character(r4$g1_3),
		crop = clean_crop(r4$g1_4),
		variety_type = ifelse(grepl("YES", as.character(r4$g1_5), ignore.case = TRUE), "improved",
		               ifelse(grepl("dont know", as.character(r4$g1_5), ignore.case = TRUE), "unknown",
		               ifelse(grepl("NO", as.character(r4$g1_5), ignore.case = TRUE), "local", NA_character_))),
		area_raw = as.numeric(r4$g1_6a),
		unit_area = tolower(trimws(as.character(r4$g1_6b))),
		pct = as.numeric(r4$g1_6c),
		harvest_kg = to_kg(r4$g1_7a, r4$g1_7b)
	)
	d4$area_raw[d4$area_raw %in% c(-99, 99) | d4$area_raw <= 0] <- NA_real_
	d4$field_size <- d4$area_raw * ha[d4$unit_area]
	d4$area_raw <- d4$unit_area <- NULL

	# Plot seed quantity (Section G2)
	s1 <- to_kg(r5$g2_5a, r5$g2_5b)
	s2 <- to_kg(r5$g2_6a, r5$g2_6b)
	s3 <- to_kg(r5$g2_7a, r5$g2_7b)
	s4 <- to_kg(r5$g2_8a, r5$g2_8b)
	s5 <- to_kg(r5$g2_9a, r5$g2_9b)
	smat <- cbind(s1, s2, s3, s4, s5)
	seed_kg <- ifelse(apply(is.na(smat), 1, all), NA_real_, rowSums(smat, na.rm = TRUE))

	d5 <- data.frame(
		hhid = as.character(r5$hhid),
		season = tolower(trimws(as.character(r5$g2_1))),
		field_id = as.character(r5$g2_2),
		plot_id = as.character(r5$g2_3),
		crop = clean_crop(r5$g2_4),
		seed_kg = seed_kg
	)
	d5 <- aggregate(seed_kg ~ hhid + season + field_id + plot_id + crop, data = d5,
		FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE), na.action = na.pass)

	# Variety details per household x crop (Section G4)
	v_name <- ifelse(!is.na(r6$g4_10a), as.character(r6$g4_10a),
	          ifelse(!is.na(r6$g4_10b), as.character(r6$g4_10b), as.character(r6$g4_10c)))
	v_traits <- ifelse(!is.na(r6$g4_12a), as.character(r6$g4_12a), as.character(r6$g4_12b))
	d6 <- data.frame(
		hhid = as.character(r6$hhid),
		crop = clean_crop(r6$g4_2),
		seed_source = as.character(r6$g4_6),
		variety = v_name,
		variety_traits = v_traits
	)
	d6 <- d6[!duplicated(d6[, c("hhid", "crop")]), ]

	# Crop residue and sales per household x crop (Section H)
	sold_kg <- to_kg(r7$h13a, r7$h13b)
	stover_kg <- to_kg(r7$h6a, r7$h6b)
	left_kg <- to_kg(r7$h8a, r7$h8b)
	h14_raw <- as.numeric(r7$h14)
	h14_raw[h14_raw %in% c(-99, 99) | h14_raw <= 0] <- NA_real_
	# h14 is unit price per unit in h13b (Quintal = 100 kg, Kilogrammes = 1 kg)
	u13 <- tolower(trimws(as.character(r7$h13b)))
	cprice <- ifelse(grepl("quintal", u13), h14_raw / 100,
	          ifelse(grepl("kilogram", u13), h14_raw, NA_real_))

	d7 <- data.frame(
		hhid = as.character(r7$hhid),
		crop = clean_crop(r7$h2),
		stover_kg = stover_kg,
		left_kg = left_kg,
		crop_amount_sold = sold_kg,
		crop_price = cprice,
		market_type = as.character(r7$h16)
	)
	d7 <- d7[!duplicated(d7[, c("hhid", "crop")]), ]

	# Community coordinates (Section CA)
	d8 <- data.frame(
		adm1 = carobiner::fix_name(r8$ca1, "Title"),
		adm2 = as.character(r8$ca2),
		adm3 = gsub("Lemo", "Lemmo", as.character(r8$ca3)),
		location = as.character(r8$ca4),
		latitude = carobiner::dms_to_dd(r8$ca5a_degree, r8$ca5a_minute, r8$ca5a_second, hem = "N"),
		longitude = carobiner::dms_to_dd(r8$ca5b_degree, r8$ca5b_minute, r8$ca5b_second, hem = "E"),
		elevation = as.numeric(r8$ca5c),
		geo_from_source = TRUE
	)
	d8$longitude[d8$location == "Upper Gana"] <- 38.717
	d8$latitude[d8$location == "Upper Gana"] <- 9.0111
	d8$geo_from_source[d8$location == "Upper Gana"] <- FALSE

	# Assemble plot-crop table
	d <- merge(d4, d5, by = c("hhid", "season", "field_id", "plot_id", "crop"), all.x = TRUE)
	d <- merge(d, d3, by = c("hhid", "field_id", "plot_id"), all.x = TRUE)
	d <- merge(d, d2, by = c("hhid", "field_id"), all.x = TRUE)
	d <- merge(d, d1[, c("hhid", "religion")], by = "hhid", all.x = TRUE)
	d <- merge(d, fl_tot, by = "hhid", all.x = TRUE)
	d <- merge(d, fl_own, by = "hhid", all.x = TRUE)
	d <- merge(d, d6, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d7, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d8, by = c("adm1", "adm2", "adm3", "location"), all.x = TRUE)

	# Compute per-ha rates using plot field_size (ha)
	# fertilizer and organic matter are reported for the plot; if the plot has more than one crop record, they are divided by the area of the plot
	k <- paste(d$hhid, d$season, d$field_id, d$plot_id)
	shared <- k %in% k[duplicated(k)]
	# plot area = area of the crop / fraction of the plot with the crop; the largest value of the crops on the plot
	plot_ha <- d$field_size / (d$pct / 100)
	plot_ha[which(d$pct <= 0 | d$pct > 100)] <- NA
	plot_ha[is.na(plot_ha)] <- -1
	plot_ha <- as.vector(tapply(plot_ha, k, function(v) if (any(v < 0)) NA else max(v))[k])
	# area to divide the inputs of the plot by
	input_ha <- ifelse(shared, plot_ha, d$field_size)
	ok_area <- !is.na(d$field_size) & d$field_size > 0
	d$yield <- ifelse(ok_area & !is.na(d$harvest_kg), d$harvest_kg / d$field_size, NA_real_)
	d$seed_rate <- ifelse(ok_area & !is.na(d$seed_kg), d$seed_kg / d$field_size, NA_real_)
	d$fertilizer_amount <- ifelse(ok_area & !is.na(d$fert_kg), d$fert_kg / input_ha, NA_real_)
	d$OM_amount <- ifelse(ok_area & !is.na(d$OM_kg), d$OM_kg / input_ha, NA_real_)
	# Household-level crop sales/residue normalized by total household area for that crop
	crop_ha <- aggregate(field_size ~ hhid + crop, data = d, FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE), na.action = na.pass)
	names(crop_ha)[3] <- "crop_ha"
	d <- merge(d, crop_ha, by = c("hhid", "crop"), all.x = TRUE)
	ok_cha <- !is.na(d$crop_ha) & d$crop_ha > 0
	d$yield_marketable <- ifelse(ok_cha & !is.na(d$crop_amount_sold), d$crop_amount_sold / d$crop_ha, NA_real_)
	d$dmy_residue <- ifelse(ok_cha & !is.na(d$stover_kg), d$stover_kg / d$crop_ha, NA_real_)
	d$residue_left <- ifelse(ok_cha & !is.na(d$left_kg), d$left_kg / d$crop_ha, NA_real_)

	# Remove intermediate working columns
	d$harvest_kg <- d$seed_kg <- d$fert_kg <- d$OM_kg <- d$stover_kg <- d$left_kg <- d$crop_ha <- d$pct <- NULL
	d$season <- ifelse(grepl("belg", d$season), "belg", "meher")
	Ncontent <- c(urea = 0.46, DAP = 0.18, none = 0)
	Pcontent <- c(urea = 0, DAP = 0.201, none = 0)
	d$N_fertilizer <- d$fertilizer_amount * Ncontent[d$fertilizer_type]
	d$P_fertilizer <- d$fertilizer_amount * Pcontent[d$fertilizer_type]
	d$K_fertilizer <- ifelse(is.na(d$N_fertilizer), NA, 0)
	d$survey_year <- 2014L
	d$planting_date <- "2013"

	d$adm1 <- gsub("SNNPR", "Snnpr", d$adm1)
	d$country <- "Ethiopia"
	d$currency <- "ETB"
	d$plot_id <- paste(d$field_id, d$plot_id, sep = "-")
	d$field_id <- NULL
	d$trial_id <- "1"
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	d$yield_part <- "none"
	d$yield_part[d$crop %in% c("barley", "maize", "oats", "sorghum", "teff", "wheat", "cereal")] <- "grain"
	d$yield_part[d$crop %in% c("chickpea", "common bean", "cowpea", "faba bean", "fenugreek", "flax", "grass pea", "lentil", "niger", "sesame", "sunflower", "coffee", "pulse")] <- "seed"
	d$yield_part[d$crop == "potato"] <- "tubers"
	d$yield_part[d$crop %in% c("carrot", "root")] <- "roots"
	d$yield_part[d$crop %in% c("garlic", "onion")] <- "bulbs"
	d$yield_part[d$crop %in% c("ginger", "enset")] <- "rhizome"
	d$yield_part[d$crop %in% c("cabbage", "gomenzer", "khat")] <- "leaves"
	d$yield_part[d$crop %in% c("apple", "banana", "bell pepper", "chili pepper", "mango", "papaya")] <- "fruit"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_part[d$crop %in% c("pasture", "forage crop")] <- "aboveground biomass"
	d$yield_part[d$crop %in% c("eucalyptus", "timber")] <- "wood"
	d$yield_isfresh <- TRUE


	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
