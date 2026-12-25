# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# slope_class: slope of the field in classes (also proposed for other survey scripts)

carob_script <- function(path) {

"
Tanzania Africa Research in Sustainable Intensification for the Next Generation (Africa RISING) Baseline Evaluation Survey

As part of the US government's Feed the Future initiative that aims to address global hunger and food security issues in sub-Saharan Africa, the US Agency for International Development is supporting three multi-stakeholder agricultural research projects under Africa Research In Sustainable Intensification for the Next Generation (Africa RISING - AR) program. The overall aim of the program is to transform agricultural systems through sustainable intensification projects in Ghana, Ethiopia, Tanzania, Malawi, Mali, and (potentially) Zambia. In Tanzania, the project, led by the International Institute of Tropical Agriculture (IITA), will be supporting cereal-based farming systems. Multiple participatory and adaptive agricultural interventions are currently taking place in Babati, Kongwa, and Kiteto, three districts in Tanzania, led by researchers from the IITA. Experts from IITA have supported or introduced intercropping, drought-tolerant crop varieties, water harvesting practices, and organic fertilizer application. The International Food Policy Research Institute (IFPRI) leads the monitoring and evaluation (M&E) activities of the AR program. As part of the M&E activities in Tanzania, IFPRI contracted Economic Development Initiatives (EDI) to conduct baseline household and community surveys in Babati, Kongwa, and Kiteto districts. The main objective of this survey is to collect high-quality baseline household data to support the M&E activities of the AR program in Tanzania. More specifically, the survey aims to collect detailed information on the composition of the household, employment, health, agriculture, income and expenditures, credit, assets, subjective welfare and food security, shocks, and the anthropometric status of children and women.
"

issues <- "
	Harvests, seed, fertilizer and manure are reported in local units. For most records the questionnaire also asked for the weight of the unit (e.g. g1_7b_q, in kg), and that weight was used. It is the farmer's estimate; for the '90 kg bag' the median reported weight is 100 kg and for the bucket or tin it is 20 kg. Amounts with a missing or negative (-99) weight, or a weight in liters, are NA.
	Yield is NA for 141 of 3,648 records: no harvest amount or unit weight (139), or no crop area (16).
	Two crop areas above 20 ha were set to NA (the largest is 8,170 acres).
	Five seed rates above 10,000 kg/ha were set to NA (the largest was 494 million kg/ha). High yields were kept as reported (the largest are 225,000 kg/ha for potato, 67,000 for common bean and 38,000 for maize).
	The planting season is missing for 3,499 of 3,690 crop records and is only given for plots with more than one planting season in the year (season is 'first' or 'second'). All other records are for the year October 2012 to September 2013.
	Manure and other organic inputs are reported for the plot and not for the crop. For plots with more than one crop, OM_amount is the plot total divided by the area of the plot (the crop area divided by the share of the plot under the crop); it is NA if that share is missing.
	Sales, prices and stover are reported for the household and crop (section H), not for the plot. Stover and the amount sold are only used if the household has a single plot with the crop.
	The village names and the community coordinates were removed by the data providers. The coordinates are for the ward; their source was not recorded in the original script.
"

notes <- "
	One record for each household, parcel, plot and crop (section G1), joined with inputs (G2) by the same key, with plot data (F) by household, parcel and plot, with parcel data (E) by household and parcel, and with sales (H) by household and crop.
	field_size is the area planted with the crop (ha). farmland and farmland_owned are the sums of the parcels of the household.
	The data are for October 2012 to September 2013; the interviews were in February and March 2014. harvest_date is set to 2013.
	sex, age, education and civil_status are those of the household head (ages of 75 and above are not given and are NA); hh_size is the number of persons in the roster.
	crop_price is the price per sales unit (h14) divided by the weight of that unit.
	N, P and K are only computed for urea (46% N), CAN (26% N) and for crops without fertilizer.
	The households are in groups of beneficiaries and controls of Africa RISING and of an input subsidy experiment (variable group). This is a baseline survey and the group was not used.
	Not processed: crop rotation, fallow, contour ploughing and trees on the plot (f4, f5, f8, f13), source of the manure (f10), crop residue left on the field, used as feed, saved as seed, consumed or given away (h7 to h12), crop losses (h3, h4), market and buyer (h15 to h18), time to the parcel (e17), land rent (e6, e7), the value of other inputs (g2_10), the fertilizer subsidy (g2_14), the community modules, and the household modules on labour, livestock, credit, income, food consumption and anthropometry (sections C, D, G3, G4, I to U).
"

	uri <- "doi:10.7910/DVN/PPUL2W"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=3,
		data_organization = "IFPRI",
		publication = NA,
		project = "Africa RISING",
		carob_date = "2026-04-01",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 70
	)

	r4 <- carobiner::read.dta(ff[basename(ff) == "004_interview.dta"])
	r5 <- carobiner::read.dta(ff[basename(ff) == "005_sectionB.dta"])
	r8 <- carobiner::read.dta(ff[basename(ff) == "008_sectionE.dta"])
	r9 <- carobiner::read.dta(ff[basename(ff) == "009_sectionF.dta"])
	r10 <- carobiner::read.dta(ff[basename(ff) == "010_sectionG1.dta"])
	r11 <- carobiner::read.dta(ff[basename(ff) == "011_sectionG2.dta"])
	r14 <- carobiner::read.dta(ff[basename(ff) == "014_sectionH.dta"])

	ha <- c(Acre = 0.404686, Hectare = 1, `Meter square` = 0.0001)

	# weight (kg) of one unit. "unit" is the unit of the amount; for local units, "q" is the reported
	# quantity per unit, and "u" its metric unit (Kilogram, Gram or Liter)
	unit_weight <- function(unit, q, u) {
		w <- q * c(Kilogram = 1, Gram = 0.001)[as.character(u)]
		w[which(w <= 0)] <- NA
		w[which(unit == "Kilogram")] <- 1
		w[which(unit == "Gram")] <- 0.001
		w
	}

### crop area and harvest (G1)
	d <- data.frame(
		hhid = as.character(r10$hhid),
		cropid = r10$cropid,
		season = c("first", "second")[r10$plantingseasonid],
		parcel = r10$g1_2,
		plot = r10$g1_3,
		crop = tolower(trimws(as.character(r10$g1_4))),
		variety_type = c("improved", "traditional")[match(as.character(r10$g1_5), c("Yes", "No"))],
		field_size = r10$g1_6a * ha[as.character(r10$g1_6b)],
		pct = r10$g1_6c,
		harv_kg = r10$g1_7a * unit_weight(r10$g1_7b, r10$g1_7b_q, r10$g1_7b_u)
	)
	d$harv_kg[which(r10$g1_7a < 0)] <- NA
	# not crops
	d <- d[!is.na(d$crop) & !(d$crop %in% c("fallow", "natural trees", "other uses")), ]
	d$field_size[which(d$field_size > 20)] <- NA

### seed and fertilizer (G2)
	qty <- cbind(r11$g2_5a, r11$g2_6a, r11$g2_7a, r11$g2_8a)
	qty[which(qty < 0)] <- NA
	seed <- cbind(
		qty[,1] * unit_weight(r11$g2_5b, r11$g2_5b_q, r11$g2_5b_u),
		qty[,2] * unit_weight(r11$g2_6b, r11$g2_6b_q, r11$g2_6b_u),
		qty[,3] * unit_weight(r11$g2_7b, r11$g2_7b_q, r11$g2_7b_u),
		qty[,4] * unit_weight(r11$g2_8b, r11$g2_8b_q, r11$g2_8b_u)
	)
	# NA if any of the amounts used has a unit that cannot be converted
	seed[is.na(qty) | qty == 0] <- 0
	seed_kg <- rowSums(seed)
	seed_kg[which(rowSums(qty, na.rm=TRUE) == 0)] <- NA

	src <- c("saved", "gift or barter", "purchased local", "purchased improved")
	used <- !is.na(qty) & qty > 0
	seed_source <- rep("", nrow(r11))
	for (i in 1:4) seed_source[used[,i]] <- paste(seed_source[used[,i]], src[i], sep = ";")
	seed_source <- gsub("^;", "", seed_source)
	seed_source[seed_source == ""] <- NA

	x <- data.frame(
		hhid = as.character(r11$hhid),
		cropid = r11$cropid,
		seed_kg = seed_kg,
		seed_source = seed_source,
		fertilizer_type = c("urea", "NPK", "D-compound", "S-compound", "DSP", "DAS", "CAN", "unknown", "unknown", "none")[
			match(as.character(r11$g2_11), c("Urea", "NPK", "D. Compound", "S. Compound", "Super D", "SA", "CAN", "Other", "A combination", "None"))],
		fert_kg = r11$g2_13a * unit_weight(r11$g2_13b, r11$g2_13b_q, r11$g2_13b_u),
		fert_value = r11$g2_13c,
		pest_value = r11$g2_9
	)
	x$fert_kg[which(x$fertilizer_type == "none")] <- 0
	x$fert_value[which(x$fertilizer_type == "none")] <- 0
	x$fert_value[which(x$fert_value < 0)] <- NA
	x$pest_value[which(x$pest_value < 0)] <- NA
	# cropid numbers the crop records of a household in G1 and in G2
	d <- merge(d, x, by = c("hhid", "cropid"), all.x = TRUE)
	d$cropid <- NULL

### tillage and organic matter (F)
	x <- data.frame(
		hhid = as.character(r9$hhid),
		parcel = r9$f2a,
		plot = r9$plotid,
		land_prep_method = c("none", "minimum tillage", "hoeing", "ploughing", "ploughing", "ploughing", "ploughing", "basins", "strip tillage")[
			match(as.character(r9$f6a), c("Did not plough", "Zero/minimum tillage", "Hand hoe", "Animal, mouldboard plough", "Animal, disc plough",
				"Tractor, mouldboard plough", "Tractor, disc plough", "Planting pits", "Strip/zonal tillage"))],
		land_prep_traction = c("manual", "animal", "animal", "tractor", "tractor")[
			match(as.character(r9$f6a), c("Hand hoe", "Animal, mouldboard plough", "Animal, disc plough", "Tractor, mouldboard plough", "Tractor, disc plough"))],
		manure_q = r9$f9a,
		manure_kg = r9$f9a * unit_weight(r9$f9b, r9$f9b_q, r9$f9b_u),
		om_other = as.character(r9$f12a),
		other_kg = r9$f12b * unit_weight(r9$f12c, r9$f12c_q, r9$f12c_u)
	)
	x$manure_q[which(x$manure_q < 0)] <- NA
	x$manure_kg[which(x$manure_q == 0)] <- 0
	x$manure_kg[is.na(x$manure_q)] <- NA
	manure <- x$manure_q > 0
	other <- !is.na(x$om_other) & x$om_other != "None"
	x$other_kg[!other] <- 0
	x$OM_used <- manure | other
	x$OM_used[is.na(manure) & !other] <- NA
	omt <- c("unknown", "compost", "crop residue", "crop residue", "unknown", "unknown")[
		match(x$om_other, c("Household waste", "Mulch/compost", "Crop residue from this farm", "Crop residue from other farms", "A combination of organic inputs", "Other"))]
	x$OM_type <- ifelse(manure & other, paste0("farmyard manure;", omt), ifelse(manure, "farmyard manure", ifelse(other, omt, "none")))
	x$OM_kg <- x$manure_kg + x$other_kg
	x <- x[, c("hhid", "parcel", "plot", "land_prep_method", "land_prep_traction", "OM_used", "OM_type", "OM_kg")]
	d <- merge(d, x, by = c("hhid", "parcel", "plot"), all.x = TRUE)

### parcels (E)
	x <- data.frame(
		hhid = as.character(r8$hhid),
		parcel = r8$parcelid,
		parcel_ha = r8$e2a * ha[as.character(r8$e2b)],
		owned = r8$e3 == "Yes",
		irrigated = r8$e9 != "Rain",
		soil_texture = c("clay", "loam", "sand", "sandy loam", "silt")[match(as.character(r8$e12), c("Clay", "Loam", "Sand", "Sand/loam", "Silt"))],
		soil_color = tolower(as.character(r8$e14)),
		slope_class = sub("gentile", "gentle", tolower(as.character(r8$e15)))
	)
	x$soil_color[which(x$soil_color == "grey/brow")] <- "grey/brown"
	farm <- aggregate(x$parcel_ha, x["hhid"], sum, na.rm = TRUE)
	names(farm)[2] <- "farmland"
	own <- aggregate(ifelse(x$owned, x$parcel_ha, 0), x["hhid"], sum, na.rm = TRUE)
	names(own)[2] <- "farmland_owned"
	x$parcel_ha <- x$owned <- NULL
	d <- merge(d, x, by = c("hhid", "parcel"), all.x = TRUE)
	d <- merge(d, farm, by = "hhid", all.x = TRUE)
	d <- merge(d, own, by = "hhid", all.x = TRUE)

### stover and sales (H), per household and crop
	sale_w <- unit_weight(r14$h13b, r14$h13b_q, r14$h13b_u)
	x <- data.frame(
		hhid = as.character(r14$hhid),
		crop = tolower(trimws(as.character(r14$h2))),
		stover_kg = r14$h6a * unit_weight(r14$h6b, r14$h6b_q, r14$h6b_u),
		sold_kg = r14$h13a * sale_w,
		crop_price = r14$h14 / sale_w
	)
	x$stover_kg[which(r14$h6a < 0)] <- NA
	x$sold_kg[which(r14$h13a < 0)] <- NA
	x$sold_kg[which(r14$h13a == 0)] <- 0
	x$crop_price[which(x$crop_price <= 0)] <- NA
	x <- x[!is.na(r14$h5a) | !is.na(r14$h6a) | !is.na(r14$h13a), ]
	d <- merge(d, x, by = c("hhid", "crop"), all.x = TRUE)
	# only use the household totals if there is one plot with the crop
	k <- paste(d$hhid, d$crop)
	many <- k %in% k[duplicated(k)]
	d$stover_kg[many] <- NA
	d$sold_kg[many] <- NA

	# organic matter is reported for the plot; if the plot has more than one crop, it is divided by the area of the plot
	k <- paste(d$hhid, d$parcel, d$plot, d$season)
	shared <- k %in% k[duplicated(k)]
	# plot area = area of the crop / fraction of the plot with the crop; the largest value of the crops on the plot
	plot_ha <- d$field_size / (d$pct / 100)
	plot_ha[which(d$pct <= 0 | d$pct > 100)] <- NA
	plot_ha[is.na(plot_ha)] <- -1
	plot_ha <- as.vector(tapply(plot_ha, k, function(v) if (any(v < 0)) NA else max(v))[k])
	input_ha <- ifelse(shared, plot_ha, d$field_size)

### per ha
	d$yield <- d$harv_kg / d$field_size
	d$seed_rate <- d$seed_kg / d$field_size
	d$seed_rate[which(d$seed_rate > 10000)] <- NA
	d$fertilizer_amount <- d$fert_kg / d$field_size
	d$fertilizer_cost <- d$fert_value / d$field_size
	d$pesticide_cost <- d$pest_value / d$field_size
	d$OM_amount <- d$OM_kg / input_ha
	d$fwy_residue <- d$stover_kg / d$field_size
	d$yield_marketable <- d$sold_kg / d$field_size
	d$percentage_sold <- 100 * d$sold_kg / d$harv_kg
	d$percentage_sold[which(d$percentage_sold > 100)] <- NA
	Ncontent <- c(urea = 0.46, CAN = 0.26, none = 0)
	d$N_fertilizer <- d$fertilizer_amount * Ncontent[d$fertilizer_type]
	d$P_fertilizer <- d$K_fertilizer <- ifelse(is.na(d$N_fertilizer), NA, 0)
	d$harv_kg <- d$seed_kg <- d$fert_kg <- d$fert_value <- d$pest_value <- d$OM_kg <- d$stover_kg <- d$sold_kg <- d$pct <- NULL

### household
	x <- data.frame(
		hhid = as.character(r4$hhid),
		adm1 = as.character(r4$a1),
		adm2 = as.character(r4$a2),
		adm3 = as.character(r4$a3),
		interview_date = ifelse(grepl("february", r4$a10a), "2014-02", ifelse(grepl("march", r4$a10a), "2014-03", NA))
	)
	d <- merge(d, x, by = "hhid", all.x = TRUE)

	x <- data.frame(
		hhid = as.character(r5$hhid),
		sex = tolower(as.character(r5$b3)),
		age = as.character(r5$b4a),
		education = tolower(trimws(as.character(r5$b6))),
		civil_status = tolower(as.character(r5$b10))
	)[which(r5$b2 == "Head of household"), ]
	# the age is top-coded
	x$age[which(x$age == ">=75")] <- NA
	x$age <- as.numeric(x$age)
	x$education[which(x$education == "do not know")] <- NA
	d <- merge(d, x, by = "hhid", all.x = TRUE)
	x <- aggregate(r5$memid, list(hhid = as.character(r5$hhid)), length)
	names(x)[2] <- "hh_size"
	d <- merge(d, x, by = "hhid", all.x = TRUE)

	# coordinates of the wards
	geo <- data.frame(
		adm3 = c("Dareda", "Gidas", "Bashnet", "Dabil", "Madunga", "Dosidos", "Magugu", "Mwada", "Arri", "Gallapo", "Chitego", "Mlali", "Chiwe", "Sagara", "Makawa", "Ugogoni", "Njoge", "Njoro", "Makame"),
		longitude = c(35.553, 35.6749, 35.41053, 35.4670, 35.4170, 36.4173, 35.7912, 35.9026, 35.60618, 35.8503, 36.3780, 36.75017, 36.737, 36.533, 36.5409, 36.4331, 36.6885, 36.50223, 36.7315),
		latitude = c(-4.2161, -4.4197, -4.2324, -4.2649, -4.1483, -5.62025, -4.0314, -3.911, -4.2267, -4.28326, -5.6139, -6.28239, -6.1580, -6.246, -5.752, -6.1659, -5.9436, -5.2486, -4.6305)
	)
	d <- merge(d, geo, by = "adm3", all.x = TRUE)
	d$geo_from_source <- FALSE

### crop names
	d$crop <- carobiner::replace_values(
		d$crop,
		c("bambara nuts", "bean", "chick-peas", "cow-peas", "green pepper", "irish potato",
		  "other perennial", "other pulses, nuts", "other vegetables", "pasture/grazing", "planted fodder", "planted trees",
		  "peas", "pigeonpea", "sugar cane", "sweet potato", "tomatoes"),
		c("bambara groundnut", "common bean", "chickpea", "cowpea", "bell pepper", "potato",
		  "unknown", "pulse", "vegetable", "pasture", "forage crop", "unknown",
		  "pea", "pigeon pea", "sugarcane", "sweetpotato", "tomato"),
		must_have = FALSE
	)

	d$yield_part <- "none"
	d$yield_part[d$crop %in% c("maize", "sorghum", "rice", "millet", "finger millet", "pearl millet", "wheat", "barley", "cereal")] <- "grain"
	d$yield_part[d$crop %in% c("common bean", "groundnut", "soybean", "cowpea", "pigeon pea", "chickpea", "bambara groundnut", "pea", "sunflower", "sesame", "pulse")] <- "seed"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato", "root")] <- "roots"
	d$yield_part[d$crop %in% c("potato", "yam")] <- "tubers"
	d$yield_part[d$crop %in% c("tomato", "pumpkin", "banana", "mango", "papaya", "avocado", "orange", "bell pepper", "chili pepper", "okra", "eggplant", "watermelon")] <- "fruit"
	d$yield_part[d$crop %in% c("cabbage", "vegetable", "tobacco", "tea", "amaranth")] <- "leaves"
	d$yield_part[d$crop %in% c("onion", "garlic")] <- "bulbs"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_part[d$crop %in% c("pasture", "forage crop")] <- "aboveground biomass"

	d$plot_id <- paste(d$parcel, d$plot, sep = "-")
	d$field_id <- as.character(d$parcel)
	d$parcel <- d$plot <- NULL

	d$country <- "Tanzania"
	d$currency <- "TZS"
	d$harvest_date <- "2013"
	d$survey_year <- 2014L
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- TRUE
	d$trial_id <- "1"

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
