# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_production: production of this crop by the household (kg)
# crop_amount_consumed: amount of the crop used as food by the household (kg)
# crop_amount_labour: amount of the crop used as payment (food) for hired labour (kg)
# crop_amount_seed: amount of the crop kept as seed (kg)
# farm_income_perc: part of the household income that comes from crops and livestock (%)
# offfarm_worker: does a household member work on land of other people?
# crop_manager: household member(s) that manage the field
# sale_manager: household member(s) that decide about the sale of the harvest
# residue_use: what the residue (haulms) of the crop is used for
# production_constraint: major constraints to crop production according to the farmer
# food_shortage_months: months in which the household struggles to get sufficient food
# farm_implements: labour-saving tools used by the household

carob_script <- function(path) {

"
N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project. This dataset covers the Uganda baseline survey conducted in 2014 across even action sites: Kabale, Kanungu, Kapchorwa, Kibuku, Kole, Oyam, and Palisa.
"

issues <- "
	The source has one harvest amount per field, also if it is intercropped, and does not say for which crop.
	Local field size units ('timad', 86 fields) are not consistent with the size in acres; acres were used.
	The mineral fertilizer 'BK' (one field) is not known.
	Many of the coordinates are for the district town, not for the village.
"

notes <- "
	There is one row for each crop in a field.
	The yield of sole crops is the harvest of the field divided by its size.
	The yield of intercropped legumes is the household production divided by the area of all fields with that legume.
	The yield of other intercrops is not known.
	Varieties of intercrops are only given if the name clearly belongs to one of the crops.
	A harvest of zero without a weight unit is a missing value.
	Not used because implausible: maize 11250 kg on 0.81 ha (BL_UG010 field 1), climbing bean 1500 kg on 0.24 ha (BL_UG314 field 2).
	Not used because implausible: sesame 24000 kg on 4.86 ha (BL_UG067 field 3).
	The size of field 1 of BL_UG102 is missing because it is 3 ha as well as 10 m2.
	Kibuku district was in Pallisa, and Kole and Oyam were in Apac. adm1 has the old (GADM) district.
	crop_rotation is for the household: '_' intercrop, ';' next season, '#' another field.
	Fertilizer amounts are not reported. N, P and K are only known (0) for unfertilized fields.
	'Small red' and 'Improved' in the fertilizer column are varieties.
	Livestock numbers are in the long table.
	NOT PROCESSED
	harvest of intercropped fields: one amount per field, and it is not known for which crop
	varieties of intercropped fields: names such as 'local' or 'red' that could be of any of the crops
	a_b_general_2.csv: age of the household head if that is not the farmer (some errors, e.g. 488)
	c_livestock_feed files: monthly feed availability and its nutrition scores
	i_information_access files: sources of information
	j_nutrition_2.csv: months in which the food comes from the farm or from other sources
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
		carob_completion = 85,
		carob_LLM = "Claude Opus 5.6",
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
	f10 <- ff[basename(ff) == "d_labour_1.csv"]
	f11 <- ff[basename(ff) == "f_crop_production_2.csv"]
	f12 <- ff[basename(ff) == "h_labour_saving_tools_2.csv"]
	f13 <- ff[basename(ff) == "j_nutrition_2.csv"]

	r1 <- read.csv(f1, na.strings = c("", "NA"))
	r2 <- read.csv(f2, na.strings = c("", "NA"))
	r3 <- read.csv(f3, na.strings = c("", "NA"))
	r4 <- read.csv(f4, na.strings = c("", "NA"))
	r5 <- read.csv(f5, na.strings = c("", "NA"))
	r6 <- read.csv(f6, na.strings = c("", "NA"))
	r7 <- read.csv(f7, na.strings = c("", "NA"))
	r8 <- read.csv(f8, na.strings = c("", "NA"))
	r9 <- read.csv(f9, na.strings = c("", "NA"))
	r10 <- read.csv(f10, na.strings = c("", "NA"))
	r11 <- read.csv(f11, na.strings = c("", "NA"))
	r12 <- read.csv(f12, na.strings = c("", "NA"))
	r13 <- read.csv(f13, na.strings = c("", "NA"))

	# Standardize crop names; used for the fields, the rotations and the legumes
	clean_crop <- function(x) {
		x <- gsub("\\s+", " ", trimws(tolower(x)))
		x[grepl("sorghum", x)] <- "sorghum"
		x[grepl("millet", x)] <- "millet"
		x[grepl("rice", x)] <- "rice"
		x[grepl("sweet ?potato", x)] <- "sweetpotato"
		x[grepl("irish potato", x)] <- "potato"
		x[grepl("banana", x)] <- "banana"
		x[grepl("plantain", x)] <- "plantain"
		x[grepl("soy ?bean", x)] <- "soybean"
		x[grepl("bush bean|common bean|clim[b]?ing bean|^beans?$", x)] <- "common bean"
		x[grepl("ground ?nut", x)] <- "groundnut"
		x[grepl("^peas?$", x)] <- "pea"
		x[grepl("sunflower", x)] <- "sunflower"
		x[grepl("simsim|sesame", x)] <- "sesame"
		x[grepl("cabbage", x)] <- "cabbage"
		x[grepl("tomato", x)] <- "tomato"
		x[grepl("onion", x)] <- "onion"
		x[grepl("yam", x)] <- "yam"
		x[grepl("sukuma|kale", x)] <- "kale"
		x[grepl("egg ?plant", x)] <- "eggplant"
		x[grepl("passion", x)] <- "passion fruit"
		# dodo is the local name of a leafy amaranth
		x[x == "dodo"] <- "amaranth"
		x[x == "fruits"] <- "fruit"
		x[x == "vegetables"] <- "vegetable"
		x[x == "grass"] <- "pasture"
		x[x %in% c("", "trees")] <- NA
		x
	}
	bean_type <- function(x) {
		x <- tolower(x)
		ifelse(grepl("bush bean", x), "bush", ifelse(grepl("clim[b]?ing bean", x), "climbing", NA))
	}

	# a_b_general_1.csv: location and date
	site <- gsub("Palisa", "Pallisa", carobiner::fix_name(tolower(trimws(r1$action_site)), "title"))
	d1 <- data.frame(
		hhid = r1$farm_id,
		country = "Uganda",
		adm1 = carobiner::replace_values(site, c("Kibuku", "Kole", "Oyam"), c("Pallisa", "Apac", "Apac")),
		village = tolower(trimws(r1$village)),
		elevation = as.numeric(r1$gps_altitude),
		survey_year = r1$date_interview_yyyy,
		interview_date = sprintf("%04d-%02d-%02d", r1$date_interview_yyyy, r1$date_interview_mm, r1$date_interview_dd)
	)
	d1$location <- paste0(carobiner::fix_name(d1$village, "title"), ", ", site, " district")
	d1$location <- gsub("Tcb,", "TCB,", d1$location)

	geo <- data.frame(matrix(ncol = 5, byrow = TRUE, c(
		"hamurwa", -1, 29.8, 8000, NA,
		"nyamabale", -0.9575, 29.7897, 20000, "GeoNames, Kanungu town",
		"kashumurizi", -1.2486, 29.9900, 20000, "GeoNames, Kabale town",
		"kanshana", -1.2486, 29.9900, 20000, "GeoNames, Kabale town",
		"buseta 1", 1.0833, 33.7500, 3000, "GeoNames, Buseta village",
		"kituti", 1.0433, 33.7975, 15000, "GeoNames, Kibuku town",
		"omalingai", 1.1450, 33.7094, 20000, "GeoNames, Pallisa town",
		"odusai", 1.1450, 33.7094, 20000, "GeoNames, Pallisa town",
		"gamatui", 1.3292, 34.3864, 3000, "GeoNames, Gamatui parish",
		"pilat", 1.4008, 34.4503, 15000, "GeoNames, Kapchorwa town",
		"kapnyikew", 1.4008, 34.4503, 15000, "GeoNames, Kapchorwa town",
		"swenya", 1.4008, 34.4503, 15000, "GeoNames, Kapchorwa town",
		"atigumer", 2.2969, 32.7439, 25000, "GeoNames, Kole district",
		"te-akwar", 2.2969, 32.7439, 25000, "GeoNames, Kole district",
		"otwal tcb", 2.5469, 32.6706, 8000, "GeoNames, Otwal sub-county",
		"anyomoliech", 2.3811, 32.5006, 30000, "GeoNames, Oyam district"
	)))
	names(geo) <- c("village", "latitude", "longitude", "geo_uncertainty", "geo_source")
	geo[, 2:4] <- lapply(geo[, 2:4], as.numeric)
	# only Hamurwa has GPS coordinates; these are rounded to 0.1 degree
	geo$geo_from_source <- geo$village == "hamurwa"
	d1 <- merge(d1, geo, by = "village", all.x = TRUE)
	d1$village <- NULL

	# a_b_general_2.csv: demographics
	d2 <- data.frame(
		hhid = r2$farm_id,
		sex = carobiner::replace_values(r2$sex_farmer, c("M", "F"), c("male", "female")),
		age = as.numeric(r2$age_farmer),
		is_head = r2$farmer_head_hh == "Y",
		hh_size = as.numeric(r2$total_number_hh),
		hh_adult_women = r2$females_17_35 + r2$females_36_60,
		hh_adult_men = r2$males_17_35 + r2$males_36_60,
		hh_child_18 = r2$children_0_16,
		hh_elders = r2$females_over_60 + r2$males_over_60,
		education = tolower(r2$highest_education_hh)
	)
	d2$age[which(d2$age < 12)] <- NA

	# d_labour_1.csv
	d10 <- data.frame(
		hhid = r10$farm_id,
		hired_labour = r10$labour_hired == "Y",
		offfarm_worker = r10$working_on_other_people_fields == "Y"
	)

	# a_b_general_3.csv: income
	inc <- r3[which(toupper(r3$main_source_income_hh) == "Y"), ]
	inc$src <- gsub("remitttances", "remittances", tolower(inc$importance_agriculture_hh))
	d3 <- aggregate(src ~ farm_id, inc, \(x) paste(x, collapse = ";"))
	names(d3) <- c("hhid", "hh_income_source")
	r3$farm <- ifelse(r3$importance_agriculture_hh %in% c("Cropping", "Livestock"), r3$proportion_of_total_income, 0)
	inc <- aggregate(cbind(farm, proportion_of_total_income) ~ farm_id, r3, sum)
	inc <- inc[inc$proportion_of_total_income > 0, ]
	inc <- data.frame(hhid = inc$farm_id, farm_income_perc = round(100 * inc$farm / inc$proportion_of_total_income, 1))
	d3 <- merge(d3, inc, by = "hhid", all = TRUE)

	# f_crop_production_2.csv: constraints
	constraints <- tolower(trimws(gsub(" *\n+ *", ";", trimws(r11$production_constraints))))
	d11 <- data.frame(hhid = r11$farm_id, production_constraint = gsub("  +", " ", constraints))

	# h_labour_saving_tools_2.csv
	d12 <- aggregate(tool ~ farm_id, r12, \(x) paste(unique(tolower(trimws(x))), collapse = ";"))
	names(d12) <- c("hhid", "farm_implements")

	# j_nutrition_2.csv
	fs <- r13[r13$item == "Struggling to get sufficient food", ]
	mnt <- c("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sept", "oct", "nov", "dec")
	d13 <- data.frame(
		hhid = fs$farm_id,
		food_shortage_months = apply(fs[, mnt], 1, \(x) {
			if (all(is.na(x))) return(NA)
			if (!any(x == "Y", na.rm = TRUE)) return("none")
			paste(gsub("sept", "sep", mnt[which(x == "Y")]), collapse = ";")
		})
	)

	# c_livestock_composition.csv: long table
	lvs <- tolower(trimws(r4$livestock_type))
	dlong <- data.frame(
		hhid = r4$farm_id,
		animal = carobiner::replace_values(lvs,
			c("goats", "pigs", "ducks", "rabbits", "pigeons", "turkies", "improved dairy cows", "local dairy cows", "fattening cattle", "draught cattle"),
			c("goat", "pig", "duck", "rabbit", "pigeon", "turkey", "cattle", "cattle", "cattle", "cattle")),
		purpose = ifelse(grepl("dairy", lvs), "dairy", ifelse(grepl("fattening", lvs), "fattening", ifelse(grepl("draught", lvs), "draught", "unknown"))),
		breed_type = ifelse(grepl("improved", lvs), "improved", ifelse(grepl("local", lvs), "local", "unknown")),
		heads = as.numeric(r4$livestock_number)
	)
	dlong <- aggregate(heads ~ hhid + animal + purpose + breed_type, dlong, sum)

	# e_land_use_1.csv: farm size
	d5 <- data.frame(
		hhid = r5$farm_id,
		farmland = ifelse(r5$total_area_ha > 0, r5$total_area_ha, ifelse(r5$total_area_acre > 0, r5$total_area_acre * 0.4046863, NA))
	)

	# e_land_use_2.csv: crop rotation. A newline separates the crops within a season
	rot <- apply(r6[, c("season_1", "season_2", "season_3", "season_4")], 1, \(s) {
		x <- sapply(strsplit(s[!is.na(s)], "\n|,"), \(i) paste(unique(na.omit(clean_crop(i))), collapse = "_"))
		paste(x[x != ""], collapse = ";")
	})
	d6 <- data.frame(hhid = r6$farm_id, crop_rotation = rot)
	d6 <- aggregate(crop_rotation ~ hhid, d6[d6$crop_rotation != "", ], \(x) paste(unique(x), collapse = "#"))

	# f_crop_production_1.csv: fields
	fsize <- ifelse(r7$size_acres > 0, r7$size_acres * 0.4046863, NA)

	harvest <- as.numeric(r7$harvest_amount_kg)
	harvest[harvest == 0 & is.na(r7$weight_unit)] <- NA
	# implausible, see notes
	harvest[paste(r7$farm_id, r7$field) %in% c("BL_UG010 1", "BL_UG314 2", "BL_UG067 3")] <- NA

	ft <- tolower(r7$min_fert_type)
	# varieties
	ft[ft %in% c("small red", "improved")] <- NA
	ft <- sapply(strsplit(ft, ", *"), \(x) {
		x <- carobiner::replace_values(x,
			c("n", "dap", "dak", "npk", "npk 17:17:17", "can", "super grow", "bk"),
			c("none", "DAP", "DAP", "NPK", "NPK", "CAN", "Super Grow", "unknown"), must_have = FALSE)
		if (anyNA(x)) NA else paste(x, collapse = ";")
	})
	fused <- ft != "none"
	no_fert <- ifelse(fused, NA, 0)

	manager <- function(x) {
		x <- tolower(x)
		# "KG" and "Kagondo" (a banana variety) are from other columns
		x[x %in% c("kg", "kagondo")] <- NA
		x
	}

	fields <- data.frame(
		hhid = r7$farm_id,
		field_id = as.character(r7$field),
		field_size = fsize,
		field_distance = as.numeric(r7$walking_distance_min),
		harvest = harvest,
		varieties = tolower(gsub(" *(\n|,| {3,})+ *", ";", trimws(r7$varieties))),
		fertilizer_used = fused,
		fertilizer_type = ft,
		fertilizer_amount = no_fert,
		N_fertilizer = no_fert,
		P_fertilizer = no_fert,
		K_fertilizer = no_fert,
		OM_used = r7$organic_input_applied == "Y",
		inoculated = r7$inoculant_applied == "Y",
		crop_manager = manager(r7$field_managed_by),
		sale_manager = manager(r7$harvest_sale_decided_by)
	)

	# one row for each crop in a field
	d7 <- lapply(1:4, \(i) {
		x <- r7[[paste0("crop_", i)]]
		share <- r7[[paste0("crop_", i, "_rel_share")]]
		share[share == "Maize"] <- NA
		data.frame(fields, rec = 1:nrow(r7), crop = clean_crop(x), variety_type = bean_type(x), share = as.numeric(share))
	})
	d7 <- do.call(rbind, d7)
	d7 <- d7[!is.na(d7$crop), ]
	d7 <- d7[!duplicated(d7[, c("rec", "crop")]), ]
	ncrops <- table(d7$rec)
	d7$intercropped <- as.vector(ncrops[as.character(d7$rec)]) > 1
	all_crops <- split(d7$crop, d7$rec)
	d7$intercrops <- mapply(\(crop, rec) paste(setdiff(all_crops[[rec]], crop), collapse = ";"), d7$crop, as.character(d7$rec))
	d7$intercrops[!d7$intercropped] <- NA
	d7$intercrop_fraction <- ifelse(d7$intercropped, d7$share / 100, NA)
	# varieties are given for the field. In intercropped fields, only use the names that clearly belong to one of the crops
	d7$variety <- ifelse(d7$intercropped, NA, d7$varieties)
	known <- c(
		"maize" = "^(longe?|dh10|dk|h[a-z]* ?[56]1|61[34]|six 14|pana and kenyan)",
		"common bean" = "^(tanzania|kanyebwa|sugar 31|kaw[ou]la|kingume|kasabule|rushare|kagondo|mubano|taso|nambale|k20|(small|black|yellow) beans)",
		"soybean" = "^(nam ?[12]|maksoy)",
		"cassava" = "^nigeria",
		"groundnut" = "^(serenut|red beauty)",
		"sunflower" = "^(mukwano|sypra)",
		"potato" = "^(rwashaki|rutuku)",
		"sweetpotato" = "^rwabafuruki",
		"sorghum" = "^(serena|epurepu)",
		"banana" = "^(nakitembu|mbwaziluma)",
		"pea" = "^kishanka",
		"cabbage" = "^gloria"
	)
	for (crop in names(known)) {
		i <- which(d7$intercropped & d7$crop == crop)
		d7$variety[i] <- sapply(strsplit(d7$varieties[i], ";"), \(x) {
			x <- unique(grep(known[crop], trimws(x), value = TRUE))
			if (length(x) == 0) NA else paste(x, collapse = ";")
		})
	}
	d7$varieties <- NULL
	d7$share <- NULL

	# g_legume_utilisation_1.csv
	d8 <- data.frame(
		hhid = r8$farm_id,
		crop = clean_crop(r8$crop),
		crop_production = r8$total_production_farm,
		crop_amount_sold = r8$amount_for_sale,
		crop_amount_consumed = r8$amount_for_hh,
		crop_amount_labour = r8$amount_for_payment_food_hired_lab,
		crop_amount_seed = r8$amount_kept_seed_planting
	)
	d8 <- aggregate(. ~ hhid + crop, d8, sum, na.action = na.pass)

	# g_legume_utilisation_3.csv
	perc <- r9[, c("perc_fed_to_livestock", "perc_mulched", "perc_burnt", "perc_sold", "perc_other")]
	use <- c("fed to livestock", "mulched", "burned", "sold", "other")
	d9 <- data.frame(
		hhid = r9$farm_id,
		crop = clean_crop(r9$legume),
		residue_use = apply(perc, 1, \(x) paste(use[x > 0], collapse = ";"))
	)
	d9 <- d9[d9$residue_use != "", ]
	d9 <- aggregate(residue_use ~ hhid + crop, d9, \(x) paste(unique(unlist(strsplit(x, ";"))), collapse = ";"))

	d <- merge(d7, d8, by = c("hhid", "crop"), all = TRUE)
	d <- merge(d, d9, by = c("hhid", "crop"), all.x = TRUE)

	# yield of sole crops
	d$yield <- ifelse(d$intercropped, NA, d$harvest / d$field_size)
	# yield of intercropped legumes: household production over the area of all its fields with that legume
	area <- aggregate(field_size ~ hhid + crop, d, sum, na.action = na.pass)
	names(area)[3] <- "crop_area"
	d <- merge(d, area, by = c("hhid", "crop"), all.x = TRUE)
	i <- which(d$intercropped & !is.na(d$crop_production))
	d$yield[i] <- (d$crop_production / d$crop_area)[i]
	d$crop_area <- d$rec <- d$harvest <- NULL

	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "sorghum", "millet", "rice")] <- "grain"
	d$yield_part[d$crop %in% c("common bean", "soybean", "groundnut", "pea", "coffee", "cotton", "sesame", "sunflower")] <- "seed"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato")] <- "roots"
	d$yield_part[d$crop %in% c("potato", "yam")] <- "tubers"
	d$yield_part[d$crop %in% c("tomato", "pumpkin", "eggplant", "banana", "plantain", "passion fruit")] <- "fruit"
	d$yield_part[d$crop %in% c("cabbage", "kale")] <- "leaves"
	d$yield_part[d$crop == "onion"] <- "bulbs"
	d$yield_part[is.na(d$yield)] <- NA
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)

	d <- merge(d1, d, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, d3, by = "hhid", all.x = TRUE)
	d <- merge(d, d5, by = "hhid", all.x = TRUE)
	d <- merge(d, d6, by = "hhid", all.x = TRUE)
	d <- merge(d, d10, by = "hhid", all.x = TRUE)
	d <- merge(d, d11, by = "hhid", all.x = TRUE)
	d <- merge(d, d12, by = "hhid", all.x = TRUE)
	d <- merge(d, d13, by = "hhid", all.x = TRUE)

	# the household is the unit of the survey
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
