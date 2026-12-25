# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# farmer_role: role of the farmer in the N2Africa project (lead or satellite farmer)
# inputs_received: inputs received from the project
# crop_production: production of this crop by the household (kg)
# crop_production_past: production of this crop by the household four years before the survey (kg)
# crop_area_past: area of this crop four years before the survey (ha)
# crop_amount_consumed: amount of the crop used as food by the household (kg)
# crop_amount_labour: amount of the crop used as payment (food) for hired labour (kg)
# crop_amount_seed: amount of the crop kept as seed (kg)
# farm_income_perc: part of the household income that comes from crops and livestock (%)
# offfarm_worker: does a household member work on land of other people?
# residue_use: what the residue (haulms) of the crop is used for
# food_shortage_months: months in which the household struggles to get sufficient food

carob_script <- function(path) {

"N2Africa impact survey - Mozambique, 2013

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	The unit of the fertilizer amounts is not given. They were used as kg per field.
	The grade of the NPK fertilizer is not given, so that N, P and K are not known for most fertilized fields.
	The harvest and the fields are for the 2012-2013 season by assumption; the source does not say it.
	For most fields without inoculant the question was not answered; inoculated is then NA.
"

notes <- "
	There is one row for each crop in a field. Yield is the harvest of the field divided by its size.
	The yield is only given for sole crops, and for the intercrops with separate amounts.
	The crop amounts (production, sales, etc.) are for the household, and repeated if there are several fields.
	Varieties of intercrops are only given if the name clearly belongs to one of the crops.
	The harvest of IS_MOZ348 field 3 (25050 kg on 0.25 ha) is 250 kg, the soybean production of the farm.
	The harvests of IS_MOZ280 fields 5 (soybean) and 6 (cabbage) were swapped. The farm production shows that.
	Not used because implausible: 10000 kg of soybean on 1 ha (IS_MOZ307 field 1).
	The past area of IS_MOZ144 (250 ha) and IS_MOZ161 (700 ha) were also not used.
	Twelve fields have the harvest in the column with the unit (IS_MOZ055 to 058, and 202).
	IS_MOZ296 field 1 is maize and common bean. It has two varieties, two amounts and that production.
	Fields without a fertilizer type and with an amount of zero are unfertilized.
	The month of six interviews (e.g. September) was changed to June, as for the others in the same village and day.
	The latitude of Vorra (-1.7) is -15.7, and that of Chikuizo (-52) is that of Chiquizo.
	The longitude of one farm in Mecutamala (33.5) is 39.5, and one latitude in Chimbua (-14.5) is -19.5.
	Murimo, Muripa and Namurequele (Gurue) had the coordinates of Angonia; these were not used.
	The GPS coordinates are rounded to 0.1 degree.
	education_years is for the head of the household.
	crop_rotation is for the household: '_' intercrop, ';' next season, '#' another field.
	Livestock numbers are in the long table.
	NOT PROCESSED
	harvest of intercropped fields: one amount per field, and it is not known for which crop
	varieties of intercropped fields: names such as 'local' that could be of any of the crops
	b_inputs_2.csv: inputs and training from other organisations
	c_land_holding_management.csv: where seed and fertilizer were obtained, fallow
	d_crop_production_use.csv: total production of crops that the household has no field with
	e_changes_production_use.csv and e_changes_area_in_last_4_years.csv: reasons for changes (free text)
	e_changes_legume_grain_process.csv: products made of the legumes
	e_legumes_produced_4_years_ago.csv: varieties and inputs four years ago
	f_nutrition_1 to 4: sources of food, how often legumes are eaten, dishes and comments
"

	uri <- "doi:10.25502/r6mn-jn95"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Mitchelle Njukuya",
		carob_date = "2026-07-09",
		carob_completion = 90,
		carob_LLM = "Claude Opus 5.6",
		carob_effort = 5
	)

	f1 <- ff[basename(ff) == "a_general_1.csv"]
	f2 <- ff[basename(ff) == "a_general_2.csv"]
	f3 <- ff[basename(ff) == "a_general_3.csv"]
	f4 <- ff[basename(ff) == "a_general_4.csv"]
	f5 <- ff[basename(ff) == "b_inputs_1.csv"]
	f6 <- ff[basename(ff) == "c_land_holding_management.csv"]
	f7 <- ff[basename(ff) == "c_land_holding_management_2.csv"]
	f8 <- ff[basename(ff) == "d_crop_production_use.csv"]
	f9 <- ff[basename(ff) == "e_changes_legume_haulm_process.csv"]
	f10 <- ff[basename(ff) == "e_changes_production_use_2.csv"]
	f11 <- ff[basename(ff) == "f_nutrition_1.csv"]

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

	# Standardize crop names; used for the fields, the rotations and the legumes
	clean_crop <- function(x) {
		x <- gsub("\\s+", " ", trimws(tolower(x)))
		x[grepl("^butter", x)] <- "lima bean"
		x[grepl("^com+[ou]?n?|^coomon|^beans?$", x)] <- "common bean"
		x[grepl("^c?so[iy]a? ?be|^soy|^syb", x)] <- "soybean"
		x[grepl("^cow ?pea", x)] <- "cowpea"
		x[grepl("^p[ie]g", x)] <- "pigeon pea"
		x[grepl("^gr?[ou]+u?n?d|^amendoim", x)] <- "groundnut"
		x[grepl("^sesa|^gergelim", x)] <- "sesame"
		x[grepl("^sunfl", x)] <- "sunflower"
		x[grepl("^sh?or?g", x)] <- "sorghum"
		x[grepl("^potato", x)] <- "potato"
		x[grepl("^tobac|^snuff", x)] <- "tobacco"
		x[grepl("^milho|^mize|^maize", x)] <- "maize"
		x[grepl("cabbage", x)] <- "cabbage"
		x[grepl("^onion", x)] <- "onion"
		x[x == "manihot"] <- "cassava"
		x[x == "tomatoes"] <- "tomato"
		x[x == "coton"] <- "cotton"
		x[x == "boer bean"] <- "faba bean"
		x[x %in% c("", "n", "na", "haulms", "yes", "y")] <- NA
		x
	}
	split_crops <- function(s) {
		if (is.na(s)) return(NULL)
		s <- gsub("maize soybean", "maize,soybean", gsub("soybeancowpea", "soybean,cowpea", tolower(s)))
		s <- gsub("[0-9.]+ ?%", "", s)
		x <- unique(clean_crop(unlist(strsplit(s, ",|/|\\+| - | and | ana | e "))))
		x[!is.na(x)]
	}

	# a_general_1.csv: location and date
	site <- carobiner::fix_name(tolower(trimws(r1$action_site)), "title")
	site[which(site == "Angonnia")] <- "Angonia"
	village <- carobiner::fix_name(gsub("\\s+", " ", tolower(trimws(r1$village))), "title")
	village[grepl("^(Chi|Xin)deque$", village)] <- "Chindeque"
	village[grepl("^Murr?im", village)] <- "Murrimo"
	village[grepl("^Pissi", village)] <- "Pissi-1"
	village[grepl("^[UVW]or+a$", village)] <- "Uorra"
	village[grepl("^Marr?asse$", village)] <- "Marrasse"
	village[grepl("^Mah?u[hl][uw]?w?a$", village)] <- gsub("Muhula", "Mahula", village[grepl("^Mah?u[hl][uw]?w?a$", village)])
	village <- carobiner::replace_values(village,
		c("Niza", "Massacumbira", "Chicuizo", "Chikuizo", "Chikuzo", "Chiquiso", "Chimbue", "Chimbuwa", "Muhuwa", "Muhula", "Muiane", "Chissesse"),
		c("Nisa", "Mussacumbira", "Chiquizo", "Chiquizo", "Chiquizo", "Chiquizo", "Chimbua", "Chimbua", "Mahuwa", "Mahula", "Muiwane", "Chicesse"))
	# places that are entered as the district or province
	site[which(site == "Chimbuwa")] <- "Angonia"
	site[which(site == "Chindeque")] <- "Tsangano"
	site[is.na(site) & village == "Muripa"] <- "Gurue"
	stopifnot(!anyNA(site))

	lat <- r1$gps_latitude_dec
	lon <- r1$gps_longitude_dec
	lat[r1$farm_id == "IS_MOZ041"] <- -15.7
	lat[which(lat == -52)] <- -19.6
	lat[which(site == "Sussundenga" & lat == -14.5)] <- -19.5
	lon[which(site == "Mogovolas" & lon < 34)] <- 39.5
	wrong <- site == "Gurue" & lon < 35
	lat[which(wrong)] <- lon[which(wrong)] <- NA
	i <- is.na(lat) | is.na(lon)
	lat[i] <- lon[i] <- NA
	month <- ifelse(r1$date_interview_mm %in% c(3, 5, 7, 9), 6, r1$date_interview_mm)

	d1 <- data.frame(
		hhid = r1$farm_id,
		country = "Mozambique",
		adm1 = carobiner::replace_values(site,
			c("Sussundenga", "Gondola", "Mogovolas", "Gurue", "Angonia", "Tsangano"),
			c("Manica", "Manica", "Nampula", "Zambezia", "Tete", "Tete")),
		adm2 = site,
		location = village,
		longitude = lon,
		latitude = lat,
		elevation = ifelse(r1$gps_altitude > 5000 | wrong, NA, r1$gps_altitude),
		geo_from_source = !i,
		# rounded to 0.1 degree
		geo_uncertainty = 8000,
		geo_source = NA_character_,
		interview_date = ifelse(is.na(month), "2013", sprintf("2013-%02d-%02d", month, r1$date_interview_dd)),
		survey_year = r1$date_interview_yyyy
	)
	# missing coordinates: the village, the village in another survey, or the district
	med <- function(x) median(x, na.rm = TRUE)
	key <- paste(d1$adm2, d1$location)
	vlat <- ave(d1$latitude, key, FUN = med)
	vlon <- ave(d1$longitude, key, FUN = med)
	dlat <- ave(d1$latitude, d1$adm2, FUN = med)
	dlon <- ave(d1$longitude, d1$adm2, FUN = med)
	hwdb <- "median of the households in the village in doi:10.25502/hwdb-p578"
	geo <- data.frame(matrix(ncol = 5, byrow = TRUE, c(
		"Fonte", -14.8, 34.5, 15000, hwdb,
		"Mankhoma", -14.8, 34.5, 20000, "median of the households in Fonte Boa in doi:10.25502/hwdb-p578",
		"Micolongo", -14.7, 34.4, 10000, hwdb,
		"Lizulo", -14.85, 34.35, 15000, hwdb,
		"Nangoly", -14.8, 34.3, 10000, hwdb,
		"Mepenha", -14.8, 34.3, 10000, hwdb,
		"Murrimo", -15.2, 36.5, 15000, hwdb,
		"Namurequele", -15.2, 36.5, 15000, hwdb,
		"Ruace", -14.9158, 36.3528, 10000, "GeoNames, Ruace"
	)))
	geo[, 2:4] <- lapply(geo[, 2:4], as.numeric)
	k <- match(ifelse(grepl("Fonte", d1$location), "Fonte", gsub(" .*", "", d1$location)), geo[, 1])
	i <- !d1$geo_from_source
	src <- ifelse(!is.na(vlat), "median of the other households in the village", ifelse(is.na(k), "median of the other households in the district", geo[k, 5]))
	unc <- ifelse(!is.na(vlat), 10000, ifelse(is.na(k), 40000, geo[k, 4]))
	la <- ifelse(!is.na(vlat), vlat, ifelse(is.na(k), dlat, geo[k, 2]))
	lo <- ifelse(!is.na(vlat), vlon, ifelse(is.na(k), dlon, geo[k, 3]))
	d1$latitude[i] <- la[i]
	d1$longitude[i] <- lo[i]
	d1$geo_uncertainty[i] <- unc[i]
	d1$geo_source[i] <- src[i]
	# there are no coordinates for Tsangano
	i <- is.na(d1$latitude)
	d1$latitude[i] <- -14.8
	d1$longitude[i] <- 34.5
	d1$geo_uncertainty[i] <- 30000
	d1$geo_source[i] <- "median of the households in Tsangano in doi:10.25502/hwdb-p578"

	# a_general_2.csv: demographics
	d2 <- data.frame(
		hhid = r2$farm_id,
		sex = carobiner::replace_values(r2$sex_farmer, c("M", "F"), c("male", "female")),
		age = ifelse(r2$age_farmer > 0, r2$age_farmer, NA),
		is_head = r2$farmer_head_hh == "Y",
		hh_size = ifelse(r2$total_number_hh > 0, r2$total_number_hh, NA),
		hh_child_18 = r2$children_0_16,
		hh_adult_women = r2$females_17_35 + r2$females_36_65,
		hh_adult_men = r2$males_17_35 + r2$males_36_65,
		hh_elder_women = r2$females_over_65,
		hh_elder_men = r2$males_over_65,
		education_years = r2$highest_education_head_hh,
		farmer_role = ifelse(grepl("^No role", r2$role_farmer_n2africa), "none", tolower(r2$role_farmer_n2africa)),
		hired_labour = r2$hired_labour_outside_hh == "Y",
		offfarm_worker = r2$work_on_other_people_fields == "Y"
	)
	v <- c("hh_child_18", "hh_adult_women", "hh_adult_men", "hh_elder_women", "hh_elder_men")
	d2[which(rowSums(d2[, v]) == 0), v] <- NA

	# a_general_3.csv: income
	r3$src <- gsub("remitttances", "remittances", trimws(tolower(r3$importance_agriculture_hh)))
	r3$src[r3$src == "machamba"] <- "cropping"
	# a house and a bicycle
	r3 <- r3[!(r3$src %in% c("casa", "bicicleta")), ]
	inc <- r3[r3$main_source_income_hh == "Y", ]
	d3 <- aggregate(src ~ farm_id, inc, \(x) paste(unique(x), collapse = ";"))
	names(d3) <- c("hhid", "hh_income_source")
	r3$farm <- ifelse(r3$src %in% c("cropping", "livestock"), r3$proportion_of_total_income, 0)
	inc <- aggregate(cbind(farm, proportion_of_total_income) ~ farm_id, r3, sum)
	inc <- inc[inc$proportion_of_total_income > 0, ]
	inc <- data.frame(hhid = inc$farm_id, farm_income_perc = round(100 * inc$farm / inc$proportion_of_total_income, 1))
	d3 <- merge(d3, inc, by = "hhid", all = TRUE)

	# a_general_4.csv: livestock, long table
	dlong <- data.frame(
		hhid = r4$farm_id,
		animal = carobiner::replace_values(trimws(tolower(r4$livestock_type)),
			c("goats", "chickens", "pigeons", "ducks", "pigs", "rabit"),
			c("goat", "chicken", "pigeon", "duck", "pig", "rabbit"), must_have = FALSE),
		heads = as.numeric(r4$livestock_number)
	)
	dlong <- aggregate(heads ~ hhid + animal, dlong, sum)

	# b_inputs_1.csv; the inputs are sometimes in another column
	seasons <- c("legume_varieties_1", "legume_varieties_2", "material_non_legumes", "mineral_fertiliser", "organic_inputs", "inoculants")
	x <- r5[, c(paste0(seasons, "_season_1"), paste0(seasons, "_season_2"))]
	x[is.na(x)] <- ""
	fert <- tolower(paste(x$mineral_fertiliser_season_1, x$mineral_fertiliser_season_2, x$organic_inputs_season_1, x$organic_inputs_season_2, x$material_non_legumes_season_1))
	seed <- x$legume_varieties_1_season_1 != "" | x$legume_varieties_1_season_2 != ""
	inoc <- x$inoculants_season_1 != "" | x$inoculants_season_2 != "" | grepl("inoculant", fert)
	inp <- cbind(
		ifelse(seed, "legume seed", NA),
		ifelse(grepl("npk", fert), "NPK", NA),
		ifelse(grepl("urea|ureia", fert), "urea", NA),
		ifelse(grepl("ssp|super", fert), "SSP", NA),
		ifelse(grepl("(^| )p( |$)|phosphori?um|(^| )phosphorus", gsub("super phosphorus", "", fert)), "P fertilizer", NA),
		ifelse(grepl("cal", fert), "lime", NA),
		ifelse(inoc, "inoculant", NA)
	)
	d5 <- data.frame(hhid = r5$farm_id, inputs_received = apply(inp, 1, \(x) paste(na.omit(x), collapse = ";")))
	d5$inputs_received[d5$inputs_received == ""] <- ifelse(r5$received_inputs_n2africa[d5$inputs_received == ""] == "N", "none", NA)

	# c_land_holding_management.csv: farm size and crop rotation
	d6 <- data.frame(hhid = r6$farm_id, farmland = ifelse(r6$farm_size_ha > 0, r6$farm_size_ha, NA))
	rot <- sapply(1:2, \(k) {
		s <- r6[, paste0("crop_rotation_", k, "_season_", 1:4)]
		apply(s, 1, \(i) {
			x <- sapply(i[!is.na(i)], \(j) paste(split_crops(j), collapse = "_"))
			paste(x[x != ""], collapse = ";")
		})
	})
	d6$crop_rotation <- apply(rot, 1, \(x) paste(unique(x[x != ""]), collapse = "#"))
	d6$crop_rotation[d6$crop_rotation == ""] <- NA

	# c_land_holding_management_2.csv: fields
	id <- paste(r7$farm_id, r7$field)
	harv <- r7$harvest_amount
	# the harvest is in the column with the unit
	i <- is.na(harv) & grepl("^[0-9.]+$", r7$weight_unit)
	harv[i] <- r7$weight_unit[i]
	harv[id == "IS_MOZ348 3"] <- 250
	i <- match(c("IS_MOZ280 5", "IS_MOZ280 6"), id)
	harv[i] <- harv[rev(i)]
	harv[id == "IS_MOZ307 1"] <- NA
	r7$crops_grown[id == "IS_MOZ296 1"] <- "maize, common bean"
	# fields with an amount for each crop
	harv <- lapply(regmatches(harv, gregexpr("[0-9.]+", harv)), as.numeric)

	x <- tolower(trimws(r7$min_fert_type))
	ft <- cbind(
		ifelse(grepl("npk", x), "NPK", NA),
		ifelse(grepl("urea|ureia", x), "urea", NA),
		ifelse(grepl("ssp|super", x), "SSP", NA),
		ifelse(x %in% "p", "unknown", NA)
	)
	ftype <- apply(ft, 1, \(x) paste(na.omit(x), collapse = ";"))
	stopifnot(all(ftype != "" | is.na(r7$min_fert_type)))
	ftype[ftype == "" & r7$min_fert_amount > 0] <- "unknown"
	ftype[ftype == ""] <- "none"
	fused <- ftype != "none"

	size <- ifelse(r7$size_ha > 0, r7$size_ha, NA)
	rate <- ifelse(fused, r7$min_fert_amount / size, 0)
	# a type, but no amount
	rate[fused & r7$min_fert_amount == 0] <- NA
	grade <- data.frame(
		type = c("urea", "SSP", "none"),
		N = c(0.46, 0, 0),
		P = c(0, 0.0874, 0),
		K = 0
	)
	# NA for NPK, unknown, and combinations of fertilizers
	k <- match(ftype, grade$type)

	varieties <- gsub("\\s+", " ", trimws(tolower(r7$varieties)))
	varieties <- gsub(" ?(,|&|/| and | ana ) ?", ";", varieties)
	fields <- data.frame(
		hhid = r7$farm_id,
		field_id = as.character(r7$field),
		field_size = size,
		varieties = varieties,
		fertilizer_used = fused,
		fertilizer_type = ftype,
		fertilizer_amount = rate,
		N_fertilizer = rate * grade$N[k],
		P_fertilizer = rate * grade$P[k],
		K_fertilizer = rate * grade$K[k],
		OM_used = r7$organic_input_applied == "Y",
		inoculated = r7$inoculant_applied == "Y"
	)

	# one row for each crop in a field
	crops <- lapply(r7$crops_grown, split_crops)
	shares <- regmatches(r7$crops_grown, gregexpr("[0-9.]+(?= ?%)", r7$crops_grown, perl = TRUE))
	n <- lengths(crops)
	stopifnot(all(n > 0))
	d7 <- fields[rep(1:nrow(fields), n), ]
	d7$crop <- unlist(crops)
	d7$intercropped <- rep(n > 1, n)
	d7$intercrops <- unlist(lapply(crops, \(x) sapply(x, \(i) paste(setdiff(x, i), collapse = ";"))))
	d7$intercrops[!d7$intercropped] <- NA
	d7$intercrop_fraction <- unlist(lapply(seq_along(n), \(i) if (n[i] > 1 && length(shares[[i]]) == n[i]) as.numeric(shares[[i]]) / 100 else rep(NA, n[i])))
	crop_harvest <- unlist(lapply(seq_along(n), \(i) if (length(harv[[i]]) == n[i]) harv[[i]] else rep(NA, n[i])))
	d7$yield <- crop_harvest / d7$field_size

	# varieties; in intercropped fields, only use the names that clearly belong to one of the crops
	known <- c(
		"maize" = "^(pan |matuba|manica|sussuma|malawiano)",
		"common bean" = "^(catarina|kaki)",
		"cowpea" = "^it ?1[68]",
		"soybean" = "^(santa|safari|storm|serenade|tgx)",
		"groundnut" = "^(nametil|mamane)"
	)
	v <- strsplit(d7$varieties, ";")
	d7$variety <- sapply(seq_along(v), \(i) {
		x <- trimws(v[[i]])
		x <- gsub("^pan(nar)? ?([0-9])", "pan \\2", x)
		x <- gsub("^it ([0-9])", "it\\1", x)
		x[grepl("^l ?o[ck][ao]l", x)] <- "local"
		x[grepl("santa\\)?$|^sana$", x)] <- "santa"
		x[grepl("^safar", x)] <- "safari"
		x[grepl("^storme?$", x)] <- "storm"
		x[grepl("^(sar|ser)[ae]?na|^seren|^serema", x)] <- "serenade"
		x[grepl("^[ck]at[ar]*r?ina", x)] <- "catarina"
		x[grepl("^(caqui|kaki)", x)] <- "kaki"
		x[grepl("^unk", x)] <- NA
		if (d7$intercropped[i]) {
			x <- if (d7$crop[i] %in% names(known)) grep(known[d7$crop[i]], x, value = TRUE)
		}
		x <- unique(x[!is.na(x) & x != ""])
		if (length(x) == 0) NA else paste(carobiner::fix_name(x, "title"), collapse = ";")
	})
	d7$variety <- gsub("Pan ", "PAN ", gsub("It1", "IT1", gsub("Tgx", "TGx", d7$variety)))
	d7$varieties <- NULL

	# d_crop_production_use.csv
	amount <- r8[, c("total_production_farm", "amount_for_sale", "amount_for_hh", "amount_for_payment_food_hired_lab", "amount_kept_seed_planting")]
	# the letter O
	amount$amount_for_hh <- as.numeric(gsub("O", "0", amount$amount_for_hh))
	d8 <- data.frame(r8$farm_id, clean_crop(r8$crop), amount)
	names(d8) <- c("hhid", "crop", "crop_production", "crop_amount_sold", "crop_amount_consumed", "crop_amount_labour", "crop_amount_seed")
	d8 <- aggregate(. ~ hhid + crop, d8, sum, na.action = na.pass)

	# e_changes_legume_haulm_process.csv
	use <- tolower(r9$haulm_use_now)
	use <- cbind(
		ifelse(grepl("feed|animal", use), "fed to livestock", NA),
		ifelse(grepl("fert|incorp|adub|organic", use), "soil fertilization", NA),
		ifelse(grepl("compos", use), "compost", NA),
		ifelse(grepl("keep on farm", use), "left in the field", NA),
		ifelse(grepl("sale", use), "sold", NA)
	)
	hc <- lapply(gsub(" ?(the )?ha?ulms?", "", r9$legume_haulm_type), split_crops)
	d9 <- data.frame(hhid = rep(r9$farm_id, lengths(hc)), crop = unlist(hc), residue_use = rep(apply(use, 1, \(x) paste(na.omit(x), collapse = ";")), lengths(hc)))
	d9 <- d9[d9$residue_use != "", ]
	d9 <- aggregate(residue_use ~ hhid + crop, d9, \(x) paste(unique(unlist(strsplit(x, ";"))), collapse = ";"))

	# e_changes_production_use_2.csv
	past <- r10$yield_amount_4_years_ago
	past[!(tolower(r10$yield_unit_4_years_ago) %in% "kg")] <- NA
	area <- r10$legume_area_4_years_ago_ha
	area[area == 0 | area > 100] <- NA
	d10 <- data.frame(hhid = r10$farm_id, crop = clean_crop(r10$crop), crop_production_past = past, crop_area_past = area)
	d10 <- aggregate(. ~ hhid + crop, d10, sum, na.action = na.pass)

	# f_nutrition_1.csv
	fs <- r11[r11$item == "Struggling to get sufficient food", ]
	mnt <- c("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sept", "oct", "nov", "dec")
	d11 <- data.frame(
		hhid = fs$farm_id,
		food_shortage_months = apply(fs[, mnt], 1, \(x) {
			if (all(is.na(x))) return(NA)
			if (!any(x == "Y", na.rm = TRUE)) return("none")
			paste(gsub("sept", "sep", mnt[which(x == "Y")]), collapse = ";")
		})
	)

	d <- merge(d7, d8, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d9, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d10, by = c("hhid", "crop"), all.x = TRUE)

	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% c("maize", "sorghum", "rice")] <- "grain"
	d$yield_part[d$crop %in% c("common bean", "lima bean", "faba bean", "soybean", "groundnut", "cowpea", "pigeon pea", "sesame", "sunflower")] <- "seed"
	d$yield_part[d$crop == "cassava"] <- "roots"
	d$yield_part[d$crop == "potato"] <- "tubers"
	d$yield_part[d$crop == "cotton"] <- "bolls"
	d$yield_part[d$crop %in% c("tobacco", "cabbage", "lettuce")] <- "leaves"
	d$yield_part[d$crop %in% c("onion", "garlic")] <- "bulbs"
	d$yield_part[d$crop == "tomato"] <- "fruit"
	stopifnot(!anyNA(d$yield_part))
	d$yield_part[is.na(d$yield)] <- NA
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)

	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, d3, by = "hhid", all.x = TRUE)
	d <- merge(d, d5, by = "hhid", all.x = TRUE)
	d <- merge(d, d6, by = "hhid", all.x = TRUE)
	d <- merge(d, d11, by = "hhid", all.x = TRUE)

	# the household is the unit of the survey
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
