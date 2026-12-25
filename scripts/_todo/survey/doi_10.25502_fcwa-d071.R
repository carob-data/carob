# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# farmer_role: role of the farmer in the N2Africa project (e.g. lead or satellite farmer)
# inputs_received: inputs received from the project in the first season with the project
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

"N2Africa impact survey - Malawi, 2013

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	The unit of the fertilizer amounts is not given. They were used as kg per field.
	Many fields (e.g. 0.01 ha) are so small that rounding makes the yield very uncertain.
	The harvest and the fields are for the 2012-2013 season by assumption; the source does not say it.
	Most fertilized maize and tobacco has two fertilizers and only the total amount, so that N, P and K are not known.
	The grades of the 'NPK' and of the D compounds are not given.
"

notes <- "
	There is one row for each crop in a field. Yield is the harvest of the crop divided by the size of the whole field.
	The yield is only given for sole crops, and for the intercrops with separate amounts.
	Some intercrops have only a total harvest. If the farm production of these crops (d_crop_production_use.csv) adds up
	to that total, and they are not in another field, the farm production was used as the harvest.
	The yield is NA for single crops that have only a part of the field (e.g. 'Beans (10%)'), because the area is unknown,
	and for fields with a size of zero.
	Not used because implausible: legume yields above 5000 kg/ha, cereals above 8500 kg/ha,
	tobacco, cotton and sunflower above 6000 kg/ha, and other crops above 60000 kg/ha.
	IS_MAL089 has the same fields and the same production of each crop as IS_MAL090 and was not used.
	IS_MAL108 field 1 has 286 kg of groundnut (110 kg of Nsinjiro and 176 kg of Chalimbana).
	Fertilizer rates above 1000 kg/ha were not used.
	Fields without a fertilizer type and with an amount of zero are unfertilized.
	Chitowe is the 23:21:0+4S basal fertilizer. N, P and K were computed for 23:21:0+4S, urea, CAN (26% N), TSP
	and Sympal (0-23-15), if it is the only fertilizer.
	Varieties of intercrops are only given if the name clearly belongs to one of the crops.
	Ground beans are bambara groundnut, chimanga is maize and mtedza is groundnut. 'Barley' is Burley tobacco.
	The GPS coordinates are rounded to 0.1 degree. The minus sign of the latitudes was added.
	Ten farms in Salima have a latitude of 14.7 or 14.8 but the altitude of the lake shore (about 500 m); these were
	changed to 13.7 and 13.8. The longitude of IS_MAL174 (34.7) is 33.7.
	Households with missing or wrong coordinates (IS_MAL011, 043, 044, 151, 167) got the median of the district.
	crop_rotation is for the household: '_' intercrop, ';' next season, '#' another field. In the source, '-' separates the
	fields, and there is a column for each season.
	The crop amounts (production, sales, etc.) are for the household, and repeated if there are several fields.
	Livestock numbers are in the long table.
	NOT PROCESSED
	harvest of intercropped fields: one amount per field, and it is not known for which crop
	a_general_2.csv and a_general_4.csv: education of the household head, most valuable assets
	b_inputs_1.csv and b_inputs_2.csv: varieties, training, inputs of the second season and from other organisations
	c_land_holding_management.csv: where seed and fertilizer were obtained, fallow
	d_crop_production_use.csv: total production of crops that the household has no field with
	e_changes_production_use.csv and e_changes_area_in_last_4_years.csv: reasons for changes (free text)
	e_changes_legume_grain_process.csv: products made of the legumes
	e_legumes_produced_4_years_ago.csv: varieties and inputs four years ago
	f_nutrition_1 to 4: sources of food, how often legumes are eaten, dishes and comments
"

	uri <- "doi:10.25502/fcwa-d071"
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
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 85
	)

	f1 <- ff[basename(ff) == "a_general_1.csv"]
	f2 <- ff[basename(ff) == "a_general_2.csv"]
	f3 <- ff[basename(ff) == "a_general_3.csv"]
	f4 <- ff[basename(ff) == "a_general_5.csv"]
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

	# this household has the same fields and production as IS_MAL090
	r1 <- r1[r1$farm_id != "IS_MAL089", ]
	r7 <- r7[r7$farm_id != "IS_MAL089", ]

	# Standardize crop names; used for the fields, the rotations and the legumes
	clean_crop <- function(x) {
		x <- gsub("\\s+", " ", trimws(gsub("[()]", " ", tolower(x))))
		x[grepl("^sweet", x)] <- "sweetpotato"
		x[grepl("^(irish )?potato", x)] <- "potato"
		x[grepl("^soy (groundnuts|ground nuts)", x)] <- "groundnut"
		x[grepl("^soy|^soay", x)] <- "soybean"
		x[grepl("^ground ?beans?", x)] <- "bambara groundnut"
		x[grepl("^[gb]r?o+u?o?n?[dst]?n?d?u?n?t?s? ?[nu]+t?s?|^mtedza", x)] <- "groundnut"
		x[grepl("^beans?( |$)", x)] <- "common bean"
		x[grepl("^co[wp][ pw]*e", x)] <- "cowpea"
		x[grepl("^(pi|pe|oi)[ge]+i?o", x)] <- "pigeon pea"
		x[grepl("^ma?i?nz|^maize|^mia?z|^mazie|^chima", x)] <- "maize"
		x[grepl("^cas+a?va", x)] <- "cassava"
		x[grepl("^sun ?fl", x)] <- "sunflower"
		x[grepl("^tob+ac+", x)] <- "tobacco"
		x[x %in% c("", "n/a", "na", "n a", "c", "ma")] <- NA
		x
	}
	split_crops <- function(s) {
		if (is.na(s)) return(NULL)
		x <- clean_crop(gsub("[0-9]+ ?%?|%", "", unlist(strsplit(tolower(s), "/|,|\\+| and "))))
		x[!is.na(x)]
	}

	# a_general_1.csv: location and date
	district <- carobiner::fix_name(trimws(r1$action_site), "title")
	lat <- -r1$gps_latitude
	lon <- r1$gps_longitude
	i <- which(district == "Salima" & lat < -14.6 & lon < 34.5)
	lat[i] <- lat[i] + 1
	lon[r1$farm_id == "IS_MAL174"] <- 33.7
	# these are far from the other farms in the district, and at another altitude
	wrong <- is.na(lat) | r1$farm_id %in% paste0("IS_MAL", c("011", "043", "044", "151"))
	lat[wrong] <- lon[wrong] <- NA
	med <- function(x) round(median(x, na.rm = TRUE), 1)
	d1 <- data.frame(
		hhid = r1$farm_id,
		country = "Malawi",
		adm1 = district,
		location = carobiner::fix_name(trimws(tolower(r1$village)), "title"),
		longitude = ifelse(wrong, ave(lon, district, FUN = med), lon),
		latitude = ifelse(wrong, ave(lat, district, FUN = med), lat),
		# Lake Malawi is at about 475 m
		elevation = ifelse(r1$gps_altitude > 450, r1$gps_altitude, NA),
		geo_from_source = !wrong,
		# rounded to 0.1 degree
		geo_uncertainty = ifelse(wrong, 30000, 8000),
		geo_source = ifelse(wrong, "median of the other households in the district", NA),
		interview_date = sprintf("%04d-%02d-%02d", r1$date_interview_yyyy, r1$date_interview_mm, r1$date_interview_dd),
		survey_year = r1$date_interview_yyyy
	)

	# a_general_2.csv: demographics
	education <- tolower(trimws(r2$highest_education_hh))
	education[grepl("^sec", education)] <- "secondary"
	education[grepl("^tert", education)] <- "tertiary"
	education[grepl("^no ", education)] <- "none"
	d2 <- data.frame(
		hhid = r2$farm_id,
		sex = carobiner::replace_values(toupper(r2$sex_farmer), c("M", "F"), c("male", "female")),
		age = as.numeric(r2$age_farmer),
		is_head = r2$farmer_head_hh == "Y",
		hh_size = as.numeric(r2$total_number_hh),
		hh_adult_women = r2$females_17_35 + r2$females_36_60,
		hh_adult_men = r2$males_17_35 + r2$males_36_60,
		hh_child_18 = r2$children_0_16,
		hh_elders = r2$females_over_60 + r2$males_over_60,
		education = education,
		farmer_role = tolower(trimws(r2$role_farmer_n2africa)),
		hired_labour = toupper(r2$hired_labour_outside_hh) == "Y",
		offfarm_worker = toupper(r2$work_on_other_people_fields) == "Y"
	)
	d2$age[which(d2$age < 12)] <- NA
	d2$hh_size[which(d2$hh_size == 0)] <- NA
	i <- which(rowSums(d2[, c("hh_adult_women", "hh_adult_men", "hh_child_18", "hh_elders")]) == 0)
	d2[i, c("hh_adult_women", "hh_adult_men", "hh_child_18", "hh_elders")] <- NA

	# a_general_3.csv: income
	r3$src <- trimws(tolower(r3$importance_agriculture_hh))
	r3$src[r3$src == "remitttances"] <- "remittances"
	inc <- r3[which(toupper(r3$main_source_income_hh) == "Y" & !is.na(r3$src)), ]
	d3 <- aggregate(src ~ farm_id, inc, \(x) paste(unique(x), collapse = ";"))
	names(d3) <- c("hhid", "hh_income_source")
	r3$farm <- ifelse(r3$src %in% c("cropping", "livestock"), r3$proportion_of_total_income, 0)
	inc <- aggregate(cbind(farm, proportion_of_total_income) ~ farm_id, r3, sum)
	inc <- inc[inc$proportion_of_total_income > 0, ]
	inc <- data.frame(hhid = inc$farm_id, farm_income_perc = round(100 * inc$farm / inc$proportion_of_total_income, 1))
	d3 <- merge(d3, inc, by = "hhid", all = TRUE)

	# a_general_4.csv: livestock, long table
	x <- tolower(trimws(r4$livestock_type))
	animal <- rep(NA_character_, length(x))
	animal[grepl("goat", x)] <- "goat"
	animal[grepl("cattle", x)] <- "cattle"
	animal[grepl("sheep", x)] <- "sheep"
	animal[grepl("^pigs?$", x)] <- "pig"
	animal[grepl("chicken", x)] <- "chicken"
	animal[grepl("duck", x)] <- "duck"
	animal[grepl("pigeon|pegion|dove", x)] <- "pigeon"
	animal[grepl("guinea", x)] <- "guinea fowl"
	animal[grepl("rab+it|hare", x)] <- "rabbit"
	dlong <- data.frame(
		hhid = r4$farm_id,
		animal = animal,
		purpose = ifelse(grepl("beef", x), "beef", ifelse(grepl("dairy", x), "dairy", ifelse(grepl("oxen", x), "draught", "unknown"))),
		heads = as.numeric(r4$livestock_number)
	)
	dlong <- dlong[dlong$hhid %in% r1$farm_id, ]
	dlong <- aggregate(heads ~ hhid + animal + purpose, dlong, sum)

	# b_inputs_1.csv
	x <- tolower(r5$mineral_fertiliser_season_1)
	inp <- cbind(
		ifelse(is.na(r5$legume_varieties_1_season_1) | r5$legume_varieties_1_season_1 == "N/A" | grepl("^specify", tolower(r5$legume_varieties_1_season_1)), NA, "legume seed"),
		ifelse(grepl("sympal", x), "sympal", NA),
		ifelse(grepl("npk|23[:;]21", x), "NPK", NA),
		ifelse(grepl("com|super.d", x), "D-compound", NA),
		ifelse(grepl("tsp|stp|super triph", x), "TSP", NA),
		ifelse(grepl("urea", x), "urea", NA),
		ifelse(grepl("can", x), "CAN", NA),
		ifelse(grepl("^inn?oc|^y", tolower(r5$inoculants_season_1)), "inoculant", NA))
	d5 <- data.frame(hhid = r5$farm_id, inputs_received = apply(inp, 1, \(x) paste(na.omit(x), collapse = ";")))
	d5 <- d5[d5$inputs_received != "", ]

	# c_land_holding_management.csv: farm size and crop rotation
	d6 <- data.frame(hhid = r6$farm_id, farmland = as.numeric(r6$farm_size_ha))
	d6$farmland[which(d6$farmland == 0)] <- NA
	rot <- sapply(1:2, \(k) {
		s <- r6[, paste0("crop_rotation_", k, "_season_", 1:4)]
		apply(s, 1, \(i) {
			i <- gsub(" *,?-+ *$", "", trimws(i[!(is.na(i) | toupper(i) == "N/A")]))
			x <- lapply(strsplit(i, ",?-"), \(j) sapply(j, \(v) paste(unique(split_crops(v)), collapse = "_")))
			# only if all seasons have the same number of fields
			if (length(x) == 0 || length(unique(lengths(x))) != 1) return("")
			x <- do.call(rbind, x)
			if (any(x == "")) return("")
			paste(apply(x, 2, paste, collapse = ";"), collapse = "#")
		})
	})
	d6$crop_rotation <- apply(rot, 1, \(x) paste(x[x != ""], collapse = "#"))
	d6$crop_rotation[d6$crop_rotation == ""] <- NA

	# d_crop_production_use.csv
	r8$crop <- clean_crop(r8$crop)
	amount <- lapply(r8[, c("total_production_farm", "amount_for_sale", "amount_for_hh", "amount_for_payment_food_hired_lab", "amount_kept_seed_planting")], \(x) {
		x[which(toupper(trimws(x)) %in% c("NO RECORDS", "NONE", "NOT GRADED YET"))] <- NA
		as.numeric(x)
	})
	d8 <- data.frame(r8$farm_id, r8$crop, amount)
	names(d8) <- c("hhid", "crop", "crop_production", "crop_amount_sold", "crop_amount_consumed", "crop_amount_labour", "crop_amount_seed")
	d8 <- aggregate(. ~ hhid + crop, d8, sum, na.action = na.pass)

	# c_land_holding_management_2.csv: fields
	r7$harvest_amount[r7$farm_id == "IS_MAL108" & r7$field == 1] <- "286"
	crops <- lapply(r7$crops_grown, split_crops)
	n <- lengths(crops)
	shares <- lapply(regmatches(r7$crops_grown, gregexpr("[0-9]+", r7$crops_grown)), \(x) as.numeric(x) / 100)
	# a total or "900 (Maize), 50 (Beans)"; the crops can be in another order than in crops_grown
	total <- as.numeric(ifelse(grepl("^[0-9.]+$", r7$harvest_amount), r7$harvest_amount, NA))
	labels <- lapply(regmatches(r7$harvest_amount, gregexpr("[a-zA-Z][a-zA-Z ]+", gsub("kg", "  ", r7$harvest_amount))), clean_crop)
	amounts <- lapply(regmatches(r7$harvest_amount, gregexpr("[0-9.]+", r7$harvest_amount)), as.numeric)
	harv <- lapply(1:nrow(r7), \(i) {
		if (n[i] == 1 && !is.na(total[i])) return(total[i])
		x <- labels[[i]][!is.na(labels[[i]])]
		if (n[i] < 2 || length(x) != length(amounts[[i]])) return(rep(NA_real_, n[i]))
		amounts[[i]][match(crops[[i]], x)]
	})
	size <- ifelse(r7$size_ha > 0, r7$size_ha, NA)

	x <- tolower(trimws(r7$min_fert_type))
	x[is.na(x)] <- ""
	compound <- grepl("com[a-z]*d|super.?d", x)
	# Chitowe is 23:21:0+4S
	basal <- grepl("[12][13][:;]21[:;][01]|chitowe", x)
	ft <- cbind(
		ifelse(grepl("npk", x) & !basal, "NPK", NA),
		ifelse(basal, "NPKS", NA),
		ifelse(compound, "D-compound", NA),
		ifelse(grepl("ure", x), "urea", NA),
		ifelse(grepl("can", x), "CAN", NA),
		ifelse(grepl("sympa", x), "sympal", NA),
		ifelse(grepl("tsp|stp|triphosphate", x), "TSP", NA),
		ifelse(grepl("cotton|super compound", x), "unknown", NA)
	)
	ftype <- apply(ft, 1, \(x) paste(na.omit(x), collapse = ";"))
	stopifnot(all(ftype != "" | x %in% c("", "n/a", "none", "n")))
	famount <- as.numeric(r7$min_fert_amount)
	famount[which(famount < 0)] <- NA
	ftype[ftype == ""] <- ifelse(famount[ftype == ""] > 0, "unknown", "none")
	fused <- ftype != "none"
	rate <- famount / size
	# a type, but no amount
	rate[fused & famount == 0] <- NA
	rate[which(!fused)] <- 0
	# implausible; see notes
	rate[which(rate > 1000)] <- NA

	# NA for unknown grades and for combinations of fertilizers
	grade <- data.frame(
		type = c("NPKS", "urea", "CAN", "sympal", "TSP", "none"),
		N = c(0.23, 0.46, 0.26, 0, 0, 0),
		P = c(0.21 / 2.29, 0, 0, 0.23 / 2.29, 0.1923, 0),
		K = c(0, 0, 0, 0.15 / 1.2051, 0, 0),
		S = c(0.04, 0, 0, 0.04, 0.02, 0)
	)
	k <- match(ftype, grade$type)

	fields <- data.frame(
		hhid = r7$farm_id,
		field_id = make.unique(paste(r7$farm_id, r7$field), sep = "_"),
		field_size = size,
		varieties = r7$varieties,
		fertilizer_used = fused,
		fertilizer_type = ftype,
		fertilizer_amount = rate,
		N_fertilizer = rate * grade$N[k],
		P_fertilizer = rate * grade$P[k],
		K_fertilizer = rate * grade$K[k],
		S_fertilizer = rate * grade$S[k],
		OM_used = toupper(r7$organic_input_applied) == "Y",
		inoculated = toupper(r7$inoculant_applied) == "Y",
		total = total
	)
	# a few households have several fields without a number (0)
	fields$field_id <- gsub(".* ", "", fields$field_id)

	# one row for each crop in a field
	d7 <- fields[rep(1:nrow(fields), n), ]
	d7$crop <- unlist(crops)
	d7$intercropped <- rep(n > 1, n)
	d7$intercrops <- unlist(lapply(crops[n > 0], \(x) sapply(seq_along(x), \(i) paste(x[-i], collapse = ";"))))
	d7$intercrops[!d7$intercropped] <- NA
	share <- unlist(lapply(which(n > 0), \(i) if (length(shares[[i]]) == n[i]) shares[[i]] else rep(NA, n[i])))
	d7$intercrop_fraction <- ifelse(d7$intercropped & share < 1, share, NA)
	d7$harvest <- unlist(harv)

	# intercrops with only a total harvest; see notes
	d7 <- merge(d7, d8[, c("hhid", "crop", "crop_production")], by = c("hhid", "crop"), all.x = TRUE)
	n_crop <- ave(rep(1, nrow(d7)), d7$hhid, d7$crop, FUN = sum)
	production <- ifelse(n_crop == 1, d7$crop_production, NA)
	i <- which(d7$intercropped & !is.na(d7$total))
	k <- paste(d7$hhid, d7$field_id)[i]
	ok <- abs(ave(production[i], k, FUN = sum) / d7$total[i] - 1) < 0.02
	d7$harvest[i[which(ok)]] <- production[i[which(ok)]]
	d7$crop_production <- NULL

	# single crops with a part of a field
	part <- fields[n == 1 & sapply(shares, \(s) length(s) > 0 && sum(s) < 1), ]
	i <- !d7$intercropped & paste(d7$hhid, d7$field_id) %in% paste(part$hhid, part$field_id)
	d7$yield <- ifelse(i, NA, d7$harvest / d7$field_size)
	d7$yield[which(d7$yield == 0)] <- NA
	d7$intercropped[i] <- NA

	# varieties are given for the field. In intercropped fields, only use the names that clearly belong to one of the crops
	v <- gsub("n/a", "", gsub("\\s+", " ", tolower(d7$varieties)))
	v <- gsub("[0-9]+ ?%|\\([^)]*\\)?|\\(?hybrid\\)|local (variety|varieties|maize)", " ", gsub("local (variety|varieties|maize)", "local", v))
	v <- gsub("dk ?c? ?([0-9])", "dk\\1", gsub("sc ?([4-7])", "sc \\1", gsub("seed.?co\\.?", "seed co", v)))
	v <- gsub("sufdan", "sudan", gsub("sudan ?1", "sudan 1", gsub("cg&", "cg7", gsub("barley", "burley", v))))
	v <- gsub("mk?halatsona|mkhalatsonga|khalatsonga", "mkhalatsonga", gsub("napirira", "napilira", gsub("kholophether|kholopethe", "kholophethe", gsub("msinjiro", "nsinjiro", v))))
	v <- strsplit(v, " ?(,|&|/) ?| and ")
	v <- lapply(v, \(x) unique(trimws(x[!(trimws(x) %in% c("", "not given", "hybrid", "."))])))
	known <- list(
		"maize" = "^(sc [4-7]|dk[0-9]|dk$|dekalb|deekalb|seed co|pannar|phb|phg|mh ?[0-9]|zm621|kanyani|mkango|njobvu|demeter|opv demeter|bantam)",
		"common bean" = "^(nanyati|khol?ophe|kalima|maluwa|n?k?amaluwa|napilira|phalombe|kayera)",
		"soybean" = "^(makwacha|nasoko|tikolo[lr]e|solit|osc?pera)",
		"groundnut" = "^(cg7|nsinjiro|chalimbana|kamlomo|chitala|manipinta|malipinta|makuluni)",
		"cowpea" = "^(sudan|it ?82|it16|nseula)",
		"tobacco" = "^(burley|banket)",
		"cotton" = "^(albar|zimbabwe)"
	)
	all_known <- paste(unlist(known), collapse = "|")
	d7$variety <- sapply(1:nrow(d7), \(i) {
		x <- v[[i]]
		crop <- d7$crop[i]
		own <- if (is.null(known[[crop]])) character(0) else grep(known[[crop]], x, value = TRUE)
		# for a sole crop, also the other names, but not the varieties of another crop
		if (isFALSE(d7$intercropped[i])) own <- unique(c(own, x[!grepl(all_known, x)]))
		if (length(own) == 0 || all(is.na(own))) NA else paste(own, collapse = ";")
	})
	d7$varieties <- d7$harvest <- d7$total <- NULL

	legumes <- c("common bean", "soybean", "groundnut", "bambara groundnut", "cowpea", "pigeon pea")
	cereals <- c("maize", "sorghum", "millet", "rice")
	limit <- ifelse(d7$crop %in% legumes, 5000, ifelse(d7$crop %in% cereals, 8500,
		ifelse(d7$crop %in% c("tobacco", "cotton", "sunflower"), 6000, 60000)))
	d7$yield[which(d7$yield > limit)] <- NA

	# e_changes_production_use_2.csv
	kg <- tolower(r10$yield_unit_4_years_ago) %in% c("kg", "kgs")
	d10 <- data.frame(
		hhid = r10$farm_id,
		crop = clean_crop(gsub("local variety|new variety|-.*", "", tolower(r10$crop))),
		crop_production_past = ifelse(kg, r10$yield_amount_4_years_ago, NA),
		crop_area_past = r10$legume_area_4_years_ago_ha
	)
	d10 <- aggregate(. ~ hhid + crop, d10, sum, na.action = na.pass)

	# e_changes_legume_haulm_process.csv
	use <- tolower(r9$haulm_use_now)
	use <- cbind(
		ifelse(grepl("anima|livestock", use), "fed to livestock", NA),
		ifelse(grepl("compost", use), "compost", NA),
		ifelse(grepl("manure|organ", use) & !grepl("compost", use), "manure", NA),
		ifelse(grepl("soda|chidulo", use), "cooking soda", NA),
		ifelse(grepl("fuel", use), "fuel", NA),
		ifelse(grepl("relish", use), "food", NA)
	)
	d9 <- data.frame(hhid = r9$farm_id, crop = clean_crop(gsub(" (haulm|lea).*", "", tolower(r9$legume_haulm_type))), residue_use = apply(use, 1, \(x) paste(na.omit(x), collapse = ";")))
	d9 <- d9[d9$residue_use != "", ]
	d9 <- aggregate(residue_use ~ hhid + crop, d9, \(x) paste(unique(unlist(strsplit(x, ";"))), collapse = ";"))

	# f_nutrition_1.csv
	fs <- r11[r11$item == "Struggling to get sufficient food", ]
	mnt <- c("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sept", "oct", "nov", "dec")
	d11 <- data.frame(
		hhid = fs$farm_id,
		food_shortage_months = apply(fs[, mnt], 1, \(x) {
			if (all(is.na(x))) return(NA)
			if (!any(toupper(x) == "Y", na.rm = TRUE)) return("none")
			paste(gsub("sept", "sep", mnt[which(toupper(x) == "Y")]), collapse = ";")
		})
	)

	d <- merge(d7, d8, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d9, by = c("hhid", "crop"), all.x = TRUE)
	d <- merge(d, d10, by = c("hhid", "crop"), all.x = TRUE)

	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% cereals] <- "grain"
	d$yield_part[d$crop %in% c(legumes, "sunflower")] <- "seed"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato")] <- "roots"
	d$yield_part[d$crop == "potato"] <- "tubers"
	d$yield_part[d$crop == "cotton"] <- "bolls"
	d$yield_part[d$crop %in% c("tobacco", "cabbage")] <- "leaves"
	d$yield_part[d$crop == "tomato"] <- "fruit"
	d$yield_part[is.na(d$yield)] <- NA
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)

	d <- merge(d1, d, by = "hhid")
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
