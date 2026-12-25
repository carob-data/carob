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

carob_script <- function(path) {

"N2Africa Baseline Survey - Ethiopia, 2014

'N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project. 

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.'
"

issues <- "
	Most intercropped fields have one harvest amount, and the source does not say for which crop.
	BS_ET011_LPLM and BS_ET012_LPLM are different households, but their fields and harvests are the same.
	Sixteen interviews in Boricha are dated March 2013, the others March 2014; 2013 may be an error.
	The coordinates are rounded to 0.1 degree.
	Many fields are very small, so that rounding of the field size makes the yield uncertain.
"

notes <- "
	There is one row for each crop in a field.
	The yield of sole crops is the harvest of the field divided by its size.
	The yield of intercrops and of crops in a part of a field is the harvest of the crop, if given, divided by the size. Otherwise it is the household
	production of the crop (g_legume_utilisation_1.csv) divided by the area of all fields with that crop.
	Fields with crops in separate parts, such as 'teff(1timad) and grasspea(0.5)', have the size of the part (1 timad = 0.25 ha).
	BS_ET100_HMLP_V2M5 is a copy of BS_ET093_HMHP_V2M49 (same household, fields, livestock and answers) and was removed.
	A harvest of 99999.99 kg is a missing value. The amount is then in the local unit; 1 quintal (kuntal) is 100 kg.
	In Sinana, the harvest in quintal was used if the amount in kg did not match it (e.g. '20 quintal' and 20000 kg).
	In almost 80 fields in Boricha the values are in the wrong columns, for example the harvest under 'field_managed_by'. These were moved.
	Harvests of zero (crop lost, or not harvested yet) are NA.
	Harvests in donkey carts, chinet, zirba, bags or numbers are NA because the weight is not known.
	Not used because implausible: yields above 5000 kg/ha for legumes and oil crops, above 10000 kg/ha for cereals,
	above 60000 kg/ha for enset, sugarcane, roots, tubers and banana, and above 20000 kg/ha for other crops.
	Field sizes of zero, or that do not match the size in timad (e.g. 75 ha and 3 timad), were computed from the size in m2.
	Legume production below 20 kg in Sinana is in quintal, because the amounts sold and consumed add up to 100 times as much.
	Kocho is a product of enset. Haricot bean (HB), 'bean' and 'hr-relay' are common bean.
	Fields with only 'solo cropping' or 'relay' as crop name were removed, as were fallow, grazing and rented land.
	Varieties of intercrops are only given if the name clearly belongs to one of the crops.
	Fertilizer amounts are not reported. N, P and K are only known (0) for unfertilized fields.
	Coordinates that are missing are the median of the woreda in this dataset. That was also done for 20 households in
	Boricha with a latitude of 7.4, 7.5 or 9, because the others in the same villages are at 6.9 or 7.0.
	There are no coordinates for Enemay, and the center of the woreda was used.
	crop_rotation is for the household: '_' intercrop, ';' next season, '#' another field.
	Crop amounts (production, sales, etc.) are for the household, and repeated if there are several fields with the crop.
	Livestock numbers are in the long table. Zero persons in all age classes and zero ages are missing values.
	NOT PROCESSED
	harvest of intercropped fields: one amount per field, and it is not known for which crop
	stratum in the household id (e.g. HPLM: high potential, low market access); the codes are not explained
	a_b_general_4.csv: most valuable assets
	c_livestock_feed_avail_score, c_livestock_last_year, c_livestock_nutrition_score: livestock feed
	d_labour_2.csv, h_labour_saving_tools: delayed activities and tools of the household, not linked to a field
	g_legume_utilisation_2.csv, i_information_access: processing, marketing and information sources (free text)
	j_nutrition_1.csv and j_nutrition_3.csv: legumes in the diet
"

	uri <- "doi:10.25502/a1qc-3b87/d"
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

	f1 <- ff[basename(ff) == "a_b_general_1.csv"]
	f2 <- ff[basename(ff) == "a_b_general_2.csv"]
	f3 <- ff[basename(ff) == "a_b_general_3.csv"]
	f4 <- ff[basename(ff) == "c_livestock_composition.csv"]
	f5 <- ff[basename(ff) == "d_labour_1.csv"]
	f6 <- ff[basename(ff) == "e_land_use_1.csv"]
	f7 <- ff[basename(ff) == "e_land_use_2.csv"]
	f8 <- ff[basename(ff) == "f_crop_production_1.csv"]
	f9 <- ff[basename(ff) == "f_crop_production_2.csv"]
	f10 <- ff[basename(ff) == "g_legume_utilisation_1.csv"]
	f11 <- ff[basename(ff) == "g_legume_utilisation_3.csv"]
	f12 <- ff[basename(ff) == "j_nutrition_2.csv"]

	r1 <- read.csv(f1, na.strings = c("", "NA"))
	r2 <- read.csv(f2, na.strings = c("", "NA"))
	r3 <- read.csv(f3, na.strings = c("", "NA"))
	r4 <- read.csv(f4, na.strings = c("", "NA"))
	r5 <- read.csv(f5, na.strings = c("", "NA"))
	r6 <- read.csv(f6, na.strings = c("", "NA"))
	r7 <- read.csv(f7, na.strings = c("", "NA"))
	# text, because many values are in the wrong column
	r8 <- read.csv(f8, colClasses = "character", na.strings = NULL)
	r9 <- read.csv(f9, na.strings = c("", "NA"))
	r10 <- read.csv(f10, na.strings = c("", "NA", "."), strip.white = TRUE)
	r11 <- read.csv(f11, na.strings = c("", "NA"))
	r12 <- read.csv(f12, na.strings = c("", "NA"))

	# regular expressions for the crop names; used for the fields, the rotations and the legumes
	crops <- c(
		"soybean" = "so[yb]+[ae]*b?e*a",
		"groundnut" = "gr[ound]+t? ?nut|g\\. nut|oundnut",
		"faba bean" = "fab+a+ ?bea",
		"grass pea" = "grass? *pea?",
		"chickpea" = "chic[kp]* ?pea",
		"pea" = "field+ ?pea",
		"common bean" = "har[iy ]*co[a-z]*[ ,]*[by]*e?a?|hai?r?c[a-z]*[ ,]*b?e?a?|hb|hr-relay|\\bcb\\b|bean",
		"lentil" = "lent[ei]l",
		"finger millet" = "fing[a-z]* m|dagusa",
		"maize" = "ma[iz]+e",
		"sorghum" = "sorg|gumsor",
		"teff" = "tef|^fte",
		"durum wheat" = "durum wheat",
		"wheat" = "wheat|\\bweat|heatw",
		"barley" = "ba[ir]*[le]*[iy]",
		"enset" = "ens?et|kocho",
		"sesame" = "sesame",
		"coffee" = "coff[ea]+",
		"khat" = "cha?t|catt",
		"rice" = "rice",
		"fenugreek" = "abi?sh",
		"noug" = "noug|niger",
		"flax" = "linseed",
		"chili pepper" = "pep+er|paper",
		"sugarcane" = "sug[a-z]* ?c",
		"pineapple" = "annanas",
		"sweetpotato" = "swe[ea]t ?p",
		"potato" = "potato",
		"kale" = "kale",
		"avocado" = "avocado",
		"banana" = "ba?nana",
		"cabbage" = "cab+[ae]g",
		"garlic" = "garlic",
		"mango" = "mango",
		"papaya" = "papaya",
		"eucalyptus" = "eucalyptus"
	)
	# the crops in a string. Values without a crop (such as "solo cropping" or "fallow") give nothing
	find_crops <- function(s) {
		s <- tolower(s)
		x <- regmatches(s, gregexpr(paste(crops, collapse = "|"), s))[[1]]
		unique(vapply(x, \(i) names(crops)[which(sapply(crops, grepl, i))[1]], ""))
	}

	# a_b_general_1.csv: location and date
	site <- carobiner::fix_name(tolower(trimws(gsub("\\(.*", "", r1$action_site))), "title")
	d1 <- data.frame(
		hhid = r1$farm_id,
		country = "Ethiopia",
		adm1 = carobiner::replace_values(site, c("Enemay", "Pawe", "Sinana", "Boricha"),
			c("Amhara", "Benshangul-Gumaz", "Oromia", "Southern Nations, Nationalities")),
		adm2 = carobiner::replace_values(site, c("Enemay", "Pawe", "Sinana", "Boricha"),
			c("Misraq Gojjam", "Metekel", "Bale", "Sidama")),
		adm3 = carobiner::replace_values(site, "Pawe", "Pawe Special"),
		location = gsub("\\s+", " ", tolower(trimws(r1$village))),
		longitude = r1$gps_longitude_dec,
		latitude = r1$gps_latitude_dec,
		elevation = r1$gps_altitude_dec,
		# only the year is known in Pawe
		interview_date = ifelse(r1$date_interview_mm %in% 1:12,
			sprintf("%04d-%02d-%02d", r1$date_interview_yyyy, r1$date_interview_mm, r1$date_interview_dd), r1$date_interview_yyyy),
		survey_year = r1$date_interview_yyyy
	)
	# different spellings of the same village
	d1$location <- gsub("^y+irba.*", "Yirba Gangesso", d1$location)
	d1$location <- gsub("^c[hirkqco]+ wacho", "Chiriko Wacho", d1$location)
	d1$location <- gsub("^cheniko wacho", "Cheniko Wacho", d1$location)
	d1$location <- gsub("^d[ei]l+a ?a?[ir]+e?f.*|^cirqo arifee", "Dilla Arfe", d1$location)
	d1$location <- gsub("^sa[a-z]* ?challa", "Sadamo Challa", d1$location)
	d1$location <- gsub("^shall?o$", "Shalo", d1$location)
	d1$location <- gsub("^sh[ae]w[ae]de", "Shewade", d1$location)
	d1$location <- gsub("^welt[ae]'i berisa$", "Welta'i Berisa", d1$location)
	d1$location <- gsub("^hisu", "Hisu", d1$location)
	d1$location <- gsub("^ad+s?is+ alem", "Addis Alem", d1$location)
	d1$location <- gsub("^densa.*", "Densa Enekora", d1$location)
	d1$location <- gsub("^(en?i?d[eh]?s|enekerker).*", "Endeshignit Enekerkir", d1$location)
	d1$location <- gsub("^w[a-z]+ d[a-z]+$", "Woyinam Deligolima", d1$location)
	d1$location <- gsub("-? ?(gote|berber)", "-\\1", gsub("^v ?-? ?", "V-", gsub("v-51", "V-51", d1$location)))
	d1$interview_date <- gsub("-00$|-NA$", "", d1$interview_date)
	d1$interview_date[which(d1$survey_year < 2000)] <- NA
	d1$survey_year[which(d1$survey_year < 2000)] <- NA
	# the altitude of Ethiopia is below 4550 m; Pawe is a lowland
	d1$elevation[which(d1$elevation < 0 | d1$elevation > 4550 | (site == "Pawe" & d1$elevation > 2000))] <- NA
	# Boricha is south of 7.2 degrees N; the other households in the same villages are at 6.9 or 7.0
	wrong <- site == "Boricha" & d1$latitude > 7.2
	d1$geo_from_source <- d1$longitude > 0 & d1$latitude > 0 & !wrong
	d1$geo_from_source[is.na(d1$geo_from_source)] <- FALSE
	d1$geo_uncertainty <- ifelse(d1$geo_from_source, 8000, 30000)
	d1$geo_source <- ifelse(d1$geo_from_source, NA, "median of the other households in the woreda")
	d1[!d1$geo_from_source, c("longitude", "latitude")] <- NA
	d1$longitude <- ifelse(d1$geo_from_source, d1$longitude, ave(d1$longitude, site, FUN = \(x) median(x, na.rm = TRUE)))
	d1$latitude <- ifelse(d1$geo_from_source, d1$latitude, ave(d1$latitude, site, FUN = \(x) median(x, na.rm = TRUE)))
	i <- site == "Enemay"
	d1$longitude[i] <- 38.1744
	d1$latitude[i] <- 10.5010
	d1$geo_uncertainty[i] <- 25000
	d1$geo_source[i] <- "GADM 4.1, center of the woreda"

	# a_b_general_2.csv: demographics
	d2 <- data.frame(
		hhid = r2$farm_id,
		sex = carobiner::replace_values(r2$sex_farmer, c("M", "F"), c("male", "female")),
		age = r2$age_farmer,
		is_head = r2$farmer_head_hh == "Y",
		hh_size = r2$total_number_hh,
		hh_adult_women = r2$females_17_35 + r2$females_36_60,
		hh_adult_men = r2$males_17_35 + r2$males_36_60,
		# some households have the children by sex
		hh_child_18 = pmax(r2$children_0_16, r2$females_0_16 + r2$males_0_16, na.rm = TRUE),
		hh_elders = r2$females_over_60 + r2$males_over_60,
		education = tolower(trimws(r2$highest_education_hh))
	)
	d2$age[which(d2$age < 12)] <- NA
	i <- which(rowSums(d2[, c("hh_adult_women", "hh_adult_men", "hh_child_18", "hh_elders")]) == 0)
	d2[i, c("hh_adult_women", "hh_adult_men", "hh_child_18", "hh_elders")] <- NA
	d2$hh_size[which(d2$hh_size == 0)] <- NA

	# a_b_general_3.csv: income
	src <- gsub("remitttances", "remittances", tolower(trimws(r3$importance_agriculture_hh)))
	i <- which(r3$main_source_income_hh == "Y")
	d3 <- aggregate(list(hh_income_source = src[i]), list(hhid = r3$farm_id[i]), \(x) paste(x, collapse = ";"))
	farm <- src %in% c("cropping", "livestock", "bee keeping", "honey bee", "livestock fattening and selling", "fattening")
	inc <- aggregate(cbind(farm = r3$proportion_of_total_income * farm, total = r3$proportion_of_total_income),
		list(hhid = r3$farm_id), sum, na.rm = TRUE)
	inc <- inc[inc$total > 0, ]
	inc$farm_income_perc <- round(100 * inc$farm / inc$total, 1)
	d3 <- merge(d3, inc[, c("hhid", "farm_income_perc")], by = "hhid", all = TRUE)

	# c_livestock_composition.csv: long table
	animal <- tolower(trimws(r4$livestock_type))
	animal <- ifelse(grepl("cow|cattle|cal[fv]|h[ei]+f|oxen|bull|tija", animal), "cattle", animal)
	animal <- ifelse(grepl("^do", animal), "donkey", ifelse(grepl("^ho", animal), "horse", animal))
	dlong <- data.frame(
		hhid = r4$farm_id,
		animal = carobiner::replace_values(animal, c("goats", "pigs"), c("goat", "pig"), must_have = FALSE),
		heads = r4$livestock_number
	)
	dlong <- aggregate(heads ~ hhid + animal, dlong[which(dlong$heads > 0), ], sum)

	# d_labour_1.csv
	d5 <- data.frame(hhid = r5$farm_id, hired_labour = r5$labour_hired == "Y", offfarm_worker = r5$working_on_other_people_fields == "Y")

	# e_land_use_1.csv: farm size
	d6 <- data.frame(hhid = r6$farm_id, farmland = ifelse(r6$total_area_ha > 0, r6$total_area_ha, NA))

	# e_land_use_2.csv: crop rotation
	rot <- apply(r7[, paste0("season_", 1:4)], 1, \(s) {
		x <- sapply(s[!is.na(s)], \(i) paste(find_crops(i), collapse = "_"))
		paste(x[x != ""], collapse = ";")
	})
	d7 <- data.frame(hhid = r7$farm_id, crop_rotation = rot)
	d7 <- aggregate(crop_rotation ~ hhid, d7[d7$crop_rotation != "", ], \(x) paste(unique(x), collapse = "#"))

	# f_crop_production_2.csv
	constraints <- tolower(gsub("\\s+", " ", trimws(r9$production_constraints)))
	d9 <- data.frame(hhid = r9$farm_id, production_constraint = gsub(";$", "", gsub(" *[,;] *", ";", constraints)))

	# f_crop_production_1.csv: fields
	r8[] <- lapply(r8, trimws)
	r8 <- r8[r8$farm_id != "", ]
	r8$harvest_amount_kg[as.numeric(r8$harvest_amount_kg) > 99999] <- ""

	# values in the wrong columns (Boricha). The columns have been shifted in three ways
	y <- r8
	i <- which(r8$harvest_amount_local_unit %in% c("Y", "N") & r8$weight_unit %in% c("Y", "N"))
	# the inoculant column has the first letter of the fertilizer (d is DAP), or N
	y$min_fert_type[i] <- carobiner::replace_values(tolower(r8$inoculant_applied[i]), c("d", "n"), c("dap", "no"))
	# the organic input column has the first letter of the variety or of the crop
	y$varieties[i] <- ""
	y[i, c("organic_input_applied", "inoculant_applied", "harvest_amount_local_unit", "weight_unit")] <-
		r8[i, c("harvest_amount_local_unit", "weight_unit", "field_managed_by", "harvest_sale_decided_by")]
	y$field_managed_by[i] <- y$harvest_sale_decided_by[i] <- ""
	i <- which(r8$harvest_sale_decided_by == "N")
	y[i, c("varieties", "min_fert_type", "organic_input_applied", "inoculant_applied")] <-
		r8[i, c("harvest_amount_local_unit", "weight_unit", "field_managed_by", "harvest_sale_decided_by")]
	y[i, c("harvest_amount_local_unit", "weight_unit", "field_managed_by", "harvest_sale_decided_by")] <- ""
	i <- which(r8$min_fert_type == "kg")
	y[i, c("varieties", "min_fert_type", "organic_input_applied", "inoculant_applied", "harvest_amount_local_unit", "weight_unit")] <-
		r8[i, c("crop_3", "crop_3_rel_share", "crop_4", "crop_4_rel_share", "varieties", "min_fert_type")]
	# B is "both"
	y$field_managed_by[i] <- y$harvest_sale_decided_by[i] <- "both husband and wife"
	y[i, c("crop_3", "crop_3_rel_share", "crop_4", "crop_4_rel_share")] <- ""
	r8 <- y

	# harvest. The local unit has the amount if there is no amount in kg, or both (e.g. "20 quintal" and 2000 kg)
	local <- tolower(r8$harvest_amount_local_unit)
	unit <- tolower(r8$weight_unit)
	quintal <- "quint|kunt|quntal|quental"
	# "0.5 quental" with "50 kgm" and "300kg"
	to_kg <- ifelse(grepl(quintal, local) | grepl(quintal, unit), 100, ifelse(grepl("kg", local) | unit %in% c("kg", "kg/year"), 1, NA))
	to_kg[grepl("bag|chinet|zuriba|cart", paste(local, unit))] <- NA
	amount <- rep(NA_real_, nrow(r8))
	i <- grepl("^[0-9.]+ *([a-z(]|$)", local)
	amount[i] <- as.numeric(gsub("^([0-9.]+).*", "\\1", local[i]))
	harvest <- as.numeric(r8$harvest_amount_kg)
	i <- which(!is.na(amount * to_kg) & (is.na(harvest) | harvest == 0 | (to_kg == 100 & harvest != amount * 100)))
	harvest[i] <- (amount * to_kg)[i]
	harvest[which(harvest == 0)] <- NA
	# a separate harvest for each of the crops: "7 , 1.5" (quintal) or "maize=300, common bean 10" (kg)
	local[!grepl("^[0-9.]+ *, *[0-9.]+$|^maize=300", local) | is.na(to_kg)] <- ""
	split_harvest <- lapply(regmatches(local, gregexpr("[0-9.]+", local)), as.numeric)
	split_harvest <- mapply("*", split_harvest, to_kg)

	# size in ha. Use the size in m2 if there is no size in ha, or if only the m2 agrees with the size in timad (0.25 ha)
	size <- as.numeric(r8$size_ha)
	m2 <- as.numeric(r8$size_m2)
	timad <- as.numeric(r8$size_timad)
	i <- which(m2 > 0 & (size == 0 | (abs(m2 / 2500 - timad) < 0.02 & abs(size * 10000 / m2 - 1) > 0.5)))
	size[i] <- m2[i] / 10000
	size[which(size == 0)] <- NA

	wd <- tolower(gsub(" ", "", r8$walking_distance_min))
	wd[grepl("near|nill|^o$", wd)] <- "0"
	wd <- gsub("min|m$", "", wd)
	wd[wd %in% c("", "null")] <- NA
	# for a range, use the mean
	wd <- sapply(strsplit(wd, "-"), \(x) mean(as.numeric(x)))

	ft <- tolower(r8$min_fert_type)
	dap <- grepl("dap", ft)
	urea <- grepl("ur[er]?e?a|uera", ft)
	fertilizer <- ifelse(dap & urea, "DAP;urea", ifelse(dap, "DAP", ifelse(urea, "urea",
		ifelse(ft %in% c("n", "no", "non", "0"), "none", ifelse(ft == "yes", "unknown", NA)))))
	no_fert <- ifelse(fertilizer == "none", 0, NA)

	varieties <- tolower(gsub("\\s+", " ", r8$varieties))
	varieties[grepl("dap", varieties) | varieties %in% c("", "others")] <- NA

	fields <- data.frame(
		hhid = r8$farm_id,
		field_id = r8$field,
		field_size = size,
		field_distance = wd,
		harvest = harvest,
		varieties = varieties,
		fertilizer_type = fertilizer,
		fertilizer_used = fertilizer != "none",
		fertilizer_amount = no_fert,
		N_fertilizer = no_fert,
		P_fertilizer = no_fert,
		K_fertilizer = no_fert,
		OM_used = c(Y = TRUE, N = FALSE)[toupper(r8$organic_input_applied)],
		inoculated = c(Y = TRUE, N = FALSE)[toupper(r8$inoculant_applied)],
		crop_manager = tolower(r8$field_managed_by),
		sale_manager = tolower(r8$harvest_sale_decided_by),
		rec = 1:nrow(r8)
	)
	fields$crop_manager[fields$crop_manager == ""] <- NA
	fields$sale_manager[fields$sale_manager == ""] <- NA

	# one row for each crop in a field
	d8 <- lapply(1:4, \(i) {
		x <- tolower(r8[[paste0("crop_", i)]])
		share <- as.numeric(r8[[paste0("crop_", i, "_rel_share")]])
		found <- lapply(x, find_crops)
		n <- lengths(found)
		harvest_i <- sapply(split_harvest, \(h) h[i])
		# size of the parts of a field: "teff(1timad) and grasspea(0.5)" or "1250m2 grasspea,and 2500m2 teff"
		numbers <- gsub("m2|bh540", "", x)
		numbers <- regmatches(numbers, gregexpr("[0-9]+[.]?[0-9]*", numbers))
		area <- lapply(seq_along(x), \(j) {
			a <- numbers[[j]]
			if (length(a) != n[j] || n[j] < 2) return(rep(NA_real_, n[j]))
			a <- as.numeric(a)
			ifelse(a > 100, a / 10000, a * 0.25)
		})
		data.frame(
			fields[rep(1:nrow(r8), n), ],
			crop = unlist(found),
			share = rep(ifelse(n == 1, share, NA), n),
			crop_harvest = rep(harvest_i, n),
			part = unlist(area),
			emmer = rep(grepl("^em", x), n)
		)
	})
	d8 <- do.call(rbind, d8)
	d8 <- d8[!duplicated(d8[, c("rec", "crop")]), ]
	ncrops <- table(d8$rec)
	several <- as.vector(ncrops[as.character(d8$rec)]) > 1
	parts <- !is.na(d8$part)
	d8$field_size <- ifelse(parts, d8$part, d8$field_size)
	d8$several <- several
	d8$intercropped <- several & !parts
	all_crops <- split(d8$crop, d8$rec)
	d8$intercrops <- mapply(\(crop, rec) paste(setdiff(all_crops[[rec]], crop), collapse = ";"), d8$crop, as.character(d8$rec))
	d8$intercrops[!d8$intercropped] <- NA
	# shares are fractions or percentages
	d8$intercrop_fraction <- ifelse(d8$intercropped & d8$share > 0, ifelse(d8$share > 1, d8$share / 100, d8$share), NA)
	d8$harvest[several] <- d8$crop_harvest[several]

	# varieties are given for the field. If it has several crops, only use the names that clearly belong to one of them
	known <- c(
		"maize" = "bh[-_ ]?[15]40|shone",
		"common bean" = "h(awassa|\\.) ?d[a-z]+|nas+ir|red w[a-z]+",
		"teff" = "qunch?o|qoncho|qucho|adal",
		"wheat" = "di?n?ge?l[ue]+|tusi|dan?da'a+|sofum[ae]r|med[ew]+ ?[wl]+[a-z]+|madda ?walabu"
	)
	d8$variety <- ifelse(several, NA, d8$varieties)
	for (crop in names(known)) {
		i <- which(several & d8$crop == crop)
		d8$variety[i] <- sapply(regmatches(d8$varieties[i], gregexpr(known[crop], d8$varieties[i])), \(x) {
			x <- unique(x[!is.na(x)])
			if (length(x) == 0) NA else paste(x, collapse = ";")
		})
	}
	v <- d8$variety
	v[grepl("^lo+cal?( vari?e?ties.*| variety| enset)?$|^lacal$|^(all local|local[ ,+&and]*local)$|^local ?$", v)] <- "local"
	v[grepl("^(imp?roved)( variety| but no name| un known.)?$", v)] <- "improved"
	v <- gsub(" *\\((local.*|amirach|red color)\\)| variety", "", v)
	v <- gsub("\\b(digalu|digelu|degalu|degalo|dingelu)\\b", "Digelu", v)
	v <- gsub("\\b(da?e?nda'a+|dada'a|dende'a)\\b", "Danda'a", v)
	v <- gsub("\\b(mede ?w[eo]labu|madda walabu|madawalabu)\\b", "Madda Walabu", v)
	v <- gsub("\\bsofum[ae]r\\b", "Sofumer", v)
	v <- gsub("\\btusi\\b", "Tusi", v)
	v <- gsub("\\bejers[ae]\\b", "Ejersa", v)
	v <- gsub("\\b(quncho|qunicho|qucho|qocho|qoncho)\\b", "Quncho", v)
	v <- gsub("\\b(adal|adual|aduale)\\b", "Adal", v)
	v <- gsub("\\b(dz[- ]*(cross)?[- ]*354|cross 354)\\b", "DZ-Cr-354", v)
	v <- gsub("\\b(abshi lemine|abish lemini?e|abishlemine)\\b", "Abish Lemine", v)
	v <- gsub("(maize-)?\\bbh[-_ ]*540\\b", "BH-540", v)
	v <- gsub("(maize )?\\bbh[-_ ]*140\\b", "BH-140", v)
	v <- gsub("\\b(hawas+a +du[ra]*m[ea]|hawas+a|h\\.duma)\\b", "Hawassa Dume", v)
	v <- gsub("\\bnas+ir\\b", "Nasir", v)
	v <- gsub("\\bred w[eo]l[aiy]*ta\\b", "Red Wolaita", v)
	v <- gsub("\\b(b-95|belesa-95)\\b", "Belessa-95", v)
	v <- gsub("\\btgx\\b", "TGx", v)
	v <- gsub("\\bmanipii?i?ter\\b", "Manipintar", v)
	v <- gsub("\\babas+ina\\b", "Abasena", v)
	v <- gsub("\\betsubi?\\b", "Etsub", v)
	v <- gsub("\\bmareko\\b", "marako", v)
	v <- gsub("\\bshone\\b", "Shone", v)
	v <- gsub("\\bshall?o\\b", "Shallo", v)
	v <- gsub("\\b(gelobal|global)\\b", "Global", v)
	v <- gsub("\\b(improved )?\\(?ferenji\\)?|yefernji", "ferenji", v)
	v <- gsub(" and | *[,&'] *(?!a)", ";", v, perl = TRUE)
	# the name of the crop
	v[v %in% c("chat", "chatt", "sugarcane", "banana", "coffee", "grasspea", "sweetpotato")] <- NA
	# emmer is also wheat, but not a bread wheat
	i <- which(d8$crop == "wheat" & d8$emmer & !several)
	v[i] <- ifelse(is.na(v[i]) | v[i] == "local", "emmer", paste0("emmer (", v[i], ")"))
	d8$variety <- v
	d8 <- d8[, !(names(d8) %in% c("varieties", "share", "crop_harvest", "part", "emmer"))]

	# g_legume_utilisation_1.csv
	production <- r10$total_production_farm
	unit <- tolower(r10$weight_unit)
	amount <- r10[, c("amount_for_sale", "amount_for_hh", "amount_for_payment_food_hired_lab", "amount_kept_seed_planting")]
	# production in quintal (100 kg). Some amounts are then in quintal and others in kg
	quintal <- which(unit %in% c("quintal", "quntal", "kuntal") | (production < 20 & rowSums(amount) > 20 * production))
	production[quintal] <- production[quintal] * 100
	amount[quintal, ] <- lapply(amount[quintal, ], \(x) ifelse(x * 100 <= production[quintal], x * 100, x))
	# unclear: 2 of "200kg" and 0.5 of "50kg"
	i <- which(unit %in% c("200kg", "50kg"))
	production[i] <- NA
	production[which(production == 0)] <- NA
	amount[is.na(production), ] <- NA
	d10 <- data.frame(r10$farm_id, sapply(r10$crop, \(x) find_crops(x)[1]), production, amount)
	names(d10) <- c("hhid", "crop", "crop_production", "crop_amount_sold", "crop_amount_consumed", "crop_amount_labour", "crop_amount_seed")
	d10 <- d10[!is.na(d10$crop) & !is.na(d10$crop_production), ]
	d10 <- aggregate(. ~ hhid + crop, d10, sum, na.action = na.pass)

	# g_legume_utilisation_3.csv
	use <- cbind(
		ifelse(r11$perc_fed_to_livestock > 0, "fed to livestock", NA),
		ifelse(r11$perc_mulched > 0, "mulched", NA),
		ifelse(r11$perc_burnt > 0, "burned", NA),
		ifelse(r11$perc_sold > 0, "sold", NA),
		ifelse(grepl("house|const?r?|mud", tolower(r11$specify_other)), "construction", ifelse(grepl("compost", tolower(r11$specify_other)), "compost", NA))
	)
	use <- apply(use, 1, \(x) paste(na.omit(x), collapse = ";"))
	found <- lapply(r11$legume, find_crops)
	d11 <- data.frame(hhid = rep(r11$farm_id, lengths(found)), crop = unlist(found), residue_use = rep(use, lengths(found)))
	d11 <- d11[!is.na(d11$crop) & d11$residue_use != "", ]
	d11 <- d11[!duplicated(d11[, c("hhid", "crop")]), ]

	# j_nutrition_2.csv
	fs <- r12[which(r12$item == "Struggling to get sufficient food"), ]
	mnt <- c("jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sept", "oct", "nov", "dec")
	d12 <- data.frame(
		hhid = fs$farm_id,
		food_shortage_months = apply(fs[, mnt], 1, \(x) {
			if (all(is.na(x))) return(NA)
			if (!any(x == "Y", na.rm = TRUE)) return("none")
			paste(gsub("sept", "sep", mnt[which(x == "Y")]), collapse = ";")
		})
	)

	d <- merge(d8, d10, by = c("hhid", "crop"), all = TRUE)
	d <- merge(d, d11, by = c("hhid", "crop"), all.x = TRUE)

	d$yield <- d$harvest / d$field_size
	# several crops in a field without their own harvest: household production over the area of all fields with that crop
	area <- aggregate(field_size ~ hhid + crop, d, sum, na.action = na.pass)
	names(area)[3] <- "crop_area"
	d <- merge(d, area, by = c("hhid", "crop"), all.x = TRUE)
	i <- which(d$several & is.na(d$harvest) & !is.na(d$crop_production))
	d$yield[i] <- (d$crop_production / d$crop_area)[i]
	d$crop_area <- d$rec <- d$harvest <- d$several <- NULL

	cereals <- c("maize", "wheat", "durum wheat", "teff", "barley", "sorghum", "finger millet", "rice")
	seeds <- c("soybean", "groundnut", "faba bean", "common bean", "grass pea", "chickpea", "pea", "lentil", "sesame", "noug", "flax", "fenugreek")
	bulky <- c("enset", "sugarcane", "banana", "sweetpotato", "potato")
	high <- ifelse(d$crop %in% cereals, 10000, ifelse(d$crop %in% seeds, 5000, ifelse(d$crop %in% bulky, 60000, 20000)))
	d$yield[which(d$yield > high)] <- NA

	d$yield_part <- NA_character_
	d$yield_part[d$crop %in% cereals] <- "grain"
	d$yield_part[d$crop %in% c(seeds, "coffee")] <- "seed"
	d$yield_part[d$crop %in% c("khat", "cabbage")] <- "leaves"
	d$yield_part[d$crop %in% c("avocado", "banana", "mango", "papaya", "pineapple", "chili pepper")] <- "fruit"
	d$yield_part[d$crop == "enset"] <- "rhizome"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_part[d$crop == "sweetpotato"] <- "roots"
	d$yield_part[d$crop == "potato"] <- "tubers"
	d$yield_part[d$crop == "garlic"] <- "bulbs"
	d$yield_part[is.na(d$yield)] <- NA
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)

	# copy of BS_ET093_HMHP_V2M49
	d1 <- d1[d1$hhid != "BS_ET100_HMLP_V2M5", ]
	dlong <- dlong[dlong$hhid != "BS_ET100_HMLP_V2M5", ]
	d <- merge(d1, d, by = "hhid")
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, d3, by = "hhid", all.x = TRUE)
	d <- merge(d, d5, by = "hhid", all.x = TRUE)
	d <- merge(d, d6, by = "hhid", all.x = TRUE)
	d <- merge(d, d7, by = "hhid", all.x = TRUE)
	d <- merge(d, d9, by = "hhid", all.x = TRUE)
	d <- merge(d, d12, by = "hhid", all.x = TRUE)

	# the household is the unit of the survey
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
