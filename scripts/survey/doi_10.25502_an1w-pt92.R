# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# farmer_role: role of the farmer in the N2Africa project (lead or satellite farmer)
# inputs_received: inputs received from the project in the previous season (2011-2012)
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

"N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project. The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries."

issues <- "
	The unit of the fertilizer amounts is not given. They were used as kg per field.
	Many fields (e.g. 0.01 ha) are so small that rounding makes the yield very uncertain.
	Most fields have two fertilizers and only the total amount, so that N, P and K are not known.
	The harvest and the fields are for the 2012-2013 season by assumption; the source does not say it.
"

notes <- "
	There is one row for each crop in a field. Yield is the harvest of the field divided by its size.
	The yield is only given for sole crops, and for the intercrops with separate amounts.
	Varieties of intercrops are only given if the name clearly belongs to one of the crops.
	Not used because implausible: legume yields above 5000 kg/ha, and maize above 8500 kg/ha.
	The original harvests and field sizes (IS_ZIM number and field) are, for maize: 025 field 1 (3500 kg, 0.4 ha),
	for groundnut: 024 field 3 (300, 0.04), 033 field 2 (1650, 0.1), 086 field 2 (1500, 0.25), 149 field 1 (100, 0.01),
	163 field 2 (100, 0.01), 310 field 3 (720, 0.1), for soybean: 021 field 3 (75, 0.01), 151 field 2 (125, 0.02),
	and for common bean: 251 field 2 (100, 0.01), 260 field 2 (100, 0.01).
	Not used because implausible: fertilizer rates above 1000 kg/ha (IS_ZIM210 field 2: 300 kg on 0.2 ha,
	IS_ZIM189 field 4: 50 on 0.02, IS_ZIM154 field 1: 125 on 0.1, IS_ZIM058 field 3: 500 on 0.4,
	IS_ZIM046 field 1: 250 on 0.2, IS_ZIM021 field 3: 20 on 0.01).
	Harvests in bales (tobacco and cotton) are not used because the weight of a bale is unknown.
	Fields without a fertilizer type and with an amount of zero are unfertilized.
	Compound grades (N-P2O5-K2O) are from FAO, https://www.fao.org/4/a0395e/a0395e08.htm:
	C is 6-17-15, D is 8-14-7, L is 5-18-10 and S is 7-21-7. Ammonium nitrate has 34.5% N.
	Rapoko is finger millet, roundnut is bambara groundnut and sugar bean is common bean. Paprika is bell pepper.
	The GPS coordinates are rounded to 0.1 degree. Twelve households without them got those of the same ward or village.
	crop_rotation is for the household: '_' intercrop, ';' next season, '#' another field.
	Livestock numbers are in the long table.
	NOT PROCESSED
	harvest of intercropped fields: one amount per field, and it is not known for which crop
	varieties of intercropped fields: names such as 'local' or 'red' that could be of any of the crops
	b_inputs_1.csv: subjects of the training, and the organisations that gave it
	c_land_holding_management.csv: where the seed and fertilizer were obtained
	d_crop_production_use.csv: total production of crops that the household has no field with
	e_changes_production_use.csv: reasons for changes in the last four years (free text)
	f_nutrition_1.csv: months in which the food comes from the farm or from other sources
"

	uri <- "doi:10.25502/an1w-pt92"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		publication = NA,
		data_organization = "IITA;ICRAF;WUR",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2023-08-20",
		carob_effort = NA,
		carob_completion = 90,
		carob_LLM = "Claude Opus 5.6",
		data_type = "survey",
		response_vars = "yield",
		treatment_vars = "none",
		project = "N2Africa",
		design = NA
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

	# Standardize crop names; used for the fields, the rotations and the legumes
	clean_crop <- function(x) {
		x <- gsub("\\s+", " ", trimws(tolower(x)))
		x[grepl("^maize", x)] <- "maize"
		x[grepl("soya? ?beans?|^soya", x)] <- "soybean"
		x[grepl("sweet ?pot", x)] <- "sweetpotato"
		x[grepl("^potato|^potaoes", x)] <- "potato"
		x[grepl("^cow ?pe?as?$", x)] <- "cowpea"
		x[grepl("^rapp?oko", x)] <- "finger millet"
		x[grepl("^s?sug[a-z]* ?beans?|^com+on beans?|^beans?$", x)] <- "common bean"
		x[grepl("^roun?dn|^bambara", x)] <- "bambara groundnut"
		x[x == "paprika"] <- "bell pepper"
		# natal common is a groundnut variety
		x[grepl("^gr?oun?d|^natal common", x)] <- "groundnut"
		x[grepl("^sunflower", x)] <- "sunflower"
		x[grepl("^tob+ac+o|^tabac+o|^tobaco", x)] <- "tobacco"
		x[grepl("^lab ?lab", x)] <- "lablab"
		x[grepl("^velvet", x)] <- "velvet bean"
		x[x == "tomatoes"] <- "tomato"
		x[x == "vegetables"] <- "vegetable"
		x[x == "butternuts"] <- "squash"
		x[x == "legumes"] <- "legume"
		x[grepl("^pumpkin", x)] <- "pumpkin"
		x[x %in% c("", "fallow", ",")] <- NA
		x
	}
	split_crops <- function(s) {
		if (is.na(s)) return(NULL)
		s <- gsub("intercrop|[0-9]+ ?%?|\\(|\\)|%", "", tolower(s))
		x <- unique(clean_crop(unlist(strsplit(s, ",|/| ?and "))))
		x[!is.na(x)]
	}

	# a_general_1.csv: location and date
	site <- carobiner::fix_name(tolower(trimws(r1$action_site)), "title")
	# the town of Rusape is in Makoni district
	site[site == "Rusape"] <- "Makoni"
	d1 <- data.frame(
		hhid = r1$farm_id,
		country = "Zimbabwe",
		adm1 = carobiner::replace_values(site,
			c("Makoni", "Guruve", "Mudzi", "Goromonzi", "Chegutu"),
			c("Manicaland", "Mashonaland Central", "Mashonaland East", "Mashonaland East", "Mashonaland West")),
		adm2 = site,
		location = ifelse(is.na(r1$village), paste("ward", trimws(r1$ward)), paste0(trimws(r1$village), ", ward ", trimws(r1$ward))),
		longitude = r1$gps_longitude_dec,
		latitude = r1$gps_latitude_dec,
		elevation = r1$gps_altitude,
		geo_from_source = r1$gps_latitude_dec != 0,
		# rounded to 0.1 degree
		geo_uncertainty = 8000,
		geo_source = NA_character_,
		interview_date = ifelse(is.na(r1$date_interview_dd), sprintf("%04d-%02d", r1$date_interview_yyyy, r1$date_interview_mm),
			sprintf("%04d-%02d-%02d", r1$date_interview_yyyy, r1$date_interview_mm, r1$date_interview_dd)),
		survey_year = r1$date_interview_yyyy
	)
	i <- !d1$geo_from_source
	d1$latitude[i] <- carobiner::replace_values(d1$adm2[i], c("Makoni", "Guruve", "Goromonzi"), c(-18.8, -16.6, -17.8))
	d1$longitude[i] <- carobiner::replace_values(d1$adm2[i], c("Makoni", "Guruve", "Goromonzi"), c(32.1, 30.5, 31.5))
	d1$latitude <- as.numeric(d1$latitude)
	d1$longitude <- as.numeric(d1$longitude)
	d1$geo_uncertainty[i] <- 15000
	d1$geo_source[i] <- "coordinates of other households in the ward in this dataset"

	# a_general_2.csv: demographics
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
		education = tolower(trimws(r2$highest_education_hh)),
		farmer_role = tolower(r2$role_farmer_n2africa),
		hired_labour = r2$hired_labour_outside_hh == "Y",
		offfarm_worker = r2$work_on_other_people_fields == "Y"
	)
	d2$education[d2$education == "no school attended"] <- "none"
	d2$age[which(d2$age < 12)] <- NA
	d2$hh_size[which(d2$hh_size == 0)] <- NA
	i <- which(rowSums(d2[, c("hh_adult_women", "hh_adult_men", "hh_child_18", "hh_elders")]) == 0)
	d2[i, c("hh_adult_women", "hh_adult_men", "hh_child_18", "hh_elders")] <- NA

	# a_general_3.csv: income
	r3$src <- trimws(tolower(r3$importance_agriculture_hh))
	r3$src <- gsub("remitttances", "remittances", r3$src)
	r3$src[grepl("^livestock", r3$src)] <- "livestock"
	inc <- r3[r3$main_source_income_hh == "Y", ]
	d3 <- aggregate(src ~ farm_id, inc, \(x) paste(unique(x), collapse = ";"))
	names(d3) <- c("hhid", "hh_income_source")
	r3$farm <- ifelse(r3$src %in% c("cropping", "livestock", "horticulture", "gardening"), r3$proportion_of_total_income, 0)
	inc <- aggregate(cbind(farm, proportion_of_total_income) ~ farm_id, r3, sum)
	inc <- inc[inc$proportion_of_total_income > 0, ]
	inc <- data.frame(hhid = inc$farm_id, farm_income_perc = round(100 * inc$farm / inc$proportion_of_total_income, 1))
	d3 <- merge(d3, inc, by = "hhid", all = TRUE)

	# a_general_5.csv: livestock, long table
	x <- tolower(trimws(r4$livestock_type))
	animal <- rep(NA, length(x))
	animal[grepl("goat", x)] <- "goat"
	animal[grepl("cattle|cow|oxen", x)] <- "cattle"
	animal[grepl("sheep", x)] <- "sheep"
	animal[grepl("pig", x)] <- "pig"
	animal[grepl("chicken|poultry|broiler|layer", x)] <- "chicken"
	animal[grepl("turkey", x)] <- "turkey"
	animal[grepl("guinea", x)] <- "guinea fowl"
	animal[grepl("rabbit", x)] <- "rabbit"
	animal[grepl("donkey", x)] <- "donkey"
	animal[grepl("duck", x)] <- "duck"
	animal[grepl("pigeon|pegion", x)] <- "pigeon"
	dlong <- data.frame(
		hhid = r4$farm_id,
		animal = animal,
		purpose = ifelse(grepl("beef", x), "beef", ifelse(grepl("dairy", x), "dairy", ifelse(grepl("oxen", x), "draught", ifelse(grepl("layer", x), "eggs", "unknown")))),
		heads = as.numeric(r4$livestock_number)
	)
	dlong <- dlong[!is.na(dlong$animal), ]
	dlong <- aggregate(heads ~ hhid + animal + purpose, dlong, sum)

	# b_inputs_1.csv
	x <- tolower(r5$mineral_fertiliser_season_1)
	inp <- cbind("legume seed",
		ifelse(grepl("ssp", x), "SSP", NA),
		ifelse(grepl("gypsum", x), "gypsum", NA),
		ifelse(grepl("lime", x), "lime", NA),
		ifelse(is.na(r5$inoculants_season_1), NA, "inoculant"))
	d5 <- data.frame(hhid = r5$farm_id, inputs_received = apply(inp, 1, \(x) paste(na.omit(x), collapse = ";")))

	# c_land_holding_management.csv: farm size and crop rotation
	d6 <- data.frame(hhid = r6$farm_id, farmland = as.numeric(r6$farm_size_ha))
	d6$farmland[which(d6$farmland == 0)] <- NA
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
	unit <- trimws(tolower(r7$weight_unit))
	harv <- r7$harvest_amount
	# fields with an amount for each crop
	harv[which(harv == "2,000,200,100")] <- "2000,200,100"
	harv[which(harv == "60SOYAAND10")] <- "10,60"
	harv[which(harv == "MAIZE1100ANDBEANS100")] <- "1100,100"
	harv <- lapply(strsplit(harv, ","), as.numeric)
	harvest <- sapply(harv, sum)
	i <- which(unit %in% c("tonne", "tones"))
	harvest[i] <- harvest[i] * 1000
	harvest[which(unit == "bales")] <- NA
	harvest[which(harvest == 0 & is.na(unit))] <- NA

	# there are many spelling variants of "compound"
	x <- gsub("\\s+", " ", tolower(trimws(r7$min_fert_type)))
	x <- gsub("compoundd", "compound d", gsub("compoun d", "compound d", x))
	x <- gsub("(^| )a?co[a-z]+d( |,|$)", "\\1compound\\2", x)
	x[which(x == "c, an")] <- "compound c, an"
	ft <- cbind(
		ifelse(grepl("compound d", x), "D-compound", NA),
		ifelse(grepl("compound c", x), "C-compound", NA),
		ifelse(grepl("compound l", x), "L-compound", NA),
		ifelse(grepl("compound s", x), "S-compound", NA),
		ifelse(grepl("compound ?(,|$)", x), "unknown", NA),
		ifelse(grepl("(^|[^a-z])an($|[^a-z])|ammonium nitrate", x), "AN", NA),
		ifelse(grepl("ssp", x), "SSP", NA),
		ifelse(grepl("gyps", x), "gypsum", NA),
		ifelse(grepl("foliar", x), "foliar", NA)
	)
	lime <- grepl("lime", x)
	ftype <- apply(ft, 1, \(x) paste(na.omit(x), collapse = ";"))
	stopifnot(all(ftype != "" | lime | is.na(r7$min_fert_type)))
	ftype[ftype == ""] <- "none"
	fused <- ftype != "none"

	size <- ifelse(r7$size_ha > 0, r7$size_ha, NA)
	rate <- r7$min_fert_amount / size
	# a type, but no amount
	rate[fused & r7$min_fert_amount == 0] <- NA
	rate[!fused] <- 0
	rate[lime & fused] <- NA
	# implausible; see notes
	rate[which(rate > 1000)] <- NA

	grade <- data.frame(
		type = c("D-compound", "C-compound", "L-compound", "S-compound", "AN", "SSP", "gypsum", "none"),
		N = c(8, 6, 5, 7, 34.5, 0, 0, 0) / 100,
		P = c(14, 17, 18, 21, 0, 0, 0, 0) / 229,
		K = c(7, 15, 10, 7, 0, 0, 0, 0) / 120.51
	)
	grade$P[grade$type == "SSP"] <- 0.0874
	# NA for combinations of fertilizers
	k <- match(ftype, grade$type)

	fields <- data.frame(
		hhid = r7$farm_id,
		field_id = as.character(r7$field),
		field_size = size,
		varieties = tolower(gsub(" ?(,|&| and ) ?", ";", trimws(r7$varieties))),
		fertilizer_used = fused,
		fertilizer_type = ftype,
		fertilizer_amount = rate,
		N_fertilizer = rate * grade$N[k],
		P_fertilizer = rate * grade$P[k],
		K_fertilizer = rate * grade$K[k],
		lime_used = lime,
		OM_used = r7$organic_input_applied == "Y",
		inoculated = r7$inoculant_applied == "Y",
		rec = 1:nrow(r7)
	)

	# one row for each crop in a field
	crops <- lapply(r7$crops_grown, split_crops)
	shares <- regmatches(r7$crops_grown, gregexpr("[0-9]+", r7$crops_grown))
	n <- lengths(crops)
	d7 <- fields[rep(1:nrow(fields), n), ]
	d7$crop <- unlist(crops)
	d7$intercropped <- rep(n > 1, n)
	d7$intercrops <- unlist(lapply(crops[n > 0], \(x) sapply(x, \(i) paste(setdiff(x, i), collapse = ";"))))
	d7$intercrops[!d7$intercropped] <- NA
	d7$intercrop_fraction <- unlist(lapply(which(n > 0), \(i) if (n[i] > 1 && length(shares[[i]]) == n[i]) as.numeric(shares[[i]]) / 100 else rep(NA, n[i])))
	# "rapoko 55" with 70% maize and 20% groundnut
	d7$intercrop_fraction[which(d7$intercrop_fraction == 0.55)] <- NA
	crop_harvest <- unlist(lapply(which(n > 0), \(i) if (length(harv[[i]]) == n[i] && n[i] > 1) harv[[i]] else rep(if (n[i] == 1) harvest[i] else NA, n[i])))
	d7$yield <- crop_harvest / d7$field_size
	# varieties are given for the field. In intercropped fields, only use the names that clearly belong to one of the crops
	d7$variety <- ifelse(d7$intercropped, NA, d7$varieties)
	known <- c(
		"maize" = "^(sc ?[456]|pioneer|30g19|maize pan)",
		"common bean" = "^car?dinal",
		"cowpea" = "^cbc",
		"soybean" = "^safari",
		"groundnut" = "^(kasawaya|natal common)"
	)
	for (crop in names(known)) {
		i <- which(d7$intercropped & d7$crop == crop)
		d7$variety[i] <- sapply(strsplit(d7$varieties[i], ";"), \(x) {
			x <- unique(grep(known[crop], trimws(x), value = TRUE))
			if (length(x) == 0) NA else paste(x, collapse = ";")
		})
	}
	d7$varieties <- NULL
	d7$rec <- NULL

	legumes <- c("common bean", "soybean", "groundnut", "bambara groundnut", "cowpea", "lablab", "velvet bean")
	i <- which((d7$crop %in% legumes & d7$yield > 5000) | (d7$crop == "maize" & d7$yield > 8500))
	d7$yield[i] <- NA

	# d_crop_production_use.csv
	u <- trimws(tolower(r8$weight_unit))
	# a few amounts are followed by an S
	amount <- lapply(r8[, c("total_production_farm", "amount_for_sale", "amount_for_hh", "amount_for_payment_food_hired_lab", "amount_kept_seed_planting")], \(x) {
		x <- trimws(x)
		tonnes <- grepl("TONNES$", x)
		x <- as.numeric(gsub("TONNES$|S$", "", x))
		x[tonnes] <- x[tonnes] * 1000
		x[which(u == "bales")] <- NA
		x
	})
	i <- which(u %in% c("tonne", "tonnes"))
	amount[[1]][i] <- amount[[1]][i] * 1000
	d8 <- data.frame(r8$farm_id, clean_crop(r8$crop), amount)
	names(d8) <- c("hhid", "crop", "crop_production", "crop_amount_sold", "crop_amount_consumed", "crop_amount_labour", "crop_amount_seed")
	d8 <- aggregate(. ~ hhid + crop, d8, sum, na.action = na.pass)

	# e_changes_production_use_2.csv
	d10 <- data.frame(
		hhid = r10$farm_id,
		crop = clean_crop(r10$crop),
		crop_production_past = ifelse(is.na(r10$yield_unit_4_years_ago) | r10$yield_unit_4_years_ago == "g", NA, r10$yield_amount_4_years_ago),
		crop_area_past = ifelse(r10$legume_area_4_years_ago_ha > 100, NA, r10$legume_area_4_years_ago_ha)
	)
	d10 <- aggregate(. ~ hhid + crop, d10, sum, na.action = na.pass)

	# e_changes_legume_haulm_process.csv
	use <- tolower(r9$haulm_use_now)
	use <- cbind(
		ifelse(grepl("feed|livestock|graz", use), "fed to livestock", NA),
		ifelse(grepl("compos", use), "compost", NA),
		ifelse(grepl("manure|kraal|dung", use) & !grepl("compost", use), "manure", NA),
		ifelse(grepl("mulch|left in|leave", use), "left in the field", NA),
		ifelse(grepl("burn", use), "burned", NA)
	)
	d9 <- data.frame(hhid = r9$farm_id, crop = clean_crop(r9$legume_haulm_type), residue_use = apply(use, 1, \(x) paste(na.omit(x), collapse = ";")))
	d9 <- d9[d9$residue_use != "", ]
	d9 <- aggregate(residue_use ~ hhid + crop, d9, \(x) paste(unique(unlist(strsplit(x, ";"))), collapse = ";"))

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
	d$yield_part[d$crop %in% c("maize", "sorghum", "finger millet", "pearl millet", "millet", "rice")] <- "grain"
	d$yield_part[d$crop %in% c(legumes, "sunflower")] <- "seed"
	d$yield_part[d$crop == "sweetpotato"] <- "roots"
	d$yield_part[d$crop == "potato"] <- "tubers"
	d$yield_part[d$crop == "cotton"] <- "bolls"
	d$yield_part[d$crop == "tobacco"] <- "leaves"
	d$yield_part[d$crop == "squash"] <- "fruit"
	d$yield_part[is.na(d$yield)] <- NA
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)

	d <- merge(d1, d, by = "hhid", all.x = TRUE)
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
