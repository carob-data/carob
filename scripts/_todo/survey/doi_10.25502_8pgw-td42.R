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

"N2Africa impact survey - Ghana, 2013

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	The title says Ghana, but the data are for Sud-Kivu, D.R. Congo.
	The unit of the fertilizer amounts is not given. They were used as kg per field.
	Many fields (e.g. 0.01 ha) are so small that rounding makes the yield very uncertain.
	The season of the harvests is not given.
	It is not clear if cassava and banana harvests are for one season or for one year.
	For most fields without inoculant the question was not answered; inoculated is then NA.
	Some coordinates, rounded to 0.1 degree, are just across the border in Rwanda or Burundi.
"

notes <- "
	There is one row for each crop in a field. Yield is the harvest of the crop divided by the size of the whole field.
	The yield is only given for sole crops, and for the intercrops with separate amounts.
	Some intercrops have only a total harvest. If the farm production of these crops (d_crop_production_use.csv) adds up
	to that total, and they are not in another field, the farm production was used as the harvest.
	Eight harvests had been changed to dates by a spreadsheet, e.g. '5/15/2013' is 5 and 15 kg, and '10/20/2020' is
	10, 20 and 20 kg. The farm production confirms this for IS_DRC010, 026, 056, 150, 256 and 290.
	Harvests without a unit were used as kg, the unit of all the others.
	The yield is NA for single crops that have only a part of the field (e.g. '30% cassava'), because the area is unknown,
	and for fields with a size of zero.
	Not used because implausible: legume yields above 5000 kg/ha, cereals above 8500 kg/ha,
	coffee above 5000 kg/ha, and other crops above 60000 kg/ha.
	Fourteen households are in the data twice, with the same age, household composition, village and date,
	but with small differences in the fields. Only the first one of each pair was used, except that IS_DRC159 was used
	and not IS_DRC124, because the fields of IS_DRC124 are those of IS_DRC153.
	Fertilizer rates above 1000 kg/ha were not used (IS_DRC034: 700 kg on each of three small fields; IS_DRC294).
	Fields without a fertilizer type and with an amount of zero are unfertilized.
	N, P and K are only given for NPK 17-17-17 and urea. '17-17-18' and '17-171-17' were used as 17-17-17.
	Varieties of intercrops are only given if the name clearly belongs to one of the crops.
	Quinquina is quinine, colocase is taro and haricot is common bean. Fields with trees of an unknown species, forest and fallow are not included.
	Two farm sizes (80.94 and 2175 ha) were not used.
	The GPS coordinates are rounded to 0.1 degree. Positive latitudes were made negative, and one longitude (29.6) is 28.6.
	Households without coordinates got the median of the other households in the same area.
	crop_rotation is for the household: '_' intercrop, ';' next season, '#' another field.
	The crop amounts (production, sales, etc.) are for the household, and repeated if there are several fields.
	Livestock numbers are in the long table.
	NOT PROCESSED
	harvest of intercropped fields: one amount per field, and it is not known for which crop
	a_general_2.csv: most valuable goods, education of the household head
	b_inputs_1.csv and b_inputs_2.csv: varieties, training, inputs of the second season and from other organisations
	c_land_holding_management.csv: where seed and fertilizer were obtained, fallow
	d_crop_production_use.csv: total production of crops that the household has no field with
	e_changes_production_use.csv and e_changes_area_in_last_4_years.csv: reasons for changes (free text)
	e_changes_legume_grain_process.csv: products made of the legumes
	e_legumes_produced_4_years_ago.csv: varieties and inputs four years ago
	f_nutrition_1 to 4: sources of food, how often legumes are eaten, dishes and comments
"

	uri <- "doi:10.25502/8pgw-td42"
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

	# households that are in the data twice; see notes
	copies <- paste0("IS_DRC", c(124, 253, 255, 257, 259, 263, 265, 267, 269, 270, 272, 273, 279, 300))
	r1 <- r1[!(r1$farm_id %in% copies), ]
	r7 <- r7[!(r7$farm_id %in% copies), ]

	# Standardize crop names; used for the fields, the rotations and the legumes
	clean_crop <- function(x) {
		x <- gsub("\\s+", " ", trimws(gsub(":", "", tolower(x))))
		x[grepl("^s ?w?ee?t.?(p|\\()|^patate|^sweet", x)] <- "sweetpotato"
		x[grepl("^(seed.)?pat[ao]t|^pota|^spud", x)] <- "potato"
		x[grepl("^so[yjt]|^sobe|^soybean", x)] <- "soybean"
		x[grepl("^gr?ou?ng?d? ?n|^peanut", x)] <- "groundnut"
		x[grepl("^be+a*n|^bens?$|^sean$|^haricot", x)] <- "common bean"
		x[grepl("^c?a+s+a?v|^cassa|^manioc", x)] <- "cassava"
		x[grepl("^mai[zs]e?|^mayz|^corn$", x)] <- "maize"
		x[grepl("^banan", x)] <- "banana"
		x[grepl("^a[rm]+ar?h?ant", x)] <- "amaranth"
		x[grepl("^sugar", x)] <- "sugarcane"
		x[grepl("^colo?cas", x)] <- "taro"
		x[grepl("^aubergine", x)] <- "eggplant"
		x[grepl("^c[ao]b+ag", x)] <- "cabbage"
		x[grepl("^tomato", x)] <- "tomato"
		x[x == "oignon"] <- "onion"
		x[x == "green pea"] <- "pea"
		x[x %in% c("quinquina", "cinchona")] <- "quinine"
		x[grepl("^eucal", x)] <- "eucalyptus"
		x[x %in% c("garden of vegetables", "vegetables")] <- "vegetable"
		x[x == "legumes"] <- "legume"
		x[x %in% c("fallow land", "jachere")] <- "fallow"
		x[x %in% c("", "fallow", "forest", "trees", "reforestation")] <- NA
		x
	}
	split_crops <- function(s) {
		if (is.na(s)) return(NULL)
		# decimal commas in the percentages
		s <- gsub("([0-9]),([0-9])", "\\1.\\2", tolower(s))
		x <- clean_crop(gsub("[0-9.]+ ?%?|%", "", unlist(strsplit(s, "/|,|\\+| and | ans "))))
		x[!is.na(x)]
	}

	# a_general_1.csv: location and date
	site <- gsub("/|\\)", "", trimws(tolower(r1$action_site)))
	site[grepl("cagombe", site)] <- "cagombe"
	site[grepl("murhesa", site)] <- "murhesa"
	site[site %in% c("bughore", "bugore", "bugare")] <- "bugorhe"
	site[site == "burinyi"] <- "burhinyi"
	site[site %in% c("biremebe", "bwiremebe", "bwibembe", "bigobegobe", "igobegobe")] <- "bwirembe"
	site[site == "mulanba"] <- "mulamba"
	site[site == "mmushinga"] <- "mushinga"
	site[site == "mosho"] <- "mumosho"
	village <- carobiner::fix_name(trimws(tolower(r1$village)), "title")
	area <- carobiner::fix_name(site, "title")
	area[is.na(site) | site %in% c("south", "north", "nord")] <- NA
	d1 <- data.frame(
		hhid = r1$farm_id,
		country = "Democratic Republic of the Congo",
		adm1 = "Sud-Kivu",
		location = ifelse(is.na(area) | (!is.na(village) & area == village), village, ifelse(is.na(village), area, paste0(village, ", ", area))),
		longitude = r1$gps_longitude_dec,
		latitude = -abs(r1$gps_latitude_dec),
		elevation = r1$gps_altitude,
		# rounded to 0.1 degree
		geo_uncertainty = 8000,
		geo_source = NA_character_,
		interview_date = sprintf("%04d-%02d-%02d", r1$date_interview_yyyy, r1$date_interview_mm, as.integer(ifelse(r1$date_interview_dd == "DRC074", NA, r1$date_interview_dd))),
		survey_year = r1$date_interview_yyyy
	)
	d1$interview_date <- gsub("-NA", "", d1$interview_date)
	d1$geo_from_source <- !(is.na(d1$latitude) | d1$latitude == 0 | is.na(d1$longitude) | d1$longitude == 0)
	# -0.2 and 29.3 are not in the study area
	d1$geo_from_source[d1$latitude > -1 | (d1$longitude > 29.2 & d1$longitude < 29.4)] <- FALSE
	d1$longitude[which(d1$longitude == 29.6)] <- 28.6
	# areas are chiefdoms, groupements or towns
	d1$adm2 <- NA
	d1$adm2[site %in% c("birava", "bugorhe", "bwirembe", "cishozi", "luhihi", "mudibi", "mumosho", "murhesa")] <- "Kabare"
	d1$adm2[site == "kalehe"] <- "Kalehe"
	d1$adm2[site == "burhinyi"] <- "Mwenga"
	d1$adm2[site %in% c("cagombe", "ikoma", "karhongo", "mulamba", "mushinga", "nyangezi", "walungu")] <- "Walungu"

	i <- !d1$geo_from_source
	near <- site
	near[site %in% c("karhongo", "nord")] <- "nyangezi"
	known <- !i
	med <- aggregate(d1[known, c("longitude", "latitude")], list(near = near[known]), median)
	m <- match(near[i], med$near)
	d1$longitude[i] <- round(med$longitude[m], 1)
	d1$latitude[i] <- round(med$latitude[m], 1)
	d1$geo_uncertainty[i] <- 15000
	d1$geo_source[i] <- "coordinates of other households in the area in this dataset"
	# one household has no area
	j <- i & is.na(near)
	d1$longitude[j] <- median(d1$longitude[known])
	d1$latitude[j] <- median(d1$latitude[known])
	d1$geo_uncertainty[j] <- 60000

	# a_general_2.csv: demographics
	edu <- tolower(r2$highest_education_hh)
	education <- rep(NA_character_, nrow(r2))
	education[edu %in% c("none", "0", "level 0")] <- "none"
	education[grepl("prim|pimary", edu)] <- "primary"
	education[grepl("sec|seondary|1th co|diploma", edu)] <- "secondary"
	education[grepl("univ|bachelor|bac\\+5|graduate|g3", edu)] <- "university"
	role <- tolower(trimws(r2$role_farmer_n2africa))
	role[grepl("^mast?er|^mater", role)] <- "master farmer"
	role[grepl("^facil", role)] <- "facilitator"
	role[grepl("^no role", role)] <- "none"
	d2 <- data.frame(
		hhid = r2$farm_id,
		sex = carobiner::replace_values(toupper(r2$sex_farmer), c("M", "F"), c("male", "female")),
		age = as.numeric(r2$age_farmer),
		# "o" is "oui"
		is_head = toupper(r2$farmer_head_hh) %in% c("Y", "O"),
		hh_size = as.numeric(r2$total_number_hh),
		hh_adult_women = r2$females_17_35 + r2$females_36_65,
		hh_adult_men = r2$males_17_35 + r2$males_36_65,
		hh_child_18 = r2$children_0_16,
		hh_elders = r2$females_over_65 + r2$males_over_65,
		education = education,
		farming_experience = as.numeric(r2$farming_for_years),
		farmer_role = role,
		hired_labour = toupper(r2$hired_labour_outside_hh) == "Y",
		offfarm_worker = toupper(r2$work_on_other_people_fields) == "Y"
	)
	d2$is_head[is.na(r2$farmer_head_hh)] <- NA
	d2$age[which(d2$age < 12)] <- NA
	d2$farming_experience[which(d2$farming_experience == 0 | d2$farming_experience > d2$age)] <- NA
	d2$hh_size[which(d2$hh_size == 0)] <- NA
	i <- which(rowSums(d2[, c("hh_adult_women", "hh_adult_men", "hh_child_18", "hh_elders")]) == 0)
	d2[i, c("hh_adult_women", "hh_adult_men", "hh_child_18", "hh_elders")] <- NA

	# a_general_3.csv: income
	r3$src <- trimws(tolower(r3$importance_agriculture_hh))
	r3$src <- carobiner::replace_values(r3$src,
		c("remitttances", "manpower at the neighbor", "briclk manufacturing", "menusier", "constructor"),
		c("remittances", "casual labour", "brick making", "carpentry", "construction"))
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
	animal[grepl("^pig", x)] <- "pig"
	animal[grepl("chiken|^hens?$|poules", x)] <- "chicken"
	animal[grepl("guine|cob+aye|cavy", x)] <- "guinea pig"
	animal[grepl("rabbit", x)] <- "rabbit"
	animal[grepl("duck", x)] <- "duck"
	animal[grepl("dinde", x)] <- "turkey"
	animal[grepl("dog", x)] <- "dog"
	dlong <- data.frame(hhid = r4$farm_id, animal = animal, heads = as.numeric(r4$livestock_number))
	dlong <- dlong[dlong$hhid %in% r1$farm_id, ]
	dlong <- aggregate(heads ~ hhid + animal, dlong, sum)

	# b_inputs_1.csv
	x <- tolower(r5$mineral_fertiliser_season_1)
	inp <- cbind(
		ifelse(is.na(r5$legume_varieties_1_season_1), NA, "legume seed"),
		ifelse(grepl("npk", x), "NPK", NA),
		ifelse(grepl("dap", x), "DAP", NA),
		ifelse(grepl("ure[ae]", x), "urea", NA),
		ifelse(grepl("tsp", x), "TSP", NA),
		ifelse(grepl("compost|manure", tolower(r5$organic_inputs_season_1)), "compost or manure", NA),
		ifelse(is.na(r5$inoculants_season_1), NA, "inoculant"))
	d5 <- data.frame(hhid = r5$farm_id, inputs_received = apply(inp, 1, \(x) paste(na.omit(x), collapse = ";")))
	d5 <- d5[d5$inputs_received != "", ]

	# c_land_holding_management.csv: farm size and crop rotation
	d6 <- data.frame(hhid = r6$farm_id, farmland = as.numeric(r6$farm_size_ha))
	d6$farmland[which(d6$farmland == 0 | d6$farmland > 80)] <- NA
	rot <- sapply(1:2, \(k) {
		s <- r6[, paste0("crop_rotation_", k, "_season_", 1:4)]
		apply(s, 1, \(i) {
			x <- sapply(i[!is.na(i)], \(j) if (grepl("fallow|jachere", tolower(j))) "none" else paste(unique(split_crops(j)), collapse = "_"))
			paste(x[x != ""], collapse = ";")
		})
	})
	d6$crop_rotation <- apply(rot, 1, \(x) paste(unique(x[x != ""]), collapse = "#"))
	d6$crop_rotation[d6$crop_rotation == ""] <- NA

	# d_crop_production_use.csv
	r8$crop <- clean_crop(r8$crop)
	# one crop is written as "cassava bean"
	r8$crop[which(r8$crop == "cassava bean")] <- NA
	amount <- lapply(r8[, c("total_production_farm", "amount_for_sale", "amount_for_hh", "amount_for_payment_food_hired_lab", "amount_kept_seed_planting")], \(x) {
		# "12O" is 120
		x <- gsub("O$", "0", toupper(x))
		x[which(x == "UNKNOWN")] <- NA
		as.numeric(x)
	})
	d8 <- data.frame(r8$farm_id, r8$crop, amount)
	names(d8) <- c("hhid", "crop", "crop_production", "crop_amount_sold", "crop_amount_consumed", "crop_amount_labour", "crop_amount_seed")
	d8 <- aggregate(. ~ hhid + crop, d8, sum, na.action = na.pass)

	# c_land_holding_management_2.csv: fields
	# harvests changed to dates by a spreadsheet; see notes
	r7$harvest_amount <- carobiner::replace_values(r7$harvest_amount,
		c("5/15/2013", "2/20/2013", "7/12/2013", "8/1/2025", "10/20/2020", "5/20/2025", "10/30/1935", "10/20/1960"),
		c("5/15", "2/20", "7/12", "8/25", "10/20/20", "5/20/25", "10/30/35", "10/20/60"))
	harv <- trimws(tolower(r7$harvest_amount))
	harv[is.na(harv) | harv == "-88"] <- ""
	harv <- gsub("unknown?", "", gsub(" and | et ", "/", gsub(",", ".", harv)))
	# also keep an empty amount at the end
	harv <- lapply(strsplit(paste0(gsub("\\s", "", harv), "/end"), "/"), \(x) as.numeric(ifelse(x == "", NA, x)[x != "end"]))

	r7$crops_grown[grepl("^trees$", tolower(trimws(r7$crops_grown))) & grepl("eucal", tolower(r7$varieties))] <- "eucalyptus"
	r7$crops_grown[grepl("trees$", tolower(trimws(r7$crops_grown))) & grepl("eucal", tolower(r7$varieties))] <- "100% eucalyptus"
	crops <- lapply(r7$crops_grown, split_crops)
	n <- lengths(crops)
	shares <- lapply(r7$crops_grown, \(s) {
		s <- gsub("([0-9]),([0-9])", "\\1.\\2", s)
		as.numeric(gsub(" ?%", "", unlist(regmatches(s, gregexpr("[0-9.]+ ?%", s))))) / 100
	})
	size <- ifelse(r7$size_ha > 0, r7$size_ha, NA)

	x <- toupper(trimws(r7$min_fert_type))
	ft <- cbind(
		ifelse(grepl("NPK", x), "NPK", NA),
		ifelse(grepl("DAP", x), "DAP", NA),
		ifelse(grepl("UREA", x), "urea", NA)
	)
	ftype <- apply(ft, 1, \(x) paste(na.omit(x), collapse = ";"))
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

	# N, P and K are known for urea and for the 17-17-17 NPK
	npk <- ftype == "NPK" & grepl("17", x)
	fN <- ifelse(ftype == "none", 0, ifelse(ftype == "urea", 0.46, ifelse(npk, 0.17, NA)))
	fP <- ifelse(ftype %in% c("none", "urea"), 0, ifelse(npk, 0.17 / 2.29, NA))
	fK <- ifelse(ftype %in% c("none", "urea"), 0, ifelse(npk, 0.17 / 1.2051, NA))

	fields <- data.frame(
		hhid = r7$farm_id,
		field_id = as.character(r7$field),
		field_size = size,
		varieties = r7$varieties,
		fertilizer_used = fused,
		fertilizer_type = ftype,
		fertilizer_amount = rate,
		N_fertilizer = rate * fN,
		P_fertilizer = rate * fP,
		K_fertilizer = rate * fK,
		OM_used = toupper(r7$organic_input_applied) == "Y",
		inoculated = toupper(r7$inoculant_applied) == "Y",
		total = sapply(harv, \(x) if (length(x) == 1) x else NA)
	)

	# one row for each crop in a field
	d7 <- fields[rep(1:nrow(fields), n), ]
	d7$crop <- unlist(crops)
	d7$intercropped <- rep(n > 1, n)
	d7$intercrops <- unlist(lapply(crops[n > 0], \(x) sapply(seq_along(x), \(i) paste(x[-i], collapse = ";"))))
	d7$intercrops[!d7$intercropped] <- NA
	share <- unlist(lapply(which(n > 0), \(i) if (length(shares[[i]]) == n[i]) shares[[i]] else rep(NA, n[i])))
	d7$intercrop_fraction <- ifelse(d7$intercropped & share < 1, share, NA)
	d7$harvest <- unlist(lapply(which(n > 0), \(i) if (length(harv[[i]]) == n[i]) harv[[i]] else rep(NA, n[i])))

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
	x <- tolower(r7$crops_grown)
	part <- fields[n == 1 & sapply(shares, \(s) length(s) > 0 && sum(s) < 1), ]
	i <- !d7$intercropped & paste(d7$hhid, d7$field_id) %in% paste(part$hhid, part$field_id)
	d7$yield <- ifelse(i, NA, d7$harvest / d7$field_size)
	d7$yield[which(d7$yield == 0)] <- NA
	d7$intercropped[i] <- NA

	# varieties are given for the field. In intercropped fields, only use the names that clearly belong to one of the crops
	v <- toupper(gsub("\\s+", " ", d7$varieties))
	v <- gsub("CO[A-Z]* ?[MLB]{2,3}[ .]*[0O]*[14]?9?|(^|[^A-Z])MLB[ .]*0*1", ";CODMLB001;", v)
	v <- gsub("R[WR]+[KRL ]*0?10|RW10", ";RWR10;", v)
	v <- gsub("P[KO]? ?0?6(,|\\.|/|;| |$)", ";PK6;", v)
	v <- gsub("SB ?24", ";SB24;", v)
	v <- gsub("SAWA[ZS]?[ -]?(SAWA|AWA|WAZA|SAW|WA)?[A-Z]*", ";SAWASAWA;", v)
	v <- strsplit(gsub("([(][A-Z]+[)])", "", v), " ?(,|/|;|&| AND | ET |\\. ) ?")
	v <- lapply(v, \(x) unique(trimws(x[!(trimws(x) %in% c("", "-88", "N/A", "NO SPECIFY", "."))])))
	known <- list(
		"common bean" = "^(CODMLB001|RWR10|M'SOLE|NJ?W?I[JN]?[JW]INJ?W?I|NJWI[JN]JWI|SUD AFRICA|SOUTH AFRICA|D6)",
		"soybean" = "^(SB24|PK6|IMPERIALS?|LMPERIAL)$",
		"cassava" = "^(SAWASAWA|LIYAYI|M'BAILO|MWA ?BAILO|MAYOMBE)$",
		"sweetpotato" = "^MUGANDE$",
		"maize" = "^(BAMBOUS?|KASS?AI( II)?)$",
		"banana" = "^(NDUNDU|NSHIKAZI|BARABESHA|GROS MICHEL)$"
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
	i <- which(d7$variety %in% c("LOCAL", "LOCOL", "LOCALE", "LOCAL VARIETY", "ORDINARY"))
	d7$variety[i] <- "local"
	d7$varieties <- d7$harvest <- d7$total <- NULL

	legumes <- c("common bean", "soybean", "groundnut", "pea", "legume")
	cereals <- c("maize", "sorghum", "wheat")
	limit <- ifelse(d7$crop %in% c(legumes, "coffee"), 5000, ifelse(d7$crop %in% cereals, 8500, 60000))
	d7$yield[which(d7$yield > limit)] <- NA

	# e_changes_production_use_2.csv
	kg <- tolower(r10$yield_unit_4_years_ago) %in% c("kg", "kgs")
	d10 <- data.frame(
		hhid = r10$farm_id,
		crop = clean_crop(r10$crop),
		crop_production_past = ifelse(kg, r10$yield_amount_4_years_ago, NA),
		# the larger numbers are not in ha
		crop_area_past = ifelse(r10$legume_area_4_years_ago_ha > 12, NA, r10$legume_area_4_years_ago_ha)
	)
	d10 <- aggregate(. ~ hhid + crop, d10, sum, na.action = na.pass)

	# e_changes_legume_haulm_process.csv
	use <- tolower(r9$haulm_use_now)
	use <- cbind(
		ifelse(grepl("animal|livestock|fodder|chiken", use), "fed to livestock", NA),
		ifelse(grepl("comp|copm", use), "compost", NA),
		ifelse(grepl("manure|fumier|fertili[sz]", use) & !grepl("compost", use), "manure", NA),
		ifelse(grepl("spread|bury", use), "left in the field", NA),
		ifelse(grepl("burn|bunring", use), "burned", NA),
		ifelse(grepl("sell", use), "sold", NA)
	)
	use <- apply(use, 1, \(x) paste(na.omit(x), collapse = ";"))
	x <- tolower(r9$legume_haulm_type)
	soy <- grepl("so[yt]", x)
	bean <- grepl("bea+n", gsub("so[yt]a? ?bean", "", x))
	nut <- grepl("nut", x)
	d9 <- data.frame(
		hhid = r9$farm_id[c(which(soy), which(bean), which(nut))],
		crop = rep(c("soybean", "common bean", "groundnut"), c(sum(soy), sum(bean), sum(nut))),
		residue_use = use[c(which(soy), which(bean), which(nut))]
	)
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
	d$yield_part[d$crop %in% c(legumes, "coffee")] <- "seed"
	d$yield_part[d$crop %in% c("cassava", "sweetpotato")] <- "roots"
	d$yield_part[d$crop %in% c("potato", "taro")] <- "tubers"
	d$yield_part[d$crop == "onion"] <- "bulbs"
	d$yield_part[d$crop == "sugarcane"] <- "stems"
	d$yield_part[d$crop %in% c("banana", "tomato", "eggplant", "cucumber")] <- "fruit"
	d$yield_part[d$crop %in% c("cabbage", "amaranth")] <- "leaves"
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
