# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# soil_P_method: method used to determine soil_P (Olsen)
# soil_quality_relative: soil fertility of the N2Africa plot, relative to the own plot
# soil_erosion: are there signs of soil erosion?
# soil_conservation: soil conservation structures present
# offfarm_worker: does a household member work on land of other people?
# inputs_received: agricultural inputs acquired by the farmer
# previous_fertilizer_type: fertilizers used on the plot in the previous season
# previous_OM_type: organic fertilizers used on the plot in the previous season

carob_script <- function(path) {

"
N2Africa farm monitoring - Ethiopia, 2013

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	Jamma: weights (888 to 3213) are taken as g from 8 m2; if they are kg/ha, the yields are 20% lower.
	Sinana: faba bean yields are up to 8.3 t/ha; high for farms, but kept.
	The amount of DAP is equal to 25 kg/ha at all sites; that is low and it may be the amount of P2O5.
	Soil data: some farms have the same texture, P and CEC as another farm, and pH and N are often per village.
"

notes <- "
	Farms have four plots: two varieties of common bean, chickpea or faba bean, with and without inoculant and DAP.
	In Bichena, Jamma and Yilmana Densa all plots have DAP, and the treatments are variety and inoculant.
	The unit of the weight is different between sites: kg in Boricha, Shalla, Mandura, Bichena and Damot Gale, g in Jamma.
	Sinana has yields in t/ha: multiplied with the area of 4.8 m2 these are exact weights in 0.1 g.
	Yilmana Densa has yields in 100 kg/ha: multiplied with the area of 4 m2 these are exact weights in g.
	The amount of fertilizer is for the plot (100 or 12 m2), and not for the harvested area.
	Farm Boricha 015 has impossible yields (7 to 8.5 t/ha of common bean from 2 m2); set to missing.
	Farm Boricha 003 has no crop, variety or inputs and was removed.
	Blank inoculant and fertilizer are taken as not used, as on the control plots of other farms.
	Mandura 001 and 005 have no harvest weights. Shalla has no dates; the year is from the season.
	Chemicals used in Jamma are DAP according to the brand name, and not a pesticide.
	Latitude and longitude were switched in Sinana. Coordinates have one decimal.
	Boricha 001 (38.9 E), Mandura 003 (36.9 E) and 005 (11.6 N) are outside the district; the village or district median was used.
	Farms without coordinates have the median of the village or district (Shalla) or the centre of the district.
	Bichena is the main town of the Enemay district.
	Harvest 36 days after planting (Bichena 002), and weeding before planting or in 2005 were removed.
	Soil K of 23.4 and CEC of 1.4 and 6.05 cmol/kg are impossible and were removed.
	Livestock is in the long table.
	NOT PROCESSED
	a_general.csv: legumes grown on other fields
	a_technician.csv: names of the technicians
	b_info_site_2.csv: inoculant used in the last season, crops and inputs two seasons ago
	c_use_of_package_2.csv: handling of the inoculant
	f_farmer_assessment.csv: scores 1, 2 and 3 for the plots, these are not explained
	g_treatments (4 files): opinions of the farmers
"

	uri <- "doi:10.25502/m5h6-cj32/d"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety;inoculated;fertilizer_type",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "a_general.csv"]
	f2 <- ff[basename(ff) == "a_family_composition.csv"]
	f3 <- ff[basename(ff) == "a_livestock.csv"]
	f4 <- ff[basename(ff) == "a_inputs.csv"]
	f5 <- ff[basename(ff) == "b_conservation_structure.csv"]
	f6 <- ff[basename(ff) == "b_info_site_1.csv"]
	f7 <- ff[basename(ff) == "b_info_site_2.csv"]
	f8 <- ff[basename(ff) == "c_use_of_package_1.csv"]
	f9 <- ff[basename(ff) == "c_use_of_package_3.csv"]
	f10 <- ff[basename(ff) == "d_cropping_calendar.csv"]
	f11 <- ff[basename(ff) == "e_harvest.csv"]
	f12 <- ff[basename(ff) == "h_soil_data.csv"]

	# household
	r1 <- read.csv(f1, na.strings = c("", "NA"))
	# family composition
	r2 <- read.csv(f2, na.strings = c("", "NA"))
	# number of animals
	r3 <- read.csv(f3, na.strings = c("", "NA"))
	# inputs acquired
	r4 <- read.csv(f4, na.strings = c("", "NA"))
	# soil conservation structures
	r5 <- read.csv(f5, na.strings = c("", "NA"))
	# site
	r6 <- read.csv(f6, na.strings = c("", "NA"))
	# crops and inputs in the previous seasons
	r7 <- read.csv(f7, na.strings = c("", "NA"))
	# variety and inputs by plot
	r8 <- read.csv(f8, na.strings = c("", "NA"))
	# spacing (cm) and germination by plot
	r9 <- read.csv(f9, na.strings = c("", "NA"))
	# dates
	r10 <- read.csv(f10, na.strings = c("", "NA"))
	# harvested area (m2) and weight by plot
	r11 <- read.csv(f11, na.strings = c("", "NA"))
	# soil analysis by farm
	r12 <- read.csv(f12, na.strings = c("", "NA"))

	edu <- tolower(trimws(r1$highest_education_household))
	edu <- ifelse(edu == "0", NA, ifelse(edu == "no", "none", ifelse(grepl("read", edu), "literate",
		ifelse(grepl("diploma|degree|college", edu), "tertiary",
		ifelse(grepl("^1$|^2$|^5$|primary|^6th|^7th|grade 7", edu), "primary school", "secondary school")))))
	sinana <- r1$district == "Sinana"
	d1 <- data.frame(
		hhid = r1$farm_id,
		country = "Ethiopia",
		location = carobiner::fix_name(gsub("Shalo", "Shelo", gsub("Balela", "Balelo", trimws(r1$vilage))), "title"),
		district = r1$district,
		# switched in Sinana
		latitude = ifelse(sinana, r1$gps_longitude, r1$gps_latitude),
		longitude = ifelse(sinana, r1$gps_latitude, r1$gps_longitude),
		elevation = r1$gps_altitude,
		sex = r1$gender_of_farmer,
		age = ifelse(r1$age > 0, r1$age, NA),
		is_head = r1$interviewee_head_household == "Y",
		education = edu,
		farmland = ifelse(r1$farm_size_ha > 0, r1$farm_size_ha, NA),
		hired_labour = r1$hired_labour == "Y",
		offfarm_worker = r1$family_working_other_people_land == "Y"
	)
	# names in GADM
	adm <- data.frame(
		district = c("Bichena", "Boricha", "Damot Gale", "Jamma", "Mandura", "Shalla", "Sinana", "Yilmana Densa"),
		adm1 = c("Amhara", "Southern Nations, Nationalities", "Southern Nations, Nationalities", "Amhara", "Benshangul-Gumaz", "Oromia", "Oromia", "Amhara"),
		adm2 = c("Misraq Gojjam", "Sidama", "Wolayita", "Debub Wollo", "Metekel", "Mirab Arsi", "Bale", "Mirab Gojjam"),
		adm3 = c("Enemay", "Boricha", "Damot Gale", "Jama", "Mandura", "Shalla", "Sinana", "Yilmana Densa")
	)
	d1 <- merge(d1, adm, by = "district", all.x = TRUE)

	# outside of the district
	i <- d1$hhid %in% c("FM_ETH_BEAN_BABYTRIAL_BORICHA_001_HWU", "FM_ETH_BEAN_BABYTRIAL_MANDURA_003_EIAR_PARC", "FM_ETH_BEAN_BABYTRIAL_MANDURA_005_EIAR_PARC")
	d1$latitude[i] <- d1$longitude[i] <- NA
	d1$geo_from_source <- !is.na(d1$latitude)
	d1$geo_uncertainty <- ifelse(d1$geo_from_source, 8000, 20000)
	d1$geo_source <- NA
	# farms without coordinates get the median of the farms in the same village, or else in the same district
	for (v in c("location", "district")) {
		x <- aggregate(d1[c("latitude", "longitude")], d1[v], \(i) median(i, na.rm = TRUE))
		i <- which(is.na(d1$latitude) & d1[[v]] %in% x[[v]][!is.na(x$latitude)])
		k <- match(d1[[v]][i], x[[v]])
		d1$latitude[i] <- x$latitude[k]
		d1$longitude[i] <- x$longitude[k]
		d1$geo_source[i] <- paste("median of the farms in the same", ifelse(v == "location", "village", "district"))
	}
	# centroids
	i <- d1$district == "Bichena"
	d1$latitude[i] <- 10.49
	d1$longitude[i] <- 38.21
	d1$geo_uncertainty[i] <- 27000
	d1$geo_source[i] <- "GADM 4.1, adm3"
	i <- d1$district == "Yilmana Densa"
	d1$latitude[i] <- 11.25
	d1$longitude[i] <- 37.59
	d1$geo_uncertainty[i] <- 35000
	d1$geo_source[i] <- "GADM 4.1, adm3"
	d1$district <- NULL

	d2 <- data.frame(
		hhid = r2$farm_id,
		hh_child_18 = r2$no_females_0_16_years + r2$no_males_0_16_years,
		hh_adult_women = r2$no_females_17_60_years,
		hh_adult_men = r2$no_males_17_60_years,
		hh_elders = r2$no_females_over_60_years + r2$no_males_over_60_years
	)
	d2$hh_size <- rowSums(d2[, -1])
	d2[which(d2$hh_size == 0), -1] <- NA

	d3 <- data.frame(
		hhid = r6$farm_id,
		land_tenure = tolower(r6$owner_trial_plot),
		soil_quality = tolower(r6$perception_soil_fertility_farmer),
		soil_quality_relative = tolower(r6$fertility_n2africa_plot),
		soil_drainage = carobiner::replace_values(r6$soil_drainage, c("Good", "Moderate"),
			c("well drained", "moderately well drained")),
		soil_erosion = r6$signs_of_soil_erosion_plot == "Y",
		has_structure = r6$soil_conservation_structures == "Y"
	)
	x <- aggregate(list(soil_conservation = tolower(r5$conservation_method)), list(hhid = r5$farm_id), \(i) paste(unique(i), collapse = ";"))
	d3 <- merge(d3, x, by = "hhid", all.x = TRUE)
	i <- is.na(d3$soil_conservation)
	d3$soil_conservation[i] <- ifelse(d3$has_structure[i], "unknown", "none")
	d3$has_structure <- NULL
	d3$land_tenure[which(d3$land_tenure == "other (specify)")] <- "other"

	# dates; zero is used for missing days, months and years
	x <- c(planting_date = "planting", fertilizer_date = "min_fert",
		harvest_date = "harvest", weeding1 = "weeding_1", weeding2 = "weeding_2", weeding3 = "weeding_3")
	d4 <- data.frame(hhid = r10$farm_id)
	for (i in names(x)) {
		y <- r10[[paste0("date_", x[i], "_yyyy")]]
		m <- r10[[paste0("date_", x[i], "_mm")]]
		dd <- r10[[paste0("date_", x[i], "_dd")]]
		d4[[i]] <- ifelse(y == 0, NA, sprintf("%d-%02d-%02d", y, m, dd))
	}
	# harvest within 50 days after planting is not possible
	i <- which(as.Date(d4$harvest_date) - as.Date(d4$planting_date) < 50)
	d4$harvest_date[i] <- NA
	# weeding before planting
	for (i in c("weeding1", "weeding2", "weeding3")) d4[[i]][which(d4[[i]] <= d4$planting_date)] <- NA
	w <- d4[c("weeding1", "weeding2", "weeding3")]
	d4$weeding_times <- as.integer(rowSums(!is.na(w)))
	d4$weeding_dates <- apply(w, 1, \(i) paste(sort(unique(i[!is.na(i)])), collapse = ";"))
	d4$weeding_dates[d4$weeding_times == 0] <- NA
	d4$weeding_times[d4$weeding_times == 0] <- NA
	d4[c("weeding1", "weeding2", "weeding3")] <- NULL
	d4$planting_date[is.na(d4$planting_date)] <- "2013"

	# previous season
	x <- c("maize" = "maize", "common bean" = "common bean|hari*cot*|haricoat", "teff" = "tef", "wheat" = "wheat",
		"barley" = "barley", "potato" = "^potato|and potato", "sweetpotato" = "sweet potato", "tomato" = "tomato",
		"finger millet" = "finger millet", "sesame" = "sesame", "sorghum" = "sorghum", "pea" = "field pea", "none" = "fallow")
	y <- sapply(x, \(i) grepl(i, tolower(r7$main_crop_last_season)))
	prevcrop <- apply(y, 1, \(i) paste(names(x)[i], collapse = ";"))
	x <- tolower(r7$type_synth_fert_last_season)
	fert <- ifelse(x == "no", "none", ifelse(grepl("urea", x), "DAP;urea", "DAP"))
	fert[is.na(x)] <- NA
	d5 <- data.frame(
		hhid = r7$farm_id,
		previous_crop = ifelse(prevcrop == "", NA, prevcrop),
		previous_fertilizer_type = fert,
		previous_OM_type = carobiner::replace_values(r7$type_organic_fert_last_season, c("No", "Compost", "Manure"), c("none", "compost", "farmyard manure"))
	)

	# inputs acquired. Seed of legumes and cereals, and planting material
	x <- c("maize seed" = "maize", "teff seed" = "teff", "wheat seed" = "wheat", "common bean seed" = "bean|adengare", "potato seed" = "^potato",
		"sweetpotato cuttings" = "sweet potato", "finger millet seed" = "fing[eu]r millet", "sesame seed" = "sesame", "sorghum seed" = "sorg",
		"oats seed" = "oat", "mango seedlings" = "mango", "coffee seedlings" = "coffee", "banana seedlings" = "banana", "taro seed" = "taro",
		"DAP" = "dap", "urea" = "urea", "organic fertilizer" = "man+[uo]re|organic", "herbicide" = "2-4-d|palas|weed killer",
		"fungicide" = "f[eu]ngicide", "pesticide" = "pesticide")
	y <- sapply(x, \(i) grepl(i, tolower(r4$input)))
	y <- data.frame(hhid = r4$farm_id, inputs_received = apply(y, 1, \(i) paste(names(x)[i], collapse = ";")))
	y <- y[y$inputs_received != "", ]
	d7 <- aggregate(inputs_received ~ hhid, y, \(i) paste(sort(unique(unlist(strsplit(i, ";")))), collapse = ";"))

	crop <- tolower(r8$crop)
	dap <- toupper(trimws(r8$min_fertilizer_type)) %in% "DAP"
	compost <- r8$org_fertilizer_type %in% "Compost"
	# only in Sinana
	fungicide <- grepl("SINANA", r8$farm_id)
	d8 <- data.frame(
		hhid = r8$farm_id,
		plot_id = as.character(r8$plot_no),
		plot_area = ifelse(r8$plot_size == "3m*4m", 12, 100),
		crop = carobiner::replace_values(crop, c("bush bean", "chick pea"), c("common bean", "chickpea"), must_have = FALSE),
		variety = carobiner::replace_values(r8$variety, "Nassir", "Nasir", must_have = FALSE),
		inoculated = r8$inoculant_used %in% "Y",
		OM_used = compost,
		OM_type = ifelse(compost, "compost", "none"),
		OM_amount = ifelse(compost, r8$org_fertilizer_amount_kg, 0),
		fertilizer_used = dap,
		fertilizer_type = ifelse(dap, "DAP", "none"),
		fertilizer_amount = ifelse(dap, r8$min_fertiliser_amount_kg, 0),
		fungicide_used = ifelse(fungicide, TRUE, NA),
		fungicide_product = ifelse(fungicide, "mancozeb", NA)
	)

	d6 <- data.frame(
		hhid = r9$farm_id,
		plot_id = as.character(r9$plot_no),
		row_spacing = r9$crop_1_spacing_row_to_row,
		plant_spacing = r9$crop_1_spacing_plant_to_plant,
		germination_class = r9$crop_1_germination,
		planting_method = "line sowing"
	)

	# from kg, or from g in Jamma. Sinana has t/ha and Yilmana Densa has 100 kg/ha
	yield <- 10000 * r11$weight_grain / r11$area_harvested_m2
	yield <- ifelse(grepl("JAMMA", r11$farm_id), yield / 1000,
		ifelse(grepl("SINANA", r11$farm_id), r11$weight_grain * 1000,
		ifelse(grepl("YILMANA", r11$farm_id), r11$weight_grain * 100, yield)))
	d10 <- data.frame(
		hhid = r11$farm_id,
		plot_id = as.character(r11$plot_no),
		yield = yield,
		yield_part = ifelse(r11$crop_1_grain_unshelled %in% "Y", "pod", "seed")
	)
	# 7 to 8.5 t/ha
	d10$yield[d10$hhid == "FM_ETH_BEAN_BABYTRIAL_BORICHA_015_HWU"] <- NA

	d9 <- data.frame(
		# lower case letters in some of these
		hhid = toupper(r12$farm_id),
		soil_pH = r12$ph,
		soil_C_total = r12$tc.perc,
		# from % to mg/kg
		soil_N_total = r12$n.perc * 10000,
		soil_sand = r12$sand.perc,
		soil_silt = r12$silt.perc,
		soil_clay = r12$clay.perc,
		soil_P = r12$p_olsen.ppm,
		soil_P_method = ifelse(is.na(r12$p_olsen.ppm), NA, "Olsen"),
		soil_K_exch = ifelse(r12$k.cmol_per_kg > 20, NA, r12$k.cmol_per_kg),
		soil_Ca_exch = r12$ca.cmol_per_kg,
		soil_Mg_exch = r12$mg.cmol_per_kg,
		soil_Na_exch = r12$na.cmol_per_kg,
		# lower than the sum of the cations
		soil_CEC = ifelse(r12$cec.cmol_per_kg < 7, NA, r12$cec.cmol_per_kg)
	)

	# livestock (long table)
	x <- tolower(gsub("No. of ", "", r3$livestock))
	dlong <- data.frame(
		hhid = r3$farm_id,
		animal = carobiner::replace_values(x, c("goats", "pigs"), c("goat", "pig"), must_have = FALSE),
		heads = r3$no
	)
	dlong <- dlong[!grepl("other", dlong$animal), ]

	d <- merge(d8, d6, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d10, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- Reduce(\(x, y) merge(x, y, by = "hhid", all.x = TRUE), list(d, d1, d2, d3, d4, d5, d7, d9))
	dlong <- dlong[dlong$hhid %in% d$hhid, ]

	d$treatment <- paste0(ifelse(d$fertilizer_used, "+DAP", ""), ifelse(d$inoculated, "+inoculant", ""), ifelse(d$OM_used, "+compost", ""))
	d$treatment <- ifelse(d$treatment == "", "control", gsub("^[+]", "", d$treatment))

	d$OM_amount <- d$OM_amount * 10000 / d$plot_area
	d$fertilizer_amount <- d$fertilizer_amount * 10000 / d$plot_area
	# DAP has 18% N and 20.1% P
	d$N_fertilizer <- d$fertilizer_amount * 0.18
	d$P_fertilizer <- d$fertilizer_amount * 0.201
	d$K_fertilizer <- 0

	d$yield_part[is.na(d$yield)] <- NA
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)
	d$fertilizer_date[!d$fertilizer_used] <- NA
	d$intercrops <- "none"

	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
