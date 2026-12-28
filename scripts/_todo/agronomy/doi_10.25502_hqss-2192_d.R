# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# soil_quality_relative: soil fertility of the N2Africa plot, relative to the own plot
# soil_erosion: are there signs of soil erosion?
# soil_conservation: soil conservation structures present
# offfarm_worker: does a household member work on land of other people?
# farmer_role: role of the farmer in the N2Africa project (lead or satellite farmer)
# crop_manager: who manages the plot
# sale_manager: who decides on the use of the harvest
# inputs_received: agricultural inputs acquired by the farmer
# previous_fertilizer_type: fertilizers used on the plot in the previous season
# previous_OM_type: organic fertilizers used on the plot in the previous season

carob_script <- function(path) {

"
N2Africa farm monitoring - Ghana, 2012

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	Soybean yields between 4 and 6 t/ha from 20 m2 are high for farms in this region.
	The unit of farm_size is not given; it was taken as ha.
	Farm 266 has 6 kg of TSP on one plot of 200 m2, twice the amount on other farms.
"

notes <- "
	Three to five plots per farm. Soybean: TSP and inoculant; cowpea: two varieties, TSP and urea;
	groundnut: two varieties with and without TSP and KCl.
	The amount of TSP is for the plot (2.3 kg on 150 m2 or 3 kg on 200 m2, about 30 kg P/ha).
	The harvested area was 20 m2 within that plot.
	Plot sizes of 0, 20, 40, 60 and 600 m2 were changed to the size that goes with the amount of TSP.
	4.6 kg on four groundnut farms is the amount for two plots, according to the comments; changed to 2.3 kg.
	The amounts of KCl and urea are not given; N or K and the total amount are missing for these plots.
	On three farms (041, 254 and 313) the type and amount of fertilizer disagree; set to missing for these plots.
	Farm 081 has the weights in g. Yields above 6 t/ha are impossible and are missing.
	Farms 084, 109, 113, 010, 234, 300 and 288 have the same yields as other farms and were removed.
	The harvest of farm 267 plot 4 has no crop or inputs and was removed.
	The product cyperdicot in the column for organic fertilizer is an insecticide; no organic fertilizer was used.
	Coordinates have one decimal. Farms without coordinates have the median of the village or district.
	Nadowli and Daffiama are in Upper West, not in Northern.
	Altitudes above 400 are in feet and were changed to m.
	Harvest dates within 50 days after planting, and weeding on or before the day of planting were removed.
	Beans as the previous crop is taken as cowpea.
	Livestock is in the long table.
	NOT PROCESSED
	a_general.csv: names of the head of the household, legumes grown on other fields
	b_info_site_2.csv: inoculant used in the last season, crops and inputs two seasons ago
	c_use_of_package_3.csv: name of the insecticide, handling of the inoculant
	g_farmer_assessment.csv: scores 1, 2 and 3 for the plots, these are not explained
	f_treatments.csv: opinions of the farmers
"

	uri <- "doi:10.25502/hqss-2192/d"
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
	f5 <- ff[basename(ff) == "b_info_site_1.csv"]
	f6 <- ff[basename(ff) == "b_info_site_2.csv"]
	f7 <- ff[basename(ff) == "c_use_of_package_1.csv"]
	f8 <- ff[basename(ff) == "c_use_of_package_2.csv"]
	f9 <- ff[basename(ff) == "c_use_of_package_4.csv"]
	f10 <- ff[basename(ff) == "d_cropping_calendar.csv"]
	f11 <- ff[basename(ff) == "e_harvest.csv"]

	# household
	r1 <- read.csv(f1, na.strings = c("", "NA"))
	# family composition
	r2 <- read.csv(f2, na.strings = c("", "NA"))
	# number of animals
	r3 <- read.csv(f3, na.strings = c("", "NA"))
	# inputs acquired
	r4 <- read.csv(f4, na.strings = c("", "NA"))
	# site
	r5 <- read.csv(f5, na.strings = c("", "NA"))
	# crops and inputs in the previous seasons
	r6 <- read.csv(f6, na.strings = c("", "NA"))
	# plot size (m2)
	r7 <- read.csv(f7, na.strings = c("", "NA"))
	# variety and inputs by plot
	r8 <- read.csv(f8, na.strings = c("", "NA"))
	# spacing (cm) and germination by plot
	r9 <- read.csv(f9, na.strings = c("", "NA"))
	# dates
	r10 <- read.csv(f10, na.strings = c("", "NA"))
	# harvested area (m2) and weight by plot
	r11 <- read.csv(f11, na.strings = c("", "NA"))

	x <- tolower(gsub("[^A-Za-z]+", " ", r1$district))
	x <- carobiner::replace_values(x, c("dafiama", "nadwoli", "savelegu nanton", "kassena nankana east district", "gonyiri", "charikpong"),
		c("daffiama", "nadowli", "savelugu nanton", "kassena nankana east", "daffiama", "nadowli"), must_have = FALSE)
	edu <- tolower(trimws(gsub("[(].*", "", r1$highest_education_household)))
	edu <- ifelse(grepl("^ni", edu), "none", ifelse(grepl("jhs|jss|junior", edu), "junior secondary school",
		ifelse(grepl("^shs|sss|^ssce", edu), "senior secondary school", ifelse(grepl("^sec", edu), "secondary school",
		ifelse(grepl("^prim", edu), "primary school", ifelse(edu == "2", NA, edu))))))
	d1 <- data.frame(
		hhid = r1$farm_id,
		season = "wet",
		country = "Ghana",
		adm1 = ifelse(x %in% c("wa east", "nadowli", "daffiama"), "Upper West",
			ifelse(x %in% c("chereponi", "karaga", "savelugu nanton"), "Northern", "Upper East")),
		adm2 = carobiner::fix_name(x, "title"),
		location = carobiner::fix_name(trimws(r1$vilage), "title"),
		latitude = ifelse(r1$gps_latitude == 0, NA, r1$gps_latitude),
		longitude = ifelse(r1$gps_longitude == 0, NA, r1$gps_longitude),
		# above 400 it is in feet; values below 60 are impossible in this region
		elevation = ifelse(r1$gps_altitude < 60, NA, ifelse(r1$gps_altitude > 400, round(r1$gps_altitude * 0.3048), r1$gps_altitude)),
		sex = r1$gender_of_farmer,
		age = ifelse(r1$age > 0, r1$age, NA),
		farmer_role = ifelse(grepl("^sat", tolower(r1$role_farmer)), "satellite farmer", ifelse(is.na(r1$role_farmer), NA, "lead farmer")),
		is_head = r1$interviewee_head_household == "Y",
		education = edu,
		farmland = ifelse(r1$farm_size > 0, r1$farm_size, NA),
		hired_labour = r1$hired_labour == "Y",
		offfarm_worker = r1$family_working_other_people_land == "Y"
	)
	d1$geo_from_source <- !is.na(d1$latitude)
	d1$geo_uncertainty <- ifelse(d1$geo_from_source, 8000, 25000)
	d1$geo_source <- NA
	# farms without coordinates get the median of the farms in the same village, or else in the same district
	for (v in c("location", "adm2")) {
		x <- aggregate(d1[c("latitude", "longitude")], d1[v], \(i) median(i, na.rm = TRUE))
		i <- which(is.na(d1$latitude) & d1[[v]] %in% x[[v]][!is.na(x$latitude)])
		k <- match(d1[[v]][i], x[[v]])
		d1$latitude[i] <- x$latitude[k]
		d1$longitude[i] <- x$longitude[k]
		d1$geo_source[i] <- paste("median of the farms in the same", ifelse(v == "adm2", "district", "village"))
	}
	i <- d1$adm2 == "Garu Tempane"
	d1$latitude[i] <- 10.85
	d1$longitude[i] <- -0.18
	d1$geo_source[i] <- "LLM memory"

	d2 <- data.frame(
		hhid = r2$farm_id,
		hh_child_18 = r2$no_females_0_16_years + r2$no_males_0_16_years,
		hh_adult_women = r2$no_females_17_35_years + r2$no_females_36_60_years,
		hh_adult_men = r2$no_males_17_35_years + r2$no_males_36_60_years,
		hh_elders = r2$no_females_over_60_years + r2$no_males_over_60_years
	)
	d2$hh_size <- rowSums(d2[, -1])
	d2[which(d2$hh_size == 0), -1] <- NA

	d3 <- data.frame(
		hhid = r5$farm_id,
		land_tenure = tolower(r5$owner_trial_plot),
		crop_manager = tolower(trimws(r5$who_manages_plot)),
		sale_manager = tolower(trimws(r5$who_decides_use_harvest)),
		landscape_position = tolower(trimws(r5$location_plot_landscape)),
		soil_quality = tolower(r5$perception_soil_fertility_farmer),
		soil_quality_relative = tolower(r5$soil_fertility_rel_to_own_plot),
		soil_drainage = carobiner::replace_values(r5$soil_drainage, c("Good", "Moderate", "Poor"),
			c("well drained", "moderately well drained", "poorly drained"), must_have = FALSE),
		soil_erosion = r5$signs_of_soil_erosion == "Y",
		soil_conservation = tolower(r5$which_structure)
	)
	i <- is.na(d3$soil_conservation)
	d3$soil_conservation[i] <- ifelse(r5$presence_soil_conservation_struc[i] == "Y", "unknown", "none")
	d3$soil_conservation[which(d3$soil_conservation == "other (specify)")] <- "other"
	x <- d3$soil_quality_relative
	d3$soil_quality_relative <- ifelse(grepl("better", x), "better than in most fields",
		ifelse(grepl("poorer", x), "poorer than in most other fields", ifelse(grepl("same", x), "same as in other fields", NA)))
	for (i in c("crop_manager", "sale_manager")) {
		x <- d3[[i]]
		d3[[i]] <- ifelse(is.na(x), NA, ifelse(x %in% c("husband", "household head", "family head"), "husband",
			ifelse(x == "wive", "wife", ifelse(x == "both", "husband;wife", "other"))))
	}
	d3$landscape_position <- ifelse(grepl("^foot *pl|^pl*ai", d3$landscape_position), "plain", ifelse(grepl("^foot", d3$landscape_position), "foot slope",
		ifelse(grepl("^slop", d3$landscape_position), "slope", d3$landscape_position)))
	# the year is missing for some dates
	for (i in grep("_yyyy$", names(r10), value = TRUE)) {
		k <- which(r10[[i]] == 0 & r10[[gsub("yyyy$", "mm", i)]] > 0)
		r10[[i]][k] <- 2012
	}

	# dates; zero is used for missing days, months and years
	x <- c(planting_date = "planting", OM_date = "organic_fert", fertilizer_date = "min_fert",
		harvest_date = "harvest", weeding1 = "weeding_1", weeding2 = "weeding_2", weeding3 = "weeding_3")
	d4 <- data.frame(hhid = r10$farm_id)
	for (i in names(x)) {
		y <- r10[[paste0("date_", x[i], "_yyyy")]]
		m <- r10[[paste0("date_", x[i], "_mm")]]
		dd <- r10[[paste0("date_", x[i], "_dd")]]
		d4[[i]] <- ifelse(is.na(y) | y == 0, NA, ifelse(is.na(m) | m == 0, y,
			ifelse(is.na(dd) | dd == 0, sprintf("%d-%02d", y, m), sprintf("%d-%02d-%02d", y, m, dd))))
	}
	# planted in August; the other dates of the farm are from 9 August on
	d4$planting_date[d4$planting_date %in% "2012-10-09"] <- "2012-08-09"
	# planted after the harvest, and in April, four months before the first weeding
	d4$planting_date[d4$planting_date %in% c("2012-11-11", "2012-04-04")] <- NA
	d4$fertilizer_date[d4$fertilizer_date %in% "2012-04-04"] <- NA
	# harvest within 50 days after planting is not possible
	i <- which(nchar(d4$planting_date) == 10 & nchar(d4$harvest_date) == 10)
	i <- i[as.Date(d4$harvest_date[i]) - as.Date(d4$planting_date[i]) < 50]
	d4$harvest_date[i] <- NA
	# weeding on the day of planting, or before that
	for (i in c("weeding1", "weeding2", "weeding3")) d4[[i]][which(d4[[i]] <= d4$planting_date)] <- NA
	w <- d4[c("weeding1", "weeding2", "weeding3")]
	d4$weeding_times <- as.integer(rowSums(!is.na(w)))
	d4$weeding_dates <- apply(w, 1, \(i) paste(sort(unique(i[!is.na(i)])), collapse = ";"))
	d4$weeding_dates[d4$weeding_times == 0] <- NA
	d4$weeding_times[d4$weeding_times == 0] <- NA
	d4[c("weeding1", "weeding2", "weeding3")] <- NULL

	# previous season
	x <- c("maize" = "maize|miaze|, corn|a/corn", "sorghum" = "sorgh|g/corn|gui[an]|guiea|guain|giun",
		"groundnut" = "g/n|gro[a-z]*n|chinese|samnut|yardakar", "cowpea" = "cowp|kan+a|^bean|/bean",
		"bambara groundnut" = "bambar", "soybean" = "soy", "millet" = "millet", "rice" = "rice", "yam" = "yam",
		"cassava" = "cassava", "sweetpotato" = "sweet pot", "potato" = "^potato", "pepper" = "pepper", "onion" = "onion",
		"tomato" = "tomato", "melon" = "melon", "none" = "fallow|follow")
	y <- sapply(x, \(i) grepl(i, gsub("bambara (ground|bean)[a-z]*", "bambara", tolower(r6$main_crop_last_season))))
	prevcrop <- apply(y, 1, \(i) paste(names(x)[i], collapse = ";"))
	prevcrop[prevcrop == ""] <- NA
	x <- tolower(r6$type_synth_fert_last_season)
	fert <- cbind(ifelse(grepl("npk|15|23-10", x), "NPK", NA), ifelse(grepl("s/a|sul", x), "DAS", NA),
		ifelse(grepl("tsp", x), "TSP", NA), ifelse(grepl("mop", x), "KCl", NA), ifelse(grepl("urea", x), "urea", NA), ifelse(grepl("^nil", x), "none", NA))
	fert <- apply(fert, 1, \(i) paste(i[!is.na(i)], collapse = ";"))
	om <- tolower(r6$type_organic_fert_last_season)
	d5 <- data.frame(
		hhid = r6$farm_id,
		previous_crop = prevcrop,
		previous_fertilizer_type = ifelse(fert == "", NA, fert),
		previous_OM_type = ifelse(grepl("^nil", om), "none", ifelse(grepl("animal", om), "farmyard manure", NA))
	)

	# inputs acquired
	x <- c("maize seed" = "maize", "cowpea seed" = "cowpea", "soybean seed" = "soy|janguma", "groundnut seed" = "groundnut",
		"NPK" = "npk|n.p.k|15|23-10|compound", "DAS" = "s/a|soa|sulph|suphate|sulf", "urea" = "urea", "TSP" = "tsp",
		"inoculant" = "inn*oc", "herbicide" = "weedic|herbic|round|sarosate|scerosate|sawsate",
		"insecticide" = "insecticides|insecticide$|kombat|kombart")
	y <- sapply(x, \(i) grepl(i, tolower(r4$input)))
	y <- data.frame(hhid = r4$farm_id, inputs_received = apply(y, 1, \(i) paste(names(x)[i], collapse = ";")))
	y <- y[y$inputs_received != "", ]
	d7 <- aggregate(inputs_received ~ hhid, y, \(i) paste(sort(unique(unlist(strsplit(i, ";")))), collapse = ";"))

	d8 <- data.frame(
		hhid = r8$farm_id,
		plot_id = as.character(r8$plot_no),
		crop = tolower(r8$crop_1),
		inoculated = ifelse(is.na(r8$inoculant_used) & tolower(r8$crop_1) != "soybean", FALSE, r8$inoculant_used == "Y"),
		pesticide_used = r8$chemicals_used == "Y"
	)
	v <- tolower(trimws(gsub("[(].*|p[+]k", "", r8$variety_1)))
	v <- ifelse(grepl("277", v), "IT90K-277-2", ifelse(grepl("^jl", v), "JL 24", ifelse(grepl("^samnut", v), gsub("samnut", "Samnut", v),
		ifelse(grepl("^ap", v), "Apagbaala", ifelse(grepl("^bawuta", v), "Bawutawuta", ifelse(grepl("^song", v), "Songotra",
		ifelse(grepl("^j[ae]ng", v), "Jenguma", ifelse(v == "chinese", "Chinese", v))))))))
	# Jenguma is a soybean variety
	v[which(v == "Jenguma" & d8$crop == "cowpea")] <- NA
	d8$variety <- v

	ft <- tolower(r8$mineral_fert_type)
	kg <- r8$mineral_fert_amount
	d8$fertilizer_type <- ifelse(!grepl("tsp", ft), "none", ifelse(grepl("mop|k", ft), "TSP;KCl", ifelse(grepl("urea", ft), "TSP;urea",
		ifelse(grepl("sulph", ft), "TSP;DAS", "TSP"))))
	# with P and K according to the treatment
	d8$fertilizer_type[grepl("[+]K[+]P", r8$plot_treatment) & d8$fertilizer_type == "none"] <- "TSP;KCl"
	# the amount for two plots
	kg[grepl("GHA131|GHA146|GHA152|GHA154", r8$farm_id) & kg == 4.6] <- 2.3
	# type and amount disagree
	i <- which((d8$fertilizer_type == "none") != (kg == 0))
	kg[i] <- NA
	d8$fertilizer_type[i[d8$fertilizer_type[i] != "TSP;KCl"]] <- NA
	d8$fertilizer_used <- d8$fertilizer_type != "none"
	d8$tsp <- kg
	d8$OM_used <- FALSE

	size <- data.frame(hhid = r7$farm_id, plot_area = r7$plot_size)
	d8 <- merge(d8, size, by = "hhid", all.x = TRUE)
	# 2.3 kg of TSP was used on 150 m2 and 3 kg on 200 m2. The size is 0, 20, 40, 60 (part of the plot),
	# or 600 (four plots) for some farms
	x <- aggregate(list(maxkg = d8$tsp), d8["hhid"], \(i) max(c(0, i), na.rm = TRUE))
	d8 <- merge(d8, x, by = "hhid")
	i <- d8$plot_area %in% c(0, 20, 40, 60, 600)
	d8$plot_area[i] <- ifelse(d8$maxkg[i] == 2.3, 150, ifelse(d8$maxkg[i] == 3, 200, NA))
	d8$maxkg <- NULL

	d6 <- data.frame(
		hhid = r9$farm_id,
		plot_id = as.character(r9$plot_no),
		row_spacing = r9$crop_1_spacing_row_to_row,
		plant_spacing = r9$crop_1_spacing_plant_to_plant,
		germination_class = r9$crop_1_germination,
		planting_method = "line sowing"
	)

	d10 <- data.frame(
		hhid = r11$farm_id,
		plot_id = as.character(r11$plot_no),
		area = r11$crop_1_area_harvested_m2,
		weight = r11$crop_1_weight_grain_kg,
		yield_part = ifelse(r11$crop_1_grain_unshelled == "Y", "pod", "seed")
	)
	# in g
	i <- d10$weight > 600
	d10$weight[i] <- d10$weight[i] / 1000

	# livestock (long table)
	x <- tolower(r3$livestock)
	dlong <- data.frame(
		hhid = r3$farm_id,
		animal = ifelse(grepl("cattle|cow|bull|ox", x), "cattle", ifelse(grepl("goat", x), "goat", ifelse(grepl("sheep|ram", x), "sheep",
			ifelse(grepl("pig", x), "pig", ifelse(grepl("chi[ck]|poultry|fowl|bird", x), "chicken", ifelse(grepl("duck", x), "duck",
			ifelse(grepl("rab", x), "rabbit", ifelse(grepl("donkey", x), "donkey", ifelse(grepl("horse", x), "horse", NA))))))))),
		heads = r3$no
	)
	dlong <- dlong[!is.na(dlong$animal), ]
	dlong <- aggregate(heads ~ hhid + animal, dlong, sum)

	d <- merge(d8, d6, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d10, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- Reduce(\(x, y) merge(x, y, by = "hhid", all.x = TRUE), list(d, d1, d2, d3, d4, d5, d7))

	# the same yields on all plots as farms 071, 009, 215, 298 and 286
	copies <- paste0("FM_GHA", c("084", "109", "113", "010", "234", "300", "288"), "_052013")
	d <- d[!(d$hhid %in% copies), ]
	dlong <- dlong[!(dlong$hhid %in% copies), ]

	x <- gsub(";", "+", d$fertilizer_type)
	x <- paste0(ifelse(x == "none", "", x), ifelse(d$inoculated %in% TRUE, "+inoculant", ""))
	d$treatment <- ifelse(x == "", "control", gsub("^[+]", "", x))
	d$treatment[is.na(d$fertilizer_type)] <- NA

	d$P_fertilizer <- d$tsp * 10000 / d$plot_area
	d$P_fertilizer[which(d$fertilizer_type == "none")] <- 0
	# the amount of KCl, urea and ammonium sulfate is not given
	d$fertilizer_amount <- ifelse(d$fertilizer_type %in% c("none", "TSP"), d$P_fertilizer, NA)
	d$N_fertilizer <- ifelse(d$fertilizer_type %in% c("none", "TSP", "TSP;KCl"), 0, NA)
	d$K_fertilizer <- ifelse(is.na(d$fertilizer_type) | d$fertilizer_type == "TSP;KCl", NA, 0)
	# TSP has 19.23% P and 2% S
	d$S_fertilizer <- ifelse(d$fertilizer_type %in% "TSP;DAS", NA, d$P_fertilizer * 0.02)
	d$P_fertilizer <- d$P_fertilizer * 0.1923

	d$yield <- 10000 * d$weight / d$area
	# impossible
	d$yield[which(d$yield > 6000)] <- NA
	# 29.5 kg, while the other plots of the farm have 2 to 3 kg, was removed as well.
	# No harvest on any plot is taken as missing
	x <- aggregate(list(maxy = d$yield), d["hhid"], \(i) max(c(0, i), na.rm = TRUE))
	d$yield[d$hhid %in% x$hhid[x$maxy == 0]] <- NA
	d$yield_part[is.na(d$yield)] <- NA
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)
	d$fertilizer_date[which(!d$fertilizer_used)] <- NA
	d$OM_date <- NULL
	d$intercrops <- "none"
	d$weight <- d$area <- d$tsp <- NULL

	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
