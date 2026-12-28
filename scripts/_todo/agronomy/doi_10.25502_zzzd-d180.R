# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# soil_quality_relative: soil fertility of the N2Africa plot, relative to the own plot
# soil_erosion: are there signs of soil erosion?
# soil_conservation: soil conservation structures present
# offfarm_worker: does a household member work on land of other people?
# inputs_received: agricultural inputs acquired by the farmer

carob_script <- function(path) {

"
N2Africa farm monitoring - Uganda, 2013, II - Groundnut

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
"

notes <- "
	Each farm has four plots of 50 m2: Serenut 5 and Serenut 6 with and without the input tested on that farm.
	The input is TSP, gypsum, or both.
	The crop is not in the tables but in the title of the dataset; the varieties (Serenut) are groundnut.
	Season 2013B (planted in September 2013, harvested in December and January) is the second season.
	The harvest is unshelled groundnut (yield_part is pod).
	TSP of 1.38 kg on one plot was changed to 0.38 kg, the amount on all other plots.
	Three harvest dates with a wrong year were corrected.
	The altitude is in feet (3381 to 3517) and was changed to m.
	There are no coordinates; this is an estimate for Minakulu sub-county.
	Farm MA058 has the same four yields as MA057 and was removed.
	Livestock is in the long table.
	NOT PROCESSED
	a_general.csv: names of the head of the household, legumes grown on other fields
	b_info_site_2.csv: crops and inputs two seasons ago
	f_farmer_assessment.csv: scores 1, 2 and 3 for the plots, these are not explained
	g_treatments_n2africa_plot.csv: opinions of the farmers
	a_technician.csv: names of the technicians
	c_use_of_package_2.csv: no inoculant or chemicals were used
"

	uri <- "doi:10.25502/zzzd-d180"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety;fertilizer_type;fertilizer_amount",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "a_general.csv"]
	f2 <- ff[basename(ff) == "a_family_composition.csv"]
	f3 <- ff[basename(ff) == "a_livestock.csv"]
	f4 <- ff[basename(ff) == "a_technician.csv"]
	f5 <- ff[basename(ff) == "a_inputs.csv"]
	f6 <- ff[basename(ff) == "b_conservation_structure.csv"]
	f7 <- ff[basename(ff) == "b_info_site_1.csv"]
	f8 <- ff[basename(ff) == "b_info_site_2.csv"]
	f9 <- ff[basename(ff) == "c_use_of_package_1.csv"]
	f10 <- ff[basename(ff) == "c_use_of_package_3.csv"]
	f11 <- ff[basename(ff) == "d_cropping_calendar.csv"]
	f12 <- ff[basename(ff) == "e_harvest.csv"]

	# household
	r1 <- read.csv(f1, na.strings = c("", "NA"))
	# family composition
	r2 <- read.csv(f2, na.strings = c("", "NA"))
	# number of animals
	r3 <- read.csv(f3, na.strings = c("", "NA"))
	# visits, only the date is used
	r4 <- read.csv(f4, na.strings = c("", "NA"))
	# inputs acquired
	r5 <- read.csv(f5, na.strings = c("", "NA"))
	# soil conservation structures
	r6 <- read.csv(f6, na.strings = c("", "NA"))
	# site
	r7 <- read.csv(f7, na.strings = c("", "NA"))
	# crops and inputs in the previous seasons
	r8 <- read.csv(f8, na.strings = c("", "NA"))
	# variety and inputs by plot
	r9 <- read.csv(f9, na.strings = c("", "NA"))
	# spacing (cm) and germination by plot
	r10 <- read.csv(f10, na.strings = c("", "NA"))
	# dates
	r11 <- read.csv(f11, na.strings = c("", "NA"))
	# harvested area (m2) and weight by plot
	r12 <- read.csv(f12, na.strings = c("", "NA"))

	d1 <- data.frame(
		hhid = r1$farm_id,
		season = ifelse(grepl("a$", tolower(r1$season)), "first", "second"),
		country = "Uganda",
		adm1 = "Oyam",
		adm2 = r1$action_site,
		location = carobiner::fix_name(trimws(r1$vilage), "title"),
		# from feet
		elevation = round(r1$gps_altitude * 0.3048),
		sex = r1$gender_of_farmer,
		age = ifelse(r1$age > 0, r1$age, NA),
		is_head = r1$interviewee_head_household == "Y",
		education = tolower(r1$highest_education_household),
		# from acres
		farmland = ifelse(r1$farm_size_acre > 0, r1$farm_size_acre * 0.4047, NA),
		hired_labour = r1$hired_labour == "Y",
		offfarm_worker = r1$family_working_other_people_land == "Y"
	)
	d1$location <- gsub("Araca", "Arac", gsub("[\"']", "", d1$location))
	x <- carobiner::replace_values(gsub("primary |senior ", "", d1$education), c("3", "4"), c("three", "four"), must_have = FALSE)
	d1$education <- ifelse(grepl("primary|senior", d1$education), paste(gsub(" .*", "", d1$education), x), d1$education)

	d2 <- data.frame(
		hhid = r2$farm_id,
		hh_child_18 = r2$no_females_0_16_years + r2$no_males_0_16_years,
		hh_adult_women = r2$no_females_17_60_years,
		hh_adult_men = r2$no_males_17_60_years,
		hh_elders = r2$no_females_over_60_years + r2$no_males_over_60_years
	)
	d2$hh_size <- rowSums(d2[, -1])
	d2[which(d2$hh_size == 0), -1] <- NA
	# 48 boys is an error
	d2[which(d2$hh_child_18 > 40), c("hh_child_18", "hh_size")] <- NA

	d3 <- data.frame(
		hhid = r7$farm_id,
		land_tenure = tolower(r7$owner_trial_plot),
		soil_quality = tolower(r7$perception_soil_fertility_farmer),
		soil_quality_relative = tolower(r7$fertility_n2africa_plot),
		soil_drainage = carobiner::replace_values(r7$soil_drainage, c("Good", "Moderate", "Poor"),
			c("well drained", "moderately well drained", "poorly drained"), must_have = FALSE),
		soil_erosion = r7$signs_of_soil_erosion_plot == "Y",
		has_structure = r7$soil_conservation_structures == "Y"
	)
	x <- aggregate(list(soil_conservation = tolower(r6$conservation_method)), list(hhid = r6$farm_id), \(i) paste(unique(i), collapse = ";"))
	d3 <- merge(d3, x, by = "hhid", all.x = TRUE)
	i <- is.na(d3$soil_conservation)
	d3$soil_conservation[i] <- ifelse(d3$has_structure[i], "unknown", "none")
	d3$has_structure <- NULL
	d3$land_tenure[which(d3$land_tenure == "other (specify)")] <- "other"

	# dates; zero is used for missing days, months and years
	x <- c(planting_date = "planting", OM_date = "organic_fert", fertilizer_date = "min_fert",
		harvest_date = "harvest", weeding1 = "weeding_1", weeding2 = "weeding_2", weeding3 = "weeding_3")
	d4 <- data.frame(hhid = r11$farm_id)
	for (i in names(x)) {
		y <- r11[[paste0("date_", x[i], "_yyyy")]]
		m <- r11[[paste0("date_", x[i], "_mm")]]
		dd <- r11[[paste0("date_", x[i], "_dd")]]
		d4[[i]] <- ifelse(is.na(y) | y == 0, NA, ifelse(is.na(m) | m == 0, y,
			ifelse(is.na(dd) | dd == 0, sprintf("%d-%02d", y, m), sprintf("%d-%02d-%02d", y, m, dd))))
	}
	# planted in September 2013, wrong years around new year
	d4$harvest_date <- gsub("2013-01", "2014-01", gsub("2014-12", "2013-12", d4$harvest_date))
	w <- d4[c("weeding1", "weeding2", "weeding3")]
	d4$weeding_times <- as.integer(rowSums(!is.na(w)))
	d4$weeding_dates <- apply(w, 1, \(i) paste(sort(unique(i[!is.na(i)])), collapse = ";"))
	d4$weeding_dates[d4$weeding_times == 0] <- NA
	d4$weeding_times[d4$weeding_times == 0] <- NA
	d4[c("weeding1", "weeding2", "weeding3")] <- NULL

	x <- tolower(trimws(r8$main_crop_last_season))
	d5 <- data.frame(
		hhid = r8$farm_id,
		previous_crop = carobiner::replace_values(x,
			c("bean", "beans", "cowpeas", "peas", "simsim", "simsim/sorghum", "fallow"),
			c("common bean", "common bean", "cowpea", "pea", "sesame", "sesame;sorghum", "none"), must_have = FALSE)
	)

	x <- strsplit(r4$date, "[.]")
	d7 <- data.frame(hhid = r4$farm_id, interview_date = sapply(x, \(i) sprintf("%s-%02d-%02d", i[3], as.integer(i[2]), as.integer(i[1]))))

	x <- tolower(r5$input)
	x <- ifelse(grepl("^hand", x), "hand hoe", paste(ifelse(grepl("^sorg", x), "sorghum", gsub(" .*", "", x)), "seed"))
	x <- aggregate(list(inputs_received = x), list(hhid = r5$farm_id), \(i) paste(sort(unique(i)), collapse = ";"))
	d7 <- merge(d7, x, by = "hhid", all = TRUE)

	d6 <- data.frame(
		hhid = r10$farm_id,
		plot_id = as.character(r10$plot_no),
		row_spacing = r10$crop_1_spacing_row_to_row,
		plant_spacing = r10$crop_1_spacing_plant_to_plant,
		germination_class = r10$crop_1_germination,
		planting_method = "line sowing"
	)

	# TSP was 0.38 kg (once written as 1.38). Gypsum was 0.5 or 0.6 kg
	ft <- tolower(trimws(r9$min_fertilizer_type))
	tsp <- ifelse(grepl("tsp", ft), 0.38, 0)
	gyp <- ifelse(grepl("gypsum", ft), ifelse(grepl("0.6", r9$min_fertiliser_amount_kg), 0.6, 0.5), 0)
	d8 <- data.frame(
		hhid = r9$farm_id,
		plot_id = as.character(r9$plot_no),
		# 10 x 5 m
		plot_area = 50,
		crop = "groundnut",
		variety = r9$variety,
		inoculated = r9$inoculant_used == "Y",
		pesticide_used = r9$chemicals_used == "Y",
		OM_used = FALSE,
		fertilizer_used = ft != "control",
		fertilizer_type = carobiner::replace_values(ft, c("control", "tsp", "tsp + gypsum"), c("none", "TSP", "TSP;gypsum")),
		# from kg per plot to kg/ha
		tsp = tsp * 200,
		gypsum = gyp * 200
	)

	d10 <- data.frame(
		hhid = r12$farm_id,
		plot_id = as.character(r12$plot_no),
		area = r12$area_harvested_m2,
		weight = r12$weight_kg
	)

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

	# same yields on all four plots as MA057
	d <- d[d$hhid != "FM_UGA_MA058", ]
	dlong <- dlong[dlong$hhid != "FM_UGA_MA058", ]

	d$treatment <- carobiner::replace_values(d$fertilizer_type, c("none", "TSP;gypsum"), c("control", "TSP+gypsum"))
	d$fertilizer_amount <- d$tsp + d$gypsum
	# TSP has 19.23% P, 2% S and 14% Ca; gypsum has 19% S and 22% Ca
	d$N_fertilizer <- 0
	d$P_fertilizer <- d$tsp * 0.1923
	d$K_fertilizer <- 0
	d$S_fertilizer <- d$tsp * 0.02 + d$gypsum * 0.19
	d$Ca_fertilizer <- d$tsp * 0.14 + d$gypsum * 0.22

	d$yield <- 10000 * d$weight / d$area
	d$yield_part <- ifelse(is.na(d$yield), NA, "pod")
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)
	d$fertilizer_date[which(!d$fertilizer_used)] <- NA
	d$OM_date <- NULL
	d$intercrops <- "none"
	d$weight <- d$area <- d$tsp <- NULL

	d$latitude <- 2.4167
	d$longitude <- 32.4500
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 15000
	d$geo_source <- "LLM memory"

	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
