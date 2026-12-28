# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# soil_quality_relative: soil fertility of the N2Africa plot, relative to the own plot
# soil_erosion: are there signs of soil erosion?
# soil_conservation: soil conservation structures present
# offfarm_worker: does a household member work on land of other people?

carob_script <- function(path) {

"
N2Africa farm monitoring - Uganda, 2013, II - Soybean

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	The type of the inoculant is not given.
"

notes <- "
	Each farm has six plots of 25 m2: three soybean varieties with and without the input tested on that farm.
	The input is inoculant (15 farms), TSP (15 farms) or manure (10 farms).
	The crop is not in the tables but in the title of the dataset; the varieties (Maksoy) are soybean.
	Season 2013A (planted in April, harvested in August) is the first season.
	The weight in kg is used; it differs a little from weight_grain on three plots.
	The values of farms AP031 to AP040 are in the wrong columns in a_general.csv; that was corrected.
	There are no coordinates; this is an estimate for Bala sub-county.
	Livestock is in the long table.
	NOT PROCESSED
	a_general.csv: names of the head of the household, legumes grown on other fields
	b_info_site_2.csv: crops and inputs two seasons ago
	f_farmer_assessment.csv: scores 1, 2 and 3 for the plots, these are not explained
	g_treatments_n2africa_plot.csv: opinions of the farmers
	c_use_of_package_2.csv: handling of the inoculant (sugar solution as adhesive, planted immediately)
	a_technician.csv: names of the technicians, there are no dates
"

	uri <- "doi:10.25502/k3v2-zr87"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety;inoculated;OM_type;fertilizer_type",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "a_general.csv"]
	f2 <- ff[basename(ff) == "a_family_composition.csv"]
	f3 <- ff[basename(ff) == "a_livestock.csv"]
	f4 <- ff[basename(ff) == "b_conservation_structure.csv"]
	f5 <- ff[basename(ff) == "b_info_site_1.csv"]
	f6 <- ff[basename(ff) == "b_info_site_2.csv"]
	f7 <- ff[basename(ff) == "c_use_of_package_1.csv"]
	f8 <- ff[basename(ff) == "c_use_of_package_3.csv"]
	f9 <- ff[basename(ff) == "d_cropping_calendar.csv"]
	f10 <- ff[basename(ff) == "e_harvest.csv"]

	# household
	r1 <- read.csv(f1, na.strings = c("", "NA"))
	# family composition
	r2 <- read.csv(f2, na.strings = c("", "NA"))
	# number of animals
	r3 <- read.csv(f3, na.strings = c("", "NA"))
	# soil conservation structures
	r4 <- read.csv(f4, na.strings = c("", "NA"))
	# site
	r5 <- read.csv(f5, na.strings = c("", "NA"))
	# crops and inputs in the previous seasons
	r6 <- read.csv(f6, na.strings = c("", "NA"))
	# variety and inputs by plot
	r7 <- read.csv(f7, na.strings = c("", "NA"))
	# spacing (cm) and germination by plot
	r8 <- read.csv(f8, na.strings = c("", "NA"))
	# dates
	r9 <- read.csv(f9, na.strings = c("", "NA"))
	# harvested area (m2) and weight by plot
	r10 <- read.csv(f10, na.strings = c("", "NA"))

	# the values of ten farms are one column to the right; the education and farm size are lost
	i <- which(r1$highest_education_household == "ha")
	r1$interviewee_head_household[i] <- r1$role_farmer[i]
	r1$highest_education_household[i] <- NA

	d1 <- data.frame(
		hhid = r1$farm_id,
		season = ifelse(grepl("a$", tolower(r1$season)), "first", "second"),
		country = "Uganda",
		adm1 = "Kole",
		adm2 = r1$action_site,
		location = carobiner::fix_name(trimws(r1$vilage), "title"),
		elevation = r1$gps_altitude,
		sex = r1$gender_of_farmer,
		age = ifelse(r1$age > 0, r1$age, NA),
		is_head = r1$interviewee_head_household == "Y",
		education = tolower(r1$highest_education_household),
		# from acres
		farmland = ifelse(r1$farm_size_acre > 0, r1$farm_size_acre * 0.4047, NA),
		hired_labour = r1$hired_labour == "Y",
		offfarm_worker = r1$family_working_other_people_land == "Y"
	)
	d1$education <- ifelse(grepl("ordinary", d1$education), "ordinary level certificate", ifelse(grepl("a.c.e", d1$education), "advanced level certificate", d1$education))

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
		hhid = r5$farm_id,
		land_tenure = tolower(r5$owner_trial_plot),
		soil_quality = tolower(r5$perception_soil_fertility_farmer),
		soil_quality_relative = tolower(r5$fertility_n2africa_plot),
		soil_drainage = carobiner::replace_values(r5$soil_drainage, c("Good", "Moderate", "Poor"),
			c("well drained", "moderately well drained", "poorly drained"), must_have = FALSE),
		soil_erosion = r5$signs_of_soil_erosion_plot == "Y",
		has_structure = r5$soil_conservation_structures == "Y"
	)
	x <- aggregate(list(soil_conservation = tolower(r4$conservation_method)), list(hhid = r4$farm_id), \(i) paste(unique(i), collapse = ";"))
	d3 <- merge(d3, x, by = "hhid", all.x = TRUE)
	i <- is.na(d3$soil_conservation)
	d3$soil_conservation[i] <- ifelse(d3$has_structure[i], "unknown", "none")
	d3$has_structure <- NULL
	d3$land_tenure[which(d3$land_tenure == "other (specify)")] <- "other"

	# dates; zero is used for missing days, months and years
	x <- c(planting_date = "planting", OM_date = "organic_fert", fertilizer_date = "min_fert",
		harvest_date = "harvest", weeding1 = "weeding_1", weeding2 = "weeding_2", weeding3 = "weeding_3")
	d4 <- data.frame(hhid = r9$farm_id)
	for (i in names(x)) {
		y <- r9[[paste0("date_", x[i], "_yyyy")]]
		m <- r9[[paste0("date_", x[i], "_mm")]]
		dd <- r9[[paste0("date_", x[i], "_dd")]]
		d4[[i]] <- ifelse(is.na(y) | y == 0, NA, ifelse(is.na(m) | m == 0, y,
			ifelse(is.na(dd) | dd == 0, sprintf("%d-%02d", y, m), sprintf("%d-%02d-%02d", y, m, dd))))
	}
	w <- d4[c("weeding1", "weeding2", "weeding3")]
	d4$weeding_times <- as.integer(rowSums(!is.na(w)))
	d4$weeding_dates <- apply(w, 1, \(i) paste(sort(unique(i[!is.na(i)])), collapse = ";"))
	d4$weeding_dates[d4$weeding_times == 0] <- NA
	d4$weeding_times[d4$weeding_times == 0] <- NA
	d4[c("weeding1", "weeding2", "weeding3")] <- NULL

	x <- tolower(trimws(r6$main_crop_last_season))
	d5 <- data.frame(
		hhid = r6$farm_id,
		previous_crop = carobiner::replace_values(x,
			c("bean", "beans", "groundnuts", "simsim", "fallow"),
			c("common bean", "common bean", "groundnut", "sesame", "none"), must_have = FALSE)
	)

	d6 <- data.frame(
		hhid = r8$farm_id,
		plot_id = as.character(r8$plot_no),
		row_spacing = r8$crop_1_spacing_row_to_row,
		plant_spacing = r8$crop_1_spacing_plant_to_plant,
		germination_class = r8$crop_1_germination,
		planting_method = "line sowing"
	)

	manure <- r7$org_fertilizer_type %in% "Manure"
	# 0.193 is a typo for 0.1903
	tsp <- ifelse(r7$min_fertilizer_type %in% "TSP", 0.1903, 0)
	d8 <- data.frame(
		hhid = r7$farm_id,
		plot_id = as.character(r7$plot_no),
		# 5 x 5 m
		plot_area = 25,
		crop = "soybean",
		variety = r7$variety,
		inoculated = r7$inoculant_used == "Y",
		OM_used = manure,
		OM_type = ifelse(manure, "farmyard manure", "none"),
		# 5 kg; on farm AP032 the amount is in the row of the control plots
		OM_amount = ifelse(manure, 5, 0),
		fertilizer_used = tsp > 0,
		fertilizer_type = ifelse(tsp > 0, "TSP", "none"),
		fertilizer_amount = tsp,
		pesticide_used = r7$chemicals_used == "Y"
	)

	d10 <- data.frame(
		hhid = r10$farm_id,
		plot_id = as.character(r10$plot_no),
		area = r10$area_harvested_m2,
		weight = r10$weight_kg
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
	d <- Reduce(\(x, y) merge(x, y, by = "hhid", all.x = TRUE), list(d, d1, d2, d3, d4, d5))

	d$treatment <- ifelse(d$inoculated, "inoculant", ifelse(d$OM_used, "manure", ifelse(d$fertilizer_used, "TSP", "control")))
	d$OM_amount <- d$OM_amount * 10000 / d$plot_area
	d$fertilizer_amount <- d$fertilizer_amount * 10000 / d$plot_area
	# TSP has 19.23% P and 2% S
	d$N_fertilizer <- 0
	d$P_fertilizer <- d$fertilizer_amount * 0.1923
	d$K_fertilizer <- 0
	d$S_fertilizer <- d$fertilizer_amount * 0.02

	d$yield <- 10000 * d$weight / d$area
	d$yield_part <- ifelse(is.na(d$yield), NA, "seed")
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)
	d$fertilizer_date[which(!d$fertilizer_used)] <- NA
	d$OM_date[which(!d$OM_used)] <- NA
	d$intercrops <- "none"
	d$weight <- d$area <- NULL

	d$latitude <- 2.2667
	d$longitude <- 32.7833
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 15000
	d$geo_source <- "LLM memory"

	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
