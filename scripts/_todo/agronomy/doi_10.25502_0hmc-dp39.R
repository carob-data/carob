# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# soil_quality_relative: soil fertility of the N2Africa plot, relative to the own plot
# soil_erosion: are there signs of soil erosion?
# soil_conservation: soil conservation structures present
# offfarm_worker: does a household member work on land of other people?
# inputs_received: agricultural inputs acquired by the farmer
# previous_fertilizer_type: fertilizers used on the plot in the previous season
# previous_OM_type: organic fertilizers used on the plot in the previous season

carob_script <- function(path) {

"
N2Africa farm monitoring - Tanzania, 2013

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	TSP was 24 g on 16 m2 or 9 g on 6 m2, that is 15 kg/ha. That is very low; the numbers may be the amount of P.
	Two farms in Lushoto (L9 and L10) have 90 g of TSP on most plots, ten times that of the other farms.
	The harvests of farms M006 and M007 are also given for M008 and M009, but with the control on plots 1 to 3 (now 4 to 6).
	Farm M002 has TSP on plots 7-9 that have no other inputs, and not on the plots with manure and inoculant.
"

notes <- "
	Each farm has three bush bean varieties, three climbing bean varieties, or both (12 plots).
	Each variety was grown with inputs (inoculant, farmyard manure and TSP) and without inputs.
	Farms M004, M008, M009 and M012 have the same harvests as M003, M006, M007 and M011 and were removed.
	The plots of five farms are numbered 1, 3, 5, 7, 8, 9 or similar in the table with the inputs; changed to 1 to 6.
	Plot sizes were filled as a series (16, 17, 18); the size of the first plot is used for all plots of the farm.
	Farms L011 and L012 have 16 m2 with the inputs of plots of 6 m2, and no harvested area; yield is missing.
	Harvested areas of 289 to 342 m2 and of 0 were changed to the plot size (16 m2) for farms M007 and M010.
	Yield is from the weight in g; the weight in kg is zero for many plots.
	There are no harvest data for farms M002 (plots 7-12), M005 (plots 10-12), A1A, A1B, A5, A7, H8 and L3.
	Variety is given as NO for plot 12 of a few farms; these are Selian 05, as on the other farms.
	Blank inputs are taken as not used; they are blank on control plots.
	Harvest dates of bush and climbing beans are from the comments. Weeding dates on the day of planting were removed.
	There are no coordinates; these are for the district (town). The district was derived from the farm code.
	Livestock is in the long table.
	NOT PROCESSED
	a_general.csv: legumes grown on other fields
	b_info_site_2.csv: crops and inputs two seasons ago
	c_use_of_package_2.csv: handling of the inoculant (gum arabic as adhesive, planted immediately)
	f_farmer_assessment.csv: scores 1, 2 and 3 for the plots, these are not explained
	g_treatments_n2africa_plot.csv: opinions of the farmers
	a_technician.csv: names of the technicians, there are no dates
"

	uri <- "doi:10.25502/0hmc-dp39"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety;inoculated;OM_type;fertilizer_type;fertilizer_amount",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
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

	# the first letter after FM_TZ_ or FM_TZ_NT_ is the district
	dist <- substr(gsub("FM_TZ_|NT_", "", r1$farm_id), 1, 1)
	d1 <- data.frame(
		hhid = r1$farm_id,
		season = "long rains",
		country = "Tanzania",
		code = dist,
		location = carobiner::fix_name(trimws(r1$vilage), "title"),
		elevation = as.numeric(gsub(" meter", "", r1$gps_altitude)),
		sex = r1$gender_of_farmer,
		age = ifelse(r1$age > 0, r1$age, NA),
		is_head = r1$interviewee_head_household == "Y",
		education = tolower(r1$highest_education_household),
		# from acres
		farmland = ifelse(r1$farm_size_acre > 0, r1$farm_size_acre * 0.4047, NA),
		hired_labour = r1$hired_labour == "Y",
		offfarm_worker = r1$family_working_other_people_land == "Y"
	)
	d1$education[which(d1$education == "certicate in gen agriculture")] <- "certificate in general agriculture"
	d1$location[which(d1$location == "Makuyumi")] <- "Makuyuni"
	geo <- data.frame(
		code = c("L", "H", "A", "M"),
		adm1 = c("Tanga", "Kilimanjaro", "Arusha", "Kilimanjaro"),
		adm2 = c("Lushoto", "Hai", "Arumeru", "Moshi"),
		latitude = c(-4.7833, -3.3000, -3.3667, -3.3833),
		longitude = c(38.2833, 37.2167, 36.8500, 37.5333),
		geo_source = c("GeoNames (Lushoto town)", "LLM memory", "GeoNames (Usa River)", "LLM memory")
	)
	d1 <- merge(d1, geo, by = "code")
	d1$code <- NULL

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
		soil_drainage = carobiner::replace_values(r6$soil_drainage, c("Good", "Moderate", "Poor"),
			c("well drained", "moderately well drained", "poorly drained"), must_have = FALSE),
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
	x <- c(land_prep_date = "preperation", planting_date = "planting", OM_date = "organic_fert", fertilizer_date = "min_fert",
		harvest_date = "harvest", weeding1 = "weeding_1", weeding2 = "weeding_2", weeding3 = "weeding_3")
	d4 <- data.frame(hhid = r10$farm_id)
	for (i in names(x)) {
		y <- r10[[paste0("date_", x[i], "_yyyy")]]
		m <- r10[[paste0("date_", x[i], "_mm")]]
		dd <- r10[[paste0("date_", x[i], "_dd")]]
		d4[[i]] <- ifelse(is.na(y) | y == 0, NA, ifelse(is.na(m) | m == 0, y,
			ifelse(is.na(dd) | dd == 0, sprintf("%d-%02d", y, m), sprintf("%d-%02d-%02d", y, m, dd))))
	}
	# the month is missing; the fertilizer was applied on 2013-03-27
	d4$planting_date[d4$hhid == "FM_TZ_NT_H10"] <- "2013-03-27"
	# only a year
	d4$harvest_date[which(d4$harvest_date == "2013")] <- NA
	# weeding on the day of planting, or before that
	for (i in c("weeding1", "weeding2", "weeding3")) d4[[i]][which(d4[[i]] <= d4$planting_date)] <- NA
	w <- d4[c("weeding1", "weeding2", "weeding3")]
	d4$weeding_times <- as.integer(rowSums(!is.na(w)))
	d4$weeding_dates <- apply(w, 1, \(i) paste(sort(unique(i[!is.na(i)])), collapse = ";"))
	d4$weeding_dates[d4$weeding_times == 0] <- NA
	d4$weeding_times[d4$weeding_times == 0] <- NA
	d4[c("weeding1", "weeding2", "weeding3")] <- NULL

	# farms with different dates for bush beans and climbing beans (in the comments)
	d12 <- data.frame(
		hhid = c("FM_TZ_L011", "FM_TZ_L012", "FM_TZ_NT_L10", "FM_TZ_NT_L4", "FM_TZ_NT_L5", "FM_TZ_NT_L6", "FM_TZ_NT_L7", "FM_TZ_NT_L9"),
		bush = c("2013-07-06", "2013-07-06", "2013-07-01", "2013-07-06", "2013-07-06", "2013-07-06", "2013-07-07", "2013-07-07"),
		climbing = c("2013-07-30", "2013-07-30", "2013-07-10", "2013-07-20", "2013-07-30", "2013-07-30", "2013-07-31", "2013-07-21")
	)

	# previous season
	x <- tolower(r7$main_crop_last_season)
	y <- cbind(ifelse(grepl("maize", x), "maize", NA), ifelse(grepl("bean", x), "common bean", NA),
		ifelse(grepl("cabb", x), "cabbage", NA), ifelse(grepl("sunfl", x), "sunflower", NA), ifelse(grepl("veget", x), "vegetable", NA))
	fert <- tolower(r7$type_synth_fert_last_season)
	om <- tolower(r7$type_organic_fert_last_season)
	d5 <- data.frame(
		hhid = r7$farm_id,
		previous_crop = apply(y, 1, \(i) paste(i[!is.na(i)], collapse = ";")),
		previous_fertilizer_type = carobiner::replace_values(fert, c("dap", "urea, dap", "no", "farm yard manure"), c("DAP", "DAP;urea", "none", "none")),
		previous_OM_type = ifelse(is.na(om), NA, ifelse(om %in% c("no", "none", "urea"), "none", "farmyard manure"))
	)
	d5$previous_crop[d5$previous_crop == ""] <- NA

	# inputs acquired
	x <- c("maize seed" = "maize", "common bean seed" = "bean seed|been|maize, beans", "soybean seed" = "soybean",
		"sunflower seed" = "sunflower", "vegetable seed" = "cabbage|vegetab|cucumb|egg plant|pepper|sukuma|tomato",
		"potato seed" = "irish", "urea" = "urea", "DAP" = "dap", "DAS" = "^sa | sa,", "Minjingu" = "minjingu",
		"farmyard manure" = "fym", "herbicide" = "round", "fungicide" = "fungi|dithane",
		"insecticide" = "thionex|insectic|selecron|buster")
	y <- sapply(x, \(i) grepl(i, tolower(r4$input)))
	y <- data.frame(hhid = r4$farm_id, inputs_received = apply(y, 1, \(i) paste(names(x)[i], collapse = ";")))
	y <- y[y$inputs_received != "", ]
	d7 <- aggregate(inputs_received ~ hhid, y, \(i) paste(sort(unique(unlist(strsplit(i, ";")))), collapse = ";"))

	# Four plots have number 0; these are 9 to 12, as in the harvest table
	i <- r8$farm_id == "FM_TZ_NT_L1" & r8$plot_no == 0
	r8$plot_no[i] <- 9:12
	# Six plots of these farms are numbered 1, 3, 5, 7, 8, 9 or similar, but 1 to 6 in the harvest and spacing tables.
	# The order (three varieties without and then with inputs) is as on the other farms
	for (i in c("FM_TZ_M005", "FM_TZ_M008", "FM_TZ_M009", "FM_TZ_M011", "FM_TZ_M012")) {
		k <- which(r8$farm_id == i & r8$plot_no < 10)
		r8$plot_no[k] <- rank(r8$plot_no[k])
	}

	# the size is only correct for the first plot, the numbers were then filled as a series (16, 17, 18)
	size <- as.numeric(gsub("^([0-9]+).*", "\\1", r8$plot_size))
	size <- data.frame(hhid = r8$farm_id, plot_area = size)[r8$plot_no == 1, ]
	# not given, but these farms have the inputs of the plots of 16 m2
	size$plot_area[size$hhid %in% c("FM_TZ_NT_H4", "FM_TZ_NT_H5")] <- 16
	# 16 m2 with the inputs of the plots of 6 m2
	size$plot_area[size$hhid %in% c("FM_TZ_L011", "FM_TZ_L012")] <- NA

	v <- tolower(gsub(" +", " ", r8$variety))
	v <- gsub("^selia |^sel ", "selian ", gsub("^ly ", "lyamungu ", v))
	# there is no name for plot 12 of three farms; the plots of the other farms show that it is Selian 05
	v[r8$plot_no == 12 & v == "no"] <- "selian 05"

	fert <- r8$min_fertilizer_type %in% "TSP"
	# amount in g, or in kg if below 1
	tsp <- as.numeric(gsub("[^0-9.]", "", r8$min_fertiliser_amount_kg))
	tsp <- ifelse(!fert, 0, ifelse(tsp < 1, tsp, tsp / 1000))
	om <- r8$org_fertilizer_type
	om <- !(is.na(om) | om %in% c("NO", "No", "None"))
	d8 <- data.frame(
		hhid = r8$farm_id,
		plot_id = as.character(r8$plot_no),
		crop = "common bean",
		variety = carobiner::fix_name(v, "title"),
		variety_type = ifelse(grepl("selian 0|cheupe", v), "climbing", "bush"),
		inoculated = r8$inoculant_used %in% "Y",
		OM_used = om,
		OM_type = ifelse(om, "farmyard manure", "none"),
		OM_amount = ifelse(om, as.numeric(gsub("[^0-9.]", "", r8$org_fertilizer_amount_kg)), 0),
		fertilizer_used = fert,
		fertilizer_type = ifelse(fert, "TSP", "none"),
		fertilizer_amount = tsp,
		pesticide_used = toupper(r8$chemicals_used) == "Y"
	)
	# no information on the inputs. Blank inputs on other farms are for control plots
	i <- d8$hhid == "FM_TZ_L012" & d8$plot_id == "8"
	d8[i, c("inoculated", "OM_used", "OM_type", "OM_amount", "fertilizer_used", "fertilizer_type", "fertilizer_amount")] <- NA
	d8 <- merge(d8, size, by = "hhid", all.x = TRUE)

	d6 <- data.frame(
		hhid = r9$farm_id,
		plot_id = as.character(r9$plot_no),
		row_spacing = r9$crop_1_spacing_row_to_row,
		plant_spacing = r9$crop_1_spacing_plant_to_plant,
		germination_class = r9$crop_1_germination,
		planting_method = "line sowing"
	)

	# grain in g; the column in kg is zero or wrong for some farms
	d10 <- data.frame(
		hhid = r11$farm_id,
		plot_id = as.character(r11$plot_no),
		area = r11$area_harvested_m2,
		weight = as.numeric(gsub("[^0-9]", "", r11$weight_grain)) / 1000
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
	d <- Reduce(\(x, y) merge(x, y, by = "hhid", all.x = TRUE), list(d, d1, d2, d3, d4, d5, d7, d12))

	# copies of the harvests of M003, M006, M007 and M011
	copies <- c("FM_TZ_M004", "FM_TZ_M008", "FM_TZ_M009", "FM_TZ_M012")
	d <- d[!(d$hhid %in% copies), ]
	dlong <- dlong[!(dlong$hhid %in% copies), ]

	d$harvest_date <- ifelse(is.na(d$bush), d$harvest_date, ifelse(d$variety_type == "bush", d$bush, d$climbing))
	d$harvest_date[d$hhid == "FM_TZ_NT_L10" & d$variety == "Cheupe"] <- "2013-08-14"

	d$treatment <- paste0(ifelse(d$inoculated, "+inoculant", ""), ifelse(d$OM_used, "+manure", ""), ifelse(d$fertilizer_used, "+TSP", ""))
	d$treatment <- ifelse(d$treatment == "", "control", gsub("^\\+", "", d$treatment))
	d$treatment[is.na(d$inoculated)] <- NA

	d$OM_amount <- d$OM_amount * 10000 / d$plot_area
	d$fertilizer_amount <- d$fertilizer_amount * 10000 / d$plot_area
	d$fertilizer_amount[which(d$fertilizer_type == "none")] <- 0
	d$OM_amount[which(d$OM_type == "none")] <- 0
	# TSP has 19.23% P and 2% S
	d$N_fertilizer <- ifelse(is.na(d$fertilizer_type), NA, 0)
	d$P_fertilizer <- d$fertilizer_amount * 0.1923
	d$K_fertilizer <- d$N_fertilizer
	d$S_fertilizer <- d$fertilizer_amount * 0.02

	# areas of 289 to 342 m2, and zero, on farms with plots of 16 m2
	i <- which(d$area == 0 | d$area > 100)
	d$area[i] <- d$plot_area[i]
	# not known for these two farms (see plot size)
	d$area[d$hhid %in% c("FM_TZ_L011", "FM_TZ_L012")] <- NA
	d$yield <- 10000 * d$weight / d$area
	d$yield_part <- ifelse(is.na(d$yield), NA, "seed")
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)
	d$fertilizer_date[which(!d$fertilizer_used)] <- NA
	d$OM_date[which(!d$OM_used)] <- NA
	d$intercrops <- "none"
	d[c("weight", "area", "bush", "climbing")] <- NULL

	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 25000

	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
