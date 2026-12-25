# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# leaves_harvested: were leaves of the crop harvested (as a vegetable) before the grain harvest?
# farmer_role: role of the farmer in the N2Africa project (lead or satellite farmer)
# crop_manager: who manages the plot
# sale_manager: who decides on the use of the harvest
# soil_quality_relative: soil fertility of the N2Africa plot, relative to the own plot
# soil_erosion: are there signs of soil erosion?
# soil_conservation: soil conservation structures present
# offfarm_worker: does a household member work on land of other people?
# inputs_received: agricultural inputs acquired by the farmer
# previous_fertilizer_type: fertilizers used on the plot in the previous season
# previous_OM_type: organic fertilizers used on the plot in the previous season

carob_script <- function(path) {

"N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project. The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries."

issues <- "
	The unit of the fertilizer amounts is not given; kg per plot is inferred. It gives 250 kg SSP per ha.
	For 16 plots the amount (2, 2.5 or 5) is in the fertilizer type column; the type is then unknown.
	On FB_ZIM_060 and FB_ZIM_064 the amounts for 25 m2 give 1000 and 800 kg SSP per ha.
	The groundnuts of some farms are reported as shelled, but that is not certain.
"

notes <- "
	Mineral fertilizer is per plot of 100 m2, unless another plot size is given.
	FB_ZIM_004 has four plots on 400 m2. FB_ZIM_013 and 018 have one plot of 400 m2.
	'SSP, gypsum' is an equal amount of both (farms with all treatments have 2.5, 2.5 and 5 kg).
	Plots with no fertilizer type and an amount of 0 are unfertilized if the farm has other, fertilized, plots.
	The dates of the second fertilizer application were used as the first weeding, and the other dates shifted.
	They are 2 to 3 weeks after planting on all farms, with or without fertilizer.
	The dates of the third weeding are the harvest dates. The remarks with these dates are about the harvest.
	Planting dates in November and December 2012 are 2011 (the season is 2011-2012).
	A weeding date of 2012-02-30 was changed to 2012-02.
	The yield is 0 for farms with a remark that the crop failed and that nothing was harvested.
	Other harvests of 0 kg are missing values. FB_ZIM_167 was, for example, still harvesting.
	Not used because implausible: yields above 5000 kg/ha. The original harvests, in kg (FB_ZIM number, plot), are
	for cowpea (100 m2): 021 p1 (130), 021 p3 (80), 050 p1 (60), 050 p2 (60),
	for groundnut (100 m2): 022 p1 (154), 024 p1 (110), 024 p2 (66),
	for common bean (100 m2): 023 p1 (135), 025 p1 (55), 051 p1 (52), 051 p3 (76),
	for common bean (80 m2): 055 p1 (60), 055 p3 (50), 055 p4 (55),
	for soybean (100 m2): 035 p1 (100), 035 p2 (60), 036 p1 (55), 056 p2 (55), 056 p3 (58), 056 p4 (60), 061 p1 (52), 061 p3 (89),
	for soybean (80 m2): 059 p3 (46), 059 p4 (49), and for soybean (25 m2): 060 p1 to p4 (15, 17, 18, 18).
	Unshelled grain is 'pod'.
	Most coordinates are for the ward, from the households in doi:10.25502/an1w-pt92 (many are in the same villages).
	The previous crop is that of the last season.
	Livestock numbers are in the long table. Poultry is taken to be chicken.
	NOT PROCESSED
	e_harvest.csv: harvest of FB_ZIM_045, 151, 157 and of three plots of 064, for which the crop is not given
	a_general.csv and other files: seven farms without plots
	a_inputs.csv: the quantity and price of the inputs; the units are not given
	b_info_site_2.csv: crop and inputs two seasons ago
	c_use_of_package_3.csv: storage and handling of the inoculant
	f_treatments.csv: opinions of the farmers (free text)
	a_general.csv: age and sex of the head of the household, legumes grown outside the N2Africa plot
"

	uri <- "doi:10.25502/ysjw-cw72"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		project = "N2Africa",
		publication = NA,
		data_organization = "IITA;ICRAF;WUR",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2023-09-18",
		carob_effort = NA,
		carob_completion = 90,
		carob_LLM = "Claude Opus 5.6",
		data_type = "survey",
		response_vars = "yield",
		treatment_vars = "none",
		design = NA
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
	f12 <- ff[basename(ff) == "g_farmer_assessment.csv"]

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
	r12 <- read.csv(f12, na.strings = c("", "NA"))

	# a_general.csv: location and farmer
	district <- carobiner::fix_name(tolower(trimws(r1$district)), "title")
	district[district == "Murewa"] <- "Murehwa"
	village <- trimws(r1$vilage)
	ward <- paste("ward", r1$sector_ward)
	role <- tolower(r1$role_farmer)

	d1 <- data.frame(
		hhid = r1$farm_id,
		country = "Zimbabwe",
		adm1 = carobiner::replace_values(district,
			c("Makoni", "Guruve", "Mudzi", "Goromonzi", "Murehwa", "Hwedza", "Chegutu"),
			c("Manicaland", "Mashonaland Central", rep("Mashonaland East", 4), "Mashonaland West")),
		adm2 = district,
		location = ifelse(is.na(village), ward, paste0(village, ", ", ward)),
		sex = trimws(r1$gender_of_farmer),
		age = ifelse(r1$age > 0, r1$age, NA),
		is_head = r1$interviewee_head_household == "Y",
		education = gsub("from", "form", tolower(trimws(r1$highest_education_household))),
		farmer_role = ifelse(grepl("lead", role), "lead farmer", ifelse(grepl("^sat", role), "satellite farmer", NA)),
		farmland = ifelse(r1$farm_size > 0, r1$farm_size, NA),
		hired_labour = r1$hired_labour == "Y",
		offfarm_worker = r1$family_working_other_people_land == "Y"
	)

	an1w <- "median of the households in the ward in doi:10.25502/an1w-pt92"
	geo <- data.frame(matrix(ncol = 6, byrow = TRUE, c(
		"Chegutu", 10, -18.1, 30.7, 20000, an1w,
		"Chegutu", 27, -18.3, 30.7, 20000, an1w,
		"Goromonzi", 2, -17.6, 31.2, 15000, an1w,
		"Goromonzi", 5, -17.6, 31.1, 15000, an1w,
		"Goromonzi", 12, -17.8, 31.5, 15000, an1w,
		"Goromonzi", 18, -17.8183, 31.3724, 40000, "Nominatim, Goromonzi",
		"Guruve", 7, -16.4, 30.55, 20000, an1w,
		"Guruve", 16, -16.6, 30.5, 15000, an1w,
		"Guruve", 18, -16.6, 30.5, 15000, an1w,
		"Guruve", 23, -16.6, 30.5, 15000, an1w,
		"Hwedza", 9, -18.6225, 31.5708, 40000, "Nominatim, Hwedza",
		"Makoni", 27, -18.8, 32.1, 15000, an1w,
		"Mudzi", 12, -17.1, 32.8, 30000, an1w,
		"Murehwa", 14, -17.8044, 31.8388, 40000, "Nominatim, Murehwa",
		"Murehwa", 15, -17.8044, 31.8388, 40000, "Nominatim, Murehwa"
	)))
	geo[, 2:5] <- lapply(geo[, 2:5], as.numeric)
	names(geo) <- c("adm2", "ward", "latitude", "longitude", "geo_uncertainty", "geo_source")
	i <- match(paste(d1$adm2, r1$sector_ward), paste(geo$adm2, geo$ward))
	d1 <- cbind(d1, geo[i, -c(1:2)])
	d1$geo_from_source <- FALSE

	# a_family_composition.csv
	d2 <- data.frame(
		hhid = r2$farm_id,
		hh_adult_women = r2$no_females_17_35_years + r2$no_females_36_60_years,
		hh_adult_men = r2$no_males_17_35_years + r2$no_males_36_60_years,
		hh_child_18 = r2$no_females_0_16_years + r2$no_males_0_16_years,
		hh_elders = r2$no_females_over_60_years + r2$no_males_over_60_years
	)
	# 43 men of 17 to 35 years old
	d2$hh_adult_men[d2$hh_adult_men > 40] <- NA
	d2$hh_size <- rowSums(d2[, -1])
	d2[which(d2$hh_size == 0), -1] <- NA

	# a_livestock.csv: long table
	x <- tolower(r3$livestock)
	animal <- rep(NA, length(x))
	animal[grepl("cattle", x)] <- "cattle"
	animal[grepl("pig", x)] <- "pig"
	animal[grepl("sheep", x)] <- "sheep"
	animal[grepl("goat", x)] <- "goat"
	animal[grepl("^chi|poultry", x)] <- "chicken"
	animal[grepl("guinea", x)] <- "guinea fowl"
	dlong <- data.frame(hhid = r3$farm_id, animal = animal, heads = r3$no)
	stopifnot(!anyNA(dlong$animal))
	dlong <- aggregate(heads ~ hhid + animal, dlong, sum)

	# a_inputs.csv
	x <- trimws(tolower(r4$input))
	x[grepl("^com.*d$", x)] <- "D-compound"
	x[grepl("^com.*l$", x)] <- "L-compound"
	x[grepl("^com.*c$", x)] <- "C-compound"
	x[grepl("^an|^ammonium", x)] <- "AN"
	x[grepl("maize", x)] <- "maize seed"
	x[grepl("^groundnut", x)] <- "groundnut seed"
	x[grepl("bean", x)] <- "common bean seed"
	x[x == "cowpea"] <- "cowpea seed"
	x[grepl("^herbicide", x)] <- "herbicide"
	x[x == "fertilizers"] <- "fertilizer"
	x[x == "chemical"] <- "pesticide"
	x[x == "dipterex"] <- "trichlorfon"
	d4 <- aggregate(x, list(hhid = r4$farm_id), \(i) paste(unique(i), collapse = ";"))
	names(d4)[2] <- "inputs_received"

	# b_info_site_1.csv
	who <- c("both", "wive", "husband", "other (specify)")
	who2 <- c("husband;wife", "wife", "husband", "other")
	d5 <- data.frame(
		hhid = r5$farm_id,
		land_tenure = tolower(r5$owner_trial_plot),
		crop_manager = carobiner::replace_values(tolower(r5$who_manages_plot), who, who2),
		sale_manager = carobiner::replace_values(tolower(r5$who_decides_use_harvest), who, who2),
		landscape_position = tolower(r5$location_plot_landscape),
		soil_drainage = carobiner::replace_values(r5$soil_drainage, c("Good", "Moderate", "Poor"), c("well drained", "moderately well drained", "poorly drained")),
		soil_erosion = r5$signs_of_soil_erosion == "Y",
		soil_conservation = gsub("contour ridges c", "contour ridges", trimws(tolower(r5$which_structure))),
		soil_quality = tolower(r5$perception_soil_fertility_farmer),
		soil_quality_relative = gsub("the ", "", r5$soil_fertility_rel_to_own_plot)
	)
	i <- is.na(d5$soil_conservation)
	d5$soil_conservation[i] <- ifelse(r5$presence_soil_conservation_struc[i] == "N", "none", "unknown")

	# b_info_site_2.csv: previous season
	x <- tolower(trimws(r6$main_crop_last_season))
	x[grepl("^cowp", x)] <- "cowpea"
	x[grepl("^groundn", x)] <- "groundnut"
	x[grepl("^sugar bean|^beans", x)] <- "common bean"
	x[grepl("^soy", x)] <- "soybean"
	x[grepl("^sweet", x)] <- "sweetpotato"
	x[x == "rapoko"] <- "finger millet"
	x[x == "roundnuts"] <- "bambara groundnut"
	x[x == "potatoes"] <- "potato"
	x[x == "fallow"] <- "none"
	d6 <- data.frame(hhid = r6$farm_id, previous_crop = x)
	# FB_ZIM_035 has SSP as organic fertilizer
	i <- which(r6$type_organic_fert_last_season == "SSP")
	r6$type_synth_fert_last_season[i] <- "SSP"
	r6$type_organic_fert_last_season[i] <- NA
	x <- tolower(r6$type_synth_fert_last_season)
	x <- cbind(
		ifelse(grepl("d(,|$)", x), "D-compound", NA),
		ifelse(grepl("compound l", x), "L-compound", NA),
		ifelse(grepl("compound s", x), "S-compound", NA),
		ifelse(grepl("(^| )an(,|$)|nitrate", x), "AN", NA),
		ifelse(grepl("ssp", x), "SSP", NA),
		ifelse(grepl("gypsum", x), "gypsum", NA),
		ifelse(grepl("lime", x), "lime", NA)
	)
	d6$previous_fertilizer_type <- apply(x, 1, \(i) if (all(is.na(i))) NA else paste(i[!is.na(i)], collapse = ";"))
	x <- tolower(r6$type_organic_fert_last_season)
	d6$previous_OM_type <- ifelse(grepl("compost", x), "compost", ifelse(grepl("cow|cattle", x), "cattle dung", ifelse(grepl("manure", x), "manure", NA)))
	# soil of an anthill
	d6$previous_OM_type[grepl("ant", x)] <- "unknown"

	# c_use_of_package_2.csv: plots
	crop <- tolower(r8$crop_1)
	variety <- carobiner::fix_name(gsub("comon", "common", tolower(trimws(r8$variety_1))), "title")
	variety <- gsub("Cbc ?", "CBC ", gsub("It18", "IT18", variety))
	x <- tolower(r8$mineral_fert_type)
	ssp <- grepl("ssp", x) & !grepl("no ssp", x)
	gypsum <- grepl("gyp", x)
	lime <- grepl("lime", x)
	amount <- r8$mineral_fert_amount
	# the amount is in the type column
	number <- grepl("^[0-9.]+ *$", x)
	amount[number] <- as.numeric(x[number])
	unknown <- amount > 0 & !(ssp | gypsum | lime)
	ftype <- cbind(ifelse(ssp, "SSP", NA), ifelse(gypsum, "gypsum", NA), ifelse(lime, "lime", NA), ifelse(unknown, "unknown", NA))
	ftype <- apply(ftype, 1, \(i) paste(i[!is.na(i)], collapse = ";"))
	fused <- ftype != ""
	farm_used <- r8$farm_id %in% r8$farm_id[fused]
	ftype[!fused] <- ifelse(farm_used[!fused], "none", NA)
	# a type, but no amount
	amount[fused & amount == 0] <- NA
	amount[is.na(ftype)] <- NA

	area <- r7$plot_size[match(r8$farm_id, r7$farm_id)]
	area[area == 0 | r8$farm_id == "FB_ZIM_004"] <- 100
	area[r8$farm_id %in% c("FB_ZIM_013", "FB_ZIM_018")] <- 400
	# kg/ha of each of the products
	rate <- 10000 * amount / area / pmax(1, ssp + gypsum + lime)

	leaves <- rep(NA, length(x))
	leaves[grepl("harv", x)] <- TRUE
	leaves[grepl("no,? ?leaf|not +harv|ssp - ", x)] <- FALSE

	d8 <- data.frame(
		hhid = r8$farm_id,
		plot_id = as.character(r8$plot_no),
		plot_area = area,
		crop = ifelse(crop %in% c("bush bean", "climbing bean"), "common bean", crop),
		variety = variety,
		variety_type = ifelse(crop == "bush bean", "bush", ifelse(crop == "climbing bean", "climbing", NA)),
		inoculated = r8$inoculant_used == "Y",
		pesticide_used = r8$chemicals_used == "Y",
		fertilizer_used = ftype != "none",
		fertilizer_type = ftype,
		fertilizer_amount = rate * (ssp + gypsum + lime + unknown),
		N_fertilizer = 0,
		P_fertilizer = rate * ssp * 0.0874,
		K_fertilizer = 0,
		S_fertilizer = rate * (ssp * 0.12 + gypsum * 0.186),
		gypsum = rate * gypsum,
		lime = rate * lime,
		leaves_harvested = leaves
	)
	nutrients <- c("N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer", "gypsum", "lime")
	d8[is.na(ftype) | unknown, nutrients] <- NA
	i <- which(ftype == "none")
	d8[i, c("fertilizer_amount", nutrients)] <- 0

	# c_use_of_package_4.csv
	d9 <- data.frame(
		hhid = r9$farm_id,
		plot_id = as.character(r9$plot_no),
		row_spacing = ifelse(r9$crop_1_spacing_row_to_row > 0, r9$crop_1_spacing_row_to_row, NA),
		plant_spacing = ifelse(r9$crop_1_spacing_plant_to_plant > 0, r9$crop_1_spacing_plant_to_plant, NA),
		planting_method = ifelse(r9$crop_1_planted_in_rows == "Y", "line sowing", NA),
		germination_class = r9$crop_1_germination
	)

	# d_cropping_calendar.csv; see the notes for the activities
	get_date <- function(name) {
		year <- r10[[paste0(name, "_yyyy")]]
		month <- r10[[paste0(name, "_mm")]]
		# the season is from November 2011 to June 2012
		year <- ifelse(month > 10, 2011, 2012)
		ifelse(month == 0, NA, sprintf("%d-%02d-%02d", year, month, r10[[paste0(name, "_dd")]]))
	}
	weeding <- cbind(get_date("date_min_fert2"), get_date("date_weeding_1"), get_date("date_weeding_2"))
	weeding[which(weeding == "2012-02-30")] <- "2012-02"
	d10 <- data.frame(
		hhid = r10$farm_id,
		planting_date = get_date("date_planting"),
		fertilizer_date = get_date("date_min_fert1"),
		weeding_dates = apply(weeding, 1, \(i) if (all(is.na(i))) NA else paste(sort(i), collapse = ";")),
		weeding_times = as.integer(rowSums(!is.na(weeding))),
		harvest_date = get_date("date_weeding_3")
	)
	d10$weeding_times[d10$weeding_times == 0] <- NA

	# e_harvest.csv
	d11 <- data.frame(
		hhid = r11$farm_id,
		plot_id = as.character(r11$plot_no),
		yield = 10000 * r11$crop_1_weight_grain / r11$crop_1_area_harvested,
		unshelled = r11$crop_1_grain_unshelled == "Y"
	)
	d11$yield[d11$yield == 0 | d11$yield > 5000] <- NA
	failed <- r10$farm_id[grepl("write off|nothing|not harvest", r10$weeding_3_comments)]

	# g_farmer_assessment.csv
	rating <- function(x) {
		carobiner::replace_values(x, c("the same", "N2Africa plot better", "own plot better"), c("same", "better", "worse"))
	}
	d12 <- data.frame(
		hhid = r12$farm_id,
		plot_id = as.character(r12$plot_no),
		rating_labour = rating(r12$labour),
		rating_weeds = rating(r12$weediness),
		rating_pests = rating(r12$pests_diseases),
		rating_yield = rating(r12$yield),
		rating_overall = rating(r12$overall)
	)

	d <- merge(d8, d9, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d11, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d12, by = c("hhid", "plot_id"), all.x = TRUE)
	d$yield[d$hhid %in% failed] <- 0
	d$yield_part <- ifelse(is.na(d$yield), NA, "seed")
	d$yield_part[which(!is.na(d$yield) & d$unshelled)] <- "pod"
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)
	d$unshelled <- NULL

	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, d4, by = "hhid", all.x = TRUE)
	d <- merge(d, d5, by = "hhid", all.x = TRUE)
	d <- merge(d, d6, by = "hhid", all.x = TRUE)
	d <- merge(d, d10, by = "hhid", all.x = TRUE)
	d$fertilizer_date[which(!d$fertilizer_used)] <- NA

	d$survey_year <- 2012L
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	# seven farms have no plots
	dlong <- dlong[dlong$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
