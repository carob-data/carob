# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# farmer_role: role of the farmer in the N2Africa project (lead or satellite farmer)
# soil_quality_relative: soil fertility of the N2Africa plot, relative to other fields of the farmer
# soil_erosion: are there signs of soil erosion?
# soil_conservation: soil conservation structures present
# offfarm_worker: does a household member work on land of other people?
# inputs_received: agricultural inputs acquired by the farmer

carob_script <- function(path) {

"N2Africa farm monitoring - Mozambique, 2012 - 2013
N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project. The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries."

issues <- "
	The unit of plot_size and of the fertilizer amounts (kg per plot) is inferred. It gives 200 kg SSP and 40 kg urea per ha.
	For 942 of 1538 plots it is not known if fertilizer was used.
	The farmer assessment is a number (1, 2, 3) for 85 farms; the meaning of the numbers is not explained.
	The GPS coordinates in Gurue district are about 30 km west of the places that are named.
	Farmers who acquired inputs may have used these on other fields.
"

notes <- "
	The latitudes were positive in the source. The coordinates are rounded to 0.1 degree.
	A longitude of 30.1 for Nametil was changed to 39.1.
	For FM_MOZ0733_TEC the inoculant is in the variety column, and the fertilizer columns are also shifted.
	Fertilizer type 'Y' with 12 kg (per 600 m2) is SSP, as for the other plots with that amount.
	Harvested areas of 101 to 104 m2 (plots 5 to 8 of two farms) are 100 m2; they seem to be autofill errors.
	Plots 2 to 5 of FM_MOZ0698_ZAM and FM_MOZ0699_ZAM are 600 m2, not 10 x 10 m.
	The harvested area (600 m2) and the amount of fertilizer (12 kg) show that.
	Some farms had two planting dates (PD1 and PD2). These were linked to the plots with PD1 or PD2 in the crop or variety name.
	For other farms with 8 plots, plots 1 to 4 are PD1 and 5 to 8 are PD2, as on the farms where it is recorded.
	In other cases only the month is given, or nothing if the two dates are in different months.
	A weeding date of 2013-02-30 was changed to 2013-02, and 2013-00 to 2013.
	Unshelled grain is 'pod'. This includes some of the soybean.
	The number of household members in each age class is zero for some households; that was considered missing.
	The interview date is that of the last visit.
	Livestock numbers are in the long table.
	NOT PROCESSED
	a_technician.csv: names of the technicians
	b_info_site_2.csv: inputs in the last two seasons (mostly 'n'), and the crop before the previous one
	c_use_of_package_2.csv: storage and handling of the inoculant
	a_general.csv: legumes grown outside the N2Africa plot
"

	uri <- "doi:10.25502/hwdb-p578"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		project = "N2Africa",
		publication = NA,
		carob_contributor = "Effie Ochieng'",
		carob_date = "2022-09-07",
		carob_effort = NA,
		carob_completion = 90,
		carob_LLM = "Claude Opus 5.6",
		data_type = "survey",
		response_vars = "yield",
		treatment_vars = "none",
		data_organization = "IITA;ICRAF;WUR",
		design = NA
	)

	f1 <- ff[basename(ff) == "a_general.csv"]
	f2 <- ff[basename(ff) == "a_family_composition.csv"]
	f3 <- ff[basename(ff) == "a_livestock.csv"]
	f4 <- ff[basename(ff) == "a_technician.csv"]
	f5 <- ff[basename(ff) == "a_inputs.csv"]
	f6 <- ff[basename(ff) == "b_info_site_1.csv"]
	f7 <- ff[basename(ff) == "b_info_site_2.csv"]
	f8 <- ff[basename(ff) == "b_conservation_structure.csv"]
	f9 <- ff[basename(ff) == "c_use_of_package_1.csv"]
	f10 <- ff[basename(ff) == "c_use_of_package_3.csv"]
	f11 <- ff[basename(ff) == "d_cropping_calendar.csv"]
	f12 <- ff[basename(ff) == "e_harvest.csv"]
	f13 <- ff[basename(ff) == "f_farmer_assessment.csv"]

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
	r13 <- read.csv(f13, na.strings = c("", "NA"))

	# a_general.csv: location and farmer
	site <- trimws(gsub("Maica", "Matica", r1$action_site))
	village <- trimws(gsub("\\s+", " ", r1$vilage))
	edu <- tolower(trimws(r1$highest_education_household))
	edu[edu == "noy estudy"] <- "none"
	edu <- gsub("^grad ", "grade ", gsub("^([0-9]+)a?$", "grade \\1", edu))

	d1 <- data.frame(
		hhid = r1$farm_id,
		country = "Mozambique",
		adm1 = carobiner::replace_values(site,
			c("Angonia", "Tete", "Tsangano-Fonte boa", "Gurue", "Mogovolas", "Zembe", "Matica"),
			c("Tete", "Tete", "Tete", "Zambezia", "Nampula", "Manica", "Manica"), must_have = FALSE),
		adm2 = carobiner::replace_values(site,
			c("Tsangano-Fonte boa", "Tete", "Nampula", "Manica", "Zembe", "Matica"),
			c("Tsangano", NA, NA, NA, NA, NA), must_have = FALSE),
		location = ifelse(is.na(village), site, village),
		longitude = r1$gps_longitude,
		latitude = -r1$gps_latitude,
		elevation = r1$gps_altitude,
		geo_from_source = !is.na(r1$gps_latitude),
		# rounded to 0.1 degree
		geo_uncertainty = ifelse(is.na(r1$gps_latitude), NA, 8000),
		sex = r1$gender_of_farmer,
		age = ifelse(r1$age > 0, r1$age, NA),
		is_head = r1$interviewee_head_household == "Y",
		education = edu,
		farmer_role = ifelse(grepl("^s[a-z]+te", tolower(r1$role_farmer)), "satellite farmer", ifelse(grepl("^l", tolower(r1$role_farmer)), "lead farmer", NA)),
		farmland = ifelse(r1$farm_size_ha > 0, r1$farm_size_ha, NA),
		hired_labour = r1$hired_labour == "Y",
		offfarm_worker = r1$family_working_other_people_land == "Y"
	)
	d1$geo_uncertainty[which(site == "Gurue")] <- 35000
	d1$geo_uncertainty[!d1$geo_from_source] <- NA
	i <- which(d1$longitude == 30.1)
	d1$longitude[i] <- 39.1

	# districts of the villages for which only the province is given as site
	d1$adm2[which(site %in% c("Tete", "Manica") & village %in% c("Domue", "Ulongue"))] <- "Angonia"
	d1$adm2[which(village %in% c("Macanga", "Tsangano", "Barue", "Mossurize"))] <- village[which(village %in% c("Macanga", "Tsangano", "Barue", "Mossurize"))]
	d1$adm2[which(village == "Nametil")] <- "Mogovolas"

	geo <- data.frame(matrix(ncol = 5, byrow = TRUE, c(
		"Barue", -17.8106, 33.1728, 60000, "GeoNames, Barue district",
		"Domue", -14.5303, 34.0858, 10000, "GeoNames, Domue village",
		"Lioma", -15.1700, 36.8047, 10000, "GeoNames, Lioma village",
		"Macanga", -14.8019, 33.5347, 60000, "GeoNames, Macanga district",
		"Mossurize", -20.5125, 32.9436, 60000, "GeoNames, Mossurize district",
		"Nametil", -15.7203, 39.3425, 10000, "GeoNames, Nametil town",
		"Niza", -19.2767, 33.3422, 15000, "GeoNames, Zembe village",
		"Ruace", -14.9158, 36.3528, 10000, "GeoNames, Ruace village",
		"Tetete", -15.3853, 36.5264, 10000, "GeoNames, Tetete village",
		"Tsangano", -15.1611, 34.5594, 20000, "GeoNames, Tsangano village",
		"Ulongue", -14.7228, 34.3608, 10000, "GeoNames, Ulongue town",
		"Siwama", -18.9360, 32.8760, 40000, "LLM memory, Manica town",
		"Gurue", -15.4636, 36.9817, 50000, "GeoNames, Gurue district"
	)))
	names(geo) <- c("key", "lat", "lon", "unc", "src")
	geo[, 2:4] <- lapply(geo[, 2:4], as.numeric)
	key <- gsub("-.*", "", village)
	# villages without known coordinates get those of the district
	key[which(!(key %in% geo$key) & site == "Gurue")] <- "Gurue"
	k <- match(key, geo$key)
	i <- is.na(d1$latitude)
	d1$latitude[i] <- geo$lat[k[i]]
	d1$longitude[i] <- geo$lon[k[i]]
	d1$geo_uncertainty[i] <- geo$unc[k[i]]
	d1$geo_source <- ifelse(i, geo$src[k], NA)
	# Mussacumbira
	i <- which(is.na(d1$latitude) & village == "Mussacumbira")
	d1$latitude[i] <- -19.3
	d1$longitude[i] <- 33.2
	d1$geo_uncertainty[i] <- 15000
	d1$geo_source[i] <- "coordinates of another household in the village in this dataset"

	# a_family_composition.csv
	d2 <- data.frame(
		hhid = r2$farm_id,
		hh_adult_women = r2$no_females_17_35_years + r2$no_females_36_60_years,
		hh_adult_men = r2$no_males_17_35_years + r2$no_males_36_60_years,
		hh_child_18 = r2$no_females_0_16_years + r2$no_males_0_16_years,
		hh_elders = r2$no_females_over_60_years + r2$no_males_over_60_years
	)
	d2$hh_size <- rowSums(d2[, -1])
	d2[d2$hh_size == 0, -1] <- NA

	# a_livestock.csv: long table
	x <- tolower(r3$livestock)
	animal <- rep(NA, length(x))
	animal[grepl("cattle|large", x)] <- "cattle"
	animal[grepl("pig", x)] <- "pig"
	animal[grepl("sheep", x)] <- "sheep"
	animal[grepl("goat", x)] <- "goat"
	animal[grepl("^chi|galinha", x)] <- "chicken"
	animal[grepl("duck|pato", x)] <- "duck"
	animal[grepl("rabbit", x)] <- "rabbit"
	# "large livestock" species are not specified
	animal[grepl("large", x)] <- NA
	dlong <- data.frame(hhid = r3$farm_id, animal = animal, heads = as.numeric(r3$no))
	dlong <- dlong[!is.na(dlong$animal), ]
	dlong <- aggregate(heads ~ hhid + animal, dlong, sum)

	# a_technician.csv
	d4 <- data.frame(hhid = r4$farm_id, interview_date = as.Date(r4$date, "%m/%d/%Y"))
	d4 <- aggregate(interview_date ~ hhid, d4, max)
	d4$interview_date <- as.character(d4$interview_date)

	# a_inputs.csv
	x <- tolower(trimws(r5$input))
	x[grepl("inoc|biofix", x)] <- "inoculant"
	x[grepl("ssp|phosphor", x)] <- "SSP"
	x[grepl("^soybean", x)] <- "soybean seed"
	x[x %in% c("cowpea", "maize", "beans")] <- paste(x[x %in% c("cowpea", "maize", "beans")], "seed")
	d5 <- aggregate(x, list(hhid = r5$farm_id), \(i) paste(unique(i), collapse = ";"))
	names(d5)[2] <- "inputs_received"

	# b_info_site_1.csv and b_conservation_structure.csv
	d6 <- data.frame(
		hhid = r6$farm_id,
		land_tenure = tolower(r6$owner_trial_plot),
		soil_quality = tolower(r6$perception_soil_fertility_farmer),
		soil_quality_relative = tolower(r6$fertility_n2africa_plot),
		soil_drainage = carobiner::replace_values(r6$soil_drainage, c("Good", "Moderate", "Poor"), c("well drained", "moderately well drained", "poorly drained")),
		soil_erosion = r6$signs_of_soil_erosion_plot == "Y",
		soil_conservation = ifelse(r6$soil_conservation_structures == "N", "none", "unknown")
	)
	i <- match(r8$farm_id, d6$hhid)
	d6$soil_conservation[i] <- tolower(r8$conservation_method)

	# b_info_site_2.csv
	pc <- strsplit(tolower(r7$main_crop_last_season), "[\n, ]*[\n,][\n, ]*")
	pc <- sapply(pc, \(x) {
		x <- trimws(x[x != ""])
		x[grepl("^gro", x)] <- "groundnut"
		x[grepl("^soy", x)] <- "soybean"
		x[grepl("^tob", x)] <- "tobacco"
		x[grepl("^irish", x)] <- "potato"
		x[grepl("^sweet", x)] <- "sweetpotato"
		x[grepl("^bean", x)] <- "common bean"
		x[x == "ma"] <- "maize"
		if (all(is.na(x))) NA else paste(unique(x), collapse = ";")
	})
	d7 <- data.frame(hhid = r7$farm_id, previous_crop = pc)

	# c_use_of_package_1.csv: plots
	# FM_MOZ0733_TEC: values are in the wrong columns
	i <- r9$farm_id == "FM_MOZ0733_TEC"
	r9$inoculant_used[i] <- r9$variety[i]
	r9$variety[i] <- NA
	i <- which(r9$org_fertilizer_amount_kg == "ssp")
	r9$min_fertiliser_amount_kg[i] <- r9$min_fertilizer_type[i]
	r9$min_fertilizer_type[i] <- "ssp"
	# FM_MOZ0184_TET: the crop is in the variety column
	i <- which(r9$crop == "100")
	r9$crop[i] <- r9$variety[i]
	r9$variety[i] <- NA

	pdate <- paste(r9$crop, r9$variety)
	pdate <- ifelse(grepl("PD ?1", pdate), 1, ifelse(grepl("PD ?2", pdate), 2, NA))
	crop <- ifelse(grepl("^gro", tolower(r9$crop)), "groundnut", ifelse(grepl("^soy", tolower(r9$crop)), "soybean", NA))
	# groundnut varieties
	crop[which(is.na(crop) & grepl("mamane|nametil|cg7", tolower(r9$variety)))] <- "groundnut"
	farmer_var <- grepl("farmer", tolower(paste(r9$crop, r9$variety)))
	variety <- toupper(trimws(gsub(" *\\(.*\\)| *PD ?[12]", "", r9$variety)))
	variety <- gsub("^TGX[- ]?", "TGx ", variety)
	i <- !grepl("^TGx|^CG", variety)
	variety[i] <- carobiner::fix_name(tolower(variety[i]), "title")

	area <- ifelse(grepl("30", r9$plot_size), 600, ifelse(grepl("10", r9$plot_size), 100, NA))
	area[r9$farm_id %in% c("FM_MOZ0698_ZAM", "FM_MOZ0699_ZAM")] <- 600
	x <- tolower(r9$min_fertilizer_type)
	ft <- rep(NA_character_, length(x))
	ft[grepl("ssp|^y$", x)] <- "SSP"
	ft[grepl("ure", x)] <- "urea"
	ft[grepl("ssp", x) & grepl("ure", x)] <- "SSP;urea"
	ft[which(x %in% c("n", "none"))] <- "none"
	# amounts are "SSP/urea" if there are two fertilizers
	amt <- gsub(" |kg/ha", "", gsub(",", ".", r9$min_fertiliser_amount_kg))
	amt[amt == "N"] <- NA
	amt <- strsplit(amt, "/")
	amt1 <- as.numeric(sapply(amt, \(x) x[1]))
	amt2 <- as.numeric(sapply(amt, \(x) x[2]))
	ssp <- ifelse(ft %in% c("SSP", "SSP;urea"), amt1, 0)
	urea <- ifelse(ft == "urea", amt1, ifelse(ft == "SSP;urea", amt2, 0))
	ssp[is.na(ft)] <- NA
	urea[is.na(ft)] <- NA
	per_ha <- 10000 / area

	d9 <- data.frame(
		hhid = r9$farm_id,
		plot_id = as.character(r9$plot_no),
		plot_area = area,
		pdate = pdate,
		crop = crop,
		variety = variety,
		variety_type = ifelse(farmer_var, "farmer variety", NA),
		inoculated = r9$inoculant_used == "Y",
		pesticide_used = r9$chemicals_used == "Y",
		OM_used = r9$org_fertilizer_type == "Y",
		fertilizer_used = ft != "none",
		fertilizer_type = ft,
		fertilizer_amount = (ssp + urea) * per_ha,
		N_fertilizer = urea * 0.46 * per_ha,
		P_fertilizer = ssp * 0.0874 * per_ha,
		K_fertilizer = ifelse(is.na(ft), NA, 0),
		S_fertilizer = ssp * 0.12 * per_ha
	)
	d9$inoculated[which(x == "ssp+inoc")] <- TRUE

	# c_use_of_package_3.csv
	d10 <- data.frame(
		hhid = r10$farm_id,
		plot_id = as.character(r10$plot_no),
		row_spacing = as.numeric(r10$crop_1_spacing_row_to_row),
		plant_spacing = as.numeric(r10$crop_1_spacing_plant_to_plant),
		germination_class = r10$crop_1_germination
	)
	# row and plant spacing are swapped
	i <- which(d10$row_spacing < d10$plant_spacing)
	d10[i, c("row_spacing", "plant_spacing")] <- d10[i, c("plant_spacing", "row_spacing")]

	# d_cropping_calendar.csv
	cal <- r11[r11$date_planting_yyyy > 0, ]
	cal$date <- ifelse(cal$date_planting_dd > 0,
		sprintf("%04d-%02d-%02d", cal$date_planting_yyyy, cal$date_planting_mm, cal$date_planting_dd),
		sprintf("%04d-%02d", cal$date_planting_yyyy, cal$date_planting_mm))
	cal$date <- gsub("-00$", "", cal$date)
	cal$date[cal$date == "2013-02-30"] <- "2013-02"
	cal$act <- tolower(cal$activity)
	# the dates of an activity for each farm
	get_dates <- function(pattern, name) {
		x <- cal[grepl(pattern, cal$act), ]
		x <- x[order(x$date), ]
		x <- aggregate(date ~ farm_id, x, \(i) paste(unique(i), collapse = ";"))
		names(x) <- c("hhid", name)
		x
	}
	d11 <- data.frame(hhid = unique(r11$farm_id))
	d11 <- merge(d11, get_dates("planting", "planting_date"), by = "hhid", all.x = TRUE)
	d11 <- merge(d11, get_dates("first planting|planting +pd1", "plant1"), by = "hhid", all.x = TRUE)
	d11 <- merge(d11, get_dates("second planting|planting +pd2", "plant2"), by = "hhid", all.x = TRUE)
	d11 <- merge(d11, get_dates("harvest", "harvest_date"), by = "hhid", all.x = TRUE)
	d11 <- merge(d11, get_dates("weeding", "weeding_dates"), by = "hhid", all.x = TRUE)
	d11 <- merge(d11, get_dates("mineral", "fertilizer_date"), by = "hhid", all.x = TRUE)
	d11 <- merge(d11, get_dates("land prep", "land_prep_date"), by = "hhid", all.x = TRUE)

	# e_harvest.csv
	d12 <- data.frame(
		hhid = r12$farm_id,
		plot_id = as.character(r12$plot_no),
		harea = r12$area_harvested_m2,
		weight = r12$weight_kg,
		unshelled = r12$crop_1_grain_unshelled == "Y"
	)
	d12$harea[which(d12$harea %in% 101:104)] <- 100

	# f_farmer_assessment.csv; numbers are not explained
	rating <- function(x) {
		x <- carobiner::replace_values(tolower(x), "the same", "same", must_have = FALSE)
		x[grepl("better", x)] <- "better"
		x[x %in% c("1", "2", "3")] <- NA
		x
	}
	d13 <- data.frame(
		hhid = r13$farm_id,
		plot_id = as.character(r13$plot_no),
		rating_labour = rating(r13$labour),
		rating_weeds = rating(r13$weediness),
		rating_pests = rating(r13$pests_diseases),
		rating_yield = rating(r13$yield),
		rating_overall = rating(r13$overall)
	)

	d <- merge(d9, d10, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d12, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d13, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d11, by = "hhid", all.x = TRUE)

	d$yield <- 10000 * d$weight / d$harea
	d$yield_part <- ifelse(is.na(d$yield), NA, ifelse(d$unshelled, "pod", "seed"))
	d$yield_part[is.na(d$unshelled) & !is.na(d$yield)] <- "seed"
	i <- is.na(d$unshelled) & !is.na(d$yield) & d$crop == "groundnut"
	d$yield_part[which(i)] <- "pod"
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)

	nplots <- as.vector(table(d$hhid)[d$hhid])
	i <- is.na(d$pdate) & nplots == 8 & !is.na(d$plant2)
	d$pdate[i] <- ifelse(as.numeric(d$plot_id[i]) < 5, 1, 2)
	i <- which(d$pdate == 1 & !is.na(d$plant1))
	d$planting_date[i] <- d$plant1[i]
	i <- which(d$pdate == 2 & !is.na(d$plant2))
	d$planting_date[i] <- d$plant2[i]
	# two dates that cannot be linked to a plot
	i <- grep(";", d$planting_date)
	m <- gsub("-..(;|$)", "\\1", d$planting_date[i])
	d$planting_date[i] <- ifelse(gsub(";.*", "", m) == gsub(".*;", "", m), gsub(";.*", "", m), NA)
	d$fertilizer_date[which(!d$fertilizer_used)] <- NA
	d$weeding_times <- lengths(strsplit(d$weeding_dates, ";"))
	d$weeding_times[is.na(d$weeding_dates)] <- NA
	d$pdate <- d$plant1 <- d$plant2 <- d$harea <- d$weight <- d$unshelled <- NULL

	d <- merge(d, d1, by = "hhid", all.x = TRUE)
	d <- merge(d, d2, by = "hhid", all.x = TRUE)
	d <- merge(d, d4, by = "hhid", all.x = TRUE)
	d <- merge(d, d5, by = "hhid", all.x = TRUE)
	d <- merge(d, d6, by = "hhid", all.x = TRUE)
	d <- merge(d, d7, by = "hhid", all.x = TRUE)

	d$survey_year <- 2013L
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
