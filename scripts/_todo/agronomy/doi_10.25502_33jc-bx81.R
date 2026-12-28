# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# soil_P_method: method used to determine soil_P (Olsen, Mehlich)
# soil_quality_relative: soil fertility of the N2Africa plot, relative to the own plot
# soil_erosion: are there signs of soil erosion?
# soil_conservation: soil conservation structures present
# offfarm_worker: does a household member work on land of other people?
# farmer_role: role of the farmer in the N2Africa project (lead or satellite farmer)
# crop_manager: who manages the plot
# sale_manager: who decides on the use of the harvest
# previous_fertilizer_type: fertilizers used on the plot in the previous season
# previous_OM_type: organic fertilizers used on the plot in the previous season

carob_script <- function(path) {

"
N2Africa farm monitoring - Nigeria, 2011

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	The data owners marked 199 plots with treatments not clearly indicated (irreg_yield_data).
	The unit of farm_size is not given; it was taken as ha.
	Farms 201 to 209 have yields from 15 to 20 m2, a part of the plot; other farms may have given the whole plot.
"

notes <- "
	Farms have two to four plots with varieties of soybean, cowpea or groundnut, SSP and inoculant.
	On 63 farms these are the control, SSP, inoculant, and both; the treatment of other farms is from the inputs.
	Plots with SSP and an amount of 0 are control plots; the other plots of these farms have 4 kg.
	Blank inoculant and organic fertilizer are taken as not used.
	Yields above 6 t/ha are impossible. If from less than 50 m2, all yields of the farm are missing.
	Farms 087, 088, 089, 100, 190 and 043 have the same yields as 086, 187 and 039 and were removed.
	Harvests of plots without a crop or inputs were removed (15 plots).
	Plot sizes below 100 and above 200 m2 are not for the plot; fertilizer rates are missing for these farms.
	Insecticides in the column for organic fertilizer were not used as such.
	Goats and sheep were counted together (long table).
	There are no coordinates; these are for the main town of the district (local government area).
	Harvest dates within 50 days after planting, and weeding on or before the day of planting were removed.
	Beans as the previous crop is taken as cowpea.
	NOT PROCESSED
	a_general.csv: legumes grown on other fields
	h_soil_data.csv: columns for Zn, Cu, Mn, Fe and acidity, these have no data
	b_info_site_2.csv: crops and inputs two seasons ago
	d_cropping_calendar.csv: dates of insecticide application
	c_use_of_package_3.csv: name of the insecticide, handling of the inoculant
	f_treatments.csv: opinions of the farmers
"

	uri <- "doi:10.25502/33jc-bx81"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ICRAF;WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "variety;inoculated;fertilizer_type;fertilizer_amount",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "a_general.csv"]
	f2 <- ff[basename(ff) == "a_livestock.csv"]
	f3 <- ff[basename(ff) == "b_info_site_1.csv"]
	f4 <- ff[basename(ff) == "b_info_site_2.csv"]
	f5 <- ff[basename(ff) == "c_use_of_package_1.csv"]
	f6 <- ff[basename(ff) == "c_use_of_package_2.csv"]
	f7 <- ff[basename(ff) == "c_use_of_package_4.csv"]
	f8 <- ff[basename(ff) == "d_cropping_calendar.csv"]
	f9 <- ff[basename(ff) == "e_harvest.csv"]
	f10 <- ff[basename(ff) == "h_soil_data.csv"]

	# household
	r1 <- read.csv(f1, na.strings = c("", "NA"))
	# number of animals
	r2 <- read.csv(f2, na.strings = c("", "NA"))
	# site
	r3 <- read.csv(f3, na.strings = c("", "NA"))
	# crops and inputs in the previous seasons
	r4 <- read.csv(f4, na.strings = c("", "NA"))
	# plot size (m2)
	r5 <- read.csv(f5, na.strings = c("", "NA"))
	# variety and inputs by plot
	r6 <- read.csv(f6, na.strings = c("", "NA"))
	# spacing (cm) and germination by plot
	r7 <- read.csv(f7, na.strings = c("", "NA"))
	# dates
	r8 <- read.csv(f8, na.strings = c("", "NA"))
	# harvested area (m2) and weight by plot
	r9 <- read.csv(f9, na.strings = c("", "NA"))
	# soil analysis by farm
	r10 <- read.csv(f10, na.strings = c("", "NA"))

	x <- gsub(" LGA", "", r1$district)
	d1 <- data.frame(
		hhid = r1$farm_id,
		season = "wet",
		country = "Nigeria",
		adm1 = ifelse(x %in% c("Giwa", "Igabi", "Kachia", "Soba", "Zango Kataf"), "Kaduna", "Kano"),
		adm2 = x,
		location = carobiner::fix_name(trimws(r1$vilage), "title"),
		sex = r1$gender_of_farmer,
		age = ifelse(r1$age > 0, r1$age, NA),
		farmer_role = ifelse(grepl("^sat", tolower(r1$role_farmer)), "satellite farmer", "lead farmer"),
		# 800 is an error
		farmland = ifelse(r1$farm_size > 0 & r1$farm_size < 800, r1$farm_size, NA),
		hired_labour = r1$hired_labour == "Y",
		offfarm_worker = r1$family_working_other_people_land == "Y",
		geo_from_source = FALSE,
		geo_uncertainty = 25000,
		geo_source = "GeoNames"
	)
	geo <- data.frame(
		adm2 = c("Zango Kataf", "Kachia", "Soba", "Giwa", "Igabi", "Bunkure", "Bichi", "Garko", "Ungogo", "Dawakin Kudu", "Gaya"),
		latitude = c(9.783, 9.873, 10.981, 11.317, 10.806, 11.700, 12.234, 11.653, 12.091, 11.835, 11.861),
		longitude = c(8.383, 7.954, 8.058, 7.450, 7.714, 8.550, 8.241, 8.803, 8.496, 8.598, 9.003)
	)
	d1 <- merge(d1, geo, by = "adm2", all.x = TRUE)

	d3 <- data.frame(
		hhid = r3$farm_id,
		land_tenure = tolower(r3$owner_trial_plot),
		crop_manager = tolower(trimws(r3$who_manages_plot)),
		sale_manager = tolower(trimws(r3$who_decides_use_harvest)),
		landscape_position = tolower(trimws(r3$location_plot_landscape)),
		soil_quality = tolower(r3$perception_soil_fertility_farmer),
		soil_quality_relative = tolower(r3$soil_fertility_rel_to_own_plot),
		soil_drainage = carobiner::replace_values(r3$soil_drainage, c("Good", "Moderate", "Poor"),
			c("well drained", "moderately well drained", "poorly drained"), must_have = FALSE),
		soil_texture = tolower(r3$soil_texture),
		soil_erosion = r3$signs_of_soil_erosion == "Y",
		soil_conservation = tolower(r3$which_structure)
	)
	i <- is.na(d3$soil_conservation)
	d3$soil_conservation[i] <- ifelse(r3$presence_soil_conservation_struc[i] == "Y", "unknown", "none")
	d3$soil_conservation[which(d3$soil_conservation == "other (specify)")] <- "other"
	x <- d3$soil_quality_relative
	d3$soil_quality_relative <- ifelse(grepl("better", x), "better than in most fields",
		ifelse(grepl("poorer", x), "poorer than in most other fields", ifelse(grepl("same", x), "same as in other fields", NA)))
	for (i in c("crop_manager", "sale_manager")) {
		x <- d3[[i]]
		d3[[i]] <- ifelse(is.na(x), NA, ifelse(x %in% c("husband", "household head", "family head"), "husband",
			ifelse(x == "wive", "wife", ifelse(x == "both", "husband;wife", "other"))))
	}
	# the year is missing for some dates
	for (i in grep("_yyyy$", names(r8), value = TRUE)) {
		k <- which(r8[[i]] == 0 & r8[[gsub("yyyy$", "mm", i)]] > 0)
		r8[[i]][k] <- 2011
	}

	# dates; zero is used for missing days, months and years
	x <- c(planting_date = "planting", emergence_date = "emergence", OM_date = "organic_fert", fertilizer_date = "min_fert",
		harvest_date = "harvest", weeding1 = "weeding_1", weeding2 = "weeding_2", weeding3 = "weeding_3")
	d4 <- data.frame(hhid = r8$farm_id)
	for (i in names(x)) {
		y <- r8[[paste0("date_", x[i], "_yyyy")]]
		m <- r8[[paste0("date_", x[i], "_mm")]]
		dd <- r8[[paste0("date_", x[i], "_dd")]]
		d4[[i]] <- ifelse(is.na(y) | y == 0, NA, ifelse(is.na(m) | m == 0, y,
			ifelse(is.na(dd) | dd == 0, sprintf("%d-%02d", y, m), sprintf("%d-%02d-%02d", y, m, dd))))
	}
	# planted after emergence, or after weeding and fertilizer application
	d4$planting_date[d4$hhid %in% c("FM_NGN_161", "FM_NGN_206")] <- NA
	d4$fertilizer_date <- gsub("2011-06-31", "2011-06-30", d4$fertilizer_date)
	d4$harvest_date <- gsub("2011-09-31", "2011-09-30", d4$harvest_date)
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
	y <- sapply(x, \(i) grepl(i, gsub("bambara (ground|bean)[a-z]*", "bambara", tolower(r4$main_crop_last_season))))
	prevcrop <- apply(y, 1, \(i) paste(names(x)[i], collapse = ";"))
	prevcrop[prevcrop == ""] <- NA
	x <- tolower(r4$type_synth_fert_last_season)
	fert <- cbind(ifelse(grepl("n[pk]+", x), "NPK", NA), ifelse(grepl("ssp", x), "SSP", NA), ifelse(grepl("urea", x), "urea", NA))
	fert <- apply(fert, 1, \(i) paste(i[!is.na(i)], collapse = ";"))
	om <- tolower(r4$type_organic_fert_last_season)
	om <- cbind(ifelse(grepl("fym|farm|cow|dung|animal|^manure", om), "farmyard manure", NA),
		ifelse(grepl("po[u]*l*try|poutry|chicken", om), "poultry manure", NA),
		ifelse(grepl("compo*a*st", om), "compost", NA))
	om <- apply(om, 1, \(i) paste(i[!is.na(i)], collapse = ";"))
	d5 <- data.frame(
		hhid = r4$farm_id,
		previous_crop = prevcrop,
		previous_fertilizer_type = ifelse(fert == "", NA, fert),
		previous_OM_type = ifelse(om == "", NA, om)
	)

	v <- toupper(gsub(" ", "", r6$variety_1))
	v <- gsub("^T[XG][CGX]*", "TGx ", v)
	v <- gsub("1488-2E|144-2E|1448-20$", "1448-2E", gsub("1952-3F|1951-35$", "1951-3F", gsub("1987-622$", "1987-62F", gsub("1906-6F", "1904-6F", v))))
	# a series after TGx 1835
	v[grepl("^TGx 183[5-8]$", v)] <- "TGx 1835-10E"
	it <- c("277" = "IT90K-277-2", "499" = "IT97K-499-35", "452" = "IT93K-452-1", "421-1" = "IT93K-452-1", "573-1" = "IT99K-573-1-1",
		"577-1" = "IT99K-573-1-1", "573-2" = "IT99K-573-2-1", "391" = "IT89KD-391", "288" = "IT89KD-288", "205-8" = "IT98K-205-8", "277.*205" = "IT90K-277-2;IT98K-205-8")
	for (i in names(it)) v[grepl(i, r6$variety_1) & !grepl("TG", v)] <- it[[i]]
	v[grepl("^KANAN|KANAN*ADO|^KANANDO", v)] <- "Kananado"
	v[grepl("YARDAKAR", v)] <- "Yardakar"
	v[grepl("KYA[MN]B", v)] <- "Kyambas"
	v[grepl("EX-RANO", v)] <- "Ex-Rano"
	v[grepl("^LOCAL|^LCOAL|FARMER", v)] <- "local"
	v <- gsub("^RMP", "RMP ", gsub("^SAMNUT([0-9]+)", "Samnut \\1", v))
	v <- gsub("^Samnut 22(/|AND|,)23", "Samnut 22;Samnut 23", gsub("^Samnut 21,22", "Samnut 21;Samnut 22", v))
	i <- which(!grepl("^TGx|^IT|^RMP|[a-z]", v))
	v[i] <- carobiner::fix_name(tolower(v[i]), "title")
	crop <- tolower(r6$crop_1)
	# not a variety of that crop
	v[(crop == "soybean" & grepl("^IT", v)) | (crop == "groundnut" & v == "Kananado")] <- NA

	ssp <- r6$mineral_fert_amount
	# this farm has the control and three other treatments; the amount for the plot with SSP is not given
	ssp[ssp == 0 & grepl("P-fert", r6$treatment)] <- 4
	om <- tolower(r6$organic_fert_type)
	om <- ifelse(is.na(om) | grepl("uper|upper|demeth|^insect", om), "none", ifelse(grepl("poutry", om), "poultry manure", "farmyard manure"))
	d8 <- data.frame(
		hhid = r6$farm_id,
		plot_id = as.character(r6$plot_no),
		crop = crop,
		variety = v,
		inoculated = r6$inoculant_used %in% "Y",
		pesticide_used = r6$chemicals_used == "Y",
		OM_used = om != "none",
		OM_type = om,
		OM_amount = ifelse(r6$organic_fert_amount > 0, r6$organic_fert_amount, NA),
		# plots with SSP and an amount of 0 are the control plots
		fertilizer_used = ssp > 0,
		fertilizer_type = ifelse(ssp > 0, "SSP", "none"),
		fertilizer_amount = ssp
	)
	size <- data.frame(hhid = r5$farm_id, plot_area = r5$plot_size)
	# smaller sizes are for the harvested part, larger ones for the whole field
	size$plot_area[size$plot_area < 100 | size$plot_area > 200] <- NA
	d8 <- merge(d8, size, by = "hhid", all.x = TRUE)

	d6 <- data.frame(
		hhid = r7$farm_id,
		plot_id = as.character(r7$plot_no),
		row_spacing = ifelse(r7$crop_1_spacing_row_to_row > 0, r7$crop_1_spacing_row_to_row, NA),
		plant_spacing = ifelse(r7$crop_1_spacing_plant_to_plant > 0, r7$crop_1_spacing_plant_to_plant, NA),
		germination_class = r7$crop_1_germination,
		planting_method = ifelse(r7$crop_1_planted_in_rows == "Y", "line sowing", NA)
	)

	d10 <- data.frame(
		hhid = r9$farm_id,
		plot_id = as.character(r9$plot_no),
		area = r9$crop_1_area_harvested,
		weight = r9$crop_1_weight_grain,
		yield_part = ifelse(r9$crop_1_grain_unshelled == "Y", "pod", "seed")
	)

	d9 <- data.frame(
		hhid = r10$farm_id,
		soil_pH = r10$ph,
		soil_SOC = r10$oc.perc,
		# from % to mg/kg
		soil_N_total = r10$n.perc * 10000,
		soil_sand = r10$sand.perc,
		soil_silt = r10$silt.perc,
		soil_clay = r10$clay.perc,
		soil_P = r10$p_olsen.ppm,
		soil_K_exch = r10$k.cmol_per_kg,
		soil_Ca_exch = r10$ca.cmol_per_kg,
		soil_Mg_exch = r10$mg.cmol_per_kg,
		soil_Na_exch = r10$na.cmol_per_kg,
		soil_ECEC = r10$ecec.cmol_per_kg
	)
	d9$soil_P_method <- ifelse(is.na(d9$soil_P), NA, "Olsen")
	d9 <- d9[rowSums(!is.na(d9)) > 1, ]

	# livestock (long table)
	x <- tolower(r2$livestock)
	dlong <- data.frame(
		hhid = r2$farm_id,
		animal = ifelse(grepl("cattle|cow|bull|ox", x), "cattle", ifelse(grepl("goat", x), "goat", ifelse(grepl("sheep|ram", x), "sheep",
			ifelse(grepl("pig", x), "pig", ifelse(grepl("chi[ck]|poultry|fowl|bird", x), "chicken", ifelse(grepl("duck", x), "duck",
			ifelse(grepl("rab", x), "rabbit", ifelse(grepl("donkey", x), "donkey", ifelse(grepl("horse", x), "horse", NA))))))))),
		heads = r2$no
	)
	dlong <- dlong[!is.na(dlong$animal), ]
	dlong <- aggregate(heads ~ hhid + animal, dlong, sum)
	dlong$animal[dlong$animal == "goat"] <- "goat;sheep"

	d <- merge(d8, d6, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- merge(d, d10, by = c("hhid", "plot_id"), all.x = TRUE)
	d <- Reduce(\(x, y) merge(x, y, by = "hhid", all.x = TRUE), list(d, d1, d3, d4, d5, d9))

	# the same yields on all plots as farms 086, 187 and 039
	copies <- paste0("FM_NGN_", c("087", "088", "089", "100", "190", "043"))
	d <- d[!(d$hhid %in% copies), ]
	dlong <- dlong[dlong$hhid %in% d$hhid, ]

	d$treatment <- paste0(ifelse(d$fertilizer_type == "none", "", paste0("+", d$fertilizer_type)),
		ifelse(d$inoculated, "+inoculant", ""), ifelse(d$OM_used, "+manure", ""))
	d$treatment <- ifelse(d$treatment == "", "control", gsub("^[+]", "", d$treatment))
	d$treatment[is.na(d$fertilizer_type) | is.na(d$inoculated)] <- NA

	d$OM_amount <- ifelse(d$OM_used, d$OM_amount * 10000 / d$plot_area, 0)
	d$fertilizer_amount <- ifelse(d$fertilizer_type == "none", 0, d$fertilizer_amount * 10000 / d$plot_area)
	npk <- d$fertilizer_type %in% "NPK"
	# SSP has 8.74% P and 12% S. The grade of NPK is not given
	d$N_fertilizer <- ifelse(npk | is.na(d$fertilizer_type), NA, 0)
	d$P_fertilizer <- ifelse(npk, NA, d$fertilizer_amount * 0.0874)
	d$K_fertilizer <- d$N_fertilizer
	d$S_fertilizer <- ifelse(npk, NA, d$fertilizer_amount * 0.12)

	d$yield <- 10000 * d$weight / d$area
	# above 6 t/ha is impossible. If the harvested area is small, the weight is probably for the whole plot
	# and the other plots of the farm are not reliable either
	i <- which(d$yield > 6000)
	small <- unique(d$hhid[i[d$area[i] < 50]])
	d$yield[i] <- NA
	d$yield[d$hhid %in% small] <- NA
	# no harvest on any plot is taken as missing
	x <- aggregate(list(maxy = d$yield), d["hhid"], \(i) max(c(0, i), na.rm = TRUE))
	d$yield[d$hhid %in% x$hhid[x$maxy == 0]] <- NA
	d$yield_part[is.na(d$yield)] <- NA
	d$yield_isfresh <- ifelse(is.na(d$yield), NA, TRUE)
	d$fertilizer_date[which(!d$fertilizer_used)] <- NA
	d$OM_date[which(!d$OM_used)] <- NA
	d$intercrops <- "none"
	d$weight <- d$area <- NULL

	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
