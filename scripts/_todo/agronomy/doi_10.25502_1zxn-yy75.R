# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# soil_P_method: method used to determine soil_P (Olsen, Mehlich)
# soil_quality_relative: soil fertility of the N2Africa plot, relative to the own plot
# soil_erosion: are there signs of soil erosion?
# soil_conservation: soil conservation structures present
# offfarm_worker: does a household member work on land of other people?
# farmer_role: role of the farmer in the N2Africa project (lead or satellite farmer)
# inputs_received: agricultural inputs acquired by the farmer
# previous_fertilizer_type: fertilizers used on the plot in the previous season
# previous_OM_type: organic fertilizers used on the plot in the previous season

carob_script <- function(path) {

"
N2Africa farm monitoring - Nigeria, 2012

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.

The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	The data owners marked 212 plots as irregular (irreg_yield_data): unclear weights, shelling, treatments or plot sizes.
	They advise to not use the yields of Zango Kataf because of irregularities.
	The amount of organic fertilizer is up to 100 t/ha on some plots; it may be for a larger area than the plot.
"

notes <- "
	Farms have two to six plots with varieties of soybean, cowpea or groundnut, SSP and inoculant.
	There is no column with the crop; it was derived from the variety, or from the other plots for local varieties.
	Organic fertilizer in tons is not for the plot; the amount is missing.
	The treatment is from the inputs; the labels in the table of the inputs were switched on some farms.
	Blank inputs are taken as not used, except inoculant for soybean if it is blank on the entire farm.
	Plots 3 and 4 of farm 172 were given as plots 1 and 2 of farm 173.
	Phosphorus, or 4 kg of a fertilizer that is not named, is SSP. Rates of N, P and K are missing for NPK (grade not given).
	Yields above 6 t/ha are impossible. If from less than 50 m2, all yields of the farm are missing (Dawakin Kudu, 3 m2).
	A harvested area of 0 was changed to the plot size.
	Twelve farms with the same yields as another farm were removed; the data owners noted most of these.
	Harvests of plots without a variety or inputs were removed.
	Coordinates have one decimal; errors of one degree (Soba) and two degrees (Zango Kataf) were corrected.
	Farms without coordinates have the median of the district; all farms in Doguwa have an estimate for the district.
	The altitude is in feet and was changed to m.
	Harvest dates within 50 days after planting, and weeding on or before the day of planting were removed.
	Harvests in 2011 were changed to 2012, the year of planting.
	Beans as the previous crop is taken as cowpea.
	Livestock is in the long table.
	NOT PROCESSED
	a_general.csv: names of the head of the household, legumes grown on other fields
	a_technician.csv: names of the technicians
	b_info_site_2.csv: inoculant used in the last season, crops and inputs two seasons ago
	c_use_of_package_2.csv: name of the insecticide, handling of the inoculant
	e_harvest.csv: weights in local measures (mudu); the weight in kg was used
	f_farmer_assessment.csv: scores 1, 2 and 3; the plot numbers are different from those in the other tables
	g_treatments (4 files): opinions of the farmers
"

	uri <- "doi:10.25502/1zxn-yy75"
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

	x <- trimws(gsub(" +", " ", gsub("LGA|ROAD", "", toupper(r1$action_site))))
	x <- carobiner::replace_values(x, c("KOGURA", "IBETO", "M AGAMA", "MAGANA", "MAGMA"), c("MAGAMA", "MAGAMA", "MAGAMA", "MAGAMA", "MAGAMA"), must_have = FALSE)
	x <- carobiner::fix_name(x, "title")
	edu <- tolower(r1$highest_education_household)
	edu <- ifelse(grepl("primary", edu), "primary school", ifelse(grepl("second|ssce|wasc|waec|gce|gec", edu), "secondary school",
		ifelse(grepl("islam|islaic|[qk]uran|quaran|arabic", edu), "islamic school", ifelse(grepl("adult", edu), "adult education",
		ifelse(is.na(edu) | grepl("^certificate|^nec$|^staff|^chew", edu), NA, "tertiary")))))
	d1 <- data.frame(
		hhid = r1$farm_id,
		season = "wet",
		country = "Nigeria",
		adm1 = ifelse(x %in% c("Giwa", "Kachia", "Kajuru", "Lere", "Soba", "Zango Kataf"), "Kaduna",
			ifelse(x %in% c("Kontagora", "Magama", "Mashegu", "Paikoro", "Shiroro"), "Niger", "Kano")),
		adm2 = x,
		location = carobiner::fix_name(trimws(r1$vilage), "title"),
		latitude = ifelse(r1$gps_latitude == 0, NA, r1$gps_latitude),
		longitude = ifelse(r1$gps_longitude == 0, NA, r1$gps_longitude),
		# from feet; lower and higher values are impossible
		elevation = ifelse(r1$gps_altitude < 300 | r1$gps_altitude > 5000, NA, round(r1$gps_altitude * 0.3048)),
		sex = r1$gender_of_farmer,
		age = ifelse(r1$age > 0, r1$age, NA),
		farmer_role = ifelse(grepl("^sat", tolower(r1$role_farmer)), "satellite farmer", "lead farmer"),
		is_head = r1$interviewee_head_household == "Y",
		education = edu,
		# 400 is an error
		farmland = ifelse(r1$farm_size_ha > 0 & r1$farm_size_ha < 400, r1$farm_size_ha, NA),
		hired_labour = r1$hired_labour == "Y",
		offfarm_worker = r1$family_working_other_people_land == "Y"
	)
	# errors of one or two degrees
	i <- which(d1$adm2 == "Soba" & d1$latitude > 11.9)
	d1$latitude[i] <- d1$latitude[i] - 1
	i <- which(d1$adm2 == "Zango Kataf" & d1$latitude > 11)
	d1$latitude[i] <- d1$latitude[i] - 2
	d1$geo_from_source <- !is.na(d1$latitude)
	d1$geo_uncertainty <- ifelse(d1$geo_from_source, 8000, 25000)
	x <- aggregate(d1[c("latitude", "longitude")], d1["adm2"], \(i) median(i, na.rm = TRUE))
	i <- which(is.na(d1$latitude))
	k <- match(d1$adm2[i], x$adm2)
	d1$latitude[i] <- x$latitude[k]
	d1$longitude[i] <- x$longitude[k]
	d1$geo_source <- NA
	d1$geo_source[i] <- "median of the farms in the same district"
	i <- d1$adm2 == "Doguwa"
	d1$latitude[i] <- 10.75
	d1$longitude[i] <- 8.60
	d1$geo_source[i] <- "LLM memory"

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
	# planted in 2012
	d4$harvest_date <- gsub("^2011", "2012", d4$harvest_date)
	# in February, five months before the fertilizer; and on 12 September, a month after the first weeding
	d4$planting_date[d4$hhid == "FM_NG025_DOG_032013"] <- NA
	d4$planting_date[d4$hhid == "FM_NG012_GAY_032013"] <- NA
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
	y <- sapply(x, \(i) grepl(i, gsub("bambara (ground|bean)[a-z]*", "bambara", tolower(r7$main_crop_last_season))))
	prevcrop <- apply(y, 1, \(i) paste(names(x)[i], collapse = ";"))
	prevcrop[prevcrop == ""] <- NA
	x <- tolower(r7$type_synth_fert_last_season)
	fert <- cbind(ifelse(grepl("n[pk]+", x), "NPK", NA), ifelse(grepl("ssp", x), "SSP", NA), ifelse(grepl("urea", x), "urea", NA))
	fert <- apply(fert, 1, \(i) paste(i[!is.na(i)], collapse = ";"))
	om <- tolower(r7$type_organic_fert_last_season)
	om <- cbind(ifelse(grepl("fym|farm|cow|dung|animal|^manure", om), "farmyard manure", NA),
		ifelse(grepl("po[u]*l*try|poutry|chicken", om), "poultry manure", NA),
		ifelse(grepl("compo*a*st", om), "compost", NA))
	om <- apply(om, 1, \(i) paste(i[!is.na(i)], collapse = ";"))
	d5 <- data.frame(
		hhid = r7$farm_id,
		previous_crop = prevcrop,
		previous_fertilizer_type = ifelse(fert == "", NA, fert),
		previous_OM_type = ifelse(om == "", NA, om)
	)

	# inputs acquired
	x <- c("maize seed" = "maize|qpm", "cowpea seed" = "cowpea|^beans*$", "groundnut seed" = "g/nut|groundnut|grondnut",
		"soybean seed" = "soy", "rice seed" = "rice|faro", "sorghum seed" = "sorghum|g/corn|guine*a corn",
		"millet seed" = "millet", "cassava cuttings" = "cassava", "yam seed" = "yam", "sesame seed" = "sesame", "NPK" = "npk",
		"urea" = "urea", "SSP" = "ssp", "farmyard manure" = "fym|manure|dung|^organic",
		"herbicide" = "hebicide|herbicide|gramazon|gramozon|gl*yphosate|paraquat|faraquat|al*trazin|round up|2-4-d|pendilin|glyc[ey]l",
		"fungicide" = "fungi cide|fungicide|mancozeb",
		"insecticide" = "insecticide|cyper|dd *force|butter force|upper cot|insectide")
	y <- sapply(x, \(i) grepl(i, tolower(r4$input)))
	y <- data.frame(hhid = r4$farm_id, inputs_received = apply(y, 1, \(i) paste(names(x)[i], collapse = ";")))
	y <- y[y$inputs_received != "", ]
	d7 <- aggregate(inputs_received ~ hhid, y, \(i) paste(sort(unique(unlist(strsplit(i, ";")))), collapse = ";"))

	# one empty row
	r8 <- r8[!is.na(r8$farm_id), ]
	# plots 3 and 4 of FM_NG172 (TGx 1448-2E, as in the harvest table) are given for FM_NG173
	i <- r8$farm_id == "FM_NG173_KAJ_032013" & r8$variety %in% "TGX 1448-2E"
	r8$farm_id[i] <- "FM_NG172_KAJ_032013"
	r8$plot_no[i] <- r8$plot_no[i] + 2

	v <- toupper(gsub(" ", "", r8$variety))
	v <- gsub("^T[XG][CGX]*", "TGx ", v)
	v <- gsub("1488-2E|144-2E|1448-20$", "1448-2E", gsub("1952-3F|1951-35$", "1951-3F", gsub("1987-622$", "1987-62F", gsub("1906-6F", "1904-6F", v))))
	# a series after TGx 1835
	v[grepl("^TGx 183[5-8]$", v)] <- "TGx 1835-10E"
	it <- c("277" = "IT90K-277-2", "499" = "IT97K-499-35", "452" = "IT93K-452-1", "421-1" = "IT93K-452-1", "573-1" = "IT99K-573-1-1",
		"577-1" = "IT99K-573-1-1", "573-2" = "IT99K-573-2-1", "391" = "IT89KD-391", "288" = "IT89KD-288", "205-8" = "IT98K-205-8", "277.*205" = "IT90K-277-2;IT98K-205-8")
	for (i in names(it)) v[grepl(i, r8$variety) & !grepl("TG", v)] <- it[[i]]
	v[grepl("^KANAN|KANAN*ADO|^KANANDO", v)] <- "Kananado"
	v[grepl("YARDAKAR", v)] <- "Yardakar"
	v[grepl("KYA[MN]B", v)] <- "Kyambas"
	v[grepl("EX-RANO", v)] <- "Ex-Rano"
	v[grepl("^LOCAL|^LCOAL|FARMER", v)] <- "local"
	v <- gsub("^RMP", "RMP ", gsub("^SAMNUT([0-9]+)", "Samnut \\1", v))
	v <- gsub("^Samnut 22(/|AND|,)23", "Samnut 22;Samnut 23", gsub("^Samnut 21,22", "Samnut 21;Samnut 22", v))
	i <- which(!grepl("^TGx|^IT|^RMP|[a-z]", v))
	v[i] <- carobiner::fix_name(tolower(v[i]), "title")
	crop <- ifelse(grepl("^TGx", v), "soybean", ifelse(grepl("^IT|^Kanan", v), "cowpea",
		ifelse(grepl("^Samnut|SAMNUT|^RMP|Yardakar|Kyambas|^Ex-|^Kwankwaso|^Maiantafa", v, ignore.case = TRUE), "groundnut", NA)))
	v[grepl("^SAMNUT$", v, ignore.case = TRUE)] <- "Samnut"

	kg <- as.numeric(gsub("kg", "", tolower(r8$min_fertiliser_amount_kg)))
	ft <- toupper(r8$min_fertilizer_type)
	# "Phosphorus" and a blank type have the same amount (4 kg) as SSP on other farms
	ft <- ifelse(ft %in% "NPK", "NPK", ifelse(ft %in% c("SSP", "PHOSPHORUS") | (is.na(ft) & !is.na(kg)), "SSP", "none"))
	om <- tolower(r8$org_fertilizer_type)
	om <- ifelse(is.na(om) | om == "ssp", "none", ifelse(grepl("poultry", om), "poultry manure", "farmyard manure"))
	omkg <- tolower(r8$org_fertilizer_amount_kg)
	# tons are not for the plot
	omkg <- ifelse(om == "none", 0, ifelse(grepl("ton", omkg), NA, as.numeric(gsub("[^0-9.]", "", omkg))))
	i <- which(r8$min_fertilizer_type == "Cow dung")
	om[i] <- "farmyard manure"
	omkg[i] <- kg[i]
	# from the length and width
	size <- gsub("[ m]", "", tolower(r8$plot_size))
	size <- as.numeric(gsub("[x*].*", "", size)) * as.numeric(gsub(".*[x*]", "", size))
	d8 <- data.frame(
		hhid = r8$farm_id,
		plot_id = as.character(r8$plot_no),
		plot_area = ifelse(size == 1200, NA, size),
		crop = crop,
		variety = v,
		inoculated = r8$inoculant_used %in% "Y",
		pesticide_used = r8$chemicals_used == "Y",
		OM_used = om != "none",
		OM_type = om,
		OM_amount = omkg,
		fertilizer_used = ft != "none",
		fertilizer_type = ft,
		fertilizer_amount = kg
	)
	# for local varieties, the crop of the other plots of the farm if that is only one crop
	x <- unique(d8[!is.na(d8$crop), c("hhid", "crop")])
	x <- x[!(x$hhid %in% x$hhid[duplicated(x$hhid)]), ]
	i <- which(is.na(d8$crop))
	d8$crop[i] <- x$crop[match(d8$hhid[i], x$hhid)]
	# not known for soybean if it is blank for all plots of the farm
	x <- r8$farm_id[!is.na(r8$inoculant_used)]
	d8$inoculated[d8$crop %in% "soybean" & !(d8$hhid %in% x)] <- NA

	d6 <- data.frame(
		hhid = r9$farm_id,
		plot_id = as.character(r9$plot_no),
		row_spacing = ifelse(r9$crop_1_spacing_row_to_row > 0, r9$crop_1_spacing_row_to_row, NA),
		plant_spacing = ifelse(r9$crop_1_spacing_plant_to_plant > 0, r9$crop_1_spacing_plant_to_plant, NA),
		germination_class = r9$crop_1_germination,
		planting_method = ifelse(r9$crop_1_planted_in_rows == "Y", "line sowing", NA)
	)

	d10 <- data.frame(
		hhid = r11$farm_id,
		plot_id = as.character(r11$plot_no),
		area = r11$area_harvested_m2,
		weight = r11$weight_kg,
		yield_part = ifelse(r11$crop_1_grain_unshelled == "Y", "pod", "seed")
	)

	d9 <- data.frame(
		hhid = r12$farm_id,
		soil_pH = r12$ph,
		soil_SOC = r12$oc.perc,
		# from % to mg/kg
		soil_N_total = r12$n.perc * 10000,
		soil_sand = r12$sand.perc,
		soil_silt = r12$silt.perc,
		soil_clay = r12$clay.perc,
		soil_P = r12$p_mehlich.ppm,
		soil_K_exch = r12$k.cmol_per_kg,
		soil_Ca_exch = r12$ca.cmol_per_kg,
		soil_Mg_exch = r12$mg.cmol_per_kg,
		soil_Na_exch = r12$na.cmol_per_kg,
		soil_Zn = r12$zn.ppm,
		soil_Cu = r12$cu.ppm,
		soil_Mn = r12$mn.ppm,
		soil_Fe = r12$fe.ppm,
		soil_ex_acidity = r12$exch_acidity.cmol_per_kg,
		soil_ECEC = r12$ecec.cmol_per_kg
	)
	d9$soil_P_method <- ifelse(is.na(d9$soil_P), NA, "Mehlich")
	d9 <- d9[rowSums(!is.na(d9)) > 1, ]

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
	d <- Reduce(\(x, y) merge(x, y, by = "hhid", all.x = TRUE), list(d, d1, d2, d3, d4, d5, d7, d9))
	i <- which(d$area == 0)
	d$area[i] <- d$plot_area[i]

	# same yields as on farms 039 and 045 (Soba), 067 (Giwa), 034 (Dawakin Kudu),
	# 113, 114 and 115 (Zango Kataf) and 207 (Kontagora)
	copies <- paste0("FM_NG", c("042_SOB", "047_SOB", "050_SOB", "068_GIW", "035_DAW",
		"117_ZON", "119_ZON", "121_ZON", "116_ZON", "118_ZON", "126_ZON", "206_KON"), "_032013")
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
