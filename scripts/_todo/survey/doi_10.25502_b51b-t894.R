# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# seed_class: class of the seed that was used ("certified" or "local")
# crop_production: production of this crop by the household (kg)
# crop_amount_consumed: amount of the crop used as food by the household (kg)
# crop_amount_seed: amount of the crop kept as seed (kg)
# hh_child_15: number of children in the household that are younger than 15 years old
# trainings: subjects of the trainings about soybean that were received in the last two seasons

carob_script <- function(path) {

"Integrated Soil Fertility Managent (ISFM) end of project evaluation survey

The integrated soil fertility management (ISFM) framework provides an opportunity to select sustainable practices and customize them to local farmer conditions. Integrated soil fertility management (ISFM) can be defined as “the application of a range of technologies that support key soil processes and optimal management of organic resources, mineral fertility inputs and soil organic matter that drive productivity. The Scaling Out Integrated Soil Fertility Management Technologies in Petauke, Katete and Chipata districts of Eastern province of Zambia was an intervention by Development Aid from People to People (DAPP) and International Institute of Tropical Agriculture (IITA) with support from AGRA which commenced in December 2014. The project aimed at contributing to increased and sustained agricultural productivity, food and income security of 20,000 smallholder farmers located in Petauke, Katete and Chipata districts of Eastern Province of Zambia  through dissemination and scaling out the uptake of improved and proven ISFM practices using a value-chain approach linking ISFM with better access to markets and credit.   A secondary target group includes local micro-entrepreneurs and agro-dealers. The project is focusing on key staple food crop (maize) to be rotated with soybeans.
"

issues <- "
	The codebook only gives the first code of each question. Land unit 2 (acre) and 3 (ha), and seed class 2 (certified) are inferred.
	It is not known which of the three districts have camps 1-7, 8-14 and 15-21. The coordinates are for the three districts together.
	An empty answer and zero can not be distinguished in the data (both are 0).
	Most yields are from areas rounded to 0.5 or 1 ha or acre, and are uncertain.
"

notes <- "
	There is one row for each household, crop and season. The harvest of the crop is divided by the area of the crop.
	Households 774-793 were removed: they are copies of 754-773 (same questionnaire number, one or two different values).
	The 2016/17 harvest was asked in several questions. If two others agree with each other (hh_e8, hh_f4a), that value was used.
	In 2016/17, areas (hh_e10) that are missing or above 50 were replaced with the area and unit in hh_e1.
	In 2015/16, areas above 50 are NA.
	hh_e10 areas are in acres if hh_e1 has the same number, in acres, and the cultivated land is also in acres. 2015/16 was then also converted.
	Harvests of 3 kg or less are NA. These are mostly 1, where other answers have the real harvest.
	Yield is NA if there is no harvest, below 50 kg/ha, or above 12000 (maize) or 5000 kg/ha (soybean).
	Fertilizer rates above 1000 kg/ha are NA. Amounts of 10 kg or less are NA, because these are answers such as yes, or bags.
	N, P, K and S are given if one product was used, or if basal (D-compound) and top dressing (urea) add up to the total.
	D-compound in Zambia is 10-20-10 with 6% S (IFDC, https://hub.ifdc.org/handle/20.500.14297/2548).
	Basal or top dressing amounts of 10 or less are 50 kg bags, if that adds up to the total.
	No fertilizer is assumed if there is no amount and no fertilizer type in any of the questions.
	Fertilizer types, manure, inoculants and sales are only known for the last season (2016/17).
	The planting date is the year in which the rainy season starts. The harvest is in the next year.
	The district and camp number are in the questionnaire number, for example 0327/09/02.
	Prices below 0.3 and above 10 ZMW/kg are NA (probably prices per bag). Market distances of 500 km are NA.
	Livestock numbers are in the long table.
	The interview date is from the metadata (11 to 22 September 2017).
	NOT PROCESSED
	hh_c: off-farm income (the codes are not explained)
	hh_e2, hh_f2: areas under crop rotation; hh_e3, hh_e4: cultivated land that is owned or rented
	hh_e5-hh_e7, hh_e15: sources of seed, fertilizer and information (the codes are not explained)
	hh_e10 cultivation method (the codes are not explained)
	hh_e16, hh_e17: preferred varieties; these are not always the varieties that were grown
	hh_f1-hh_f4, hh_g: knowledge of ISFM, inoculants and lime (lime: only if it was ever used)
	hh_f3manutyp_soy: numbers without explanation
	hh_i, hh_j4, hh_j5, hh_k: decisions, preferred crops, assets and farmer groups
	hh_j1: production and sales of other crops (without area); hh_j2: food purchases
"

	uri <- "doi:10.25502/b51b-t894"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "ISFM",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 65
	)

	f <- ff[basename(ff) == "20190109aao_iita_isfm_end-project-evaluation-survey.csv"]
	# one row for each household
	r <- read.csv(f, fileEncoding = "UTF-8-BOM")

	# copies of 754-773
	r1 <- r[!(r$ID %in% 774:793), ]

	# lima, acre, ha. Other values (0, 1.5, 4, 5) are errors
	unit_ha <- c(0.25, 0.4046863, 1)
	to_ha <- function(area, unit) {
		area[area == 0] <- NA
		area * unit_ha[match(unit, 1:3)]
	}

	# there are four numbers in another format
	camp <- carobiner::replace_values(r1$Q_no,
		c("0832/0/03", "0244/0601", "0077/0201", "0802//20/03"),
		c("0832/20/03", "0244/06/01", "0077/02/01", "0802/20/03"))
	camp <- as.integer(sapply(strsplit(camp, "/"), \(x) x[2]))
	# the camps are numbered by district. The district number is wrong in ten questionnaire numbers
	district <- cut(camp, c(0, 7, 14, 21), labels = FALSE)

	subjects <- cbind(
		ifelse(r1$hh_h2agronom == 1, "agronomy", NA),
		ifelse(r1$hh_h2accinput == 1, "access to inputs", NA),
		ifelse(r1$hh_h2market == 1, "marketing", NA),
		ifelse(r1$hh_h2nutr == 1, "nutrition", NA),
		ifelse(r1$hh_h2other == 1, "other", NA)
	)
	subjects <- apply(subjects, 1, \(x) paste(na.omit(x), collapse = ";"))

	d1 <- data.frame(
		hhid = as.character(r1$ID),
		country = "Zambia",
		adm1 = "Eastern",
		location = paste0("district ", district, ", camp ", camp),
		# GADM 4.1 centroid of the three project districts (Petauke, Katete, Chipata)
		longitude = 31.6844,
		latitude = -14.0284,
		geo_from_source = FALSE,
		geo_uncertainty = 80000,
		geo_source = "GADM 4.1 Petauke+Katete+Chipata centroid",
		interview_date = "2017-09",
		survey_year = 2017L,
		sex = c("male", "female")[match(r1$hh18_gender, 1:2)],
		age = ifelse(r1$hh19_age >= 12, r1$hh19_age, NA),
		education_years = r1$hh21_educyrs,
		# one household has 90 members, of whom 9 are children
		hh_size = ifelse(r1$hh22_hhsize > 0 & r1$hh22_hhsize < 50, r1$hh22_hhsize, NA),
		hh_child_5 = r1$hh24a_u5male + r1$hh24b_u5female,
		hh_child_15 = r1$hh23a_male + r1$hh23b_female + r1$hh24a_u5male + r1$hh24b_u5female,
		farmland = to_ha(r1$hh_d01a_totfarm, r1$hh_d02a),
		cropland_used = to_ha(r1$hh_d01bcult, r1$hh_d02b),
		farmland_rentedin = to_ha(r1$hh3a_rentin, r1$hh3b_rentin),
		farmland_rentedout = to_ha(r1$hh4a_rentout, r1$hh4b_rentout),
		crop_rotation = ifelse(r1$hh_f2a1_mzsoy_rot == 1 | r1$hh_f2b1_soymz_rot == 1, "maize;soybean", NA),
		cooperative_member = c(TRUE, FALSE)[match(r1$hh_k1fgrp, 1:2)],
		trainings = ifelse(r1$hh_h1 == 2, "none", ifelse(subjects == "", NA, subjects))
	)

	# Maize and soybean have the same questions, with names that end with mz and soy.
	# This function returns the two seasons for one crop
	get_crop <- function(s, crop) {
		v <- function(name) r1[[gsub("CROP", s, name)]]

		# areas (ha)
		area1 <- if (s == "mz") r1$hh_e1mzearea else r1$hh_e1soyarea
		unit1 <- v("hh_e1CROPunit")
		acres <- area1 > 0 & v("hh_e10CROParea_17") == area1 & unit1 == 2 & r1$hh_d02b == 2
		conv <- ifelse(acres, unit_ha[2], 1)
		area16 <- v("hh_e10CROParea_16")
		area16 <- ifelse(area16 > 0 & area16 <= 50, area16 * conv, NA)
		area17 <- v("hh_e10CROParea_17")
		area17 <- ifelse(area17 > 0 & area17 <= 50, area17 * conv, to_ha(area1, unit1))

		# harvest (kg)
		h16 <- v("hh_e10CROPyield_16")
		h17 <- v("hh_e10CROPyield_17")
		h8 <- v("hh_e8CROPharv")
		i <- h8 > 0 & (h17 == 0 | v("hh_e10CROParea_17") > 50 | h8 == v("hh_f4a_harv_CROP"))
		h17[i] <- h8[i]

		# fertilizer (kg)
		basal <- v("hh_e13bdfert_CROP")
		top <- v("hh_e13tdfert_CROP")
		f16 <- v("hh_e10CROPfert_16")
		f17 <- v("hh_e10CROPfert_17")
		# type: 2 is no and 0 is no answer. In a few cases the amount was entered instead of 1 (yes)
		types <- sapply(c("can", "dcomp", "urea", "soymix", "other", "dntknow"), \(k) !(v(paste0("hh_e14", k, "_CROP")) %in% c(0, 2)))
		type <- cbind(
			ifelse(types[, "can"], "CAN", NA),
			ifelse(types[, "dcomp"], "D-compound", NA),
			ifelse(types[, "urea"], "urea", NA),
			ifelse(types[, "soymix"] | types[, "other"] | types[, "dntknow"], "unknown", NA)
		)
		type <- apply(type, 1, \(x) paste(na.omit(x), collapse = ";"))
		unfertilized <- type == "" & basal == 0 & top == 0 & f17 == 0 & v("hh_f3fertq_CROP") == 0
		type[type == ""] <- "unknown"
		type[unfertilized] <- "none"
		f17 <- ifelse(f17 > 10, f17, ifelse(basal > 10 | top > 10, ifelse((basal == 0 | basal > 10) & (top == 0 | top > 10), basal + top, NA), NA))
		f16[f16 <= 10] <- NA
		f17[unfertilized] <- 0
		f16[unfertilized & v("hh_e10CROPfert_16") == 0] <- 0

		# 50 kg bags
		basal[basal <= 10] <- basal[basal <= 10] * 50
		top[top <= 10] <- top[top <= 10] * 50
		# amounts of D-compound and urea. NA if these are not known
		split <- type == "D-compound;urea" & basal + top == f17
		dcomp <- ifelse(type == "D-compound", f17, ifelse(type %in% c("urea", "none"), 0, ifelse(split, basal, NA)))
		urea <- ifelse(type == "urea", f17, ifelse(type %in% c("D-compound", "none"), 0, ifelse(split, top, NA)))
		zero16 <- ifelse(f16 == 0, 0, NA)

		manure <- if (s == "mz") tolower(trimws(r1$hh_f3manutyp_mz)) else NA

		season16 <- data.frame(
			hhid = as.character(r1$ID),
			crop = crop,
			planting_date = "2015",
			field_size = area16,
			crop_production = ifelse(h16 > 3, h16, NA),
			seed_class = c("local", "certified")[match(v("hh_e10CROPseed_16"), 1:2)],
			fertilizer_used = f16 > 0,
			fertilizer_type = ifelse(f16 == 0, "none", NA),
			fertilizer_amount = f16 / area16,
			N_fertilizer = zero16,
			P_fertilizer = zero16,
			K_fertilizer = zero16,
			S_fertilizer = zero16
		)
		season17 <- data.frame(
			hhid = as.character(r1$ID),
			crop = crop,
			planting_date = "2016",
			field_size = area17,
			crop_production = ifelse(h17 > 3, h17, NA),
			seed_class = c("local", "certified")[match(v("hh_e10CROPseed_17"), 1:2)],
			fertilizer_used = !unfertilized,
			fertilizer_type = type,
			fertilizer_amount = f17 / area17,
			N_fertilizer = (0.10 * dcomp + 0.46 * urea) / area17,
			P_fertilizer = 0.20 / 2.29 * dcomp / area17,
			K_fertilizer = 0.10 / 1.2051 * dcomp / area17,
			S_fertilizer = 0.06 * dcomp / area17,
			manure = manure,
			inoculated = if (s == "soy") c(TRUE, FALSE)[match(r1$hh_g3, 1:2)] else NA,
			crop_amount_sold = v("hh_j1b_sold_CROP"),
			crop_amount_consumed = v("hh_f4d_home_CROP"),
			crop_amount_seed = v("hh_f4c_seed_CROP"),
			crop_price = ifelse(v("hh_j1b_sold_CROP") > 0, v("hh_j1c_rev_CROP") / v("hh_j1b_sold_CROP"), NA),
			market_distance = v("hh_j1f_mrktdist_CROP")
		)
		# the crop was grown if there is an area or a harvest
		x <- carobiner::bindr(season16, season17)
		x[!is.na(x$field_size) | !is.na(x$crop_production), ]
	}

	d2 <- rbind(get_crop("mz", "maize"), get_crop("soy", "soybean"))

	# unfertilized crops without an area
	i <- which(d2$fertilizer_type == "none")
	d2[i, c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer")] <- 0
	i <- which(d2$fertilizer_amount > 1000)
	d2[i, c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer")] <- NA

	d2$yield <- d2$crop_production / d2$field_size
	d2$yield[which(d2$yield < 50 | d2$yield > ifelse(d2$crop == "maize", 12000, 5000))] <- NA
	d2$yield_part <- ifelse(d2$crop == "maize", "grain", "seed")
	# the moisture content is not reported
	d2$yield_isfresh <- TRUE

	# more was sold, consumed or kept as seed than harvested
	for (v in c("crop_amount_sold", "crop_amount_consumed", "crop_amount_seed")) {
		d2[[v]][which(d2[[v]] > d2$crop_production)] <- NA
	}
	d2$crop_price[which(d2$crop_price < 0.3 | d2$crop_price > 10)] <- NA
	d2$currency <- ifelse(is.na(d2$crop_price), NA, "ZMW")
	d2$market_distance[which(d2$market_distance == 0 | d2$market_distance == 500)] <- NA

	# manure (maize, 2016/17). Fertilizer names and numbers are not used
	m <- d2$manure
	om <- cbind(
		ifelse(grepl("cow ?d|cow g|cow/|cattle|kraal|kroal", m), "cattle dung", NA),
		ifelse(grepl("chicken|pou", m), "poultry manure", NA),
		ifelse(grepl("goat|pig|animal|^manure", m), "animal dung", NA),
		ifelse(grepl("compos", m), "compost", NA),
		ifelse(grepl("none", m), "none", NA)
	)
	d2$OM_type <- apply(om, 1, \(x) paste(na.omit(x), collapse = ";"))
	d2$OM_type[d2$OM_type == ""] <- NA
	d2$OM_used <- d2$OM_type != "none"
	d2$manure <- NULL

	d <- merge(d1, d2, by = "hhid")
	# the household is the unit of the survey
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	# livestock
	d3 <- data.frame(
		cattle = r1$hh_j3_1b_num_ox + r1$hh_j3_2b_num_bull + r1$hh_j3_3b_num_dairy + r1$hh_j3_4b_num_othcow + r1$hh_j3_5b_num_calv,
		donkey = r1$hh_j3_6b_num_donk,
		goat = r1$hh_j3_7b_num_goat,
		pig = r1$hh_j3_8b_num_pig,
		rabbit = r1$hh_j3_9b_num_rab,
		chicken = r1$hh_j3_10b_num_chick,
		"guinea fowl" = r1$hh_j3_11b_num_gfwl,
		pigeon = r1$hh_j3_12b_num_dov,
		check.names = FALSE
	)
	dlong <- data.frame(
		hhid = rep(as.character(r1$ID), ncol(d3)),
		animal = rep(names(d3), each = nrow(d3)),
		heads = unlist(d3, use.names = FALSE)
	)
	dlong <- dlong[dlong$heads > 0 & dlong$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long = dlong, issues = issues, notes = notes)
}
