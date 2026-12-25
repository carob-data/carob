# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# extension_access: did the household receive advice about sweetpotato from an extension agent?
# farmer_group: is the household a member of a farmer group?
# survey_group: project partner(s) that the household works with ("none" if there is none)


carob_script <- function(path) {

"
Replication Data for: Rwanda Super Foods Project Baseline Survey
"

issues <- "
	Sweetpotato yield is estimated from the usual harvest per day, week or month and the number of harvest months; no total was asked.
	These sweetpotato yields are uncertain: they agree poorly with the amounts sold (rank correlation 0.37; 5% of the sellers sold more than they harvested).
	OM_amount uses weights of local units (questionnaire); half of the applications are above 7.5 t/ha.
	crop_price of bananas and other products may refer to different product forms.
"

notes <- "
	One record per household x plot x crop; harvests of late 2010 to 2011. Seasons were not recorded.
	Areas in 'Acres' are ares (0.01 ha): so in the questionnaire, and with acres yields would be 40 times too low.
	The hectares computed by the depositor for plots (0.405 ha) and owned land (sum of unit codes) are wrong and not used.
	Local units: sp_conv.dta for sweetpotato; units without a sourced weight for that crop have no yield.
	Per-hectare values are NA for areas below 0.005 ha (50 m2); these are many times higher than on other plots.
	Yields that are not possible are NA (see the limits in the script). A harvest of zero is NA.
	Harvests in December are from 2010; November harvests (2010 or 2011) have no date.
	crop_amount_sold and crop_price are for the household and crop, and repeated for each plot with that crop.
	TLU is computed from cattle, sheep, goats and pigs, as in the endline survey (doi:10.21223/P3/IPJKPG).
	hhid 1 to 596 is mostly the same household in the endline survey; see the notes there.
	Sweetpotato in the module for other crops (5 records), and codes that are not crops (5), were left out.
	Coordinates are for the district; there is no GPS position in the data.
	NOT PROCESSED: vines received and given, vine costs, manure and seed costs, wages, tasks by gender, shocks, assets.
	NOT PROCESSED: diets, nutrition knowledge, attitudes, food security, variety preferences.
"

	uri <- "doi:10.21223/P3/72YL8Q"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIP",
		publication = NA,
		project = "Rwanda Super Foods",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 65
	)

	f1 <- ff[basename(ff) == "RW_sf_b_coverpage.dta"]
	f2 <- ff[basename(ff) == "RW_sf_b_pg2_adult_demog.dta"]
	f3 <- ff[basename(ff) == "RW_sf_b_pg4_agric_land.dta"]
	f4 <- ff[basename(ff) == "RW_sf_b_pg5_crop_production.dta"]
	f5 <- ff[basename(ff) == "RW_sf_b_pg5_information.dta"]
	f6 <- ff[basename(ff) == "RW_sf_b_pg6_sp_production_02.dta"]
	f7 <- ff[basename(ff) == "RW_sf_b_pg7_other_crop_production.dta"]
	f8 <- ff[basename(ff) == "RW_sf_b_pg8_crop_sales.dta"]
	f9 <- ff[basename(ff) == "RW_sf_b_pg9_credit.dta"]
	f10 <- ff[basename(ff) == "RW_sf_b_pg9_labor.dta"]
	f11 <- ff[basename(ff) == "RW_sf_b_pg21_assets.dta"]
	f12 <- ff[basename(ff) == "sp_conv.dta"]

	# numeric codes are used, as in the questionnaire
	r1 <- haven::zap_labels(haven::read_dta(f1))
	r2 <- haven::zap_labels(haven::read_dta(f2))
	r3 <- haven::zap_labels(haven::read_dta(f3))
	r4 <- haven::zap_labels(haven::read_dta(f4))
	r5 <- haven::zap_labels(haven::read_dta(f5))
	r6 <- haven::zap_labels(haven::read_dta(f6))
	r7 <- haven::zap_labels(haven::read_dta(f7))
	r8 <- haven::zap_labels(haven::read_dta(f8))
	r9 <- haven::zap_labels(haven::read_dta(f9))
	r10 <- haven::zap_labels(haven::read_dta(f10))
	r11 <- haven::zap_labels(haven::read_dta(f11))
	r12 <- haven::zap_labels(haven::read_dta(f12))

### codes
	crops <- c("1"="maize", "2"="rice", "3"="sorghum", "4"="cassava", "5"="sweetpotato", "6"="common bean",
		"7"="groundnut", "8"="banana", "10"="potato", "11"="tobacco", "12"="chili pepper", "13"="chili pepper",
		"14"="pineapple", "17"="sugarcane", "22"="vegetable", "25"="amaranth", "27"="taro", "28"="tomato",
		"30"="finger millet", "40"="carrot", "42"="african eggplant", "43"="cucumber", "47"="mung bean",
		"48"="pigeon pea", "50"="pea", "51"="cabbage", "53"="pumpkin", "58"="tea", "62"="soybean",
		# millet in Rwanda is finger millet
		"70"="pear", "71"="finger millet", "86"="passion fruit", "92"="yam", "124"="strawberry", "127"="taro",
		"128"="wheat", "130"="coffee", "131"="green bean")
	tenure <- c("1"="owned", "2"="rented in", "3"="borrowed")
	control <- c("0"="female", "1"="male", "2"="both")
	# m2, are, ha. Code 2 is labelled "Acres", but it is "are" in the questionnaire
	ha <- c("1"=0.0001, "2"=0.01, "3"=1)
	# kg per unit of manure; local units from the sheet "Measurements" of the questionnaire
	kg_manure <- c("1"=1, "3"=100, "4"=90, "5"=70, "6"=60, "7"=50, "8"=25, "9"=10, "15"=1000,
		"20"=20, "21"=45, "22"=100, "23"=3500, "24"=7000, "25"=7000)
	# kg per unit of maize, bean and potato; bags have their nominal weight
	kg_bag <- c("1"=1, "3"=100, "4"=90, "5"=70, "6"=60, "7"=50, "8"=25, "9"=10, "15"=1000, "30"=0.001)
	# kg per unit of other crops
	kg_crop <- kg_bag[c("1", "15", "30")]
	# kg per unit of sweetpotato
	kg_sp <- stats::setNames(r12$conver, r12$unit)

### household
	d1 <- data.frame(
		hhid = as.character(r1$hhid),
		adm1 = c("Amajyaruguru", "Amajyepfo")[r1$prov + 1],
		adm2 = r1$A01A,
		adm3 = r1$A02A,
		adm4 = r1$A03A,
		location = r1$A04A,
		interview_date = sprintf("2011-%02d-%02d", as.integer(r1$A16B), as.integer(r1$A16A)),
		# 1 is a man, 2 to 4 a woman, -9 is missing
		sex = c("male", "female", "female", "female")[replace(r1$A07, r1$A07 < 0, NA)],
		hh_size = r1$A08B1,
		farmer_group = r1$A08B3 == 1,
		survey_group = trimws(paste0(ifelse(r1$A08A1 == 1, "Urwibutso;", ""), ifelse(r1$A08A2 == 1, "YWCA;", ""), ifelse(r1$A08A3 == 1, "Imbaraga;", ""))),
		# farms are between 1300 and 3000 m; zero and negative values are missing
		elevation = ifelse(r1$A15G > 1000 & r1$A15G < 3000, r1$A15G, NA)
	)
	d1$survey_group <- ifelse(d1$survey_group == "", "none", gsub(";$", "", d1$survey_group))

	head <- r2[r2$d3 == 1, ]
	d2 <- data.frame(
		hhid = as.character(head$hhid),
		age = ifelse(head$d4 > 1900, 2011 - head$d4, NA),
		# 0 to 8 is preschool to standard 8 and 9 to 12 is form 1 to 4; above that there are only levels
		education_years = ifelse(head$d7 %in% 0:12, head$d7, NA)
	)

	# the questionnaire has a column for m2, are and ha. The data have the amount in the first and marks in the other two
	d3 <- data.frame(
		hhid = as.character(r3$hhid),
		farmland_owned = as.numeric(r3$l01a) * ifelse(r3$l01c > 0, 1, ifelse(r3$l01b > 0, 0.01, 0.0001)),
		cropland_used = as.numeric(r3$l02d) * ifelse(r3$l02f > 0, 1, ifelse(r3$l02e > 0, 0.01, 0.0001)),
		n_fields = as.integer(r3$l03)
	)
	# more than 20 ha is a wrong unit
	d3$farmland_owned[d3$farmland_owned <= 0 | d3$farmland_owned > 20] <- NA
	d3$cropland_used[d3$cropland_used <= 0 | d3$cropland_used > 20] <- NA

	d5 <- data.frame(
		hhid = as.character(r5$hhid),
		extension_access = r5$I4C1 == 1 | r5$I4C2 == 1
	)
	d9 <- data.frame(
		hhid = as.character(r9$hhid),
		# ever received credit; households that never applied did not
		credit_access = r9$C0B == 1
	)
	d10 <- data.frame(
		hhid = as.character(r10$hhid),
		hired_labour = ifelse(r10$L1 < 0, NA, r10$L1 > 0),
		# hired for sweetpotato
		hired_sp = ifelse(r10$L6 < 0, NA, r10$L6 == 1)
	)
	# cattle, sheep, goats, pigs
	tlu <- c("34"=0.7, "35"=0.1, "36"=0.1, "38"=0.2)
	d11 <- data.frame(
		hhid = as.character(r11$hhid),
		TLU = r11$M02 * tlu[as.character(r11$M01)]
	)
	d11 <- aggregate(TLU ~ hhid, d11, sum)

	dhh <- merge(d1, d2, by="hhid", all.x=TRUE)
	dhh <- merge(dhh, d3, by="hhid", all.x=TRUE)
	dhh <- merge(dhh, d5, by="hhid", all.x=TRUE)
	dhh <- merge(dhh, d9, by="hhid", all.x=TRUE)
	dhh <- merge(dhh, d10, by="hhid", all.x=TRUE)
	dhh <- merge(dhh, d11, by="hhid", all.x=TRUE)

### sweetpotato plots
	months <- r6[, c("J1_9", paste0("J17_", c(10:12, 1:8)))]
	n_major <- rowSums(months == 2)
	n_minor <- rowSums(months == 1)
	# harvests per month from harvests per day, week or month
	per_month <- c("1"=365/12, "2"=52/12, "3"=1)
	major <- r6$J18_1 * per_month[as.character(r6$J18_2)] * r6$J19_1 * kg_sp[as.character(r6$J19_2)]
	minor <- r6$J20_1 * per_month[as.character(r6$J20_2)] * r6$J21_1 * kg_sp[as.character(r6$J21_2)]
	# one plot was harvested 500 times a week
	major[r6$J18_1 > 100] <- NA

	d6 <- data.frame(
		hhid = as.character(r6$hhid),
		field_id = paste0("sp", r6$fieldnumber),
		crop = "sweetpotato",
		field_size = r6$J08 * ha[r6$J09],
		harvest = ifelse(n_major == 0, 0, n_major * major) + ifelse(n_minor == 0, 0, n_minor * minor),
		farmer_gender = control[r6$J06B + 1],
		landscape_position = c("near house", "upland", "lowland")[r6$J07],
		flesh_color = trimws(paste0(ifelse(r6$J10 == 1, "white;", ""), ifelse(r6$J11 == 1, "yellow;", ""), ifelse(r6$J12 == 1, "orange;", ""))),
		intercropped = r6$J14 == 1,
		intercrops = ifelse(r6$J14 == 1, crops[as.character(r6$J15)], "none"),
		seed_source = c("own farm", "neighbor", "neighbor", "purchased from neighbor", "purchased from neighbor", "government or NGO", "purchased from government or NGO", "vine multiplier", "purchased from vine multiplier", "other")[replace(r6$J16, r6$J16 < 0, NA)]
	)
	d6$flesh_color <- ifelse(d6$flesh_color == "", NA, gsub(";$", "", d6$flesh_color))

### other crops
	crop <- unname(crops[as.character(r7$crop)])
	bags <- crop %in% c("maize", "common bean", "potato")
	unit <- as.character(r7$hunit)
	area <- r7$area * ha[r7$aunit]
	seed <- as.numeric(r7$sqt)
	fertilized <- r7$funit != -8
	manured <- r7$munit != -8

	d7 <- data.frame(
		hhid = as.character(r7$hhid),
		field_id = as.character(r7$plot),
		crop = crop,
		field_size = area,
		harvest = r7$hvt * ifelse(bags, kg_bag[unit], kg_crop[unit]),
		# December is in 2010. November can be in 2010 or 2011
		harvest_date = ifelse(r7$mharv == 12, "2010-12", ifelse(r7$mharv %in% 1:10, sprintf("2011-%02d", as.integer(r7$mharv)), NA)),
		farmer_gender = control[r7$cont + 1],
		land_tenure = tenure[as.character(r7$tenure)],
		variety_type = c("local", "improved")[replace(r7$sdtype, r7$sdtype < 0, NA)],
		intercropped = r7$inter != 0,
		intercrops = ifelse(r7$inter == 0, "none", crops[as.character(r7$inter)]),
		seed_rate = ifelse(r7$sunit == 1 & seed > 0, seed / area, NA),
		seed_price = ifelse(r7$sunit == 1 & as.numeric(r7$scost) > 0, as.numeric(r7$scost), NA),
		fertilizer_used = fertilized,
		# units other than kg are not clear (10 records)
		fertilizer_amount = ifelse(!fertilized, 0, ifelse(r7$funit == 1 & r7$fqty > 0, r7$fqty / area, NA)),
		fertilizer_price = ifelse(r7$funit == 1 & as.numeric(r7$fcost) > 0, as.numeric(r7$fcost), NA),
		# the product is not known, so that N, P and K are only known if there was none
		N_fertilizer = ifelse(fertilized, NA, 0),
		P_fertilizer = ifelse(fertilized, NA, 0),
		K_fertilizer = ifelse(fertilized, NA, 0),
		OM_used = manured,
		OM_type = ifelse(manured, "farmyard manure", "none"),
		OM_amount = ifelse(!manured, 0, ifelse(r7$mqty > 0, r7$mqty * kg_manure[as.character(r7$munit)] / area, NA)),
		labour_cost = ifelse(r7$ibcost < 0, NA, r7$ibcost / area)
	)
	# not a crop, or already in the sweetpotato module
	d7 <- d7[!is.na(d7$crop) & d7$crop != "sweetpotato", ]

### sales by household and crop
	crop <- unname(crops[as.character(r8$scrop)])
	unit <- as.character(r8$scunit)
	kg <- ifelse(crop %in% "sweetpotato", kg_sp[unit], ifelse(crop %in% c("maize", "common bean", "potato"), kg_bag[unit], kg_crop[unit]))
	d8 <- data.frame(
		hhid = as.character(r8$hhid),
		crop = crop,
		crop_amount_sold = ifelse(r8$qsold > 0, r8$qsold * kg, NA),
		crop_price = ifelse(r8$scprice > 0, r8$scprice / kg, NA)
	)
	# prices below 10 or above 5000 RWF per kg are for another unit
	d8$crop_price[d8$crop_price < 10 | d8$crop_price > 5000] <- NA
	d8 <- d8[!is.na(d8$crop), ]
	d8a <- aggregate(d8["crop_amount_sold"], d8[c("hhid", "crop")], sum)
	d8b <- aggregate(d8["crop_price"], d8[c("hhid", "crop")], median, na.rm=TRUE)
	d8 <- merge(d8a, d8b, by=c("hhid", "crop"))

### combine
	d <- carobiner::bindr(d6, d7)
	d <- merge(d, d8, by=c("hhid", "crop"), all.x=TRUE)
	d <- merge(d, dhh, by="hhid")
	d$hired_labour <- ifelse(d$crop == "sweetpotato", d$hired_sp, d$hired_labour)
	d$hired_sp <- NULL
	d$currency <- "RWF"

	d$yield <- d$harvest / d$field_size
	d$harvest <- NULL
	# one bean field of 100 ha has the wrong unit
	d$field_size[d$field_size > 20] <- NA
	d$yield[is.na(d$field_size)] <- NA
	# per hectare values are not reliable for less than 50 m2
	small <- which(d$field_size < 0.005)
	for (v in c("yield", "seed_rate", "fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "OM_amount", "labour_cost")) {
		d[small, v] <- ifelse(d[small, v] > 0, NA, d[small, v])
	}
	# not possible, probably a wrong unit
	d$OM_amount[d$OM_amount > 100000] <- NA
	d$seed_rate[d$seed_rate > 5000] <- NA
	# limits for possible yields (kg/ha), the same in the endline survey
	dry <- d$crop %in% c("maize", "rice", "sorghum", "wheat", "finger millet", "common bean", "pea", "soybean", "groundnut", "pigeon pea", "mung bean", "coffee")
	pulse <- d$crop %in% c("common bean", "pea", "soybean", "groundnut", "pigeon pea", "mung bean")
	d$yield[d$yield < ifelse(dry, 50, 200)] <- NA
	d$yield[d$yield > ifelse(pulse, 6000, ifelse(dry, 12000, 60000))] <- NA

	parts <- c(maize="grain", rice="grain", sorghum="grain", wheat="grain", "finger millet"="grain",
		"common bean"="seed", pea="seed", soybean="seed", groundnut="seed", "pigeon pea"="seed", "mung bean"="seed",
		# not stated if these are cherries or beans
		coffee="seed",
		sweetpotato="roots", cassava="roots", taro="roots", carrot="roots", potato="tubers", yam="tubers",
		tobacco="leaves", tea="leaves", cabbage="leaves", amaranth="leaves", vegetable="leaves", sugarcane="stems", "green bean"="pod",
		banana="fruit", pineapple="fruit", tomato="fruit", "chili pepper"="fruit", "african eggplant"="fruit",
		pumpkin="fruit", pear="fruit", "passion fruit"="fruit", strawberry="fruit")
	d$yield_part <- unname(parts[d$crop])
	d$yield_isfresh <- TRUE

	# one survey; use location or adm3 to group households
	d$trial_id <- "Rwanda_SuperFoods_2011"
	d$country <- "Rwanda"
	d$survey_year <- 2011L
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	d$adm3 <- carobiner::replace_values(d$adm3, c("Gachurabwenge", "Nyarusanye", "Syeza"), c("Gacurabwenge", "Nyarusange", "Cyeza"))

	# points in the districts
	geo <- data.frame(
		adm2 = c("Burera", "Gakenke", "Kamonyi", "Muhanga", "Rulindo"),
		latitude = c(-1.4833, -1.7000, -2.0167, -2.0833, -1.7500),
		longitude = c(29.8333, 29.7833, 29.9000, 29.7500, 29.9833),
		geo_uncertainty = 20000
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)
	d$geo_from_source <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
