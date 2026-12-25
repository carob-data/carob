# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# planting_method: ridges

carob_script <- function(path) {

"
Replication Data for: Marando Bora Project Endline Survey

The Marando Bora (MB) project was implemented by the International Potato Center (CIP) in collaboration with 12 other partners in the Lake Zone region, Tanzania from October 2009 to June 2012.
The Marando Bora endline survey was conducted from January to March 2013. The objective was to understand dietary diversity of households and children between six(6) to 24 months of age; production and marketing of sweetpotatoes and other crops; vines diffusion and access to quality planting materials; farmers' knowledge about sweetpotato production including diseases, vines conservation, and sweetpotato storage methods; labour-use; membership to farmer associations, access to credit, and access to information; households' food security status, knowledge about vitamin A; nutritional knowledge and dietary habits; frequency of consumption of vitamin A foods; farmers' attitudes and perceptions about sweetpotatoes in general and OFSP in particular; sweetpotato varietal preferences; household's exposure to shocks; and household's asset endowment.
"

	issues <- "
	A harvest of beans, cowpea or green grams of 1 to 10 kg seems very low. The unit could be wrong.
	Some sweetpotato plots may be in both tables: in 81 households sweetpotato is also in the crop table.
"

	notes <- "
	Household survey from January to March 2013, about the crops of October 2011 to December 2012.
	434 of the 732 households were also in the baseline survey (doi:10.21223/P3/QWFBBZ), with the same hhid.
	There are two sets of records: one for each plot, crop and season (with harvests), and one for each sweetpotato plot (without yield).
	field_size is the area with the crop. Intercrops were grown on the same plot.
	Bags are in kg of maize. This was used for the other cereals (not rice) and for pulses.
	Bags and cans of sweetpotato were converted with the factors in the data (e.g. 72.45 kg for a 100 kg bag).
	Yield is NA for other harvests in local units: bags of rice, cassava, groundnut and cotton, and tins of all crops.
	Yields below 10 kg/ha, and above 10,000 kg/ha for cereals and 5,000 kg/ha for pulses and cotton, are NA.
	Repeated records were removed.
	The harvest date is the first month of harvest. For sweetpotato plots it is the first month with a major harvest.
	Sex, age and education are of the head of the household.
	One altitude (81 m, for a region above 1100 m) and three interview dates (2012 instead of 2013) are NA.
	The coordinates are for the district.
	MISSING: planting dates (only the season), varieties, fertilizer types.
	NOT PROCESSED: sweetpotato harvest by plot. It was asked as the frequency and amount in months with a minor or major harvest. The yields that follow from this are not related to the reported harvests (median 4300 and 960 kg/ha).
	NOT PROCESSED: labour costs, vine exchange, knowledge, groups, credit, food security, diets, and assets other than livestock.
"

	uri <- "doi:10.21223/P3/ZQJNRS"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=5,
		data_organization = "CIP; WUR",
		publication = NA,
		project = "Marando Bora",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		related_to = "doi:10.21223/P3/QWFBBZ",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	fhh <- ff[basename(ff) == "mbend_pg1_cover_page.dta"]
	fmem <- ff[basename(ff) == "mbend_pg2_adult_demog.dta"]
	fland <- ff[basename(ff) == "mbend_pg4_agricultural_land.dta"]
	fsp <- ff[basename(ff) == "mbend_pg5_sweetpotato_production_table.dta"]
	fprac <- ff[basename(ff) == "mbend_pg5_HH_sp_production_J00_J07B.dta"]
	fcrop <- ff[basename(ff) == "mbend_pg7_production_other_crops.dta"]
	fsale <- ff[basename(ff) == "mbend_pg8_crop_sales.dta"]
	fass <- ff[basename(ff) == "mbend_pg23_genderbased_Household assets_part2.dta"]

	rhh <- haven::read_dta(fhh, encoding="latin1")
	rmem <- haven::read_dta(fmem, encoding="latin1")
	rland <- haven::read_dta(fland, encoding="latin1")
	rsp <- haven::read_dta(fsp, encoding="latin1")
	rprac <- haven::read_dta(fprac, encoding="latin1")
	rcrop <- haven::read_dta(fcrop, encoding="latin1")
	rsale <- haven::read_dta(fsale, encoding="latin1")
	rass <- haven::read_dta(fass, encoding="latin1")

	# "bag": is the weight of a bag in maize used?
	crops <- data.frame(
		code = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 33, 41, 42, 44, 45, 46, 47, 48, 49, 50, 51, 53, 56, 62, 71, 72, 130),
		crop = c("maize", "rice", "sorghum", "cassava", "sweetpotato", "common bean", "groundnut", "banana", "sweetpotato", "potato", "tobacco", "chili pepper", "chili pepper", "pineapple", "sunflower", "sesame", "sugarcane", "cotton", "vegetable", "papaya", "orange", "amaranth", "mango", "taro", "tomato", "onion", "finger millet", "watermelon", "bambara groundnut", "african eggplant", "cowpea", "lemon", "guava", "mung bean", "pigeon pea", "chickpea", "pea", "cabbage", "pumpkin", "sesame", "soybean", "millet", "okra", "coffee"),
		yield_part = c("grain", "grain", "grain", "roots", "roots", "seed", "pod", "fruit", "roots", "tubers", "leaves", "fruit", "fruit", "fruit", "seed", "seed", "stems", "fruit", "leaves", "fruit", "fruit", "leaves", "fruit", "tubers", "fruit", "bulbs", "grain", "fruit", "seed", "fruit", "seed", "fruit", "fruit", "seed", "seed", "seed", "seed", "leaves", "fruit", "seed", "seed", "grain", "fruit", "seed")
	)
	graincrops <- c("maize", "sorghum", "millet", "finger millet", "common bean", "cowpea", "mung bean", "pigeon pea", "chickpea", "pea", "soybean")
	pulses <- c("common bean", "cowpea", "mung bean", "pigeon pea", "chickpea", "pea", "soybean", "bambara groundnut")
	# the units have the same codes in all tables
	units <- data.frame(
		code = c(1, 3:15, 17, 30),
		kg = c(1, 100, 90, 70, 60, 50, 25, 10, NA, NA, NA, NA, NA, 1000, 2, 0.001),
		kg_sp = c(1, 72.45, 65.1, 50.925, 43.575, 36.225, 18.113, 7.2, 20, 12.6, 6.3, 3.045, NA, 1000, 2, 0.001)
	)

	# negative numbers are codes for missing values
	rcrop <- as.data.frame(lapply(rcrop, as.numeric))
	rcrop[rcrop < 0] <- NA
	rcrop <- unique(rcrop)
	i <- match(rcrop$CR2, crops$code)
	d1 <- data.frame(
		hhid = rcrop$hhid,
		plot_id = rcrop$CR1,
		crop = crops$crop[i],
		yield_part = crops$yield_part[i],
		season = c("short rains", "long rains")[rcrop$CR3 + 1],
		planting_date = c("2011", "2012")[rcrop$CR3 + 1],
		field_size = rcrop$CR5,
		variety_type = c("landrace", "improved")[rcrop$CR11],
		hired_labour = rcrop$CR10 > 0,
		land_tenure = c("owned", "rented", "borrowed")[rcrop$CR9]
	)
	d1$field_size[which(d1$field_size == 0)] <- NA
	k <- match(rcrop$CR7, crops$code)
	d1$intercrops <- ifelse(rcrop$CR7 == 0, "none", crops$crop[k])
	d1$flesh_color <- ifelse(rcrop$CR2 == 9, "orange", NA)

	# weight of a unit, for bags and tins that depends on the crop
	u <- as.data.frame(lapply(rcrop[c("CR13", "CR16", "CR19", "CR22")], function(x) units$kg[match(x, units$code)]))
	sp <- which(d1$crop == "sweetpotato")
	u$CR22[sp] <- units$kg_sp[match(rcrop$CR22[sp], units$code)]
	local <- !(d1$crop %in% c(graincrops, "sweetpotato"))
	u$CR22[local & !(rcrop$CR22 %in% c(1, 15))] <- NA
	u$CR13[local & !(rcrop$CR13 %in% c(1, 15))] <- NA
	# vines
	u$CR13[d1$crop %in% c("sweetpotato", "cassava")] <- NA

	d1$yield <- rcrop$CR21 * u$CR22 / d1$field_size
	d1$yield[which(d1$yield < 10)] <- NA
	d1$yield[which(d1$yield > 10000 & d1$yield_part == "grain")] <- NA
	d1$yield[which(d1$yield > 5000 & d1$crop %in% c(pulses, "cotton"))] <- NA
	d1$seed_rate <- rcrop$CR12 * u$CR13 / d1$field_size
	# more than 300 kg/ha of seed is not plausible
	d1$seed_rate[which(d1$seed_rate > 300 | d1$seed_rate == 0)] <- NA
	price <- rcrop$CR14
	price[which(price >= 88888000)] <- NA
	d1$seed_cost <- rcrop$CR12 * price / d1$field_size
	# the price of a bag was probably used for a kg
	d1$seed_cost[which(d1$seed_cost > 1000000)] <- NA

	# only bags of 50 and 25 kg, and kg
	u$CR16[!(rcrop$CR16 %in% c(1, 7, 8))] <- NA
	d1$fertilizer_used <- rcrop$CR15 > 0
	d1$fertilizer_amount <- ifelse(rcrop$CR15 == 0, 0, rcrop$CR15 * u$CR16 / d1$field_size)
	d1$fertilizer_cost <- ifelse(rcrop$CR15 == 0, 0, rcrop$CR15 * rcrop$CR17 / d1$field_size)
	d1$fertilizer_cost[which(d1$fertilizer_cost > 1000000)] <- NA
	d1$N_fertilizer <- d1$P_fertilizer <- d1$K_fertilizer <- ifelse(d1$fertilizer_used, NA, 0)
	# a big ox cart has 1000 kg
	u$CR19 <- c(1, 1000, 1000)[match(rcrop$CR19, c(1, 15, 31))]
	d1$OM_used <- rcrop$CR18 > 0
	d1$OM_amount <- ifelse(rcrop$CR18 == 0, 0, rcrop$CR18 * u$CR19 / d1$field_size)

	# the year is not certain for October to December
	m <- rcrop$M1
	d1$harvest_date <- ifelse(m <= 9 | d1$season == "long rains", sprintf("2012-%02d", m), NA)
	d1$harvest_date[is.na(m)] <- NA

	# price of a kg, for crops sold in kg or bags
	rsale <- as.data.frame(lapply(rsale, as.numeric))
	rsale[rsale < 0] <- NA
	sale <- data.frame(
		hhid = rsale$hhid,
		crop = crops$crop[match(rsale$CS1, crops$code)],
		kg = units$kg[match(rsale$CS5, units$code)]
	)
	i <- which(sale$crop == "sweetpotato")
	sale$kg[i] <- units$kg_sp[match(rsale$CS5[i], units$code)]
	sale$kg[!(sale$crop %in% c(graincrops, "sweetpotato")) & rsale$CS5 != 1] <- NA
	sale$crop_price <- rsale$CS6 / sale$kg
	# this must be the price of a bag or of the total amount
	sale$crop_price[which(sale$crop_price > 5000 | sale$crop_price < 10)] <- NA
	sale <- aggregate(crop_price ~ hhid + crop, sale, mean)
	d1 <- merge(d1, sale, by=c("hhid", "crop"), all.x=TRUE)
	d1$intercrops[which(d1$intercrops == d1$crop)] <- NA
	d1 <- d1[!is.na(d1$crop), ]

	# sweetpotato plots
	hv <- as.matrix(sapply(rsp[paste0("j22_", 0:12)], as.numeric))
	first <- apply(hv, 1, function(x) c(which(x == 2), which(x == 1))[1])
	color <- cbind(ifelse(rsp$j15 == 1, "orange", NA), ifelse(rsp$j13 == 1, "white", NA), ifelse(rsp$j14 == 1, "yellow", NA))
	inter <- sapply(rsp[c("j18", "j18a", "j18b")], function(x) crops$crop[match(as.numeric(x), crops$code)])
	d2 <- data.frame(
		hhid = as.numeric(rsp$hhid),
		plot_id = as.numeric(rsp$j8),
		crop = "sweetpotato",
		yield_part = "roots",
		field_size = as.numeric(rsp$j11),
		flesh_color = apply(color, 1, function(x) paste(x[!is.na(x)], collapse=";")),
		intercrops = apply(inter, 1, function(x) paste(unique(x[!is.na(x)]), collapse=";")),
		landscape_position = c("homestead", "upland", "lowland")[match(rsp$j10, 1:3)],
		seed_source = c("own farm", "male neighbor or relative", "female neighbor or relative", "male neighbor or relative", "female neighbor or relative", "government or NGO", "government or NGO", "vine multiplier", "vine multiplier", "voucher", NA)[match(rsp$j19, 1:11)],
		OM_used = c(FALSE, TRUE)[match(rsp$j20, 0:1)],
		fertilizer_used = c(FALSE, TRUE)[match(rsp$j21, 0:1)],
		harvest_date = c("2011-12", sprintf("2012-%02d", 1:12))[first]
	)
	d2$flesh_color[d2$flesh_color == ""] <- NA
	d2$intercrops[d2$intercrops == ""] <- NA
	d2$intercrops[rsp$j17 == 0] <- "none"
	d2$N_fertilizer <- d2$P_fertilizer <- d2$K_fertilizer <- ifelse(d2$fertilizer_used, NA, 0)

	d <- unique(carobiner::bindr(d1, d2))

	# sweetpotato is grown on ridges by nearly all households
	i <- match(d$hhid, rprac$hhid)
	k <- which(d$crop == "sweetpotato" & rprac$J05A[i] == 1 & rprac$J05B[i] == 0 & rprac$J05C[i] == 0)
	d$planting_method <- NA_character_
	d$planting_method[k] <- "ridges"

	i <- match(d$hhid, rland$hhid)
	d$farmland_owned <- as.numeric(rland$L01A)[i] * 0.4046863
	d$cropland_used <- as.numeric(rland$L02A)[i] * 0.4046863
	d$n_fields <- as.integer(rland$L03)[i]
	d$n_fields[which(d$n_fields < 0)] <- NA

	head <- rmem[rmem$relation == 1, ]
	i <- match(d$hhid, head$hhid)
	d$sex <- c("female", "male")[match(head$sex[i], 0:1)]
	d$age <- 2013 - as.numeric(head$yearborn)[i]
	d$age[which(d$age > 110 | d$age < 12)] <- NA
	edu <- as.numeric(head$education)[i]
	d$education <- as.character(cut(edu, c(-1, 0, 6, 7, 10, 11, 13, 22), c("none", "primary incomplete", "primary", "secondary incomplete", "secondary", "advanced secondary", "tertiary")))

	i <- match(d$hhid, rhh$hhid)
	d$hh_size <- as.numeric(rhh$HHmembers)[i]
	d$cooperative_member <- as.numeric(rhh$farmer_group)[i] == 1
	d$country <- "Tanzania"
	d$adm1 <- as.character(haven::as_factor(rhh$Region))[i]
	d$adm2 <- as.character(haven::as_factor(rhh$District))[i]
	d$adm3 <- as.character(haven::as_factor(rhh$Ward))[i]
	d$location <- as.character(haven::as_factor(rhh$Village))[i]
	d$adm3 <- carobiner::fix_name(gsub("\u0092", "'", d$adm3), "title")
	d$location <- carobiner::fix_name(gsub("\u0092", "'", d$location), "title")
	d$elevation <- as.numeric(rhh$elevation)[i]
	d$elevation[which(d$elevation < 1000)] <- NA
	date <- sprintf("%04d-%02d-%02d", as.integer(rhh$A18C), as.integer(rhh$A18B), as.integer(rhh$A18A))
	date[rhh$A18C == 2012] <- NA
	d$interview_date <- date[i]

	geo <- data.frame(
		adm2 = c("Biharamulo", "Bukombe", "Bunda", "Chato", "Geita", "Ilemela", "Magu", "Maswa", "Misungwi", "Muleba", "Musoma", "Nyamagana", "Rorya", "Sengerema", "Tarime", "Ukerewe"),
		latitude = c(-2.6319, -3.4833, -2.0500, -2.6378, -2.8725, -2.4500, -2.5896, -3.1833, -2.8500, -1.8400, -1.5000, -2.5164, -1.2667, -2.6419, -1.3500, -2.0333),
		longitude = c(31.3089, 31.8333, 33.8667, 31.7669, 32.2295, 32.9167, 33.4381, 33.7667, 33.0833, 31.6544, 33.8000, 32.9175, 34.0500, 32.6225, 34.3667, 33.0167)
	)
	i <- match(d$adm2, geo$adm2)
	d$latitude <- geo$latitude[i]
	d$longitude <- geo$longitude[i]
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"

	d$trial_id <- "Marando Bora endline"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- TRUE
	d$currency <- "TZS"
	d$hhid <- as.character(d$hhid)
	d$plot_id <- as.character(d$plot_id)

	animals <- c("cattle", "sheep", "goat", "pig")[match(rass$MM01_1, c(34, 35, 36, 38))]
	long <- data.frame(
		hhid = as.character(rass$hhid),
		animal = animals,
		heads = as.numeric(rass$MM02)
	)
	long <- long[!is.na(long$animal) & long$heads >= 0 & long$heads < 888 & long$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
