# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: ambarella, custard apple

## NEW VARIABLES
# slope_class: slope of the plot as a class (flat, gentle slope, steep slope)

carob_script <- function(path) {

"
Tanzania - National Panel Survey 2019-2020 - Extended Panel with Sex Disaggregated Data

The NPS 2019/20 with sex-disaggregated data (NPS-SDD 2019/20) is an off-shoot survey undertaken by following the entire NPS 2014/15 “Extended Panel” sample. The NPS-SDD 2019/20 is the first Extended Panel with sex-disaggregated data survey, collecting information on a wide range of topics including agricultural production, non-farm income generating activities, individual rights to plots, consumption expenditures, and a wealth of other socioeconomic characteristics.
"

	issues <- "
	The composition of NPK, Minjingu rock phosphate and other fertilizers is not known. N, P, K and S are NA for plots with these products.
	Yields above 10,000 kg/ha for grain, seed, leaves, flowers and cotton (1 record, the highest is sorghum 44,928 kg/ha) and above 100,000 kg/ha for other crops (1) were set to NA. Harvests of 0 kg (2) are also NA.
	Seed rates of 0 or above 1,000 kg/ha (1) were set to NA.
	Yield and other values per ha are NA if the area is smaller than 0.005 ha (15 records, 4 with a yield).
	The state of the harvest (e.g. shelled or not) was not asked.
	The questionnaire is about the long rains of 2018, but the interviews were from January 2019 to January 2020. Some of the harvests reported at the end of 2019 may be of 2019.
	Crop names of 'other' crops are not in the public files.
	The district of one household is not known; it has the coordinates of its region.
"

	notes <- "
	One record for each household, plot, season and crop. The crops of the long rains and of the short rains are from sections 4A and 4B, and the fruit and other permanent crops, that have no season, from sections 6A and 6B.
	Yield is the harvest divided by the planted area: the size of the plot times the share of the plot that was planted to the crop (1/4, 1/2, 3/4 or all). The harvested area was not used: it is the farmer's estimate and leaves out the area where the crop failed.
	Plot size (field_size) was measured with GPS, or else estimated by the farmer.
	The area of permanent crops was not asked. Yield (harvest of 12 months) and plant_density are only given if the crop was not intercropped, was the only crop on the plot, and had at least 20 plants per ha (56 of 1,981 records).
	Yield is only given if the harvest was finished (11 records were not finished).
	Fertilizer and organic matter are for the plot. The rates are given to all crops on the plot.
	season_constraint is the reason for harvesting less area than was planted, and the cause of losses before the harvest.
	variety_type is the type of seed. Seed of improved varieties that was kept by the farmer is 'improved recycled'.
	The seed rate is only given for grain and seed crops, and for seed measured in kg.
	land_tenure is 'owned' for plots that were inherited, purchased or received as a gift. Crop codes are given as their position in the list of codes of the questionnaire.
	harvest_date is the last month of the harvest in the long rains of 2018, if it was from March to September. The year of the short rains is not certain.
	This release has no coordinates. For 571 of the 1,184 households the displaced coordinates of the 2012-2013 survey (doi:10.48529/7vqv-5f71) were used, because they did not move to another area. The others have the centroid of their district. Reading this dataset also requires doi:10.48529/hd8h-s870.
	The 75 records without an identified crop ('other', medicinal plants, fence trees, and local names that could not be translated) were removed. Tree species grown for wood are 'timber'.
	The crop with code 39 (star fruit) is ambarella, code 97 (durian) is soursop and code 203 (plum) is java plum, after the Swahili names given by the farmers in the earlier surveys.
	These are the households of the 'extended panel' of 2014-2015 (doi:10.48529/hd8h-s870), interviewed again.
	MISSING: planting date, harvest moisture.
	NOT PROCESSED: names of varieties (free text, often a color or 'local'), labour, sales, storage, harvested area, value of the harvest, seed purchases, pesticide amounts and types, erosion control, fallow, year of planting of trees, livestock, and the household modules.
"

	uri <- "doi:10.48529/0y7d-1v78"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, protocol = "LSMS")
	if (is.null(ff)) return(TRUE)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "WB",
		publication = NA,
		project = "LSMS-ISA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "GPT-6 Luna;Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 70,
		carob_effort = 0,
		data_citation = "National Bureau of Statistics. Tanzania - National Panel Survey 2019-2020 - Extended Panel with Sex Disaggregated Data. World Bank. https://doi.org/10.48529/0y7d-1v78"
	)

	r2 <- read.csv(ff[basename(ff) == "AG_SEC_02.csv"], na.strings=c("", "NA"))
	r3a <- read.csv(ff[basename(ff) == "AG_SEC_3A.csv"], na.strings=c("", "NA"))
	r3b <- read.csv(ff[basename(ff) == "AG_SEC_3B.csv"], na.strings=c("", "NA"))
	r4a <- read.csv(ff[basename(ff) == "AG_SEC_4A.csv"], na.strings=c("", "NA"))
	r4b <- read.csv(ff[basename(ff) == "AG_SEC_4B.csv"], na.strings=c("", "NA"))
	r6a <- read.csv(ff[basename(ff) == "AG_SEC_6A.csv"], na.strings=c("", "NA"))
	r6b <- read.csv(ff[basename(ff) == "AG_SEC_6B.csv"], na.strings=c("", "NA"))
	rh <- read.csv(ff[basename(ff) == "HH_SEC_A.csv"], na.strings=c("", "NA"))
	# The coordinates of these households are not in this dataset, but most of them live where they were interviewed in 2012-2013 (wave 3).
	f3 <- carobiner::get_data("doi:10.48529/7vqv-5f71", path, group, protocol = "LSMS")
	if (is.null(f3)) return(TRUE)
	rg <- read.csv(f3[basename(f3) == "HouseholdGeovars_Y3.csv"], na.strings=c("", "NA"))
	# the tracking status in 2014-2015 (wave 4, extended panel)
	f4 <- carobiner::get_data("doi:10.48529/hd8h-s870", path, group, protocol = "LSMS")
	if (is.null(f4)) return(TRUE)
	rh4 <- read.csv(f4[basename(f4) == "hh_sec_a.csv"], na.strings=c("", "NA"))

	crops <- data.frame(
		code = c(11, 12, 13, 14, 15, 18, 21, 22, 23, 24, 25, 26, 31, 32, 33, 34, 35, 36, 38, 39, 41, 42, 43, 44, 45, 46, 47, 50, 52, 53, 54, 56, 60, 61, 63, 64, 66, 67, 69, 70, 71, 72, 73, 74, 75, 76, 79, 80, 81, 82, 83, 84, 86, 87, 88, 90, 91, 92, 94, 97, 98, 99, 100, 200, 203, 204, 205, 212, 301, 302, 303, 304, 851, 852),
		crop = c("maize", "rice", "sorghum", "pearl millet", "finger millet", "pepper", "cassava", "sweetpotato", "potato", "yam", "taro", "onion", "common bean", "cowpea", "mung bean", "pigeon pea", "chickpea", "bambara groundnut", "malay apple", "ambarella", "sunflower", "sesame", "groundnut", "oil palm", "coconut", "cashew", "soybean", "cotton", "pyrethrum", "sisal", "coffee", "cocoa", "sugarcane", "cardamom", "tamarind", "cinnamon", "cloves", "breadfruit", "jackfruit", "passion fruit", "banana", "avocado", "mango", "papaya", "pineapple", "orange", "mandarin", "guava", "plum", "apple", "pear", "peach", "cabbage", "tomato", "spinach", "chili pepper", "amaranth", "pumpkin", "eggplant", "soursop", "bilimbi", "rambutan", "okra", "custard apple", "java plum", "peach", "pomegranate", "vanilla", "baobab", "bamboo", "firewood", "timber", "lime", "lemon"),
		yield_part = c("grain", "grain", "grain", "grain", "grain", "seed", "roots", "tubers", "tubers", "tubers", "tubers", "bulbs", "seed", "seed", "seed", "seed", "seed", "seed", "fruit", "fruit", "seed", "seed", "seed", "fruit", "fruit", "seed", "seed", "bolls", "flowers", "leaves", "seed", "seed", "stems", "fruit", "fruit", "stems", "flowers", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "leaves", "fruit", "leaves", "fruit", "leaves", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "stems", "wood", "wood", "fruit", "fruit")
	)
	# N, P, K and S in %. The composition of NPK, Minjingu rock phosphate and other fertilizers is not known.
	fert <- data.frame(
		type = c("DAP", "urea", "TSP", "CAN", "DAS", "NPK", "Minjingu", "unknown"),
		N = c(18, 46, 0, 26, 21, NA, NA, NA),
		P = c(20.1, 0, 19.23, 0, 0, NA, NA, NA),
		K = c(0, 0, 0, 0, 0, NA, NA, NA),
		S = c(0, 0, 2, 0, 24, NA, NA, NA)
	)

	# plot size in acres: measured with GPS, or else the farmer's estimate
	darea <- data.frame(hhid = r2$sdd_hhid, plotnum = r2$plotnum, gps = r2$ag2a_09, farmer = r2$ag2a_04)
	darea <- darea[!is.na(darea$plotnum) & darea$plotnum != "", ]
	i <- which(darea$gps > 0)
	darea$field_size <- darea$farmer * 0.40468564224
	darea$field_size[i] <- darea$gps[i] * 0.40468564224
	darea$field_size[which(darea$field_size == 0)] <- NA

	# long rains (a) and short rains (b) have the same questions
	names(r3b) <- sub("^ag3b_", "ag3a_", names(r3b))
	r3a$season <- "long rains"
	r3b$season <- "short rains"
	v <- c("sdd_hhid", "plotnum", "season", "ag3a_10", "ag3a_17", "ag3a_18", "ag3a_19", "ag3a_20", "ag3a_21", "ag3a_25", "ag3a_41", "ag3a_42", "ag3a_47", "ag3a_48", "ag3a_49", "ag3a_54", "ag3a_55", "ag3a_56", "ag3a_60", "ag3a_65a")
	r3 <- rbind(r3a[, v], r3b[, v])
	r3 <- r3[!is.na(r3$plotnum) & r3$plotnum != "", ]
	fert_codes <- c("DI-AMMOIUM PHOSPHATE (DAP)", "UREA", "TRIPLE SUPER PHOSPHATE (TSP)", "CALCIUM AMMONIUM NITRATE (CAN)", "SULPHATE OF AMMONIUM (SA)", "NITROGEN PHOSPHATE POTASSIUM (NPK)", "MINJINGU", "OTHER (SPECIFY)")
	f1 <- match(r3$ag3a_48, fert_codes)
	f2 <- match(r3$ag3a_55, fert_codes)
	f1[r3$ag3a_47 == "YES" & is.na(f1)] <- 8
	# the second fertilizer
	used2 <- r3$ag3a_54 %in% "YES"
	f2[!used2] <- NA
	f2[used2 & is.na(f2)] <- 8
	kg2 <- r3$ag3a_56
	kg2[!used2] <- 0
	dplot <- data.frame(
		hhid = r3$sdd_hhid,
		plotnum = r3$plotnum,
		season = r3$season,
		soil_texture = c("sand", "loam", "clay")[match(r3$ag3a_10, c("SANDY", "LOAM", "CLAY"))],
		slope_class = c("flat", "flat", "gentle slope", "steep slope")[match(r3$ag3a_17, c("FLAT BOTTOM", "FLAT TOP", "SLIGHTLY SLOPED", "VERY STEEP"))],
		land_tenure = c("owned", "owned", "borrowed", "allocated by the village", "owned", "used free of charge", "rented in", "shared rent", "shared ownership", "squatting")[match(r3$ag3a_25, c("INHERITANCE", "GIFT", "BORROWING FROM FAMILY MEMBER", "LAND ALLOCATION FROM  VILLAGE COUNCIL", "PURCHASED", "USED FREE OF CHARGE", "RENTED IN", "SHARED - RENT", "SHARED - OWN", "SQUATTING, CLEARING"))],
		irrigated = r3$ag3a_18 == "YES",
		irrigation_method = c("flood", "sprinkler", "drip", "manual", "manual")[match(r3$ag3a_19, c("FLOODING", "SPRINKLER", "DRIP IRRIGATION", "BUCKET/WATERING CAN", "WATER HOSE"))],
		irrigation_lifting = c("gravity", "manual", "manual pump", "motorized pump")[match(r3$ag3a_20, c("GRAVITY", "HAND BUCKET", "HAND/FOOT PUMP", "MOTOR PUMP"))],
		irrigation_source = c("groundwater", "groundwater", "pond", "river")[match(r3$ag3a_21, c("WELL", "BOREHOLE", "POND/TANK", "RIVER/STREAM"))],
		OM_used = r3$ag3a_41 == "YES",
		OM_kg = ifelse(r3$ag3a_41 == "NO", 0, r3$ag3a_42),
		fertilizer_used = r3$ag3a_47 == "YES",
		fertilizer_type = ifelse(is.na(f2) | f1 == f2, fert$type[f1], paste(fert$type[f1], fert$type[f2], sep=";")),
		fert_kg = r3$ag3a_49 + kg2,
		N_kg = r3$ag3a_49 * fert$N[f1] / 100 + ifelse(used2, kg2 * fert$N[f2] / 100, 0),
		P_kg = r3$ag3a_49 * fert$P[f1] / 100 + ifelse(used2, kg2 * fert$P[f2] / 100, 0),
		K_kg = r3$ag3a_49 * fert$K[f1] / 100 + ifelse(used2, kg2 * fert$K[f2] / 100, 0),
		S_kg = r3$ag3a_49 * fert$S[f1] / 100 + ifelse(used2, kg2 * fert$S[f2] / 100, 0),
		herbicide_used = r3$ag3a_60 == "YES",
		biocide_used = r3$ag3a_60 == "YES" | r3$ag3a_65a == "YES"
	)
	i <- which(!dplot$fertilizer_used)
	dplot$fertilizer_type[i] <- "none"
	dplot$fert_kg[i] <- dplot$N_kg[i] <- dplot$P_kg[i] <- dplot$K_kg[i] <- dplot$S_kg[i] <- 0
	# the plots are described once: use the soil, slope and tenure of the long rains if they are not given for the short rains
	i <- match(paste(dplot$hhid, dplot$plotnum), paste(dplot$hhid, dplot$plotnum)[dplot$season == "long rains"])
	for (v in c("soil_texture", "slope_class", "land_tenure")) {
		dplot[[v]] <- ifelse(is.na(dplot[[v]]), dplot[[v]][dplot$season == "long rains"][i], dplot[[v]])
	}

	# only for the short rains was it asked if the harvest was finished (25), so that the amount is question 28 instead of 27
	r4b$ag4b_27 <- r4b$ag4b_28
	r4b$ag4b_25 <- r4b$ag4b_25 == "YES"
	r4a$ag4a_25 <- r4a$ag4a_24_2 != "HARVEST NOT YET COMPLETE"
	names(r4b) <- sub("^ag4b_", "ag4a_", names(r4b))
	r4a$season <- "long rains"
	r4b$season <- "short rains"
	v <- c("sdd_hhid", "plotnum", "season", "cropid", "ag4a_19", "ag4a_01", "ag4a_02", "ag4a_04", "ag4a_22", "ag4a_23", "ag4a_24_2", "ag4a_25", "ag4a_27", "ag4a_17", "ag4a_18", "ag4a_08", "ag4a_10_1", "ag4a_10_2")
	r4 <- rbind(r4a[, v], r4b[, v])
	r4 <- r4[!is.na(r4$cropid), ]
	# the reason for a smaller harvested than planted area, and the cause of losses before the harvest
	less <- c("drought", "weather-related", "fire", "pests", "wild animals", "theft", "disease", "other", "other")[match(r4$ag4a_23, c("DROUGHT", "RAINS", "FIRE", "INSECTS", "ANIMALS", "CROP THEFT", "DISEASES AND COMMUNITY PROBLEMS", "LACK OF CASUAL LABOUR", "OTHER (SPECIFY)"))]
	loss <- c("birds", "wild animals", "pests", "disease", "theft", "other", "drought", "flood")[match(r4$ag4a_18, c("BIRDS", "ANIMALS", "INSECTS", "DISEASES", "THEFT", "OTHER (SPECIFY)", "DROUGHT", "FLOOD / RAIN"))]
	constraint <- ifelse(is.na(loss) | less == loss, less, paste(less, loss, sep=";"))
	constraint[is.na(less)] <- loss[is.na(less)]
	constraint[is.na(constraint) & r4$ag4a_22 == "NO" & r4$ag4a_17 == "NO"] <- "none"
	# only harvests in March to September are certain to be in the reported year of the long rains (2018); the year of the short rains is not known
	month <- match(r4$ag4a_24_2, toupper(month.name))
	month[!(month %in% 3:9 & r4$season == "long rains")] <- NA
	# cropid is the position of the crop in the list of crop codes of the questionnaire
	codes <- c(11:19, 21:27, 31:39, 41:48, 50:84, 86:101, 200:205, 210:212, 300:306, 851, 852, 998)
	dannual <- data.frame(
		hhid = r4$sdd_hhid,
		plotnum = r4$plotnum,
		season = r4$season,
		code = codes[r4$cropid],
		variety_type = c("local", "improved", "improved recycled")[match(r4$ag4a_08, c("TRADITIONAL", "IMPROVED", "IMPROVED, RECYCLED"))],
		share = ifelse(r4$ag4a_01 == "YES", 1, c(0.25, 0.5, 0.75)[match(r4$ag4a_02, c("1/4", "1/2", "3/4"))]),
		intercropped = r4$ag4a_04 == "YES",
		harvest_date = ifelse(is.na(month), NA, sprintf("2018-%02d", month)),
		season_constraint = constraint,
		harvest_kg = ifelse(r4$ag4a_25, r4$ag4a_27, NA),
		seed_kg = ifelse(r4$ag4a_10_2 == "KG", r4$ag4a_10_1, NA)
	)

	names(r6b) <- sub("^ag6b_", "ag6a_", names(r6b))
	# fruit crops (a) and other permanent crops (b)
	v <- c("sdd_hhid", "plotnum", "cropid", "ag6a_02", "ag6a_05", "ag6a_09")
	r6 <- rbind(r6a[, v], r6b[, v])
	r6 <- r6[!is.na(r6$cropid), ]
	dperm <- data.frame(
		hhid = r6$sdd_hhid,
		plotnum = r6$plotnum,
		season = NA_character_,
		code = codes[r6$cropid],
		intercropped = r6$ag6a_05 == "YES",
		plants = r6$ag6a_02,
		harvest_kg = r6$ag6a_09
	)
	d <- carobiner::bindr(dannual, dperm)

	i <- match(d$code, crops$code)
	d$crop <- crops$crop[i]
	d$yield_part <- crops$yield_part[i]
	# the crop is the only one on the plot
	key <- paste(d$hhid, d$plotnum)
	alone <- !(key %in% key[duplicated(key)])
	# crops that are not identified, e.g. 'other', medicinal plants and fence trees
	i <- !is.na(d$crop)
	d <- d[i, ]
	alone <- alone[i]

	# intercrops: the other crops on the plot that were intercropped, in the same season or permanent
	d$intercrops <- ifelse(d$intercropped, NA, "none")
	key <- paste(d$hhid, d$plotnum)
	for (i in split(which(d$intercropped), key[which(d$intercropped)])) {
		for (j in i) {
			k <- is.na(d$season[i]) | is.na(d$season[j]) | (d$season[i] == d$season[j])
			oth <- setdiff(d$crop[i][k], d$crop[j])
			if (length(oth) > 0) d$intercrops[j] <- paste(sort(oth), collapse=";")
		}
	}

	d <- cbind(d, field_size = darea$field_size[match(paste(d$hhid, d$plotnum), paste(darea$hhid, darea$plotnum))])
	# the inputs for the permanent crops are those of the long rains, or else of the short rains
	key <- paste(dplot$hhid, dplot$plotnum, dplot$season)
	i <- match(paste(d$hhid, d$plotnum, ifelse(is.na(d$season), "long rains", d$season)), key)
	j <- is.na(i) & is.na(d$season)
	i[j] <- match(paste(d$hhid, d$plotnum, "short rains"), key)[j]
	d <- cbind(d, dplot[i, !(names(dplot) %in% c("hhid", "plotnum", "season"))])

	# The area with a permanent crop is not asked. It is the whole plot if the crop is not intercropped and the only crop on the plot.
	# Less than 20 plants per ha are considered scattered trees.
	d$share[which(is.na(d$season) & alone & !d$intercropped & (d$plants / d$field_size) >= 20)] <- 1
	crop_area <- d$field_size * d$share
	d$yield <- d$harvest_kg / crop_area
	d$plant_density <- ifelse(is.na(d$season), d$plants / crop_area, NA)
	# seed rate only for grain and seed crops; other crops are planted with cuttings, tubers or seedlings
	d$seed_rate <- ifelse(d$yield_part %in% c("grain", "seed"), d$seed_kg / crop_area, NA)
	# inputs are for the whole plot
	d$fertilizer_amount <- d$fert_kg / d$field_size
	d$N_fertilizer <- d$N_kg / d$field_size
	d$P_fertilizer <- d$P_kg / d$field_size
	d$K_fertilizer <- d$K_kg / d$field_size
	d$S_fertilizer <- d$S_kg / d$field_size
	d$OM_amount <- d$OM_kg / d$field_size

	# harvests of 0 kg
	d$yield[which(d$yield == 0)] <- NA
	# no values per ha for areas smaller than 0.005 ha (50 m2)
	i <- which(crop_area < 0.005 | d$field_size < 0.005)
	d$yield[i] <- d$plant_density[i] <- d$seed_rate[i] <- NA
	i <- which(d$field_size < 0.005)
	d$fertilizer_amount[i] <- d$N_fertilizer[i] <- d$P_fertilizer[i] <- d$K_fertilizer[i] <- d$S_fertilizer[i] <- d$OM_amount[i] <- NA
	# clear errors
	i <- which(d$yield > 10000 & d$yield_part %in% c("grain", "seed", "leaves", "bolls", "flowers") & d$crop != "cabbage")
	d$yield[i] <- NA
	i <- which(d$yield > 100000)
	d$yield[i] <- NA
	i <- which(d$fertilizer_amount > 1000)
	d$fertilizer_amount[i] <- d$N_fertilizer[i] <- d$P_fertilizer[i] <- d$K_fertilizer[i] <- d$S_fertilizer[i] <- NA
	i <- which(d$OM_amount > 100000)
	d$OM_amount[i] <- NA
	i <- which(d$plant_density > 100000)
	d$plant_density[i] <- NA
	i <- which(d$seed_rate == 0 | d$seed_rate > 1000)
	d$seed_rate[i] <- NA

	# Centroids of the districts (GADM 4.1), or of the region if the district is not in GADM
	geo <- data.frame(
		region = c("DODOMA", "DAR ES SALAAM", "DODOMA", "DODOMA", "PWANI", "DODOMA", "MOROGORO", "DODOMA", "MOROGORO", "MOROGORO", "ARUSHA", "ARUSHA", "ARUSHA", "PWANI", "ARUSHA", "KILIMANJARO", "DAR ES SALAAM", "KILIMANJARO", "MBEYA", "MOROGORO", "GEITA", "DAR ES SALAAM", "KILIMANJARO", "MWANZA", "TABORA", "MWANZA", "TANGA", "TANGA", "TANGA", "TANGA", "TANGA", "SONGWE", "TANGA", "TANGA", "DAR ES SALAAM", "DAR ES SALAAM", "TANGA", "MOROGORO", "MBEYA", "MOROGORO", "MOROGORO", "PWANI", "DODOMA", "RUVUMA", "PWANI", "PWANI", "PWANI", "KAGERA", "LINDI", "KAGERA", "SINGIDA", "MTWARA", "RUVUMA", "SHINYANGA", "MARA", "SINGIDA", "MTWARA", "LINDI", "LINDI", "MTWARA", "MTWARA", "LINDI", "MTWARA", "MTWARA", "LINDI", "MTWARA", "SHINYANGA", "MTWARA", "MJINI MAGHARIBI UNGUJA", "NJOMBE", "RUVUMA", "RUVUMA", "IRINGA", "IRINGA", "IRINGA", "MBEYA", "KIGOMA", "KIGOMA", "MBEYA", "SONGWE", "RUKWA", "SINGIDA", "GEITA", "GEITA", "TABORA", "MANYARA", "TABORA", "TABORA", "TABORA", "MARA", "TABORA", "SIMIYU", "GEITA", "MWANZA", "TABORA", "SHINYANGA", "RUKWA", "RUKWA", "KIGOMA", "KATAVI", "RUKWA", "SONGWE", "MBEYA", "MBEYA", "RUKWA", "KATAVI", "KIGOMA", "SIMIYU", "KATAVI", "SHINYANGA", "MWANZA", "GEITA", "SHINYANGA", "MWANZA", "KAGERA", "KAGERA", "KAGERA", "KAGERA", "KAGERA", "KAGERA", "MARA", "GEITA", "MWANZA", "MWANZA", "SIMIYU", "MARA", "MARA", "MANYARA", "KASKAZINI UNGUJA", "KASKAZINI UNGUJA", "KUSINI UNGUJA", "MJINI MAGHARIBI UNGUJA", "KUSINI UNGUJA", "KUSINI PEMBA", "KASKAZINI PEMBA", "KASKAZINI PEMBA"),
		district = c("CHEMBA", "KINONDONI", "KONDOA", "KONDOA URBAN", "MKURANGA", "MPWAPWA", "GAIRO", "KONGWA", "KILOSA", "MOROGORO URBAN", "ARUSHA URBAN", "MERU", "KARATU", "BAGAMOYO", "MONDULI", "ROMBO", "KIGAMBONI", "MWANGA", "CHUNYA", "ULANGA", "BUKOMBE", "TEMEKE", "MOSHI URBAN", "MAGU", "KALIUA", "ILEMELA", "LUSHOTO", "KOROGWE URBAN", "MUHEZA", "KOROGWE RURAL", "TANGA URBAN", "ILEJE", "HANDENI", "HANDENI URBAN", "ILALA", "UBUNGO", "KILINDI", "KILOMBERO", "MBEYA URBAN", "MOROGORO RURAL", "MVOMERO", "KIBAHA URBAN", "DODOMA URBAN", "SONGEA URBAN", "KIBAHA RURAL", "KISARAWE", "RUFIJI", "MULEBA", "LINDI URBAN", "BUKOBA URBAN", "SINGIDA URBAN", "MASASI RURAL", "SONGEA RURAL", "KAHAMA TOWN", "TARIME TOWN", "SINGIDA RURAL", "MTWARA MIKINDANI", "RUANGWA", "KILWA", "MTWARA RURAL", "NANYAMBA TOWN", "NACHINGWEA", "NANYUMBU", "NEWALA", "LINDI RURAL", "TANDAHIMBA", "KAHAMA RURAL", "MASASI URBAN", "MJINI", "MAKETE", "MBINGA", "NYASA", "IRINGA URBAN", "MUFINDI", "MAFINGA TOWN", "MBALALI", "BUHIGWE", "KIGOMA UJIJI URBAN", "MBEYA RURAL", "SONGWE", "SUMBAWANGA RURAL", "IRAMBA", "GEITA", "MBOGWE", "IGUNGA", "BABATI RURAL", "TABORA URBAN", "UYUI", "NZEGA", "MUSOMA RURAL", "SIKONGE", "ITILIMA", "GEITA TOWN", "MWANZA URBAN", "URAMBO", "SHINYANGA RURAL", "NKASI", "", "KASULU RURAL", "MPANDA RURAL", "KALAMBO", "MOMBA", "MOMBA", "BUSOKELO", "SUMBAWANGA URBAN", "MPANDA URBAN", "KIBONDO", "MASWA", "NSIMBO", "USHETU", "MISUNGWI", "NYANG'HWALE", "MSALALA", "KWIMBA", "KARAGWE", "KYERWA", "NGARA", "MISSENYI", "BIHARAMULO", "BUKOBA RURAL", "TARIME", "CHATO", "SENGEREMA", "BUCHOSA", "BUSEGA", "BUTIAMA", "MUSOMA URBAN", "SIMANJIRO", "KASKAZINI A", "KASKAZINI B", "KUSINI", "MAGHARIBI", "KATI", "MKOANI", "WETE", "MICHEWENI"),
		adm1 = c("Dodoma", "Dar es Salaam", "Dodoma", "Dodoma", "Pwani", "Dodoma", "Morogoro", "Dodoma", "Morogoro", "Morogoro", "Arusha", "Arusha", "Arusha", "Pwani", "Arusha", "Kilimanjaro", "Dar es Salaam", "Kilimanjaro", "Mbeya", "Morogoro", "Geita", "Dar es Salaam", "Kilimanjaro", "Mwanza", "Tabora", "Mwanza", "Tanga", "Tanga", "Tanga", "Tanga", "Tanga", "Songwe", "Tanga", "Tanga", "Dar es Salaam", "Dar es Salaam", "Tanga", "Morogoro", "Mbeya", "Morogoro", "Morogoro", "Pwani", "Dodoma", "Ruvuma", "Pwani", "Pwani", "Pwani", "Kagera", "Lindi", "Kagera", "Singida", "Mtwara", "Ruvuma", "Shinyanga", "Mara", "Singida", "Mtwara", "Lindi", "Lindi", "Mtwara", "Mtwara", "Lindi", "Mtwara", "Mtwara", "Lindi", "Mtwara", "Shinyanga", "Mtwara", "Mjini Magharibi", "Njombe", "Ruvuma", "Ruvuma", "Iringa", "Iringa", "Iringa", "Mbeya", "Kigoma", "Kigoma", "Mbeya", "Songwe", "Rukwa", "Singida", "Geita", "Geita", "Tabora", "Manyara", "Tabora", "Tabora", "Tabora", "Mara", "Tabora", "Simiyu", "Geita", "Mwanza", "Tabora", "Shinyanga", "Rukwa", "Rukwa", "Kigoma", "Katavi", "Rukwa", "Songwe", "Songwe", "Mbeya", "Rukwa", "Katavi", "Kigoma", "Simiyu", "Katavi", "Shinyanga", "Mwanza", "Geita", "Shinyanga", "Mwanza", "Kagera", "Kagera", "Kagera", "Kagera", "Kagera", "Kagera", "Mara", "Geita", "Mwanza", "Mwanza", "Simiyu", "Mara", "Mara", "Manyara", "Kaskazini Unguja", "Kaskazini Unguja", "Kusini Unguja", "Mjini Magharibi", "Kusini Unguja", "Kusini Pemba", "Kaskazini Pemba", "Kaskazini Pemba"),
		adm2 = c("Chemba", "Kinondoni", "Kondoa", NA, "Mkuranga", "Mpwapwa", "Gairo", "Kongwa", "Kilosa", "Morogoro Urban", "Arusha Urban", "Meru", "Karatu", "Bagamoyo", "Monduli", "Rombo", NA, "Mwanga", "Chunya", "Ulanga", "Bukombe", "Temeke", "Moshi Urban", "Magu", "Kaliua", "Ilemela", "Lushoto", "Korogwe Town", "Muheza", "Korogwe", "Tanga", "Ileje", "Handeni", "Handeni Town", "Ilala", NA, "Kilindi", "Kilombero", "Mbeya Urban", "Morogoro Rural", "Mvomero", "Kibaha Urban", "Dodoma Urban", "Songea Urban", "Kibaha", "Kisarawe", "Rufiji", "Muleba", "Lindi Urban", "Bukoba Urban", "Singida Urban", "Masasi", "Songea Rural", "Kahama Town", NA, "Singida Rural", "Mtwara Urban", "Ruangwa", "Kilwa", "Mtwara Rural", NA, "Nachingwea", "Nanyumbu", "Newala", "Lindi Rural", "Tandahimba", "Kahama", "Masasi Town", "Mjini", "Makete", "Mbinga", "Nyasa", "Iringa Urban", "Mufindi", "Mafinga Town", "Mbarali", "Buhigwe", "Kigoma Urban", "Mbeya Rural", "Songwe", "Sumbawanga Rural", "Iramba", "Geita", "Mbogwe", "Igunga", "Babati", "Tabora", "Uyui", "Nzega", "Musoma Rural", "Sikonge", "Itilima", "Geita", NA, "Urambo", "Shinyanga Rural", "Nkasi", NA, "Kasulu", "Mpanda Rural", "Kalambo", "Momba", "Momba", NA, "Sumbawanga Urban", "Mpanda Urban", "Kibondo", "Maswa", NA, NA, "Misungwi", "Nyang'hwale", NA, "Kwimba", "Karagwe", "Kyerwa", "Ngara", "Missenyi", "Biharamulo", "Bukoba Rural", "Tarime", "Chato", "Sengerema", NA, "Busega", "Butiama", "Musoma Urban", "Simanjiro", "Kaskazini 'A'", "Kaskazini 'B'", "Kusini", NA, "Kati", "Mkoani", "Wete", "Micheweni"),
		longitude = c(35.6676, 39.1431, 35.9, 35.9223, 39.1587, 36.334, 36.9556, 36.547, 37.0004, 37.6643, 36.6754, 36.9019, 35.4351, 38.4114, 36.227, 37.4907, 39.2634, 37.6425, 33.4283, 36.6142, 31.6062, 39.4079, 37.3425, 33.4022, 31.7332, 32.9808, 38.4414, 38.4783, 38.7654, 38.3058, 39.0239, 33.3439, 38.301, 37.9686, 39.1501, 39.2634, 37.5635, 36.5343, 33.4781, 37.8422, 37.546, 38.9146, 35.792, 35.6201, 38.5524, 38.67, 38.6716, 31.5127, 39.6346, 31.8057, 34.7211, 38.9399, 35.5237, 32.598, 34.0776, 34.9823, 40.1551, 38.9871, 39.0243, 40.0112, 39.1195, 38.3638, 38.4114, 39.2847, 39.4657, 39.5698, 32.3694, 38.8582, 39.2096, 34.1472, 34.9896, 34.995, 35.7095, 35.2728, 35.2452, 34.2342, 29.9539, 29.6666, 33.4138, 32.685, 31.9446, 34.2879, 32.1749, 32.1618, 33.6887, 35.859, 32.7961, 33.2888, 33.0132, 33.5913, 33.0966, 34.4678, 32.1749, 32.8692, 32.1357, 33.0973, 31.0058, 31.3567, 30.4239, 30.6009, 31.5738, 32.3853, 32.3853, 33.7575, 31.6159, 30.9908, 30.9802, 33.7888, 31.323, 32.9368, 33.0121, 32.6056, 32.9368, 33.29, 31.0916, 30.7832, 30.7121, 31.4105, 31.2575, 31.5864, 34.4677, 31.6823, 32.5182, 32.8692, 33.7785, 33.9715, 33.7966, 37.0919, 39.3049, 39.2701, 39.4927, 39.2498, 39.3728, 39.7037, 39.7634, 39.7771),
		latitude = c(-5.2603, -6.7303, -4.744, -5.9292, -7.2729, -6.7627, -6.1806, -6.017, -6.9772, -6.7808, -3.438, -3.3374, -3.5545, -6.3142, -3.4065, -3.0954, -6.8882, -3.7351, -7.7237, -9.0542, -3.7106, -6.9807, -3.3504, -2.6156, -4.9561, -2.4598, -4.5522, -5.1639, -5.1835, -4.9241, -5.1142, -9.4186, -5.5673, -5.4778, -6.9349, -6.8882, -5.5167, -8.2784, -8.8998, -7.1963, -6.5217, -6.6941, -6.1081, -10.6534, -6.8216, -7.2123, -7.9428, -1.9144, -9.9619, -1.3197, -4.8338, -10.8275, -10.44, -3.846, -1.7136, -4.7203, -10.3165, -10.0517, -9.1057, -10.4864, -10.7778, -10.3823, -11.0317, -10.7215, -10.0351, -10.7207, -3.8501, -10.7341, -6.1673, -9.2254, -10.7755, -11.2151, -7.7358, -8.5123, -8.3656, -8.2934, -4.4624, -4.8941, -8.9501, -7.7643, -8.2292, -4.436, -2.87, -3.465, -4.3461, -4.1025, -4.9952, -5.1056, -4.3901, -1.8566, -6.0415, -2.8519, -2.87, -2.3753, -5.278, -3.6313, -7.5541, -7.9514, -4.5067, -5.9448, -8.5266, -8.7669, -8.7669, -8.16, -7.9831, -6.4124, -4.1571, -3.2326, -6.4187, -3.7543, -2.9392, -3.152, -3.7543, -3.0557, -1.7502, -1.2626, -2.6471, -1.1447, -2.7419, -1.4349, -1.3961, -2.845, -2.5996, -2.3753, -2.3921, -1.6857, -1.5252, -4.3185, -5.8583, -5.9799, -6.34, -6.1744, -6.1686, -5.3829, -5.0981, -4.9698),
		geo_uncertainty = c(80147, 18297, 61921, 178861, 41965, 71540, 52063, 61298, 103749, 15931, 13570, 31411, 85516, 83503, 82506, 37802, 73583, 35187, 114578, 136033, 86297, 58218, 6502, 48356, 110923, 27657, 48949, 15238, 36258, 69351, 22209, 52126, 82036, 33608, 21456, 73583, 72993, 175807, 14312, 111356, 97163, 20259, 42823, 25864, 48737, 63102, 97386, 132712, 27429, 7790, 20639, 76291, 137903, 29231, 170980, 44445, 10533, 52293, 111126, 49842, 152597, 93632, 56268, 43966, 67438, 49647, 79514, 27544, 3457, 57626, 72186, 90864, 15094, 79119, 22303, 95843, 45078, 11179, 53187, 122030, 105689, 60846, 79959, 45018, 69846, 75896, 35671, 138892, 66468, 34913, 121624, 90741, 79959, 122487, 66892, 56884, 89831, 161269, 82621, 116074, 84243, 58299, 58299, 172774, 28654, 19946, 97239, 51810, 198069, 146106, 43445, 35506, 146106, 51583, 65276, 41888, 58281, 69959, 69599, 55156, 35375, 61276, 73349, 122487, 34251, 44924, 7906, 125491, 15093, 15605, 18398, 30903, 27448, 15830, 18988, 16238)
	)
	# the current location, or else the location in the previous survey
	region <- ifelse(is.na(rh$hh_a01_1), rh$t0_region, rh$hh_a01_1)
	district <- ifelse(is.na(rh$hh_a02_1), rh$t0_district, rh$hh_a02_1)
	district[is.na(district)] <- ""
	# the quotes in Kaskazini 'A' and 'B' are not readable
	district[grep("^KASKAZINI.*A", district)] <- "KASKAZINI A"
	district[grep("^KASKAZINI.*B", district)] <- "KASKAZINI B"
	dgeo <- geo[match(paste(region, district), paste(geo$region, geo$district)), ]
	dhh <- data.frame(
		hhid = rh$sdd_hhid,
		interview_date = substr(rh$hh_a18, 1, 7),
		adm1 = dgeo$adm1,
		adm2 = dgeo$adm2,
		longitude = dgeo$longitude,
		latitude = dgeo$latitude,
		geo_from_source = FALSE,
		geo_uncertainty = dgeo$geo_uncertainty,
		geo_source = ifelse(is.na(dgeo$adm2), "GADM 4.1, adm1", "GADM 4.1, adm2")
	)
	i4 <- match(rh$y4_hhid, rh4$y4_hhid)
	# Use the (displaced) wave 3 coordinates of households that did not move to another area.
	# They must be in the reported district: within its radius plus 10 km from its centroid.
	i <- match(rh4$hh_a09[i4], rg$y3_hhid)
	same <- rh$hh_tracking_status %in% "HOUSEHOLD FOUND - ORIGINAL LOCATION" & rh4$hh_a11[i4] %in% c("IN SAME DWELLING", "LOCAL TRACKING")
	dist <- terra::distance(as.matrix(dhh[, c("longitude", "latitude")]), as.matrix(rg[i, c("lon_dd_mod", "lat_dd_mod")]), lonlat=TRUE, pairwise=TRUE)
	j <- which(same & dist < (dhh$geo_uncertainty + 10000))
	dhh$longitude[j] <- rg$lon_dd_mod[i[j]]
	dhh$latitude[j] <- rg$lat_dd_mod[i[j]]
	dhh$geo_uncertainty[j] <- ifelse(rh$sdd_rural[j] == "URBAN", 2000, 10000)
	dhh$geo_source[j] <- "doi_10.48529_7vqv-5f71"
	d <- merge(d, dhh, by="hhid", all.x=TRUE)

	d$country <- "Tanzania"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$trial_id <- "1"
	d$survey_year <- 2019L
	d$crop_cut <- FALSE
	d$field_id <- as.character(d$plotnum)
	d$plot_id <- paste(d$hhid, d$plotnum, sep="_")
	d <- d[, !(names(d) %in% c("plotnum", "code", "share", "harvest_kg", "plants", "seed_kg", "OM_kg", "fert_kg", "N_kg", "P_kg", "K_kg", "S_kg"))]
	# e.g. several tree species that are all 'timber'
	i <- duplicated(d) & is.na(d$yield)
	d <- d[!i, ]

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}
