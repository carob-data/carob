# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: seaweed, ambarella, custard apple

## NEW VARIABLES
# slope_class: slope of the plot as a class (flat, gentle slope, steep slope)

carob_script <- function(path) {

"
Tanzania - National Panel Survey 2012-2013, Wave 3

The main objective of the NPS is to provide high-quality household-level data to the Tanzanian government and other stakeholders for monitoring poverty dynamics, tracking the progress of the MKUKUTA II poverty reduction strategy1, and to evaluate the impact of other major, national level government policy initiatives. As an integrated survey covering a number of different socioeconomic factors, it compliments other more narrowly focused survey efforts, such as the Demographic and Health Survey on health, the Integrated Labour Force Survey on labour markets, the Household Budget Survey on expenditure, and the National Sample Census of Agriculture. Secondly, as a panel household survey in which the same households are revisited over time, the NPS allows for the study of poverty and welfare transitions and the determinants of living standard changes.
"

	issues <- "
	The pesticide codes have no labels, and in the first two waves these labels seem to be switched. Therefore only biocide_used is given, not herbicide_used.
	The composition of NPK, Minjingu rock phosphate and other fertilizers is not known. N, P, K and S are NA for plots with these products.
	Yields above 10,000 kg/ha for grain, seed, leaves, flowers and cotton (25 records, the highest is common bean 211,805 kg/ha) and above 100,000 kg/ha for other crops (1) were set to NA. Harvests of 0 kg (151) are also NA.
	Fertilizer amounts above 1,000 kg/ha (19 records), organic matter above 100,000 kg/ha (2), seed rates of 0 or above 1,000 kg/ha (1) were set to NA.
	Yield and other values per ha are NA if the area is smaller than 0.005 ha (93 records, 49 with a yield).
	The state of the harvest (e.g. shelled or not) was not asked.
	Some of the displaced coordinates are not on land.
	There are no coordinates for 3 households (14 records).
	The CSV files have no labels. The codes are those of the first two waves (that have labels) and of 2019-2020; the frequencies of the codes agree.
	The district names (adm2) are as reported. Their spelling varies, and some are not in GADM.
"

	notes <- "
	One record for each household, plot, season and crop. The crops of the long rains and of the short rains are from sections 4A and 4B, and the fruit and other permanent crops, that have no season, from sections 6A and 6B.
	Yield is the harvest divided by the planted area: the size of the plot times the share of the plot that was planted to the crop (1/4, 1/2, 3/4 or all). The harvested area was not used: it is the farmer's estimate and leaves out the area where the crop failed.
	Plot size (field_size) was measured with GPS, or else estimated by the farmer.
	The area of permanent crops was not asked. Yield (harvest of 12 months) and plant_density are only given if the crop was not intercropped, was the only crop on the plot, and had at least 20 plants per ha (328 of 10,250 records).
	Yield is only given if the harvest was finished (67 records were not finished).
	Fertilizer and organic matter are for the plot. The rates are given to all crops on the plot.
	season_constraint is the reason for harvesting less area than was planted, and the cause of losses before the harvest.
	variety_type is the type of seed. Seed of improved varieties that was kept by the farmer is 'improved recycled'.
	The seed rate is only given for grain and seed crops, and for seed measured in kg.
	harvest_date is the last month of the harvest in the long rains of 2012, if it was from March to September. The year of the short rains is not certain.
	The coordinates are the averages of the clusters, displaced by up to 2 km (urban) or 10 km (rural).
	The 101 records without an identified crop ('other', medicinal plants, fence trees, and local names that could not be translated) were removed. Tree species grown for wood are 'timber'; 62 repeated records that this gives on a plot were removed.
	The crop with code 39 is ambarella (embe ng'ong'o), code 97 is soursop (stafeli) and code 203 is java plum (zambarau), after the names given by the farmers.
	This is the third wave of a panel (first: doi:10.48529/hz8s-3489, second: doi:10.48529/jm20-c742). The household numbers differ between the waves.
	MISSING: planting date, harvest moisture.
	NOT PROCESSED: names of varieties (free text, often a color or 'local'), labour, sales, storage, harvested area, value of the harvest, seed purchases, pesticide amounts and types, erosion control, fallow, year of planting of trees, livestock, and the household modules.
"

	uri <- "doi:10.48529/7vqv-5f71"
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
		data_citation = "National Bureau of Statistics. Tanzania - National Panel Survey 2012-2013, Wave 3. World Bank. https://doi.org/10.48529/7vqv-5f71"
	)

	r2 <- read.csv(ff[basename(ff) == "AG_SEC_2A.csv"], na.strings=c("", "NA"))
	r2b <- read.csv(ff[basename(ff) == "AG_SEC_2B.csv"], na.strings=c("", "NA"))
	r3a <- read.csv(ff[basename(ff) == "AG_SEC_3A.csv"], na.strings=c("", "NA"))
	r3b <- read.csv(ff[basename(ff) == "AG_SEC_3B.csv"], na.strings=c("", "NA"))
	r4a <- read.csv(ff[basename(ff) == "AG_SEC_4A.csv"], na.strings=c("", "NA"))
	r4b <- read.csv(ff[basename(ff) == "AG_SEC_4B.csv"], na.strings=c("", "NA"))
	r6a <- read.csv(ff[basename(ff) == "AG_SEC_6A.csv"], na.strings=c("", "NA"))
	r6b <- read.csv(ff[basename(ff) == "AG_SEC_6B.csv"], na.strings=c("", "NA"))
	rh <- read.csv(ff[basename(ff) == "HH_SEC_A.csv"], na.strings=c("", "NA"))
	rg <- read.csv(ff[basename(ff) == "HouseholdGeovars_Y3.csv"], na.strings=c("", "NA"))

	crops <- data.frame(
		code = c(11, 12, 13, 14, 15, 16, 18, 19, 21, 22, 23, 24, 25, 26, 31, 32, 33, 34, 35, 36, 37, 38, 39, 41, 42, 43, 44, 45, 46, 47, 50, 51, 52, 53, 54, 55, 56, 57, 58, 59, 60, 61, 63, 64, 66, 67, 68, 69, 70, 71, 72, 73, 74, 75, 76, 78, 79, 80, 81, 82, 83, 84, 86, 87, 88, 89, 90, 91, 92, 93, 94, 95, 96, 97, 98, 99, 100, 101, 200, 203, 204, 205, 210, 301, 302, 303, 304, 851, 852),
		crop = c("maize", "rice", "sorghum", "pearl millet", "finger millet", "wheat", "pepper", "seaweed", "cassava", "sweetpotato", "potato", "yam", "taro", "onion", "common bean", "cowpea", "mung bean", "pigeon pea", "chickpea", "bambara groundnut", "pea", "malay apple", "ambarella", "sunflower", "sesame", "groundnut", "oil palm", "coconut", "cashew", "soybean", "cotton", "tobacco", "pyrethrum", "sisal", "coffee", "tea", "cocoa", "rubber", "black wattle", "kapok", "sugarcane", "cardamom", "tamarind", "cinnamon", "cloves", "breadfruit", "pomelo", "jackfruit", "passion fruit", "banana", "avocado", "mango", "papaya", "pineapple", "orange", "grape", "mandarin", "guava", "plum", "apple", "pear", "peach", "cabbage", "tomato", "spinach", "carrot", "chili pepper", "amaranth", "pumpkin", "cucumber", "eggplant", "watermelon", "cauliflower", "soursop", "bilimbi", "rambutan", "okra", "lablab", "custard apple", "java plum", "peach", "pomegranate", "date", "baobab", "bamboo", "firewood", "timber", "lime", "lemon"),
		yield_part = c("grain", "grain", "grain", "grain", "grain", "grain", "seed", "leaves", "roots", "tubers", "tubers", "tubers", "tubers", "bulbs", "seed", "seed", "seed", "seed", "seed", "seed", "seed", "fruit", "fruit", "seed", "seed", "seed", "fruit", "fruit", "seed", "seed", "bolls", "leaves", "flowers", "leaves", "seed", "leaves", "seed", "latex", "wood", "fruit", "stems", "fruit", "fruit", "stems", "flowers", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "leaves", "fruit", "leaves", "roots", "fruit", "leaves", "fruit", "fruit", "fruit", "fruit", "flowers", "fruit", "fruit", "fruit", "fruit", "seed", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "stems", "wood", "wood", "fruit", "fruit")
	)
	# Swahili crop names (mostly from 'other, specify') that are more specific than the crop code. Tree species grown for wood are 'timber'.
	crop_names <- data.frame(
		name = c("BINZARI", "CHAINESE", "CHAINIZI", "FENESI", "FIGIRI", "FOROSADI", "HOHO", "KISAMVU", "KUNGU", "KUNGUMINGA", "KWEME", "LIMAO", "MABOGA", "MAFURISI", "MAFYULISI", "MAFYURISI", "MAGIMBI", "MAJANI YA BOGA", "MAJANI YA MABOGA", "MANJANO", "MASTAFELI", "MASTAFERI", "MATAKAFELI", "MATEMBELE", "MATIKITI", "MIANZI", "MIBOYO", "MIDORIANI", "MIFURISI", "MIHOGO MPIRA", "MIJOHORO", "MIKARAFUU", "MIKARATUSI", "MIRONGE", "MISTAFEL", "MISTAFELI", "MISTAFERI", "MISTAFLI", "MISTAKAFELI", "MITIKI", "MIVINJE", "MJOHORO", "MKUNGU", "MNAVU", "MNINGA", "MSITAFERI", "MSTAFELI", "MSTAFERI", "NGOGWE", "NGWARA", "NYANYA CHUNGU", "NYANYA MSHUMAA", "NYANYACHUNGU", "PASION", "SITAFELI", "SKUMA", "SOROFAJI", "STAFELI", "STAFERI", "STAKAFELI", "SUKUMA", "SUKUMA WIKI", "SUKUMAWIKI", "TEMBELE", "TIKITI", "TOPETOPE", "UKWAJU", "VITUNGUU SAUMU", "ZAMBARAU"),
		crop = c("turmeric", "chinese cabbage", "chinese cabbage", "jackfruit", "carinata", "mulberry", "bell pepper", "cassava leaves", "indian almond", "nutmeg", "oyster nut", "lemon", "pumpkin", "peach", "peach", "peach", "taro", "pumpkin leaves", "pumpkin leaves", "turmeric", "soursop", "soursop", "soursop", "sweetpotato", "watermelon", "bamboo", "baobab", "durian", "peach", "cassava", "timber", "cloves", "eucalyptus", "moringa", "soursop", "soursop", "soursop", "soursop", "soursop", "teak", "timber", "timber", "indian almond", "african nightshade", "timber", "soursop", "soursop", "soursop", "african eggplant", "lablab", "african eggplant", "tomato", "african eggplant", "passion fruit", "soursop", "kale", "mulberry", "soursop", "soursop", "soursop", "kale", "kale", "kale", "sweetpotato", "watermelon", "custard apple", "tamarind", "garlic", "java plum"),
		yield_part = c("rhizome", "leaves", "leaves", "fruit", "leaves", "fruit", "fruit", "leaves", "seed", "seed", "seed", "fruit", "fruit", "fruit", "fruit", "fruit", "tubers", "leaves", "leaves", "rhizome", "fruit", "fruit", "fruit", "leaves", "fruit", "stems", "fruit", "fruit", "fruit", "roots", "wood", "flowers", "wood", "leaves", "fruit", "fruit", "fruit", "fruit", "fruit", "wood", "wood", "wood", "seed", "leaves", "wood", "fruit", "fruit", "fruit", "fruit", "seed", "fruit", "fruit", "fruit", "fruit", "fruit", "leaves", "fruit", "fruit", "fruit", "fruit", "leaves", "leaves", "leaves", "leaves", "fruit", "fruit", "fruit", "bulbs", "fruit")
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
	darea <- data.frame(
		hhid = c(r2$y3_hhid, r2b$y3_hhid),
		plotnum = c(r2$plotnum, r2b$plotnum),
		gps = c(r2$ag2a_09, r2b$ag2b_20),
		farmer = c(r2$ag2a_04, r2b$ag2b_15)
	)
	darea <- darea[!is.na(darea$plotnum) & darea$plotnum != "", ]
	i <- which(darea$gps > 0)
	darea$field_size <- darea$farmer * 0.40468564224
	darea$field_size[i] <- darea$gps[i] * 0.40468564224
	darea$field_size[which(darea$field_size == 0)] <- NA

	# long rains (a) and short rains (b) have the same questions
	names(r3b) <- sub("^ag3b_", "ag3a_", names(r3b))
	r3a$season <- "long rains"
	r3b$season <- "short rains"
	v <- c("y3_hhid", "plotnum", "season", "ag3a_10", "ag3a_17", "ag3a_18", "ag3a_19", "ag3a_20", "ag3a_21", "ag3a_25", "ag3a_41", "ag3a_42", "ag3a_47", "ag3a_48", "ag3a_49", "ag3a_54", "ag3a_55", "ag3a_56", "ag3a_60")
	r3 <- rbind(r3a[, v], r3b[, v])
	r3 <- r3[!is.na(r3$plotnum) & r3$plotnum != "", ]
	# codes 8 and 9 are other fertilizers
	f1 <- pmin(r3$ag3a_48, 8)
	f2 <- pmin(r3$ag3a_55, 8)
	f1[r3$ag3a_47 == 1 & is.na(f1)] <- 8
	# the second fertilizer
	used2 <- r3$ag3a_54 %in% 1
	f2[!used2] <- NA
	f2[used2 & is.na(f2)] <- 8
	kg2 <- r3$ag3a_56
	kg2[!used2] <- 0
	dplot <- data.frame(
		hhid = r3$y3_hhid,
		plotnum = r3$plotnum,
		season = r3$season,
		soil_texture = c("sand", "loam", "clay", NA)[r3$ag3a_10],
		slope_class = c("flat", "flat", "gentle slope", "steep slope")[r3$ag3a_17],
		land_tenure = c("owned", "used free of charge", "rented in", "shared rent", "shared ownership")[r3$ag3a_25],
		irrigated = r3$ag3a_18 == 1,
		irrigation_method = c("flood", "sprinkler", "drip", "manual", "manual", NA, NA)[r3$ag3a_19],
		irrigation_lifting = c("gravity", "manual", "manual pump", "motorized pump", NA)[r3$ag3a_20],
		irrigation_source = c("groundwater", "groundwater", "pond", "river", NA)[r3$ag3a_21],
		OM_used = r3$ag3a_41 == 1,
		OM_kg = ifelse(r3$ag3a_41 == 2, 0, r3$ag3a_42),
		fertilizer_used = r3$ag3a_47 == 1,
		fertilizer_type = ifelse(is.na(f2) | f1 == f2, fert$type[f1], paste(fert$type[f1], fert$type[f2], sep=";")),
		fert_kg = r3$ag3a_49 + kg2,
		N_kg = r3$ag3a_49 * fert$N[f1] / 100 + ifelse(used2, kg2 * fert$N[f2] / 100, 0),
		P_kg = r3$ag3a_49 * fert$P[f1] / 100 + ifelse(used2, kg2 * fert$P[f2] / 100, 0),
		K_kg = r3$ag3a_49 * fert$K[f1] / 100 + ifelse(used2, kg2 * fert$K[f2] / 100, 0),
		S_kg = r3$ag3a_49 * fert$S[f1] / 100 + ifelse(used2, kg2 * fert$S[f2] / 100, 0),
		biocide_used = r3$ag3a_60 == 1
	)
	i <- which(!dplot$fertilizer_used)
	dplot$fertilizer_type[i] <- "none"
	dplot$fert_kg[i] <- dplot$N_kg[i] <- dplot$P_kg[i] <- dplot$K_kg[i] <- dplot$S_kg[i] <- 0
	# the plots are described once: use the soil, slope and tenure of the long rains if they are not given for the short rains
	i <- match(paste(dplot$hhid, dplot$plotnum), paste(dplot$hhid, dplot$plotnum)[dplot$season == "long rains"])
	for (v in c("soil_texture", "slope_class", "land_tenure")) {
		dplot[[v]] <- ifelse(is.na(dplot[[v]]), dplot[[v]][dplot$season == "long rains"][i], dplot[[v]])
	}

	names(r4b) <- sub("^ag4b_", "ag4a_", names(r4b))
	r4a$season <- "long rains"
	r4b$season <- "short rains"
	v <- c("y3_hhid", "plotnum", "season", "zaocode", "zaoname", "ag4a_19", "ag4a_01", "ag4a_02", "ag4a_04", "ag4a_22", "ag4a_23", "ag4a_24_2", "ag4a_25", "ag4a_28", "ag4a_17", "ag4a_18", "ag4a_08", "ag4a_10_1", "ag4a_10_2")
	r4 <- rbind(r4a[, v], r4b[, v])
	r4 <- r4[!is.na(r4$zaocode), ]
	# the reason for a smaller harvested than planted area, and the cause of losses before the harvest
	less <- c("drought", "weather-related", "fire", "pests", "wild animals", "theft", "disease", "other", "other")[r4$ag4a_23]
	loss <- c("birds", "wild animals", "pests", "disease", "theft", "other")[r4$ag4a_18]
	constraint <- ifelse(is.na(loss) | less == loss, less, paste(less, loss, sep=";"))
	constraint[is.na(less)] <- loss[is.na(less)]
	constraint[is.na(constraint) & r4$ag4a_22 == 2 & r4$ag4a_17 == 2] <- "none"
	# only harvests in March to September are certain to be in the reported year of the long rains (2012); the year of the short rains is not known
	month <- r4$ag4a_24_2
	month[!(month %in% 3:9 & r4$season == "long rains")] <- NA
	dannual <- data.frame(
		hhid = r4$y3_hhid,
		plotnum = r4$plotnum,
		season = r4$season,
		code = r4$zaocode,
		name = toupper(trimws(r4$zaoname)),
		variety_type = c("improved", "local", "improved recycled", NA)[r4$ag4a_08],
		share = ifelse(r4$ag4a_01 == 1, 1, c(0.25, 0.5, 0.75)[r4$ag4a_02]),
		intercropped = r4$ag4a_04 == 1,
		harvest_date = ifelse(is.na(month), NA, sprintf("2012-%02d", month)),
		season_constraint = constraint,
		harvest_kg = ifelse(r4$ag4a_25 == 1, r4$ag4a_28, NA),
		seed_kg = ifelse(r4$ag4a_10_2 == 1, r4$ag4a_10_1, NA)
	)

	r6a$name <- r6a$ag6a_01
	r6b$name <- r6b$zaoname
	names(r6b) <- sub("^ag6b_", "ag6a_", names(r6b))
	# fruit crops (a) and other permanent crops (b)
	v <- c("y3_hhid", "plotnum", "zaocode", "name", "ag6a_02", "ag6a_05", "ag6a_09")
	r6 <- rbind(r6a[, v], r6b[, v])
	r6 <- r6[!is.na(r6$zaocode), ]
	dperm <- data.frame(
		hhid = r6$y3_hhid,
		plotnum = r6$plotnum,
		season = NA_character_,
		code = r6$zaocode,
		name = toupper(trimws(r6$name)),
		intercropped = r6$ag6a_05 == 1,
		plants = r6$ag6a_02,
		harvest_kg = r6$ag6a_09
	)
	d <- carobiner::bindr(dannual, dperm)

	i <- match(d$code, crops$code)
	d$crop <- crops$crop[i]
	d$yield_part <- crops$yield_part[i]
	i <- match(d$name, crop_names$name)
	d$crop <- ifelse(is.na(i), d$crop, crop_names$crop[i])
	d$yield_part <- ifelse(is.na(i), d$yield_part, crop_names$yield_part[i])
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

	i <- match(rh$y3_hhid, rg$y3_hhid)
	dhh <- data.frame(
		hhid = rh$y3_hhid,
		interview_date = sprintf("%d-%02d", rh$hh_a18_3, rh$hh_a18_2),
		adm1 = tools::toTitleCase(tolower(rh$hh_a01_2)),
		adm2 = tools::toTitleCase(tolower(rh$hh_a02_2)),
		longitude = rg$lon_dd_mod[i],
		latitude = rg$lat_dd_mod[i],
		elevation = rg$soil01[i],
		geo_from_source = TRUE,
		# the code 0 is urban: all households in Dar es Salaam have it
		geo_uncertainty = ifelse(rh$y3_rural == 0, 2000, 10000)
	)
	dhh$adm1[dhh$adm1 == "Dar Es Salaam"] <- "Dar es Salaam"
	d <- merge(d, dhh, by="hhid", all.x=TRUE)

	d$country <- "Tanzania"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$trial_id <- "1"
	d$survey_year <- 2012L
	d$crop_cut <- FALSE
	d$field_id <- as.character(d$plotnum)
	d$plot_id <- paste(d$hhid, d$plotnum, sep="_")
	d <- d[, !(names(d) %in% c("plotnum", "code", "name", "share", "harvest_kg", "plants", "seed_kg", "OM_kg", "fert_kg", "N_kg", "P_kg", "K_kg", "S_kg"))]
	# e.g. several tree species that are all 'timber'
	i <- duplicated(d) & is.na(d$yield)
	d <- d[!i, ]

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}
