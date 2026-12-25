# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: custard apple

## NEW VARIABLES
# slope_class: slope of the plot as a class (flat, gentle slope, steep slope)

carob_script <- function(path) {

"
Tanzania - National Panel Survey 2014-2015, Wave 4 - Extended Panel

The main objective of the NPS is to provide high-quality household-level data to the Tanzanian government and other stakeholders for monitoring poverty dynamics, tracking the progress of the Five Year Development Plan (FYDP) II poverty reduction strategy and its predecessor plans, and evaluating the impact of other major, national-level government policy initiatives. As an integrated survey covering a number of different socioeconomic factors, it compliments other more narrowly focused survey efforts, such as the Demographic and Health Survey (DHS) on health, the Integrated Labour Force Survey (ILFS) on labour markets, the Household Budget Survey (HBS) on expenditure, and the National Sample Census of Agriculture (NSCA). Secondly, as a panel household survey in which the same households are revisited over time, the NPS allows for the study of poverty and welfare transitions and the determinants of living standard changes.
"

	issues <- "
	The composition of NPK, Minjingu rock phosphate and other fertilizers is not known. N, P, K and S are NA for plots with these products.
	A third fertilizer was used on 8 plots, but its type and amount are not in the data. The fertilizer amounts and nutrients of these plots are NA.
	Yields above 10,000 kg/ha for grain, seed, leaves, flowers and cotton (4 records, the highest is maize 46,703 kg/ha) and above 100,000 kg/ha for other crops (0) were set to NA. Harvests of 0 kg (35) are also NA.
	Fertilizer amounts above 1,000 kg/ha (5 records), seed rates of 0 or above 1,000 kg/ha (1), more than 100,000 plants per ha (4) were set to NA.
	Yield and other values per ha are NA if the area is smaller than 0.005 ha (4 records, 4 with a yield).
	The state of the harvest (e.g. shelled or not) was not asked.
	The land tenure codes have no labels in the data. They were derived from the same plots in the 2019-2020 survey, that has labels.
	The CSV files have no labels. The codes are those of the first two waves (that have labels) and of 2019-2020; the frequencies of the codes agree.
"

	notes <- "
	One record for each household, plot, season and crop. The crops of the long rains and of the short rains are from sections 4A and 4B, and the fruit and other permanent crops, that have no season, from sections 6A and 6B.
	Yield is the harvest divided by the planted area: the size of the plot times the share of the plot that was planted to the crop (1/4, 1/2, 3/4 or all). The harvested area was not used: it is the farmer's estimate and leaves out the area where the crop failed.
	Plot size (field_size) was measured with GPS, or else estimated by the farmer.
	The area of permanent crops was not asked. Yield (harvest of 12 months) and plant_density are only given if the crop was not intercropped, was the only crop on the plot, and had at least 20 plants per ha (59 of 1,788 records).
	Yield is only given if the harvest was finished (23 records were not finished).
	Fertilizer and organic matter are for the plot. The rates are given to all crops on the plot.
	season_constraint is the reason for harvesting less area than was planted, and the cause of losses before the harvest.
	variety_type is the type of seed. Seed of improved varieties that was kept by the farmer is 'improved recycled'.
	The seed rate is only given for grain and seed crops, and for seed measured in kg.
	land_tenure is 'owned' for plots that were inherited, purchased or received as a gift.
	harvest_date is the last month of the harvest in the long rains of 2014, if it was from March to September. The year of the short rains is not certain.
	This release has no coordinates. For 794 of the 989 households the displaced coordinates of the 2012-2013 survey (doi:10.48529/7vqv-5f71) were used, because they did not move to another area. The others have the centroid of their district.
	The 23 records without an identified crop ('other', medicinal plants, fence trees, and local names that could not be translated) were removed. Tree species grown for wood are 'timber'; 1 repeated record that this gives on a plot was removed.
	The crop with code 39 is ambarella (embe ng'ong'o), code 97 is soursop (stafeli) and code 203 is java plum (zambarau), after the names given by the farmers.
	These are households of the first three waves of the panel. None of them are in the main release of 2014-2015 (doi:10.48529/y3qj-d018).
	MISSING: planting date, harvest moisture.
	NOT PROCESSED: names of varieties (free text, often a color or 'local'), labour, sales, storage, harvested area, value of the harvest, seed purchases, pesticide amounts and types, erosion control, fallow, year of planting of trees, livestock, and the household modules.
"

	uri <- "doi:10.48529/hd8h-s870"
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
		data_citation = "National Bureau of Statistics. Tanzania - National Panel Survey 2014-2015, Wave 4 - Extended Panel. World Bank. https://doi.org/10.48529/hd8h-s870"
	)

	r2 <- read.csv(ff[basename(ff) == "ag_sec_2a.csv"], na.strings=c("", "NA"))
	r2b <- read.csv(ff[basename(ff) == "ag_sec_2b.csv"], na.strings=c("", "NA"))
	r3a <- read.csv(ff[basename(ff) == "ag_sec_3a.csv"], na.strings=c("", "NA"))
	r3b <- read.csv(ff[basename(ff) == "ag_sec_3b.csv"], na.strings=c("", "NA"))
	r4a <- read.csv(ff[basename(ff) == "ag_sec_4a.csv"], na.strings=c("", "NA"))
	r4b <- read.csv(ff[basename(ff) == "ag_sec_4b.csv"], na.strings=c("", "NA"))
	r6a <- read.csv(ff[basename(ff) == "ag_sec_6a.csv"], na.strings=c("", "NA"))
	r6b <- read.csv(ff[basename(ff) == "ag_sec_6b.csv"], na.strings=c("", "NA"))
	rh <- read.csv(ff[basename(ff) == "hh_sec_a.csv"], na.strings=c("", "NA"))
	# The coordinates of these households are not in this dataset, but most of them live where they were interviewed in 2012-2013 (wave 3).
	f3 <- carobiner::get_data("doi:10.48529/7vqv-5f71", path, group, protocol = "LSMS")
	if (is.null(f3)) return(TRUE)
	rg <- read.csv(f3[basename(f3) == "HouseholdGeovars_Y3.csv"], na.strings=c("", "NA"))

	crops <- data.frame(
		code = c(11, 12, 13, 14, 15, 16, 18, 21, 22, 23, 24, 25, 26, 31, 32, 33, 34, 35, 36, 37, 38, 41, 42, 43, 44, 45, 46, 47, 50, 51, 52, 53, 54, 55, 57, 60, 61, 63, 64, 66, 69, 70, 71, 72, 73, 74, 75, 76, 78, 79, 80, 81, 82, 83, 84, 87, 88, 91, 92, 93, 94, 95, 100, 200, 203, 204, 301, 303, 304, 851, 852),
		crop = c("maize", "rice", "sorghum", "pearl millet", "finger millet", "wheat", "pepper", "cassava", "sweetpotato", "potato", "yam", "taro", "onion", "common bean", "cowpea", "mung bean", "pigeon pea", "chickpea", "bambara groundnut", "pea", "malay apple", "sunflower", "sesame", "groundnut", "oil palm", "coconut", "cashew", "soybean", "cotton", "tobacco", "pyrethrum", "sisal", "coffee", "tea", "rubber", "sugarcane", "cardamom", "tamarind", "cinnamon", "cloves", "jackfruit", "passion fruit", "banana", "avocado", "mango", "papaya", "pineapple", "orange", "grape", "mandarin", "guava", "plum", "apple", "pear", "peach", "tomato", "spinach", "amaranth", "pumpkin", "cucumber", "eggplant", "watermelon", "okra", "custard apple", "java plum", "peach", "baobab", "firewood", "timber", "lime", "lemon"),
		yield_part = c("grain", "grain", "grain", "grain", "grain", "grain", "seed", "roots", "tubers", "tubers", "tubers", "tubers", "bulbs", "seed", "seed", "seed", "seed", "seed", "seed", "seed", "fruit", "seed", "seed", "seed", "fruit", "fruit", "seed", "seed", "bolls", "leaves", "flowers", "leaves", "seed", "leaves", "latex", "stems", "fruit", "fruit", "stems", "flowers", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "leaves", "leaves", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "wood", "wood", "fruit", "fruit")
	)
	# Swahili crop names (mostly from 'other, specify') that are more specific than the crop code. Tree species grown for wood are 'timber'.
	crop_names <- data.frame(
		name = c("FURSADI", "KWEME", "MASTAFELI", "MASTAFERI", "MATEMBELE", "MATIKITI", "MCHAICHAI", "MIBOYO", "MIDODOKI", "MIJOORO", "MIKARATUSI", "MISTAFELI", "MISTAFERI", "MITIKI", "MKUNAZI", "MKWEME", "MSTAFELI", "MSTAFERI", "STAFARI", "STAFELI", "STAFERI"),
		crop = c("mulberry", "oyster nut", "soursop", "soursop", "sweetpotato", "watermelon", "lemon grass", "baobab", "luffa", "timber", "eucalyptus", "soursop", "soursop", "teak", "indian jujube", "oyster nut", "soursop", "soursop", "soursop", "soursop", "soursop"),
		yield_part = c("fruit", "seed", "fruit", "fruit", "leaves", "fruit", "leaves", "fruit", "fruit", "wood", "wood", "fruit", "fruit", "wood", "fruit", "seed", "fruit", "fruit", "fruit", "fruit", "fruit")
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
		hhid = c(r2$y4_hhid, r2b$y4_hhid),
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
	v <- c("y4_hhid", "plotnum", "season", "ag3a_10", "ag3a_17", "ag3a_18", "ag3a_19", "ag3a_20", "ag3a_21", "ag3a_25", "ag3a_41", "ag3a_42", "ag3a_47", "ag3a_48", "ag3a_49", "ag3a_54", "ag3a_55", "ag3a_56", "ag3a_59a", "ag3a_60", "ag3a_65a")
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
		hhid = r3$y4_hhid,
		plotnum = r3$plotnum,
		season = r3$season,
		soil_texture = c("sand", "loam", "clay", NA)[r3$ag3a_10],
		slope_class = c("flat", "flat", "gentle slope", "steep slope")[r3$ag3a_17],
		land_tenure = c("owned", "owned", "borrowed", "allocated by the village", "owned", "used free of charge", "rented in", "shared rent", "shared ownership", "squatting", NA)[r3$ag3a_25],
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
		herbicide_used = r3$ag3a_60 == 1,
		biocide_used = r3$ag3a_60 == 1 | r3$ag3a_65a == 1
	)
	i <- which(!dplot$fertilizer_used)
	dplot$fertilizer_type[i] <- "none"
	dplot$fert_kg[i] <- dplot$N_kg[i] <- dplot$P_kg[i] <- dplot$K_kg[i] <- dplot$S_kg[i] <- 0
	# a third fertilizer was used, but its type and amount are not known
	i <- which(r3$ag3a_59a == 1)
	dplot$fert_kg[i] <- dplot$N_kg[i] <- dplot$P_kg[i] <- dplot$K_kg[i] <- dplot$S_kg[i] <- NA
	# the plots are described once: use the soil, slope and tenure of the long rains if they are not given for the short rains
	i <- match(paste(dplot$hhid, dplot$plotnum), paste(dplot$hhid, dplot$plotnum)[dplot$season == "long rains"])
	for (v in c("soil_texture", "slope_class", "land_tenure")) {
		dplot[[v]] <- ifelse(is.na(dplot[[v]]), dplot[[v]][dplot$season == "long rains"][i], dplot[[v]])
	}

	names(r4b) <- sub("^ag4b_", "ag4a_", names(r4b))
	r4a$season <- "long rains"
	r4b$season <- "short rains"
	v <- c("y4_hhid", "plotnum", "season", "zaocode", "zaoname", "ag4a_19", "ag4a_01", "ag4a_02", "ag4a_04", "ag4a_22", "ag4a_23", "ag4a_24_2", "ag4a_25", "ag4a_28", "ag4a_17", "ag4a_18", "ag4a_08", "ag4a_10_1", "ag4a_10_2")
	r4 <- rbind(r4a[, v], r4b[, v])
	r4 <- r4[!is.na(r4$zaocode), ]
	# the reason for a smaller harvested than planted area, and the cause of losses before the harvest
	less <- c("drought", "weather-related", "fire", "pests", "wild animals", "theft", "disease", "other", "other")[r4$ag4a_23]
	loss <- c("birds", "wild animals", "pests", "disease", "theft", "other")[r4$ag4a_18]
	constraint <- ifelse(is.na(loss) | less == loss, less, paste(less, loss, sep=";"))
	constraint[is.na(less)] <- loss[is.na(less)]
	constraint[is.na(constraint) & r4$ag4a_22 == 2 & r4$ag4a_17 == 2] <- "none"
	# only harvests in March to September are certain to be in the reported year of the long rains (2014); the year of the short rains is not known
	month <- r4$ag4a_24_2
	month[!(month %in% 3:9 & r4$season == "long rains")] <- NA
	dannual <- data.frame(
		hhid = r4$y4_hhid,
		plotnum = r4$plotnum,
		season = r4$season,
		code = r4$zaocode,
		name = toupper(trimws(r4$zaoname)),
		variety_type = c("improved", "local", "improved recycled", NA)[r4$ag4a_08],
		share = ifelse(r4$ag4a_01 == 1, 1, c(0.25, 0.5, 0.75)[r4$ag4a_02]),
		intercropped = r4$ag4a_04 == 1,
		harvest_date = ifelse(is.na(month), NA, sprintf("2014-%02d", month)),
		season_constraint = constraint,
		harvest_kg = ifelse(r4$ag4a_25 == 1, r4$ag4a_28, NA),
		seed_kg = ifelse(r4$ag4a_10_2 == 1, r4$ag4a_10_1, NA)
	)

	r6a$name <- r6a$ag6a_01
	r6b$name <- r6b$zaoname
	names(r6b) <- sub("^ag6b_", "ag6a_", names(r6b))
	# fruit crops (a) and other permanent crops (b)
	v <- c("y4_hhid", "plotnum", "zaocode", "name", "ag6a_02", "ag6a_05", "ag6a_09")
	r6 <- rbind(r6a[, v], r6b[, v])
	r6 <- r6[!is.na(r6$zaocode), ]
	dperm <- data.frame(
		hhid = r6$y4_hhid,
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

	# Centroids of the districts (GADM 4.1), or of the region if the district is not in GADM
	geo <- data.frame(
		region = c("ARUSHA", "ARUSHA", "ARUSHA", "ARUSHA", "DAR ES SALAAM", "DAR ES SALAAM", "DAR ES SALAAM", "DODOMA", "DODOMA", "DODOMA", "GEITA", "GEITA", "GEITA", "GEITA", "GEITA", "IRINGA", "IRINGA", "IRINGA", "IRINGA", "IRINGA", "KAGERA", "KAGERA", "KAGERA", "KAGERA", "KAGERA", "KAGERA", "KAGERA", "KAGERA", "KASKAZINI PEMBA", "KASKAZINI PEMBA", "KASKAZINI UNGUJA", "KATAVI", "KIGOMA", "KILIMANJARO", "KILIMANJARO", "KILIMANJARO", "KUSINI PEMBA", "KUSINI UNGUJA", "LINDI", "LINDI", "LINDI", "LINDI", "LINDI", "LINDI", "MANYARA", "MANYARA", "MARA", "MARA", "MARA", "MARA", "MBEYA", "MBEYA", "MBEYA", "MBEYA", "MBEYA", "MJINI MAGHARIBI", "MJINI MAGHARIBI", "MOROGORO", "MOROGORO", "MOROGORO", "MOROGORO", "MOROGORO", "MOROGORO", "MOROGORO", "MTWARA", "MTWARA", "MTWARA", "MTWARA", "MTWARA", "MTWARA", "MTWARA", "MTWARA", "MTWARA", "MTWARA", "MTWARA", "MWANZA", "MWANZA", "MWANZA", "MWANZA", "MWANZA", "MWANZA", "MWANZA", "MWANZA", "NJOMBE", "NJOMBE", "NJOMBE", "PWANI", "PWANI", "PWANI", "PWANI", "PWANI", "RUKWA", "RUKWA", "RUVUMA", "RUVUMA", "RUVUMA", "RUVUMA", "RUVUMA", "RUVUMA", "RUVUMA", "RUVUMA", "SHINYANGA", "SHINYANGA", "SHINYANGA", "SHINYANGA", "SHINYANGA", "SIMIYU", "SIMIYU", "SINGIDA", "TABORA", "TABORA", "TABORA", "TABORA", "TABORA", "TANGA", "TANGA", "TANGA", "TANGA", "TANGA", "TANGA", "TANGA"),
		district = c("ARUSHA MJINI", "KARATU", "MERU", "MONDULI", "ILALA", "KINONDONI", "TEMEKE", "DODOMA MJINI", "KONDOA", "MPWAPWA", "BUKOMBE", "CHATO", "GEITA", "MBOGWE", "NYANG'HWALE", "IRINGA MJINI", "IRINGA MJINI1", "MAFINGA", "MFINDI", "MUFINDI", "BUKOBA MJINI", "BUKOBA VIJIJINI", "KARAGWE", "KARAGWE VIJIJINI", "KYERWA", "MISENYI", "MISSENYI", "MULEBA", "MICHEWENI", "WETE", "KASKAZINI A", "MPANDA MJINI", "KASULU VIJIJINI", "MOSHI MJINI", "MWANGA", "ROMBO", "MKOANI", "KATI", "KILWA", "LINDI MANISPAA", "LINDI MJINI", "LINDI VIJIJINI", "NACHINGWEA", "RUANGWA", "BABATI VIJIJINI", "SIMANJIRO", "BUTIAMA", "MUSOMA MJINI", "MUSOMA VIJIJINI", "TARIME", "CHUNYA", "KYELA", "MBEYA MJINI", "MBEYA VIJIJINI", "MOMBA", "MAGHARIBI", "MJINI", "KILOMBERO", "KILOSA", "MOROGORO", "MOROGORO MJINI", "MOROGORO URBAN", "MOROGORO VIJIJINI", "MVOMERO", "MASASI", "MASASI (M)", "MASASI MJINI", "MASASI TC", "MASASI VIJIJINI", "MIKINDANI", "MTWARA MIKINDANI", "MTWARA VIJIJINI", "NANYUMBU", "NEWALA", "TANDAHIMBA", "GEITA", "ILEMELA", "KWIMBA", "MAGU", "MISUNGWI", "NYAMAGANA", "SENGEREMA", "UKEREWE", "LUDEWA", "MAKETE", "NJOMBE MJINI", "BAGAMOYO", "KIBAHA", "KIBAHA RURAL", "MKURANGA", "RUFIJI", "NKASI", "SUMBAWANGA MJINI", "MBINGA", "MBINGA (NYASA)", "MBINGA NYASA", "MBINGA(NYASA)", "NYASA", "SONGEA (V)", "SONGEA MJINI", "SONGEA VIJIJINI", "KAHAMA", "KAHAMA MJINI", "KAHAMA VIJIJINI", "KAHAMA VIJIJINI/USHETU", "USHETU KAHAMA", "ITILIMA", "MASWA", "IRAMBA", "IGUNGA", "NZEGA", "SIKONGE", "TABORA MJINI", "UYUI", "HANDENI", "KOROGWE", "LUSHOTO", "LUSHOTO (BUMBULI)", "MUHEZA", "PANGANI", "TANGA MJINI"),
		adm1 = c("Arusha", "Arusha", "Arusha", "Arusha", "Dar es Salaam", "Dar es Salaam", "Dar es Salaam", "Dodoma", "Dodoma", "Dodoma", "Geita", "Geita", "Geita", "Geita", "Geita", "Iringa", "Iringa", "Iringa", "Iringa", "Iringa", "Kagera", "Kagera", "Kagera", "Kagera", "Kagera", "Kagera", "Kagera", "Kagera", "Kaskazini Pemba", "Kaskazini Pemba", "Kaskazini Unguja", "Katavi", "Kigoma", "Kilimanjaro", "Kilimanjaro", "Kilimanjaro", "Kusini Pemba", "Kusini Unguja", "Lindi", "Lindi", "Lindi", "Lindi", "Lindi", "Lindi", "Manyara", "Manyara", "Mara", "Mara", "Mara", "Mara", "Mbeya", "Mbeya", "Mbeya", "Mbeya", "Songwe", "Mjini Magharibi", "Mjini Magharibi", "Morogoro", "Morogoro", "Morogoro", "Morogoro", "Morogoro", "Morogoro", "Morogoro", "Mtwara", "Mtwara", "Mtwara", "Mtwara", "Mtwara", "Mtwara", "Mtwara", "Mtwara", "Mtwara", "Mtwara", "Mtwara", "Geita", "Mwanza", "Mwanza", "Mwanza", "Mwanza", "Mwanza", "Mwanza", "Mwanza", "Njombe", "Njombe", "Njombe", "Pwani", "Pwani", "Pwani", "Pwani", "Pwani", "Rukwa", "Rukwa", "Ruvuma", "Ruvuma", "Ruvuma", "Ruvuma", "Ruvuma", "Ruvuma", "Ruvuma", "Ruvuma", "Shinyanga", "Shinyanga", "Shinyanga", "Shinyanga", "Shinyanga", "Simiyu", "Simiyu", "Singida", "Tabora", "Tabora", "Tabora", "Tabora", "Tabora", "Tanga", "Tanga", "Tanga", "Tanga", "Tanga", "Tanga", "Tanga"),
		adm2 = c("Arusha Urban", "Karatu", "Meru", "Monduli", "Ilala", "Kinondoni", "Temeke", "Dodoma Urban", "Kondoa", "Mpwapwa", "Bukombe", "Chato", "Geita", "Mbogwe", "Nyang'hwale", "Iringa Urban", "Iringa Urban", "Mafinga Town", "Mufindi", "Mufindi", "Bukoba Urban", "Bukoba Rural", "Karagwe", "Karagwe", "Kyerwa", "Missenyi", "Missenyi", "Muleba", "Micheweni", "Wete", "Kaskazini 'A'", "Mpanda Urban", "Kasulu", "Moshi Urban", "Mwanga", "Rombo", "Mkoani", "Kati", "Kilwa", "Lindi Urban", "Lindi Urban", "Lindi Rural", "Nachingwea", "Ruangwa", "Babati", "Simanjiro", "Butiama", "Musoma Urban", "Musoma Rural", "Tarime", "Chunya", "Kyela", "Mbeya Urban", "Mbeya Rural", "Momba", NA, "Mjini", "Kilombero", "Kilosa", NA, "Morogoro Urban", "Morogoro Urban", "Morogoro Rural", "Mvomero", "Masasi", "Masasi Town", "Masasi Town", "Masasi Town", "Masasi", "Mtwara Urban", "Mtwara Urban", "Mtwara Rural", "Nanyumbu", "Newala", "Tandahimba", "Geita", "Ilemela", "Kwimba", "Magu", "Misungwi", "Nyamagana", "Sengerema", "Ukerewe", "Ludewa", "Makete", "Njombe Urban", "Bagamoyo", "Kibaha", "Kibaha", "Mkuranga", "Rufiji", "Nkasi", "Sumbawanga Urban", "Mbinga", "Nyasa", "Nyasa", "Nyasa", "Nyasa", "Songea Rural", "Songea Urban", "Songea Rural", "Kahama", "Kahama Town", "Kahama", NA, NA, "Itilima", "Maswa", "Iramba", "Igunga", "Nzega", "Sikonge", "Tabora", "Uyui", "Handeni", "Korogwe", "Lushoto", NA, "Muheza", "Pangani", "Tanga"),
		longitude = c(36.6754, 35.4351, 36.9019, 36.227, 39.1501, 39.1431, 39.4079, 35.792, 35.9, 36.334, 31.6062, 31.6823, 32.1749, 32.1618, 32.6056, 35.7095, 35.7095, 35.2452, 35.2728, 35.2728, 31.8057, 31.5864, 31.0916, 31.0916, 30.7832, 31.4105, 31.4105, 31.5127, 39.7771, 39.7634, 39.3049, 30.9908, 30.4239, 37.3425, 37.6425, 37.4907, 39.7037, 39.3728, 39.0243, 39.6346, 39.6346, 39.4657, 38.3638, 38.9871, 35.859, 37.0919, 33.9715, 33.7966, 33.5913, 34.4677, 33.4283, 33.8695, 33.4781, 33.4058, 32.3853, 39.2498, 39.2096, 36.5591, 37.0004, 36.9891, 37.6643, 37.6643, 37.8422, 37.546, 38.8981, 38.8582, 38.8582, 38.8582, 38.8981, 40.1551, 40.1551, 40.0112, 38.4114, 39.2847, 39.5698, 32.1749, 32.9808, 33.29, 33.4022, 33.0121, 32.944, 32.5182, 33.0151, 34.7643, 34.1472, 34.8873, 38.4114, 38.5524, 38.5524, 39.1587, 38.6716, 31.0058, 31.6159, 34.9896, 34.995, 34.995, 34.995, 34.995, 35.5237, 35.6201, 35.5237, 32.3694, 32.598, 32.3694, 32.9368, 32.9368, 34.4678, 33.7888, 34.2879, 33.6887, 33.0132, 33.0966, 32.7961, 33.2888, 38.301, 38.3085, 38.4414, 38.2819, 38.7654, 38.8181, 39.0239),
		latitude = c(-3.438, -3.5545, -3.3374, -3.4065, -6.9349, -6.7303, -6.9807, -6.1081, -4.744, -6.7627, -3.7106, -2.845, -2.87, -3.465, -3.152, -7.7358, -7.7358, -8.3656, -8.5123, -8.5123, -1.3197, -1.4349, -1.7502, -1.7502, -1.2626, -1.1447, -1.1447, -1.9144, -4.9698, -5.0981, -5.8583, -6.4124, -4.5067, -3.3504, -3.7351, -3.0954, -5.3829, -6.1686, -9.1057, -9.9619, -9.9619, -10.0351, -10.3823, -10.0517, -4.1025, -4.3185, -1.6857, -1.5252, -1.8566, -1.3961, -7.7237, -9.5335, -8.8998, -8.9323, -8.7669, -6.1744, -6.1673, -8.4012, -6.9772, -7.9228, -6.7808, -6.7808, -7.1963, -6.5217, -10.805, -10.7341, -10.7341, -10.7341, -10.805, -10.3165, -10.3165, -10.4864, -11.0317, -10.7215, -10.7207, -2.87, -2.4598, -3.0557, -2.6156, -2.9392, -2.5902, -2.5996, -2.0007, -10.015, -9.2254, -9.5172, -6.3142, -6.8216, -6.8216, -7.2729, -7.9428, -7.5541, -7.9831, -10.7755, -11.2151, -11.2151, -11.2151, -11.2151, -10.44, -10.6534, -10.44, -3.8501, -3.846, -3.8501, -3.7543, -3.7543, -2.8519, -3.2326, -4.436, -4.3461, -4.3901, -6.0415, -4.9952, -5.1056, -5.5673, -4.9239, -4.5522, -5.218, -5.1835, -5.5986, -5.1142),
		geo_uncertainty = c(13565, 85516, 31409, 82504, 21462, 18300, 58224, 42827, 61922, 71538, 86297, 61272, 79958, 45019, 35506, 15089, 15089, 22304, 79118, 79118, 7796, 55155, 65281, 65281, 41895, 69961, 69961, 132717, 16239, 18985, 15096, 19953, 82625, 6506, 35190, 37805, 15825, 27452, 111125, 27433, 27433, 67442, 93636, 52296, 75891, 125490, 44927, 7907, 34909, 35376, 114574, 24413, 14318, 51187, 58301, 30908, 3457, 167548, 103744, 259033, 15934, 15934, 111359, 97160, 71172, 27544, 27544, 27544, 71172, 10532, 10532, 49848, 56268, 43966, 49648, 79958, 27653, 51581, 48356, 43450, 12620, 73349, 58107, 92692, 57624, 56249, 83503, 48734, 48734, 41970, 97382, 89829, 28655, 72188, 90870, 90870, 90870, 90870, 137902, 25868, 137902, 79510, 29231, 79510, 146110, 146110, 90742, 51813, 60844, 69843, 66466, 121628, 35673, 138887, 82037, 69119, 48955, 158229, 36252, 41060, 22207)
	)
	region <- rh$hh_a01_2
	district <- rh$hh_a02_2
	dgeo <- geo[match(paste(region, district), paste(geo$region, geo$district)), ]
	dhh <- data.frame(
		hhid = rh$y4_hhid,
		interview_date = ifelse(is.na(rh$hh_a18_2), NA, sprintf("%d-%02d", rh$hh_a18_3, match(rh$hh_a18_2, toupper(month.name)))),
		adm1 = dgeo$adm1,
		adm2 = dgeo$adm2,
		longitude = dgeo$longitude,
		latitude = dgeo$latitude,
		geo_from_source = FALSE,
		geo_uncertainty = dgeo$geo_uncertainty,
		geo_source = ifelse(is.na(dgeo$adm2), "GADM 4.1, adm1", "GADM 4.1, adm2")
	)
	# Use the (displaced) wave 3 coordinates of households that did not move to another area.
	# They must be in the reported district: within its radius plus 10 km from its centroid.
	i <- match(rh$hh_a09, rg$y3_hhid)
	same <- rh$hh_a11 %in% c("IN SAME DWELLING", "LOCAL TRACKING")
	dist <- terra::distance(as.matrix(dhh[, c("longitude", "latitude")]), as.matrix(rg[i, c("lon_dd_mod", "lat_dd_mod")]), lonlat=TRUE, pairwise=TRUE)
	j <- which(same & dist < (dhh$geo_uncertainty + 10000))
	dhh$longitude[j] <- rg$lon_dd_mod[i[j]]
	dhh$latitude[j] <- rg$lat_dd_mod[i[j]]
	dhh$geo_uncertainty[j] <- ifelse(rh$y4_rural[j] == "URBAN", 2000, 10000)
	dhh$geo_source[j] <- "doi_10.48529_7vqv-5f71"
	d <- merge(d, dhh, by="hhid", all.x=TRUE)

	d$country <- "Tanzania"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$trial_id <- "1"
	d$survey_year <- 2014L
	d$crop_cut <- FALSE
	d$field_id <- as.character(d$plotnum)
	d$plot_id <- paste(d$hhid, d$plotnum, sep="_")
	d <- d[, !(names(d) %in% c("plotnum", "code", "name", "share", "harvest_kg", "plants", "seed_kg", "OM_kg", "fert_kg", "N_kg", "P_kg", "K_kg", "S_kg"))]
	# e.g. several tree species that are all 'timber'
	i <- duplicated(d) & is.na(d$yield)
	d <- d[!i, ]

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}
