# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: ambarella, custard apple

## NEW VARIABLES
# slope_class: slope of the plot as a class (flat, gentle slope, steep slope)

carob_script <- function(path) {

"
Tanzania - National Panel Survey 2008-2009, Wave 1

The NPS is nationally-representative household survey which provides measures of poverty, agricultural yields, and other key development indicators. The NPS is an “integrated” household survey, in that it covers a broad range of topics in the same questionnaire – from education and health to crime, gender-based violence and a range of other sections – to allow analysis of the links between sectors and the determinants of development outcomes.The National Panel Survey (NPS) was designed to meet three principle objectives. The first, overarching goals was to monitor progress toward the goals set out in the National Strategy for Growth and Poverty Reduction (aka, the MKUKUTA goals) and other national development objectives (MDG, PAF, etc.).  The NPS provides high-quality, annual data on a long list of MKUKUTA indicators that is both nationally representative and comparable over time. As such, the NPS is intended to provide a key benchmark for tracking progress on poverty reduction and a wide range of other development indicators.The second goal of the NPS is to facilitate better understanding of the determinants of poverty reduction in Tanzania. The NPS will enable detailed study of poverty dynamics at two levels. In addition to tracking the evolution of aggregate poverty numbers at the national level in years between Household Budget Surveys, the NPS will enable analysis of the micro-level determinants of poverty reduction at the household level. Panel data will provide the basis for analyzing the causal determinants of income growth, increasing or decreasing yields, improvements in educational achievement, and changes in the quality of public service provision over time by linking changes in these outcomes to household and community characteristics.A third objective of the NPS is to provide data to evaluate the impact of specific policies and programs. With its national coverage and long time frame, the NPS will provide an ideal platform to conduct rigorous impact evaluations of government and non-government development initiatives. To achieve this goal, the National Bureau of Statistics will need to work in close collaboration with the relevant line ministries to link administrative data on relevant projects to changes in development outcomes measured in the survey.
"

	issues <- "
	The labels of the pesticide codes seem to be switched: 'herbicide' is mostly used for cotton, cashew and beans, and 'pesticide' for rice. Therefore only biocide_used is given, not herbicide_used.
	The composition of NPK, Minjingu rock phosphate and other fertilizers is not known. N, P, K and S are NA for plots with these products.
	Yields above 10,000 kg/ha for grain, seed, leaves, flowers and cotton (17 records, the highest is maize 395,369 kg/ha) and above 100,000 kg/ha for other crops (5) were set to NA. Harvests of 0 kg (47) are also NA.
	Fertilizer amounts above 1,000 kg/ha (7 records) were set to NA.
	Yield and other values per ha are NA if the area is smaller than 0.005 ha (17 records, 8 with a yield).
	The state of the harvest (e.g. shelled or not) was not asked.
	Some of the displaced coordinates are not on land.
"

	notes <- "
	One record for each household, plot, season and crop. The crops of the long rains and of the short rains are from sections 4A and 4B, and the fruit and other permanent crops, that have no season, from sections 6A and 6B.
	Yield is the harvest divided by the planted area: the size of the plot times the share of the plot that was planted to the crop (1/4, 1/2, 3/4 or all). The harvested area was not used: it is the farmer's estimate and leaves out the area where the crop failed.
	Plot size (field_size) was measured with GPS, or else estimated by the farmer.
	The area of permanent crops was not asked. Yield (harvest of 12 months) and plant_density are only given if the crop was not intercropped, was the only crop on the plot, and had at least 20 plants per ha (211 of 5,638 records).
	Yield is only given if the harvest was finished (210 records were not finished).
	Fertilizer and organic matter are for the plot. The rates are given to all crops on the plot.
	season_constraint is the reason for harvesting less area than was planted, and the cause of losses before the harvest.
	variety_type is the type of seed (traditional or improved).
	harvest_date is the last month of the harvest in the long rains of 2008, if it was from March to September. The year of the short rains is not certain.
	The coordinates are the averages of the clusters, displaced by up to 2 km (urban) or 10 km (rural).
	Households without coordinates have those of the other households in the cluster.
	The 89 records without an identified crop ('other', medicinal plants, fence trees, and local names that could not be translated) were removed. Tree species grown for wood are 'timber'; 1 repeated record that this gives on a plot was removed.
	The crop with code 39 (star fruit) is ambarella (Swahili: embe ng'ong'o), code 97 (durian) is soursop (stafeli) and code 203 (plum) is java plum (zambarau), after the names given by the farmers.
	This is the first wave of a panel. The same households were interviewed again in later waves (doi:10.48529/jm20-c742, 7vqv-5f71, hd8h-s870 and 0y7d-1v78).
	MISSING: planting date, harvest moisture.
	NOT PROCESSED: labour, sales, storage, harvested area, value of the harvest, seed purchases, pesticide amounts and types, erosion control, fallow, year of planting of trees, livestock, and the household modules.
"

	uri <- "doi:10.48529/hz8s-3489"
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
		data_citation = "National Bureau of Statistics. Tanzania - National Panel Survey 2008-2009, Wave 1. World Bank. https://doi.org/10.48529/hz8s-3489"
	)

	r2 <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "SEC_2A.dta"], unlabel=FALSE))
	r2b <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "SEC_2B.dta"], unlabel=FALSE))
	r3a <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "SEC_3A.dta"], unlabel=FALSE))
	r3b <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "SEC_3B.dta"], unlabel=FALSE))
	r4a <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "SEC_4A.dta"], unlabel=FALSE))
	r4b <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "SEC_4B.dta"], unlabel=FALSE))
	r6a <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "SEC_6A.dta"], unlabel=FALSE))
	r6b <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "SEC_6B.dta"], unlabel=FALSE))
	rh <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "SEC_A_T.dta"], unlabel=FALSE))
	rg <- haven::zap_labels(carobiner::read.dta(ff[basename(ff) == "HH.Geovariables_Y1.dta"], unlabel=FALSE))

	crops <- data.frame(
		code = c(11, 12, 13, 14, 15, 16, 18, 21, 22, 23, 24, 25, 26, 27, 31, 32, 33, 34, 35, 36, 37, 38, 39, 41, 42, 43, 44, 45, 46, 47, 50, 51, 53, 54, 55, 56, 57, 58, 60, 61, 63, 64, 66, 67, 69, 70, 71, 72, 73, 74, 75, 76, 77, 78, 79, 80, 81, 82, 83, 84, 86, 87, 88, 89, 90, 91, 92, 93, 94, 95, 97, 98, 99, 100, 101, 200, 203, 204, 205, 210, 212, 301, 302, 303, 304, 851, 852),
		crop = c("maize", "rice", "sorghum", "pearl millet", "finger millet", "wheat", "pepper", "cassava", "sweetpotato", "potato", "yam", "taro", "onion", "ginger", "common bean", "cowpea", "mung bean", "pigeon pea", "chickpea", "bambara groundnut", "pea", "malay apple", "ambarella", "sunflower", "sesame", "groundnut", "oil palm", "coconut", "cashew", "soybean", "cotton", "tobacco", "sisal", "coffee", "tea", "cocoa", "rubber", "black wattle", "sugarcane", "cardamom", "tamarind", "cinnamon", "cloves", "breadfruit", "jackfruit", "passion fruit", "banana", "avocado", "mango", "papaya", "pineapple", "orange", "grapefruit", "grape", "mandarin", "guava", "plum", "apple", "pear", "peach", "cabbage", "tomato", "spinach", "carrot", "chili pepper", "amaranth", "pumpkin", "cucumber", "eggplant", "watermelon", "soursop", "bilimbi", "rambutan", "okra", "lablab", "custard apple", "java plum", "peach", "pomegranate", "date", "vanilla", "baobab", "bamboo", "firewood", "timber", "lime", "lemon"),
		yield_part = c("grain", "grain", "grain", "grain", "grain", "grain", "seed", "roots", "tubers", "tubers", "tubers", "tubers", "bulbs", "rhizome", "seed", "seed", "seed", "seed", "seed", "seed", "seed", "fruit", "fruit", "seed", "seed", "seed", "fruit", "fruit", "seed", "seed", "bolls", "leaves", "leaves", "seed", "leaves", "seed", "latex", "wood", "stems", "fruit", "fruit", "stems", "flowers", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "leaves", "fruit", "leaves", "roots", "fruit", "leaves", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "seed", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "stems", "wood", "wood", "fruit", "fruit")
	)
	# Swahili crop names (mostly from 'other, specify') that are more specific than the crop code. Tree species grown for wood are 'timber'.
	crop_names <- data.frame(
		name = c("DORIANI", "GRAVELIA", "KISAMVU", "MATAFELI", "MIDORIANI", "MIJOHORO", "MIKARATUSI", "MISEDELEA", "MIVINJE", "MOYO WA NG'OMBE", "MSTAFELI", "MSTAFERI", "MSTAKAFELI", "MTENDE", "NGOGWE", "PILIPILI MBUZI", "ZAMBARAU"),
		crop = c("durian", "timber", "cassava leaves", "soursop", "durian", "timber", "eucalyptus", "timber", "timber", "custard apple", "soursop", "soursop", "soursop", "date", "african eggplant", "chili pepper", "java plum"),
		yield_part = c("fruit", "wood", "leaves", "fruit", "fruit", "wood", "wood", "wood", "wood", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit", "fruit")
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
		hhid = c(r2$hhid, r2b$hhid),
		plotnum = c(r2$plotnum, r2b$plotnum),
		gps = c(r2$area, r2b$area),
		farmer = c(r2$s2aq4, r2b$s2bq9)
	)
	darea <- darea[!is.na(darea$plotnum) & darea$plotnum != "", ]
	i <- which(darea$gps > 0)
	darea$field_size <- darea$farmer * 0.40468564224
	darea$field_size[i] <- darea$gps[i] * 0.40468564224
	darea$field_size[which(darea$field_size == 0)] <- NA

	# long rains (a) and short rains (b) have the same questions
	names(r3b) <- sub("^s3bq", "s3aq", names(r3b))
	r3a$season <- "long rains"
	r3b$season <- "short rains"
	v <- c("hhid", "plotnum", "season", "s3aq7", "s3aq14", "s3aq15", "s3aq16", "s3aq17", "s3aq18", "s3aq22", "s3aq37", "s3aq38", "s3aq43", "s3aq44", "s3aq45", "s3aq49")
	r3 <- rbind(r3a[, v], r3b[, v])
	r3 <- r3[!is.na(r3$plotnum) & r3$plotnum != "", ]
	# codes 8 and 9 are other fertilizers
	f1 <- pmin(r3$s3aq44, 8)
	f1[r3$s3aq43 == 1 & is.na(f1)] <- 8
	dplot <- data.frame(
		hhid = r3$hhid,
		plotnum = r3$plotnum,
		season = r3$season,
		soil_texture = c("sand", "loam", "clay", NA)[r3$s3aq7],
		slope_class = c("flat", "flat", "gentle slope", "steep slope")[r3$s3aq14],
		land_tenure = c("owned", "used free of charge", "rented in", "shared rent", "shared ownership")[r3$s3aq22],
		irrigated = r3$s3aq15 == 1,
		irrigation_method = c("flood", "sprinkler", "drip", "manual", "manual", NA, NA)[r3$s3aq16],
		irrigation_lifting = c("gravity", "manual", "manual pump", "motorized pump", NA)[r3$s3aq17],
		irrigation_source = c("groundwater", "groundwater", "pond", "river", NA)[r3$s3aq18],
		OM_used = r3$s3aq37 == 1,
		OM_kg = ifelse(r3$s3aq37 == 2, 0, r3$s3aq38),
		fertilizer_used = r3$s3aq43 == 1,
		fertilizer_type = fert$type[f1],
		fert_kg = r3$s3aq45,
		N_kg = r3$s3aq45 * fert$N[f1] / 100,
		P_kg = r3$s3aq45 * fert$P[f1] / 100,
		K_kg = r3$s3aq45 * fert$K[f1] / 100,
		S_kg = r3$s3aq45 * fert$S[f1] / 100,
		biocide_used = r3$s3aq49 == 1
	)
	i <- which(!dplot$fertilizer_used)
	dplot$fertilizer_type[i] <- "none"
	dplot$fert_kg[i] <- dplot$N_kg[i] <- dplot$P_kg[i] <- dplot$K_kg[i] <- dplot$S_kg[i] <- 0
	# the plots are described once: use the soil, slope and tenure of the long rains if they are not given for the short rains
	i <- match(paste(dplot$hhid, dplot$plotnum), paste(dplot$hhid, dplot$plotnum)[dplot$season == "long rains"])
	for (v in c("soil_texture", "slope_class", "land_tenure")) {
		dplot[[v]] <- ifelse(is.na(dplot[[v]]), dplot[[v]][dplot$season == "long rains"][i], dplot[[v]])
	}

	names(r4b) <- sub("^s4bq", "s4aq", names(r4b))
	r4a$season <- "long rains"
	r4b$season <- "short rains"
	v <- c("hhid", "plotnum", "season", "zaocode", "s4aq1", "s4aq3", "s4aq4", "s4aq6", "s4aq9", "s4aq10", "s4aq11_2", "s4aq12", "s4aq15", "s4aq17", "s4aq18", "s4aq22")
	r4 <- rbind(r4a[, v], r4b[, v])
	r4 <- r4[!is.na(r4$zaocode), ]
	# the reason for a smaller harvested than planted area, and the cause of losses before the harvest
	less <- c("drought", "weather-related", "fire", "pests", "wild animals", "theft", "disease", "other", "other")[r4$s4aq10]
	loss <- c("birds", "wild animals", "pests", "disease", "theft", "other")[r4$s4aq18]
	constraint <- ifelse(is.na(loss) | less == loss, less, paste(less, loss, sep=";"))
	constraint[is.na(less)] <- loss[is.na(less)]
	constraint[is.na(constraint) & r4$s4aq9 == 2 & r4$s4aq17 == 2] <- "none"
	# one share is given as a fraction
	r4$s4aq4[which(r4$s4aq4 == 0.25)] <- 1
	# only harvests in March to September are certain to be in the reported year of the long rains (2008); the year of the short rains is not known
	month <- r4$s4aq11_2
	month[!(month %in% 3:9 & r4$season == "long rains")] <- NA
	dannual <- data.frame(
		hhid = r4$hhid,
		plotnum = r4$plotnum,
		season = r4$season,
		code = r4$zaocode,
		variety_type = c("local", "improved")[r4$s4aq22],
		share = ifelse(r4$s4aq3 == 1, 1, c(0.25, 0.5, 0.75)[r4$s4aq4]),
		intercropped = r4$s4aq6 == 1,
		harvest_date = ifelse(is.na(month), NA, sprintf("2008-%02d", month)),
		season_constraint = constraint,
		harvest_kg = ifelse(r4$s4aq12 == 1, r4$s4aq15, NA)
	)

	r6a$name <- r6a$s6aq1
	r6b$name <- r6b$s6bq1
	names(r6b) <- sub("^s6bq", "s6aq", names(r6b))
	# fruit crops (a) and other permanent crops (b)
	v <- c("hhid", "plotnum", "zaocode", "name", "s6aq2", "s6aq5", "s6aq8")
	r6 <- rbind(r6a[, v], r6b[, v])
	r6 <- r6[!is.na(r6$zaocode), ]
	dperm <- data.frame(
		hhid = r6$hhid,
		plotnum = r6$plotnum,
		season = NA_character_,
		code = r6$zaocode,
		name = toupper(trimws(r6$name)),
		intercropped = r6$s6aq5 == 1,
		plants = r6$s6aq2,
		harvest_kg = r6$s6aq8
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
	d$yield[i] <- d$plant_density[i] <- NA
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

	# region codes
	regions <- c("Dodoma", "Arusha", "Kilimanjaro", "Tanga", "Morogoro", "Pwani", "Dar es Salaam", "Lindi", "Mtwara", "Ruvuma", "Iringa", "Mbeya", "Singida", "Tabora", "Rukwa", "Kigoma", "Shinyanga", "Kagera", "Mwanza", "Mara", "Manyara", "Kaskazini Unguja", "Kusini Unguja", "Mjini Magharibi", "Kaskazini Pemba", "Kusini Pemba")
	# The coordinates are averages by cluster. Households without coordinates get those of the other households in the cluster.
	i <- match(rh$hhid, rg$hhid)
	j <- which(is.na(i))
	i[j] <- match(rh$clusterid[j], rh$clusterid[match(rg$hhid, rh$hhid)])
	dhh <- data.frame(
		hhid = rh$hhid,
		interview_date = ifelse(is.na(rh$sa2q18m), rh$sa2q18y, sprintf("%d-%02d", rh$sa2q18y, rh$sa2q18m)),
		adm1 = regions[match(rh$region, c(1:21, 51:55))],
		longitude = rg$lon_modified[i],
		latitude = rg$lat_modified[i],
		elevation = rg$soil01[i],
		geo_from_source = TRUE,
		geo_uncertainty = ifelse(rh$rural == "Urban", 2000, 10000)
	)
	d <- merge(d, dhh, by="hhid", all.x=TRUE)

	d$country <- "Tanzania"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$trial_id <- "1"
	d$survey_year <- 2008L
	d$crop_cut <- FALSE
	d$field_id <- as.character(d$plotnum)
	d$plot_id <- paste(d$hhid, d$plotnum, sep="_")
	d <- d[, !(names(d) %in% c("plotnum", "code", "name", "share", "harvest_kg", "plants", "OM_kg", "fert_kg", "N_kg", "P_kg", "K_kg", "S_kg"))]
	# e.g. several tree species that are all 'timber'
	i <- duplicated(d) & is.na(d$yield)
	d <- d[!i, ]

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}
