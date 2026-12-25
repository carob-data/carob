# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
## slope_class (character): slope of the plot as a class (flat, slight slope, moderate slope, steep slope)
## NEW VALUES
## crop: african walnut

carob_script <- function(path) {

"
General Household Survey, Panel 2018-2019

The General Household Survey-Panel (GHS-Panel) is implemented in collaboration with the World Bank Living Standards Measurement Study (LSMS) team as part of the Integrated Surveys on Agriculture (ISA) program. The objectives of the GHS-Panel include the development of an innovative model for collecting agricultural data, interinstitutional collaboration, and comprehensive analysis of welfare indicators and socio-economic characteristics. The GHS-Panel is a nationally representative survey of approximately 5,000 households, which are also representative of the six geopolitical zones. The 2018/19 is the fourth round of the survey with prior rounds conducted in 2010/11, 2012/13, and 2015/16. GHS-Panel households were visited twice: first after the planting season (post-planting) between July and September 2018 and second after the harvest season (post-harvest) between January and February 2019.
"

issues <- "
	Only numeric codes are in the data files. Their meaning is from the World Bank data dictionary (https://microdata.worldbank.org).
	The plot area is from GPS, for 6,873 of the 11,076 plots. The area reported by the farmer was not used for the other plots, because for plots with both, areas reported in acre or ha are 1.6 and 2.4 times larger than the GPS area (median), and because heaps, ridges and stands cannot be converted. There are 2,553 records without a plot area.
	The survey has the weight in kg of each local unit, by crop, unit, size and condition. If the harvest was not shelled, this is the weight after shelling (e.g. 36 kg for a 100 kg bag of maize on the cob, and 70 kg for a 100 kg bag of groundnut in the shell). For rice the weight is the same for the two conditions.
	The yield is NA if the harvest was not completed (1,019 harvests, about half of these are cassava).
	The yield of trees and other perennial crops is for the harvest in the last 12 months.
	Values per hectare are NA if the area is smaller than 0.005 ha (50 m2; 233 records). Yields of cereals, pulses, oilseeds and cotton above 10,000 kg/ha (105 records), and other yields above 100,000 kg/ha or below 10 kg/ha (43) were set to NA.
	The grade of NPK and the type of the other fertilizer are not known. N, P and K are NA if one of these was used, and else they are for urea (46% N). Fertilizer amounts above 1,000 kg/ha (60 records) were set to NA.
	Seed rates of cereals, pulses and oilseeds below 1 or above 1,000 kg/ha (84 records) were set to NA. No seed rate is given for other crops, because it is not clear if the amount refers to seed, seedlings, cuttings or tubers.
	In Nigeria 'beans' are cowpea, and 'millet/maiwa' is pearl millet. Cocoyam can be taro or tannia; it is stored as taro. 'Pear' is african pear (safou), 'walnut' is african walnut (Plukenetia conophora), and cherry (udara) is african star apple. Pumpkin can be the fruit, leaf or seed (fluted pumpkin).
	The coordinates are those of the enumeration area, displaced by the data providers to protect privacy (up to 2 km in urban and up to 10 km in rural areas).
	This is the fourth of five surveys of a panel. Most households are new in this survey; 837 of the 3,488 households with crops were also in the 2015-16 data. hhid links the households with the other surveys: 2010-11 (doi:10.48529/y9e2-b753), 2012-13 (doi:10.48529/kxpy-aa72), 2015-16 (doi:10.48529/7xmj-q133), 2023-24 (doi:10.48529/2v28-f876). The plot numbers (field_id) are not the same over the surveys.
"

notes <- "
	One record for each crop on each plot (sect11f), joined with the plot by household and plot, and with the harvest (secta3i, and secta3iii for trees) by household, plot and crop. Harvests of crops that were not recorded in the first visit are not included, because there is no crop area for these.
	field_size is the GPS area of the plot times the share of the plot with the crop. Crops that are mixed on the plot can have shares that add up to more than 1.
	The harvest is the amount reported by the farmer, on the planted area.
	Fertilizer, manure and pesticides are those used in the season. biocide_used is for 'pesticide', which was asked separately from herbicide.
	season_constraint is the reason why a crop was not harvested, or why the harvested area was smaller than the planted area.
	tree_density is the number of trees divided by the area with that tree crop. The planting date of trees is the year in which most were planted.
	land_prep_traction is NA if no animal traction was used.
	soil_texture is what the farmer reported (sandy, clay, mixture of sand and clay, clayey loam, loamy).
	Records without a known crop, and fallow plots, were removed.
	Not processed: amounts of herbicide and pesticide, cost of inputs, sales and use of the harvest, labour, land tenure, erosion control, machines, livestock, and the household and community modules.
"

	uri <- "doi:10.48529/1hgw-dq47"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, protocol = "LSMS")
	if (is.null(ff)) return(TRUE)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		publication = NA,
		carob_contributor = NA,
		data_organization = "WB",
		data_citation = "National Bureau of Statistics. Nigeria - General Household Survey, Panel 2018-2019, Wave 4. World Bank. https://doi.org/10.48529/1hgw-dq47",
		project = "LSMS-ISA",
		carob_date = "202?-??-??",
		carob_effort = 0,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_completion = 50,
		carob_LLM = "GPT-6 Luna;Claude Opus 5.6",
		design = NA
	)

	rplot <- read.csv(ff[basename(ff) == "sect11a1_plantingw4.csv"])
	rirri <- read.csv(ff[basename(ff) == "sect11b1_plantingw4.csv"])
	rinput <- read.csv(ff[basename(ff) == "secta11c2_harvestw4.csv"])
	rcrop <- read.csv(ff[basename(ff) == "sect11f_plantingw4.csv"])
	rharv <- read.csv(ff[basename(ff) == "secta3i_harvestw4.csv"])
	rtree <- read.csv(ff[basename(ff) == "secta3iii_harvestw4.csv"])
	rgeo <- read.csv(ff[basename(ff) == "nga_householdgeovars_y4.csv"])
	plotgeo <- read.csv(ff[basename(ff) == "nga_plotgeovariables_y4.csv"])

### plots
	# GPS area, in m2
	gps_m2 <- rplot$s11aq4c
	gps_m2[which(gps_m2 <= 0)] <- NA
	# farmer-reported area in acre, ha or m2. Only used to find GPS errors
	farmer_ha <- rplot$s11aq4aa * c(0.4047, 1, 0.0001)[match(rplot$s11aq4b, 5:7)]
	i <- which(gps_m2 > 100000 & gps_m2 / 10000 > 10 * farmer_ha)
	gps_m2[i] <- NA

	# more than one system can be used
	lift <- c("gravity", "manual", "hand pump", "treadle pump", "motorized pump", "gravity", "manual")
	systems <- rirri[, paste0("s11b1q41_", 1:7)] == 1
	ilift <- rep("", nrow(rirri))
	for (i in 1:5) {
		# divert stream and gravity, and bucket and shadouf, are combined
		j <- which(rowSums(systems[, lift == lift[i], drop = FALSE], na.rm = TRUE) > 0)
		ilift[j] <- paste(ilift[j], lift[i], sep = ";")
	}
	ilift <- gsub("^;", "", ilift)
	ilift[ilift == ""] <- NA
	isource <- c("groundwater", "groundwater", "lake", "pond", "river")[match(rirri$s11b1q40, 1:5)]
	texture <- c("sand", "clay", "sandy clay", "clay loam", "loam")[match(rirri$s11b1q44, 1:5)]
	quality <- c("good", "fair", "poor")[match(rirri$s11b1q45, 1:3)]
	slope <- c("flat", "slight slope", "moderate slope", "steep slope")[match(rirri$s11b1q46, 1:4)]
	irri <- data.frame(
		hhid = rirri$hhid,
		plotid = rirri$plotid,
		soil_texture = texture,
		soil_quality = quality,
		slope_class = slope,
		irrigated = c(TRUE, FALSE)[match(rirri$s11b1q39, 1:2)],
		irrigation_source = isource,
		irrigation_lifting = ilift
	)

	yesno <- c(TRUE, FALSE)
	inputs <- data.frame(
		hhid = rinput$hhid,
		plotid = rinput$plotid,
		herbicide_used = yesno[match(rinput$s11c2q10, 1:2)],
		biocide_used = yesno[match(rinput$s11c2q1, 1:2)],
		land_prep_traction = ifelse(rinput$s11c2q19 == 1, "animal", NA)
	)

	# NPK, urea, other. The survey gives the weight in kg of each unit
	fused <- cbind(rinput$s11c2q36_1, rinput$s11c2q36_2, rinput$s11c2q36_99) == 1
	fused[is.na(fused)] <- FALSE
	fkg <- cbind(
		rinput$s11c2q37a * rinput$s11c2q37a_conv,
		rinput$s11c2q38a * rinput$s11c2q38a_conv,
		rinput$s11c2q39a * rinput$s11c2q39a_conv
	)
	fkg[!fused] <- 0
	ftxt <- rep("", nrow(rinput))
	for (i in 1:3) {
		j <- which(fused[, i])
		ftxt[j] <- paste(ftxt[j], c("NPK", "urea", "unknown")[i], sep = ";")
	}
	ftxt <- gsub("^;", "", ftxt)
	ftxt[ftxt == ""] <- "none"
	fert_kg <- rowSums(fkg)
	N_kg <- fert_kg * 0.46
	PK_kg <- fert_kg * 0
	# composition not known
	i <- which(fused[, 1] | fused[, 3])
	N_kg[i] <- PK_kg[i] <- NA
	# question not answered, or fertilizer was used but the type was not reported
	i <- which(!(rinput$s11dq1a %in% 1:2) | (rinput$s11dq1a == 1 & ftxt == "none"))
	ftxt[i] <- fert_kg[i] <- N_kg[i] <- PK_kg[i] <- NA
	manure <- c(TRUE, FALSE)[match(rinput$s11dq36, 1:2)]
	OM_kg <- ifelse(manure, rinput$s11dq37a * rinput$s11c2q37_conv, 0)
	fert <- data.frame(
		hhid = rinput$hhid,
		plotid = rinput$plotid,
		fertilizer_used = ftxt != "none",
		fertilizer_type = ftxt,
		fert_kg = fert_kg,
		N_kg = N_kg,
		PK_kg = PK_kg,
		OM_used = manure,
		OM_kg = OM_kg
	)

	plots <- data.frame(hhid = rplot$hhid, plotid = rplot$plotid, plot_ha = gps_m2 / 10000)
	plots <- merge(plots, irri, by = c("hhid", "plotid"), all.x = TRUE)
	plots <- merge(plots, inputs, by = c("hhid", "plotid"), all.x = TRUE)
	plots <- merge(plots, fert, by = c("hhid", "plotid"), all.x = TRUE)

### crops
	# the same list of crop codes is used in the five surveys
	crop_code <- c(
		1010, 1020, 1040, 1050, 1051, 1052, 1053, 1060, 1061, 1062, 1070, 1080, 1081, 1082, 1083, 1090, 1091, 1092, 1093, 1100,
		1110, 1111, 1112, 1120, 1121, 1122, 1123, 1124, 2010, 2020, 2030, 2040, 2050, 2060, 2070, 2071, 2080, 2090, 2100, 2101,
		2102, 2103, 2110, 2120, 2130, 2140, 2141, 2142, 2143, 2150, 2160, 2170, 2180, 2181, 2190, 2191, 2192, 2193, 2194, 2195,
		2200, 2210, 2220, 2230, 2240, 2250, 2260, 2270, 2280, 2290, 2291, 3010, 3020, 3021, 3022, 3030, 3040, 3041, 3042, 3050,
		3060, 3061, 3062, 3070, 3080, 3090, 3100, 3110, 3111, 3112, 3113, 3120, 3130, 3140, 3150, 3160, 3170, 3180, 3181, 3182,
		3183, 3184, 3190, 3200, 3210, 3220, 3221, 3230, 3231, 3232, 3240, 3250, 3260, 9002, 9003, 9004, 9006, 9007, 9008, 9009,
		9011, 9012
	)
	crop_name <- c(
		"cowpea", "cassava", "taro", "cotton", "cotton", "cotton", "cotton", "groundnut", "groundnut", "groundnut",
		"sorghum", "maize", "maize", "maize", "popcorn", "melon", "melon", "melon", "watermelon", "pearl millet",
		"rice", "rice", "rice", "yam", "yam", "guinea yam", "purple yam", "three leaved yam", "fonio", "bambara groundnut",
		"banana", "sesame", "carrot", "cucumber", "cabbage", "lettuce", "african eggplant", "garlic", "ginger", "ginger",
		"ginger", "spices", "gum arabic", "okra", "onion", "chili pepper", "bell pepper", "chili pepper", "grains of paradise", "pigeon pea",
		"pineapple", "plantain", "potato", "sweetpotato", "pumpkin", "pumpkin leaves", "pumpkin", "pumpkin", "vegetable", "baobab",
		"livingstone potato", "shea nut", "soybean", "sugarcane", "tea", "tobacco", "tomato", "african walnut", "wheat", "roselle",
		"roselle", "apple", "cashew", "cashew", "cashew", "chili pepper", "cocoa", "cocoa", "cocoa", "coconut",
		"coffee", "coffee", "coffee", "date", "grapefruit", "guava", "jute mallow", "kola nut", "kola nut", "kola nut",
		"bitter kola", "lemon", "lime", "african locust bean", "tangerine", "mango", "orange", "oil palm", "oil palm", "oil palm",
		"oil palm", "oil palm", "african mango", "oil bean", "papaya", "safou", "avocado", "rubber", "rubber", "rubber",
		"african star apple", "african jointfir", "west african black pepper", "african locust bean", "moringa", "african mango", "bell pepper", "shea nut", "muskmelon", "yam",
		"turmeric", "yam"
	)
	crop_part <- c(
		"seed", "roots", "roots", "bolls", "bolls", "bolls", "seed", "seed", "seed", "seed", "grain", "grain", "grain", "grain",
		"grain", "seed", "seed", "seed", "fruit", "grain", "grain", "grain", "grain", "tubers", "tubers", "tubers", "tubers", "tubers",
		"grain", "seed", "fruit", "seed", "roots", "fruit", "leaves", "leaves", "fruit", "bulbs", "rhizome", "rhizome", "rhizome", "none",
		"none", "fruit", "bulbs", "fruit", "fruit", "fruit", "seed", "seed", "fruit", "fruit", "tubers", "roots", "none", "leaves",
		"fruit", "seed", "leaves", "leaves", "tubers", "seed", "seed", "stems", "leaves", "leaves", "fruit", "seed", "grain", "flowers",
		"flowers", "fruit", "seed", "fruit", "seed", "fruit", "seed", "pod", "seed", "fruit", "seed", "seed", "seed", "fruit",
		"fruit", "fruit", "leaves", "seed", "seed", "seed", "seed", "fruit", "fruit", "seed", "fruit", "fruit", "fruit", "fruit",
		"fruit", "fruit", "fruit", "seed", "seed", "seed", "fruit", "fruit", "fruit", "latex", "latex", "latex", "fruit", "leaves",
		"seed", "seed", "leaves", "seed", "fruit", "seed", "fruit", "tubers", "rhizome", "tubers"
	)

	share <- ifelse(rcrop$s11fq0 == 2, rcrop$s11fq4, rcrop$s11fq1)
	# 1 or 2 percent is not possible for most of these crops; probably a code
	share[which(share < 5)] <- NA
	d <- data.frame(
		hhid = rcrop$hhid,
		plotid = rcrop$plotid,
		cropcode = rcrop$cropcode,
		state = rcrop$state,
		share = share / 100,
		mixed = c(FALSE, TRUE)[match(rcrop$s11fq2a, 1:2)],
		variety_type = c("improved", "local")[match(ifelse(rcrop$s11fq0 == 2, rcrop$s11fq7a, rcrop$s11fq3b), 1:2)],
		trees = rcrop$s11fq5aa,
		month = rcrop$s11fq3_1,
		year = ifelse(rcrop$s11fq0 == 2, rcrop$s11fq6, rcrop$s11fq3_2)
	)
	d$perennial <- (d$cropcode >= 3000 & !(d$cropcode %in% c(3030, 3100)) & d$cropcode < 9000) | d$cropcode %in% c(2030, 2110, 2160, 2170, 2195, 2210, 2270, 9002, 9003, 9004, 9007)
	d$planting_date <- paste0(d$year, "-", formatC(d$month, width = 2, flag = "0"))
	# not after the first visit, and not more than two years before it
	d$planting_date[!(d$month %in% 1:12) | !(d$year %in% (2018 - 2):2018) | d$planting_date > "2018-09"] <- NA
	i <- which(d$perennial & d$year > 1900 & d$year <= 2018)
	d$planting_date[i] <- as.character(d$year[i])
	d$month <- d$year <- NULL

### harvest
	# kg in the unit, by crop, unit, size and condition. It gives the weight of the shelled
	# grain or seed if the harvest was not shelled (e.g. 0.36 for maize on the cob)
	kg <- rharv$sa3iq6_conv
	unit <- rharv$sa3iq6ii
	# liter
	kg[which(unit %in% c(3:4, 190))] <- NA
	# seed: the same units, with the weight of shelled grain
	key <- paste(rharv$cropcode, unit, rharv$sa3iq6_4)
	i <- which(!is.na(kg) & !(rharv$sa3iq6_2 %in% 1))
	seedconv <- tapply(kg[i], key[i], median)
	skg <- seedconv[paste(rcrop$cropcode, rcrop$s11fq3d_2, rcrop$s11fq3d_3)]
	skg[which(rcrop$s11fq3d_2 == 1)] <- 1
	skg[which(rcrop$s11fq3d_2 == 2)] <- 0.001
	d$seed_kg <- rcrop$s11fq3d_1 * skg
	# harvest was not finished
	kg[which(rharv$sa3iq6b == 2)] <- NA
	# month that the harvest was completed
	hdate <- paste0(rharv$sa3iq6c2, "-", formatC(rharv$sa3iq6c1, width = 2, flag = "0"))
	hdate[!(rharv$sa3iq6c1 %in% 1:12) | !(rharv$sa3iq6c2 %in% 2018:2019) | hdate > "2019-02"] <- NA
	# not harvested, or only a part of the area was harvested
	stress <- c("drought", "flood", "pests", "other", "theft", "other", "other", "other", NA, NA, "other")[match(rharv$sa3iq4, 1:11)]
	stress2 <- c(NA, "drought", "flood", "pests", "other", "theft", "other", "other", "other", "other")[match(rharv$sa3iq4c, 1:10)]
	stress <- ifelse(is.na(stress), stress2, stress)
	stress[which(rharv$sa3iq4b == 2)] <- "none"
	harv <- data.frame(
		hhid = rharv$hhid,
		plotid = rharv$plotid,
		cropcode = rharv$cropcode,
		harv_kg = rharv$sa3iq6i * kg,
		harvest_date = hdate,
		season_constraint = stress
	)
	# tree crops: harvest in the last 12 months
	kg <- rtree$sa3iiiq13_conv
	kg[which(rtree$sa3iiiq13c %in% c(3:4, 190))] <- NA
	tree <- data.frame(
		hhid = rtree$hhid,
		plotid = rtree$plotid,
		cropcode = rtree$cropcode,
		harv_kg = rtree$sa3iiiq13a * kg,
		harvest_date = NA,
		season_constraint = NA
	)
	harv <- rbind(harv, tree)
	d <- merge(d, harv, by = c("hhid", "plotid", "cropcode"), all.x = TRUE)

	geo <- data.frame(hhid = rgeo$hhid, longitude = rgeo$lon_dd_mod, latitude = rgeo$lat_dd_mod, elevation = rgeo$srtm_1k)

	adm <- c(
		"Abia", "Adamawa", "Akwa Ibom", "Anambra", "Bauchi", "Bayelsa", "Benue", "Borno", "Cross River", "Delta", "Ebonyi", "Edo", "Ekiti",
		"Enugu", "Gombe", "Imo", "Jigawa", "Kaduna", "Kano", "Katsina", "Kebbi", "Kogi", "Kwara", "Lagos", "Nasarawa", "Niger", "Ogun", "Ondo",
		"Osun", "Oyo", "Plateau", "Rivers", "Sokoto", "Taraba", "Yobe", "Zamfara", "Federal Capital Territory"
	)
	d$adm1 <- adm[d$state]

	d$crop <- crop_name[match(d$cropcode, crop_code)]
	d$yield_part <- crop_part[match(d$cropcode, crop_code)]

	# other crops on the plot
	pk <- paste(d$hhid, d$plotid)
	crops <- tapply(d$crop, pk, function(x) x)
	d$intercrops <- "none"
	for (i in which(d$mixed & pk %in% pk[duplicated(pk)])) {
		oth <- unique(crops[[pk[i]]])
		oth <- oth[!(oth %in% c(d$crop[i], NA))]
		if (length(oth) > 0) d$intercrops[i] <- paste(sort(oth), collapse = ";")
	}
	d$intercrops[is.na(d$mixed)] <- NA
	# not a crop, or the crop is not known
	d <- d[!is.na(d$crop), ]

	d <- merge(d, plots, by = c("hhid", "plotid"), all.x = TRUE)
	d <- merge(d, geo, by = "hhid", all.x = TRUE)
	i <- match(paste(d$hhid, d$plotid), paste(plotgeo$hhid, plotgeo$plotid))
	# elevation of the plot, or else of the household
	elev <- plotgeo$srtm_nga[i]
	d$elevation <- ifelse(is.na(elev), d$elevation, elev)

	d$field_size <- d$plot_ha * d$share
	# no values per ha for very small areas
	area <- d$field_size
	area[which(area < 0.005)] <- NA
	plot_ha <- d$plot_ha
	plot_ha[which(plot_ha < 0.005)] <- NA

	annual <- d$yield_part %in% c("grain", "seed", "bolls") & !d$perennial
	# annual crops are planted in the year of the survey
	d$planting_date[which(d$planting_date < "2018-01" & annual)] <- NA
	d$harv_kg[which(d$harv_kg <= 0)] <- NA
	d$yield <- d$harv_kg / area
	d$yield[which(d$yield > 10000 & annual)] <- NA
	d$yield[which(d$yield < 10 | d$yield > 100000)] <- NA
	d$yield_isfresh <- TRUE

	# before planting
	d$harvest_date[which(d$harvest_date < d$planting_date)] <- NA

	# other crops: seedlings, cuttings or tubers, the unit is not clear
	d$seed_rate <- ifelse(annual, d$seed_kg / area, NA)
	d$seed_rate[which(d$seed_rate < 1 | d$seed_rate > 1000)] <- NA
	d$tree_density <- ifelse(d$perennial, d$trees / area, NA)
	d$tree_density[which(d$tree_density <= 0 | d$tree_density > 10000)] <- NA

	d$fertilizer_amount <- d$fert_kg / plot_ha
	d$N_fertilizer <- d$N_kg / plot_ha
	d$P_fertilizer <- d$PK_kg / plot_ha
	d$K_fertilizer <- d$PK_kg / plot_ha
	i <- which(d$fertilizer_amount > 1000)
	d$fertilizer_amount[i] <- d$N_fertilizer[i] <- d$P_fertilizer[i] <- d$K_fertilizer[i] <- NA
	d$OM_amount <- d$OM_kg / plot_ha
	d$OM_amount[which(d$OM_amount > 50000)] <- NA

	d$field_id <- as.character(d$plotid)
	d$hhid <- as.character(d$hhid)
	d$plotid <- d$cropcode <- d$state <- d$share <- d$mixed <- d$harv_kg <- d$seed_kg <- d$trees <- d$perennial <- NULL
	d$plot_ha <- d$fert_kg <- d$N_kg <- d$PK_kg <- d$OM_kg <- NULL
	# the same crop recorded twice for a plot, without other information
	d <- unique(d)

	d$trial_id <- "1"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$country <- "Nigeria"
	d$currency <- "NGN"
	d$survey_year <- 2018L
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 5000

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
