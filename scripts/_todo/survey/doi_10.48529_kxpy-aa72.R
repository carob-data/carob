# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
## slope_class (character): slope of the plot as a class (flat, slight slope, moderate slope, steep slope)
## NEW VALUES
## crop: african walnut, african star apple

carob_script <- function(path) {

"
Nigeria - General Household Survey, Panel  2012-2013, Wave 2

In the past decades, Nigeria has experienced substantial gaps in producing adequate and timely data to inform policy making. In particular, the country is lagging behind in producing sufficient and accurate agricultural production statistics. The current set of household and farm surveys conducted by the NBS covers a wide range of sectors. Except for the Harmonized National Living Standard Survey (HNLSS) which covers multiple topics, these different sectors are usually covered in separate surveys none of which is conducted as a panel. As part of the efforts to continue to improve data collection and usability, the NBS has revised the content of the annual General household survey (GHS) and added a panel component. The GHS-Panel is conducted every 2 years covering multiple sectors with a focus to improve data from the agriculture sector.

The Nigeria General Hosehold Survey-Panel, is the result of a partnership that NBS has established with the Federal Ministry of Agriculture and Rural Development (FMA&RD), the National Food Reserve Agency (NFRA), the Bill and Melinda Gates Foundation (BMGF) and the World Bank (WB). Under this partnership, a method to collect agricultural and household data in such a way as to allow the study of agriculture's role in household welfare over time was developed. This GHS-Panel Survey responds to the needs of the country, given the dependence of a high percentage of households on agriculture activities in the country, for information on household agricultural activities along with other information on the households like human capital, other economic activities, access to services and resources. The ability to follow the same households over time, makes the GHS-Panel a new and powerful tool for studying and understanding the role of agriculture in household welfare over time as it allows analyses to be made of how households add to their human and physical capital, how education affects earnings and the role of government policies and programs on poverty, inter alia.

The objectives of the survey are as follows
i   Allowing welfare levels to be produced at the state level using small area estimation techniques resulting in state-level poverty figures
ii  With the integration of the longitudinal panel survey with GHS, it will be possible to conduct a more comprehensive analysis  of poverty indicators and socio-economic characteristics
iii  Support the development and implementation of a Computer  Assisted Personal Interview (CAPI) application for the paperless collection of GHS
iv Developing an innovative model for collecting agricultural data
v  Capacity building and developing sustainable systems for the production of accurate and timely information on agricultural households in Nigeria.
vi Active dissemination of agriculture statistics

The second wave consists of two visits to the household: the postplanting visit occurred directly after the planting season to collect information on preparation of plots, inputs used, labour used for planting and other issues related to the planting season. The post-harvest visit occurred after the harvest season and collected information on crops harvested, labour used for cultivating and harvest activities, and other issues related to the harvest cycle.
"

issues <- "
	Only numeric codes are in the data files. Their meaning is from the World Bank data dictionary (https://microdata.worldbank.org).
	The plot area is from GPS, for 5,155 of the 5,893 plots. The area reported by the farmer was not used for the other plots, because for plots with both, areas reported in acre or ha are 2.7 and 3.3 times larger than the GPS area (median), and because heaps, ridges and stands cannot be converted. There are 1,067 records without a plot area.
	The weight of the local units is from the conversion file of the survey. It has a standard weight for bags, baskets, basins, bunches, bundles and wheelbarrows that is the same for all crops.
	It was not asked if the harvest was shelled. Maize is often weighed on the cob, as shown by the 2018-19 survey (doi:10.48529/1hgw-dq47), where maize in baskets, basins, wheelbarrows and small bags is mostly on the cob. Therefore, the maize harvest was only used if it was given in kg, in bags of 100 kg or more, or in units used for grain such as mudu and congo (374 harvests not used). Bundles of cereals and pulses (106) are not threshed and were not used.
	Groundnut yields can be with or without the shell.
	Harvests in liter were not used.
	It was not asked if the harvest was completed. Yields of crops that are harvested over a long period, such as cassava, can be too low.
	Trees and other perennial crops have no yield. The harvest since the previous visit is for a part of the year (584 harvests), and the amounts for the last harvest period (sect11g) are not plausible (median of 38,000 kg/ha for cocoa).
	The share of the plot with a crop is the crop area divided by the plot area, both as reported by the farmer. It is NA if the two are in units that cannot be compared, or if the crop area is more than 1.1 times the plot area.
	Values per hectare are NA if the area is smaller than 0.005 ha (50 m2; 347 records). Yields of cereals, pulses, oilseeds and cotton above 10,000 kg/ha (252 records), and other yields above 100,000 kg/ha or below 10 kg/ha (135) were set to NA.
	The grade of NPK and the type of the other fertilizer are not known. N, P and K are NA if one of these was used, and else they are for urea (46% N). A few farmers mentioned grades (15-15-15, 20-10-10, 27-13-13). Fertilizer amounts above 1,000 kg/ha (120 records) were set to NA.
	Seed rates of cereals, pulses and oilseeds below 1 or above 1,000 kg/ha (272 records) were set to NA. No seed rate is given for other crops, because it is not clear if the amount refers to seed, seedlings, cuttings or tubers.
	If a crop was recorded twice on a plot, the harvest cannot be assigned and is not used (24 records).
	Soil texture, soil quality and slope were only asked for a few plots.
	In Nigeria 'beans' are cowpea, and 'millet/maiwa' is pearl millet. Cocoyam can be taro or tannia; it is stored as taro. 'Pear' is african pear (safou), 'walnut' is african walnut (Plukenetia conophora), and cherry (udara) is african star apple. Pumpkin can be the fruit, leaf or seed (fluted pumpkin).
	The coordinates are those of the enumeration area, displaced by the data providers to protect privacy (up to 2 km in urban and up to 10 km in rural areas).
	This is the second of five surveys of a panel. hhid links the households with the other surveys: 2010-11 (doi:10.48529/y9e2-b753), 2015-16 (doi:10.48529/7xmj-q133), 2018-19 (doi:10.48529/1hgw-dq47), 2023-24 (doi:10.48529/2v28-f876). The plot numbers (field_id) are not the same over the surveys.
"

notes <- "
	One record for each crop on each plot (sect11f, and sect11g for trees), joined with the plot by household and plot, and with the harvest (secta3) by household, plot and crop. Harvests of crops that were not recorded in the first visit are not included, because there is no crop area for these.
	field_size is the GPS area of the plot times the share of the plot with the crop. Crops that are mixed on the plot can have shares that add up to more than 1.
	The harvest is the amount reported by the farmer in the second visit, on the crop area (planted, not harvested).
	Fertilizer, manure and pesticides are those used until the first visit (September to November 2012). biocide_used is for 'pesticide', which was asked separately from herbicide.
	season_constraint is the reason why a crop was not harvested; it is NA for harvested crops.
	tree_density is the number of trees divided by the area with that tree crop. The planting date of trees is the year in which most were planted.
	land_prep_traction is NA if no animal traction was used.
	soil_texture is what the farmer reported (sandy, clay, mixture of sand and clay, clayey loam, loamy).
	Records without a known crop, and fallow plots, were removed.
	Not processed: amounts of herbicide and pesticide, cost of inputs, sales and use of the harvest, labour, land tenure, erosion control, machines, cowpea varieties and their seed color, livestock, and the household and community modules.
"

	uri <- "doi:10.48529/kxpy-aa72"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, protocol = "LSMS")
	if (is.null(ff)) return(TRUE)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		publication = NA,
		carob_contributor = NA,
		data_organization = "WB",
		data_citation = "National Bureau of Statistics. Nigeria - General Household Survey, Panel 2012-2013, Wave 2. World Bank. https://doi.org/10.48529/kxpy-aa72",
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

	rplot <- read.csv(ff[basename(ff) == "sect11a1_plantingw2.csv"])
	rirri <- read.csv(ff[basename(ff) == "sect11b1_plantingw2.csv"])
	rinput <- read.csv(ff[basename(ff) == "sect11c2_plantingw2.csv"])
	rfert <- read.csv(ff[basename(ff) == "sect11d_plantingw2.csv"])
	rseed <- read.csv(ff[basename(ff) == "sect11e_plantingw2.csv"])
	rcrop <- read.csv(ff[basename(ff) == "sect11f_plantingw2.csv"])
	rtree <- read.csv(ff[basename(ff) == "sect11g_plantingw2.csv"])
	rharv <- read.csv(ff[basename(ff) == "secta3_harvestw2.csv"])
	conv <- read.csv(ff[basename(ff) == "w2agnsconversion.csv"])
	rgeo <- read.csv(ff[basename(ff) == "nga_householdgeovars_y2.csv"])
	plotgeo <- read.csv(ff[basename(ff) == "nga_plotgeovariables_y2.csv"])

### plots
	# GPS area, in m2
	gps_m2 <- rplot$s11aq4c
	gps_m2[which(gps_m2 <= 0)] <- NA
	# farmer-reported area in acre, ha or m2. Only used to find GPS errors
	farmer_ha <- rplot$s11aq4a * c(0.4047, 1, 0.0001)[match(rplot$s11aq4b, 5:7)]
	i <- which(gps_m2 > 100000 & gps_m2 / 10000 > 10 * farmer_ha)
	gps_m2[i] <- NA

	lift <- c("gravity", "manual", "hand pump", "treadle pump", "motorized pump", "gravity", "manual", NA, NA)
	ilift <- lift[match(rirri$s11b1q41a, 1:9)]
	ilift2 <- lift[match(rirri$s11b1q41b, 1:9)]
	ilift <- ifelse(is.na(ilift), ilift2, ifelse(is.na(ilift2) | ilift2 == ilift, ilift, paste(ilift, ilift2, sep = ";")))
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

	# fertilizer that was left over, free, or bought from two sources
	# types: 1 is NPK, 2 is urea, 3 is composite manure, 4 is other
	ftype <- cbind(rfert$s11dq3, rfert$s11dq7, rfert$s11dq15, rfert$s11dq27)
	fkg <- cbind(rfert$s11dq4, rfert$s11dq8, rfert$s11dq16, rfert$s11dq28)
	ftype[is.na(ftype)] <- 0
	# manure that was recorded as "other"
	other <- cbind(rfert$s11dq3b, rfert$s11dq7b, rfert$s11dq15b, rfert$s11dq27b)
	ftype[ftype == 4 & grepl("dung|manu|animal|organic|dropping|compost", tolower(other))] <- 3
	ftxt <- rep("", nrow(rfert))
	for (i in 1:3) {
		j <- which(rowSums(ftype == c(1, 2, 4)[i]) > 0)
		ftxt[j] <- paste(ftxt[j], c("NPK", "urea", "unknown")[i], sep = ";")
	}
	ftxt <- gsub("^;", "", ftxt)
	ftxt[ftxt == ""] <- "none"
	mineral <- ftype %in% c(1, 2, 4)
	# the amount is not known if it is missing for one of the sources
	fert_kg <- rowSums(matrix(ifelse(mineral, fkg, 0), ncol = ncol(ftype)))
	N_kg <- fert_kg * 0.46
	PK_kg <- fert_kg * 0
	# composition not known
	i <- which(rowSums(ftype == 1 | ftype == 4) > 0)
	N_kg[i] <- PK_kg[i] <- NA
	manure <- rowSums(ftype == 3) > 0
	OM_kg <- rowSums(matrix(ifelse(ftype == 3, fkg, 0), ncol = ncol(ftype)))
	# question not answered, or fertilizer was used but the type was not reported
	i <- which(!(rfert$s11dq1 %in% 1:2) | (rfert$s11dq1 == 1 & ftxt == "none" & !manure))
	ftxt[i] <- fert_kg[i] <- N_kg[i] <- PK_kg[i] <- manure[i] <- OM_kg[i] <- NA
	fert <- data.frame(
		hhid = rfert$hhid,
		plotid = rfert$plotid,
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

	d <- data.frame(
		hhid = rcrop$hhid,
		plotid = rcrop$plotid,
		cropcode = rcrop$cropcode,
		state = rcrop$state,
		crop_qty = rcrop$s11fq1a,
		crop_unit = rcrop$s11fq1b,
		mixed = c(FALSE, TRUE, TRUE, TRUE, TRUE, TRUE)[match(rcrop$s11fq2, 1:6)],
		month = rcrop$s11fq3a,
		year = rcrop$s11fq3b
	)
	# trees
	tree <- data.frame(
		hhid = rtree$hhid,
		plotid = rtree$plotid,
		cropcode = rtree$cropcode,
		state = rtree$state,
		crop_qty = rtree$s11gq1a,
		crop_unit = rtree$s11gq1b,
		mixed = NA,
		month = NA,
		year = rtree$s11gq3
	)
	d <- d[!is.na(d$cropcode), ]
	d$trees <- NA
	d$from_tree <- FALSE
	tree$trees <- rtree$s11gq2
	# not known
	tree$trees[which(tree$trees == 999)] <- NA
	tree$from_tree <- TRUE
	tree <- tree[!is.na(tree$cropcode), ]
	# the tree roster also has the other crops, and crops can be in both files
	tk <- paste(tree$hhid, tree$plotid, tree$cropcode)
	ck <- paste(d$hhid, d$plotid, d$cropcode)
	i <- match(ck, tk)
	d$trees <- tree$trees[i]
	d <- rbind(d, tree[which((is.na(tree$trees) | tree$trees > 0) & !(tk %in% ck)), ])
	d$perennial <- (d$cropcode >= 3000 & !(d$cropcode %in% c(3030, 3100)) & d$cropcode < 9000) | d$cropcode %in% c(2030, 2110, 2160, 2170, 2195, 2210, 2270, 9002, 9003, 9004, 9007)
	d <- d[!(!d$perennial & d$from_tree), ]
	d$from_tree <- NULL
	d$planting_date <- paste0(d$year, "-", formatC(d$month, width = 2, flag = "0"))
	# not after the first visit, and not more than two years before it
	d$planting_date[!(d$month %in% 1:12) | !(d$year %in% (2012 - 2):2012) | d$planting_date > "2012-11"] <- NA
	i <- which(d$perennial & d$year > 1900 & d$year <= 2012)
	d$planting_date[i] <- as.character(d$year[i])
	d$month <- d$year <- NULL

	# share of the plot with the crop, from the crop area and plot area reported by the farmer in the same unit
	i <- match(paste(d$hhid, d$plotid), paste(rplot$hhid, rplot$plotid))
	plot_qty <- rplot$s11aq4a[i]
	plot_unit <- rplot$s11aq4b[i]
	d$share <- ifelse(d$crop_unit == plot_unit & d$crop_unit %in% 1:7, d$crop_qty / plot_qty, NA)
	# different units: acre, ha and m2
	to_ha <- c(0.4047, 1, 0.0001)
	j <- which(is.na(d$share))
	d$share[j] <- (d$crop_qty[j] * to_ha[match(d$crop_unit[j], 5:7)]) / (plot_qty[j] * to_ha[match(plot_unit[j], 5:7)])
	d$share[which(d$share <= 0 | d$share > 1.1)] <- NA
	d$share <- pmin(d$share, 1)
	# single crop on the plot
	pk <- paste(d$hhid, d$plotid)
	d$share[which(is.na(d$share) & !d$mixed & !(pk %in% pk[duplicated(pk)]))] <- 1
	d$crop_qty <- d$crop_unit <- NULL

	# the file with conversion factors has kg for most units, and liter for some
	conv <- conv[conv$kg == 1, ]
	convkey <- paste(conv$cropcode, conv$nscode)

	# seed that was left over, free, or bought from two sources
	seed_kg <- rep(0, nrow(rseed))
	for (i in c(6, 10, 18, 30)) {
		qty <- rseed[[paste0("s11eq", i, "a")]]
		unit <- rseed[[paste0("s11eq", i, "b")]]
		kg <- conv$conversion[match(paste(rseed$cropcode, unit), convkey)]
		kg[which(unit == 1)] <- 1
		kg[which(unit == 2)] <- 0.001
		# not all amounts are known
		seed_kg <- seed_kg + ifelse(is.na(qty), 0, qty * kg)
	}
	seed_kg[which(rseed$s11eq3 != 1)] <- NA
	sk <- paste(rseed$hhid, rseed$plotid, rseed$cropcode)
	ck <- paste(d$hhid, d$plotid, d$cropcode)
	d$seed_kg <- seed_kg[match(ck, sk)]
	d$seed_kg[ck %in% c(ck[duplicated(ck)], sk[duplicated(sk)])] <- NA

### harvest
	unit <- rharv$sa3q6a2
	kg <- conv$conversion[match(paste(rharv$cropcode, unit), convkey)]
	kg[which(unit == 1)] <- 1
	kg[which(unit == 2)] <- 0.001
	kg[which(unit %in% 3:4)] <- NA
	# bundles of cereals and pulses are not threshed
	kg[which(unit %in% 61:63 & rharv$cropcode %in% c(1010, 1070, 1080:1083, 1100, 1110:1112, 2010, 2020, 2040, 2150, 2220, 2280))] <- NA
	# maize: can be on the cob, unless it is in a large bag or in a unit that is used for grain (e.g. mudu)
	kg[which(!(unit %in% c(1:2, 5:15, 23:24)) & rharv$cropcode %in% 1080:1083)] <- NA
	stress <- c("drought", "flood", "pests", "other", "theft", "other", "other", "other", NA, NA, "other")[match(rharv$sa3q4, 1:11)]
	harv <- data.frame(
		hhid = rharv$hhid,
		plotid = rharv$plotid,
		cropcode = rharv$cropcode,
		harv_kg = rharv$sa3q6a1 * kg,
		season_constraint = stress
	)
	harv <- harv[!is.na(harv$cropcode), ]

	# match by household, plot and crop. Harvests of a crop that is recorded twice on a plot can not be assigned
	ck <- paste(d$hhid, d$plotid, d$cropcode)
	hk <- paste(harv$hhid, harv$plotid, harv$cropcode)
	m <- match(ck, hk)
	m[ck %in% c(ck[duplicated(ck)], hk[duplicated(hk)])] <- NA
	# the code can be general in one visit and specific in the other (e.g. "yam" and "white yam")
	gk <- d$cropcode
	i <- gk %in% c(1050:1092, 1100:1124)
	gk[i] <- gk[i] %/% 10
	gk <- paste(d$hhid, d$plotid, gk)
	hg <- harv$cropcode
	i <- hg %in% c(1050:1092, 1100:1124)
	hg[i] <- hg[i] %/% 10
	hg <- paste(harv$hhid, harv$plotid, hg)
	i <- which(is.na(m) & !(gk %in% gk[duplicated(gk)]) & !(gk %in% hg[duplicated(hg)]))
	m[i] <- match(gk[i], hg)
	d$harv_kg <- harv$harv_kg[m]
	d$season_constraint <- harv$season_constraint[m]
	# trees: the harvest since the previous visit is a part of the annual harvest
	d$harv_kg[d$perennial] <- NA

	geo <- data.frame(hhid = rgeo$hhid, longitude = rgeo$LON_DD_MOD, latitude = rgeo$LAT_DD_MOD, elevation = rgeo$srtm_nga)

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
	d$planting_date[which(d$planting_date < "2012-01" & annual)] <- NA
	d$harv_kg[which(d$harv_kg <= 0)] <- NA
	d$yield <- d$harv_kg / area
	d$yield[which(d$yield > 10000 & annual)] <- NA
	d$yield[which(d$yield < 10 | d$yield > 100000)] <- NA
	d$yield_isfresh <- TRUE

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
	d$survey_year <- 2012L
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- 5000

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
