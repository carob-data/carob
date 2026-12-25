# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: tanaposi, masuku, custard apple, pine

## NEW VARIABLES
# slope_class: slope of the plot as a class (flat, gentle slope, moderate slope, steep slope)

carob_script <- function(path) {

"
Malawi - Fifth Integrated Household Survey 2019-2020

The Integrated Household Survey is one of the primary instruments implemented by the Government of Malawi through the National Statistical Office (NSO) roughly every 3-5 years to monitor and evaluate the changing conditions of Malawian households. The IHS data have, among other insights, provided benchmark poverty and vulnerability indicators to foster evidence-based policy formulation and monitor the progress of meeting the Millennium Development Goals (MDGs), the goals listed as part of the Malawi Growth and Development Strategy (MGDS) and now the Sustainable Development Goals (SDGs).
"

	issues <- "
	Yield of an intercrop uses the midpoint of the class for the part of the plot with the crop (e.g. 0.125 for less than 1/4).
	Chitowe is 23:21:0+4S; the 21 is taken to be P2O5, but the questionnaire does not say so. The grades of D compound and of the other compound fertilizers are not given.
	The weights of local units are from later survey rounds (collected between 2010 and 2019), not from the farms in this survey.
	BEANS is taken to be common bean; the crop list does not name the species.
"

	notes <- "
	The names and rules are the same as in the scripts for the other rounds of the survey (doi:10.48529/w1jq-qh85, 4q9f-2288, g2p9-9r19, mpyk-ds48, j88n-m216).
	Harvests in pails, bags, baskets, bunches, pieces, bales and ox-carts were converted to kg with the factors of the survey by crop, condition (shelled or not) and region. A bag of 50 kg is a size, and not the weight for all crops: e.g. 22 to 25 kg for unshelled groundnut, 20 kg for burley tobacco and 13 to 24 kg for nkhwani (pumpkin leaves). The nominal weight of a bag is used if there is no factor.
	Yield is NA for unshelled maize, sorghum, millets and pulses, because that is not the weight of grain. Unshelled groundnut, bambara groundnut and rice (paddy) were kept.
	Crop area is the plot area times the part of the plot with the crop. That part is 1 for a pure stand, and if the crop was planted in the entire plot.
	Plot area is the measured (GPS) area, or else the estimate of the farmer. field_size is the size of the plot, not the area with the crop. Fertilizer amounts are per ha of plot.
	The reported total amount of fertilizer (kg) is used, or else the quantity and unit. N, P, K and S are NA if the grade is not known.
	The harvest_date is the first month of harvest.
	The soil type 'between sandy and clay' is loam. Diverting a stream is gravity irrigation.
	Yield of permanent crops is only given for plantations, because there is no area for scattered trees.
	There are no households in this dataset that are also in the panel survey of 2019 (doi:10.48529/j88n-m216).
	The survey asks about the last completed rainy season, 2017/2018 or 2018/2019.
	Planting years of the rainy season were corrected where the month shows that the year is wrong (609 records); other dates outside September 2017 to June 2019 are NA.
	Per-ha values are NA if the area with the crop is smaller than 0.005 ha (50 m2; 269 harvests). Other clear errors were set to NA: yields above 10,000 kg/ha for grains, seeds, leaves and cotton (178 records, e.g. maize 9.6 million kg/ha) and above 100,000 kg/ha for other crops (8), fertilizer above 1,000 kg/ha (381) and seed rates above 1,000 kg/ha (48).
	170 records without a crop name, or with a name that could not be identified (e.g. pakhomo, namalunga, ntchesi) were removed. The names of 'other' crops are in the plot tables.
	For 21 records of groundnut the variety in the crop name was used instead of the variety that was reported separately.
	There is no weight for 3,020 harvests, e.g. bunches of banana, baskets of mango, large pails of tanaposi, and pails of cowpea.
	39 records have no coordinates in the source.
	MISSING: harvest moisture, land tenure (not in the public files).
	NOT PROCESSED: number of trees and harvest period of permanent crops, organic fertilizer amounts, pesticide types and amounts, labour, expected harvest, crop value, sales, storage, coupons, previous crops, crop residue use, soil quality, erosion and erosion control, fallow history, irrigation application method, livestock, fisheries, consumption, roster.
"

	uri <- "doi:10.48529/mpyk-ds48"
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
		related_to = "survey:doi_10.48529_w1jq-qh85;survey:doi_10.48529_g2p9-9r19",
		data_citation = "National Statistical Office. Malawi - Fifth Integrated Household Survey 2019-2020. World Bank. https://doi.org/10.48529/mpyk-ds48"
	)

	fgeo <- ff[basename(ff) == "householdgeovariables_ihs5.csv"]
	fhh <- ff[basename(ff) == "hh_mod_a_filt.csv"]
	fc <- ff[basename(ff) == "ag_mod_c.csv"]
	fd <- ff[basename(ff) == "ag_mod_d.csv"]
	fg <- ff[basename(ff) == "ag_mod_g.csv"]
	fj <- ff[basename(ff) == "ag_mod_j.csv"]
	fk <- ff[basename(ff) == "ag_mod_k.csv"]
	fm <- ff[basename(ff) == "ag_mod_m.csv"]
	fp <- ff[basename(ff) == "ag_mod_p.csv"]

	rgeo <- read.csv(fgeo)
	rhh <- read.csv(fhh)
	rc <- read.csv(fc)
	rd <- read.csv(fd)
	rg <- read.csv(fg)
	rj <- read.csv(fj)
	rk <- read.csv(fk)
	rm <- read.csv(fm)
	rp <- read.csv(fp)

	rc$hhid <- as.character(rc$case_id)
	rd$hhid <- as.character(rd$case_id)
	rg$hhid <- as.character(rg$case_id)
	rj$hhid <- as.character(rj$case_id)
	rk$hhid <- as.character(rk$case_id)
	rm$hhid <- as.character(rm$case_id)
	rp$hhid <- as.character(rp$case_id)

	hh <- data.frame(hhid = as.character(rhh$case_id), district = rhh$district, region = match(rhh$region, c("North", "Central", "Southern")), reside = match(rhh$reside, c("URBAN", "RURAL")), survey_year = as.integer(substr(rhh$interviewDate, 1, 4)))
	geo <- data.frame(hhid = as.character(rgeo$case_id), longitude = rgeo$ea_lon_mod, latitude = rgeo$ea_lat_mod, elevation = rgeo$srtm_1k)
	hh <- merge(hh, geo, by = "hhid", all.x = TRUE)

	## the labels in this dataset are replaced by the codes of the questionnaire, as used in the other survey rounds
	cropnames <- c("MAIZE LOCAL", "MAIZE COMPOSITE/OPV", "MAIZE HYBRID", "MAIZE HYBRID RECYCLED", "TOBACCO BURLEY", "TOBACCO FLUE CURED", "TOBACCO NNDF", "TOBACCO SDF", "TOBACCO ORIENTAL", "OTHER TOBACCO (SPECIFY)", "GROUNDNUT CHALIMBANA", "GROUNDNUT CG7", "GROUNDNUT MANI-PINTAR", "GROUNDNUT MAWANGA", "GROUNDNUT JL24", "OTHER GROUNDNUT (SPECIFY)", "RICE LOCAL", "RICE FAYA", "RICE PUSA", "RICE TCG10", "RICE IET4094 (SENGA)", "RICE WAMBONE", "RICE KILOMBERO", "RICE ITA", "RICE MTUPATUPA", "OTHER RICE (SPECIFY)", "GROUND BEAN(NZAMA)", "SWEET POTATO", "IRISH [MALAWI] POTATO", "WHEAT", "FINGER MILLET(MAWERE)", "SORGHUM", "PEARL MILLET(MCHEWERE)", "BEANS", "SOYABEAN", "PIGEONPEA(NANDOLO)", "COTTON", "SUNFLOWER", "SUGAR CANE", "CABBAGE", "TANAPOSI", "NKHWANI", "THERERE/OKRA", "TOMATO", "ONION", "PEA", "PAPRIKA", "OTHER (SPECIFY)", "49")
	treenames <- c("CASSAVA", "TEA", "COFFEE", "MANGO", "ORANGE", "PAWPAW/PAPAYA", "BANANA", "AVOCADO", "GUAVA", "LEMON", "NAARTJE (TANGERINE)", "PEACH", "[CUSTADE APPLE] POZA", "MEXICAN APPLE [MASUKU]", "MASAU", "PINEAPPLE", "MACADAMIA", "FODDER TREES", "FERTILISER TREES", "FUEL WOOD TREES", "OTHER (SPECIFY)")
	months <- toupper(month.name)
	yesno <- c("YES", "NO")
	shares <- c("LESS THAN 1/4", "1/4", "1/2", "3/4", "MORE THAN 3/4")
	seedunits <- c("GRAM", "KILOGRAM", "2 KG BAG", "3 KG BAG", "3.7 KG BAG", "5 KG BAG", "10 KG BAG", "50 KG BAG")
	units <- c("KILOGRAM", "50 KG BAG", "90 KG BAG", "PAIL (SMALL)", "PAIL (LARGE)", "NO 10 PLATE", "NO 12 PLATE", "BUNCH", "PIECE", "BALE", "BASKET (DENGU)", "OX-CART", "OTHER (SPECIFY)")
	areaunits <- c("ACRE", "HECTARE", "SQUARE METERS")
	soils <- c("SANDY", "BETWEEN SANDY &AMP; CLAY", "CLAY")
	slopes <- c("FLAT", "SLIGHT SLOPE", "MODERATE SLOPE", "STEEP, HILLY")
	irrigations <- c("DIVERT STREAM", "BUCKET", "HAND PUMP", "TREADLE PUMP", "MOTOR PUMP", "GRAVITY", "RAINFED/NO IRRIGATION", "OTHER (SPECIFY)")
	waters <- c("WELL", "BOREHOLE", "LAKE / POND", "RIVER / STREAM")
	fertilizers <- c("23:21:0+4S/CHITOWE", "DAP", "CAN", "UREA", "D COMPOUND", "OTHER FERTILIZER (SPECIFY)")
	fertunits <- c("GRAM", "KILOGRAM", "2 KG BAG", "3 KG BAG", "5 KG BAG", "10 KG BAG", "50 KG BAG")

	rg$crop_code <- match(rg$crop_code, cropnames)
	rg$ag_g01 <- ifelse(rg$ag_g01 == "", NA, ifelse(grepl("^Pure", rg$ag_g01), 1, 2))
	rg$ag_g02 <- match(rg$ag_g02, yesno)
	rg$ag_g03 <- match(toupper(rg$ag_g03), shares)
	rg$ag_g04b <- match(rg$ag_g04b, seedunits)
	rg$ag_g05a <- match(rg$ag_g05a, months)
	rg$ag_g0f <- match(rg$ag_g0f, c("LOCAL", "IMPROVED"))
	rg$ag_g11a <- match(rg$ag_g11a, c("Drought", "Rains", "Fire", "Insects", "Animals", "Crop theft", "Diseases", "Community problems", "Lack of hired labor", "Other (Specify)", "Irregular Rains", "Floods"))
	rg$ag_g12a <- match(rg$ag_g12a, months)
	rg$ag_g13b <- match(rg$ag_g13b, units)
	rg$ag_g13c <- match(substr(rg$ag_g13c, 1, 1), c("S", "U", "N"))

	rm$crop_code <- match(rm$crop_code, cropnames)
	rm$ag_m01 <- ifelse(rm$ag_m01 == "", NA, ifelse(grepl("^Pure", rm$ag_m01), 1, 2))
	rm$ag_m02 <- match(rm$ag_m02, yesno)
	rm$ag_m03 <- match(toupper(rm$ag_m03), shares)
	rm$ag_m04b <- match(rm$ag_m04b, seedunits)
	rm$ag_m05a <- match(rm$ag_m05a, months)
	rm$ag_m0f <- match(rm$ag_m0f, c("LOCAL", "COMPOSITE", "HYBRID"))
	rm$ag_m11b <- match(rm$ag_m11b, units)
	rm$ag_m11c <- match(substr(rm$ag_m11c, 1, 1), c("S", "U", "N"))
	rm$ag_m12a <- match(rm$ag_m12a, months)

	rp$ag_p0c <- match(rp$ag_p0c, treenames)
	rp$ag_p01 <- match(rp$ag_p01, c("PLANTATION", "SCATTERED"))
	rp$ag_p02b <- match(rp$ag_p02b, areaunits)
	rp$ag_p09b <- match(sub("OTHER\\(", "OTHER (", rp$ag_p09b), units)
	rp$ag_p09_1 <- match(rp$ag_p09_1, c("FRESH", "DRY"))

	rc$ag_c04b <- match(rc$ag_c04b, areaunits)
	rj$ag_j05b <- match(rj$ag_j05b, areaunits)

	rd$ag_d21 <- match(toupper(sub(" *\\(.*", "", rd$ag_d21)), soils)
	rd$ag_d26 <- match(toupper(rd$ag_d26), slopes)
	rd$ag_d28a <- match(toupper(rd$ag_d28a), irrigations)
	rd$ag_d30 <- match(toupper(rd$ag_d30), waters)
	rd$ag_d36 <- match(rd$ag_d36, yesno)
	rd$ag_d38 <- match(rd$ag_d38, yesno)
	rd$ag_d39a <- match(rd$ag_d39a, fertilizers)
	rd$ag_d39c <- match(rd$ag_d39c, fertunits)
	rd$ag_d39g <- match(rd$ag_d39g, fertilizers)
	rd$ag_d39i <- match(rd$ag_d39i, fertunits)
	rd$ag_d40 <- match(rd$ag_d40, yesno)
	rd$ag_d62 <- match(sub(" *\\(.*", "", rd$ag_d62), c("Traditional Ridging", "Tied or Box Ridging", "Planting Pits", "Zero Tillage", "Ripping", "Minimum Tillage"))
	rd$ag_d63a <- match(rd$ag_d63a, c("Hand Hoe", "Animal, mouldboard plough", "Animal, disc plough", "Animal, ripper", "Tractor, mouldboard plough", "Tractor, disc plough", "Tractor, ripper"))

	rk$ag_k22 <- match(toupper(sub(" *\\(.*", "", rk$ag_k22)), soils)
	rk$ag_k27 <- match(toupper(rk$ag_k27), slopes)
	rk$ag_k29a <- match(toupper(rk$ag_k29a), irrigations)
	rk$ag_k31 <- match(toupper(rk$ag_k31), waters)
	rk$ag_k37 <- match(rk$ag_k37, yesno)
	rk$ag_k39 <- match(rk$ag_k39, yesno)
	rk$ag_k40a <- match(rk$ag_k40a, fertilizers)
	rk$ag_k40c <- match(rk$ag_k40c, fertunits)
	rk$ag_k40f <- match(rk$ag_k40f, fertilizers)
	rk$ag_k40h <- match(rk$ag_k40h, fertunits)
	rk$ag_k41 <- match(rk$ag_k41, yesno)

	# variety names; the spelling is as in the scripts for the other survey rounds
	rg$variety <- trimws(ifelse(rg$ag_g0e_1 == "Other (Specify)", rg$ag_g0e_1_oth, rg$ag_g0e_1))
	rm$variety <- trimws(ifelse(rm$ag_m0e == "Other (Specify)", rm$ag_m0e_oth, rm$ag_m0e))
	spelling <- c("CG 7" = "CG7", "Mani Pintar" = "Manipinta", "PAN 4m-19" = "PAN 4M-19", "DK8031" = "DK 8031", "DK8041" = "DK 8041", "MR1724" = "MR 1724", "ZM621" = "ZM 621", "Lady rosetta" = "Lady Rosetta", "Mnkanachitosi," = "Mnkanachitosi", "ABH43" = "ABH 43")
	i <- rg$variety %in% names(spelling)
	rg$variety[i] <- spelling[rg$variety[i]]
	i <- rm$variety %in% names(spelling)
	rm$variety[i] <- spelling[rm$variety[i]]
	rg$variety <- sub("^(MH|CZR)([0-9])", "\\1 \\2", sub("^Pan ", "PAN ", rg$variety))
	rm$variety <- sub("^(MH|CZR)([0-9])", "\\1 \\2", sub("^Pan ", "PAN ", rm$variety))

	rg$field_id <- paste(rg$gardenid, rg$plotid, sep = "_")
	rm$field_id <- paste(rm$gardenid, rm$plotid, sep = "_")
	rp$field_id <- paste(rp$gardenid, rp$plotid, sep = "_")
	rc$field_id <- paste(rc$gardenid, rc$plotid, sep = "_")
	rj$field_id <- paste(rj$gardenid, rj$plotid, sep = "_")
	rd$field_id <- paste(rd$gardenid, rd$plotid, sep = "_")
	rk$field_id <- paste(rk$gardenid, rk$plotid, sep = "_")

	## one table with the crops of the rainy season (G), the dry season (M), and the permanent crops (P)
	rg <- rg[!is.na(rg$crop_code), ]
	rm <- rm[!is.na(rm$crop_code), ]
	rp <- rp[!is.na(rp$ag_p0c), ]
	# the names of "other" crops are in the plot tables
	g <- merge(rg, rd[, c("hhid", "field_id", "ag_d20_oth", "ag_d20b_oth")], by = c("hhid", "field_id"), all.x = TRUE)
	m <- merge(rm, rk[, c("hhid", "field_id", "ag_k21_oth", "ag_k21b_oth")], by = c("hhid", "field_id"), all.x = TRUE)
	g <- data.frame(hhid = g$hhid, field_id = g$field_id, season = "wet", code = g$crop_code, other = ifelse(g$crop_code == 49, g$ag_d20b_oth, g$ag_d20_oth), variety = g$variety, seed_type = c("local", "improved")[g$ag_g0f],
		stand = g$ag_g01, entire = g$ag_g02, share = g$ag_g03, seed = g$ag_g04a, seed_unit = g$ag_g04b, plant_month = g$ag_g05a, plant_year = g$ag_g05b, reason = g$ag_g11a, harvest_month = g$ag_g12a,
		harvest = g$ag_g13a, unit = g$ag_g13b, unit_other = g$ag_g13b_oth, condition = g$ag_g13c)
	m <- data.frame(hhid = m$hhid, field_id = m$field_id, season = "dry", code = m$crop_code, other = ifelse(m$crop_code == 49, m$ag_k21b_oth, m$ag_k21_oth), variety = m$variety, seed_type = c("local", "OPV", "hybrid")[m$ag_m0f],
		stand = m$ag_m01, entire = m$ag_m02, share = m$ag_m03, seed = m$ag_m04a, seed_unit = m$ag_m04b, plant_month = m$ag_m05a, plant_year = m$ag_m05b, reason = m$ag_m10a, harvest_month = m$ag_m12a,
		harvest = m$ag_m11a, unit = m$ag_m11b, unit_other = m$ag_m11b_oth, condition = m$ag_m11c)
	# codes above 1000 are used for permanent crops
	p <- data.frame(hhid = rp$hhid, field_id = rp$field_id, season = "permanent", code = 1000 + rp$ag_p0c, other = ifelse(rp$ag_p0c_oth %in% c("", NA), rp$ag_p0_crops, rp$ag_p0c_oth),
		harvest = rp$ag_p09a, unit = rp$ag_p09b, unit_other = rp$ag_p09b_oth, condition = 3, plantation = ifelse(rp$ag_p01 == 1, rp$ag_p02a, NA), plantation_unit = rp$ag_p02b)
	# dried cassava is not the weight of fresh roots
	p$harvest[which(p$code == 1001 & rp$ag_p09_1 == 2)] <- NA
	d <- carobiner::bindr(g, m, p)

	## plot area, and plot management
	r <- rbind(
		data.frame(hhid = rc$hhid, field_id = rc$field_id, season = "wet", acre = rc$ag_c04c, area = rc$ag_c04a, area_unit = rc$ag_c04b),
		data.frame(hhid = rj$hhid, field_id = rj$field_id, season = "dry", acre = rj$ag_j05c, area = rj$ag_j05a, area_unit = rj$ag_j05b)
	)
	x <- carobiner::bindr(
		data.frame(hhid = rd$hhid, field_id = rd$field_id, season = "wet", organic = rd$ag_d36, fertilized = rd$ag_d38,
			type1 = rd$ag_d39a, other1 = rd$ag_d39a_oth, quantity1 = rd$ag_d39b, unit1 = rd$ag_d39c, total1 = rd$ag_d39d,
			type2 = rd$ag_d39g, other2 = rd$ag_d39g_oth, quantity2 = rd$ag_d39h, unit2 = rd$ag_d39i, total2 = rd$ag_d39j,
			pesticide = rd$ag_d40, irrigation = rd$ag_d28a, water = rd$ag_d30, soil = rd$ag_d21, slope = rd$ag_d26, landprep = rd$ag_d62, traction = rd$ag_d63a, weeding_times = rd$ag_d39_1),
		data.frame(hhid = rk$hhid, field_id = rk$field_id, season = "dry", organic = rk$ag_k37, fertilized = rk$ag_k39,
			type1 = rk$ag_k40a, other1 = rk$ag_k40a_oth, quantity1 = rk$ag_k40b, unit1 = rk$ag_k40c, total1 = rk$ag_k40d,
			type2 = rk$ag_k40f, other2 = rk$ag_k40f_oth, quantity2 = rk$ag_k40g, unit2 = rk$ag_k40h, total2 = rk$ag_k40i,
			pesticide = rk$ag_k41, irrigation = rk$ag_k29a, water = rk$ag_k31, soil = rk$ag_k22, slope = rk$ag_k27, weeding_times = rk$ag_k40_1)
	)

	# weight (kg) of local units by region, crop, unit and condition (1 shelled, 2 unshelled, 3 not applicable).
	# Codes above 1000 are used for permanent crops. Bunches of banana (units 8A, 8B and 8C) have no size in the data
	f1 <- ff[basename(ff) == "ihs_seasonalcropconversion_factor_2020.csv"]
	f2 <- ff[basename(ff) == "ihs_treeconversion_factor_2020.csv"]
	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	conv <- rbind(
		data.frame(region = r1$region, code = r1$crop_code, unit = r1$unit_code, condition = r1$condition, kg = r1$conversion),
		data.frame(region = r2$region, code = 1000 + r2$crop_code, unit = r2$unit_code, condition = 3, kg = r2$conversion)
	)

	stopifnot(!anyDuplicated(x[, c("hhid", "season", "field_id")]))
	stopifnot(!anyDuplicated(r[, c("hhid", "season", "field_id")]))
	stopifnot(!anyDuplicated(hh$hhid))

	## crops
	crops <- data.frame(
		code = c(1:47, 1001:1017),
		crop = c(rep("maize", 4), rep("tobacco", 6), rep("groundnut", 6), rep("rice", 10), "bambara groundnut", "sweetpotato", "potato", "wheat", "finger millet", "sorghum", "pearl millet", "common bean", "soybean", "pigeon pea", "cotton", "sunflower", "sugarcane", "cabbage", "tanaposi", "pumpkin leaves", "okra", "tomato", "onion", "pea", "bell pepper",
			"cassava", "tea", "coffee", "mango", "orange", "papaya", "banana", "avocado", "guava", "lemon", "tangerine", "peach", "custard apple", "masuku", "indian jujube", "pineapple", "macadamia nut"),
		crop_variety = c(rep(NA, 10), "Chalimbana", "CG7", "Manipinta", "Mawanga", "JL24", NA, NA, "Faya", "Pusa", "TCG10", "IET4094", "Wambone", "Kilombero", "ITA", "Mtupatupa", rep(NA, 39)),
		crop_type = c("local", "OPV", "hybrid", "hybrid recycled", "burley", "flue cured", "NNDF", "SDF", "oriental", rep(NA, 7), "local", rep(NA, 47))
	)
	# names given for "other" crops. Local names follow the Malawi Food List
	# (https://www.neverendingfood.org/wp-content/uploads/2023/01/Malawi-Food-List.pdf)
	# and https://cales.arizona.edu/OALS/malawi/PLUS/appe.pdf. Nseula is cowpea according to the IHS4 and IHS5 data ("COWPEAS(NSEULA)").
	other <- c(
		"COWPEAS" = "cowpea", "COW PEAS" = "cowpea", "KHOBWE" = "cowpea", "COW PEAS (KHOBWE)" = "cowpea", "NSEULA" = "cowpea", "COWPEAS(NSEULA)" = "cowpea", "SEWULA" = "cowpea",
		"LABLAB" = "lablab", "NKHUNGUDZU" = "lablab",
		"MUCUNA" = "velvet bean", "VELVET BEANS" = "velvet bean",
		"SESAME" = "sesame", "SESAME SEEDS" = "sesame", "CHITOWE" = "sesame",
		"NZAMA" = "bambara groundnut", "MZAMA" = "bambara groundnut", "GROUNDBEAN" = "bambara groundnut",
		"GROUNDNUTS WINTON" = "groundnut",
		"BUTTER BEANS" = "lima bean",
		"TCHANA" = "chickpea", "CHICK PEA (TCHANA)" = "chickpea",
		"NSAWAWA" = "pea", "SAWAWA" = "pea", "GREEN PEAS" = "pea",
		"MAIZE" = "maize", "LOCAL MAIZE AND HYBRID" = "maize", "POPCORN MAIZE" = "maize", "ENGLISH MAIZE" = "maize",
		"TAMBALA RICE" = "rice", "RICE AMBONI" = "rice",
		"MAPIRA" = "sorghum", "SOURGRAM(MAPILA)" = "sorghum", "MISALE" = "sorghum",
		"TOBBACO" = "tobacco",
		"INDIAN HEMP" = "hemp",
		"SUGARCANE" = "sugarcane", "SUGAR CANE" = "sugarcane", "SUGARCANES" = "sugarcane", "SUNGARCANE" = "sugarcane", "SUGARCANED" = "sugarcane",
		"CASSAVA" = "cassava", "CHINANGWA" = "cassava",
		"YAM" = "yam", "YAMS" = "yam",
		"COCO YAM" = "taro",
		"CUCUMBER" = "cucumber", "CUCUMBERS" = "cucumber", "NKHAKA" = "cucumber",
		"PUMPKIN" = "pumpkin",
		"NKHWANI" = "pumpkin leaves",
		"MPHONDA" = "bottle gourd", "MPONDA" = "bottle gourd", "PHONDA" = "bottle gourd",
		"WATERMELON" = "watermelon", "WATER MELON" = "watermelon", "WATER MILL" = "watermelon",
		"OKRA" = "okra", "OKLA(THELELE)" = "okra", "THERERE" = "okra",
		"EGGPLANT" = "eggplant", "EGG PLANT" = "eggplant", "EGG PLANTS" = "eggplant", "MABILINGANYA" = "eggplant", "BIRINGANO" = "eggplant",
		"CARROT" = "carrot", "CARROTS" = "carrot",
		"RAPE" = "tanaposi", "REP" = "tanaposi", "MPIRU" = "tanaposi", "MPILU" = "tanaposi",
		"MUSTARD" = "mustard", "MASTURD" = "mustard", "MPIRU (MUSTARD)" = "mustard", "MUSTARD MPILU" = "mustard", "MUSTARD/MPILU" = "mustard",
		"CHINESE CABBAGE" = "chinese cabbage", "CHINESE" = "chinese cabbage", "CHENESE" = "chinese cabbage", "CHINESE VEGETABLES" = "chinese cabbage",
		"BONONGWE" = "amaranth",
		"LETTUCE" = "lettuce",
		"SPINACH" = "spinach",
		"BROCCOLI" = "broccoli",
		"COCOA" = "cocoa",
		"MANGO" = "mango",
		"BANANAS" = "banana",
		"PAWPAW" = "papaya",
		"NAARTJE" = "tangerine",
		"PINEAPPLE" = "pineapple",
		"MACADAMIA" = "macadamia nut",
		"MPOZA" = "custard apple", "MPHOZA" = "custard apple",
		"MASUKU" = "masuku",
		"APPLE" = "apple", "APPLES" = "apple", "APPLE'S" = "apple",
		"PEACH" = "peach", "PEACHES" = "peach", "PICHESI" = "peach",
		"PLUMS" = "plum",
		"APRICOT" = "apricot",
		"JAMBULA" = "java plum", "MAJAMBULA" = "java plum",
		"MULBERRY" = "mulberry", "MULBERRIES" = "mulberry", "MABULOSI" = "mulberry", "MALBEN (MABULOSI)" = "mulberry",
		"GRANADILLA" = "passion fruit", "GRANADILLAS" = "passion fruit",
		"BWEMBA" = "tamarind", "MBWEMBA" = "tamarind",
		"BOABOA" = "baobab", "MALAMBE" = "baobab", "MULAMBE" = "baobab",
		"BLACKBERRY" = "blackberry",
		"COCONUT" = "coconut",
		"DATES" = "date",
		"MORINGA" = "moringa", "MORINGA(CHAMMWAMBA)" = "moringa", "CHAMMWAMBA" = "moringa", "MAURINGA (CHAMMWAMBA)" = "moringa", "MAURINGA TREE (CHAMMWAMBA)" = "moringa",
		"ACACIA" = "acacia", "ACACIAS" = "acacia", "ACCACIA" = "acacia", "ACCACIAS" = "acacia", "ACECIA" = "acacia", "ACASSIA" = "acacia", "ALCACIA" = "acacia", "ALCASIA" = "acacia",
		"MSANGU" = "white acacia", "NSANGU" = "white acacia",
		"MTHETHE" = "whitethorn acacia", "NTHETHE" = "whitethorn acacia",
		"EUCALYPTUS" = "eucalyptus", "EUCALYPTUS GLOBUS" = "eucalyptus", "EUCALYPTUS GLOBUS(BLUEGUM)" = "eucalyptus", "BLUEGUM" = "eucalyptus", "BLUGUM" = "eucalyptus", "BLUEGAM" = "eucalyptus", "BLUE GUM" = "eucalyptus", "BLUE GAM" = "eucalyptus", "BLUGAM" = "eucalyptus", "BLUEGOM" = "eucalyptus", "BLUGUEM" = "eucalyptus", "BRUEGAM" = "eucalyptus", "BRUGUM" = "eucalyptus",
		"MALAINA" = "gmelina", "MALAYINA" = "gmelina",
		"GLISIDIA" = "gliricidia", "GLYLICIDIA" = "gliricidia", "GLICIDIA" = "gliricidia",
		"PINE" = "pine",
		"BAMBOO" = "bamboo",
		"JAKARANDA" = "jacaranda",
		"KACHERE" = "fig",
		"MSEKESE" = "camel's foot tree",
		"MVUNGUTI" = "sausage tree",
		"MATOWO" = "african chewing gum",
		"KADALE" = "velvet bush willow",
		"NTOMBOZI" = "horn-pod tree"
	)
	d <- merge(d, crops, by = "code", all.x = TRUE)
	name <- toupper(trimws(gsub("[[:space:]]+", " ", d$other)))
	name <- gsub("^T[0-9]+ | TREES?$", "", name)
	i <- is.na(d$crop)
	d$crop[i] <- other[name[i]]
	# "other" crops without a name, or with a name that could not be identified
	d <- d[!is.na(d$crop), ]

	d$variety[is.na(d$variety)] <- ""
	d$variety <- trimws(d$variety)
	d$variety[toupper(d$variety) %in% c("", "0", "N/A", "LOCAL", "LOCAL MAIZE", "HYBRID MAIZE", "IMPROVED", "MIXEDSEEDS", "WHITE", "YELLOW", "REDCOLOURED", "DON'T KNOW", "OTHER (SPECIFY)", "UKA", "NOTFAMILIARWITHTHEVARIETY", "SHEISNOTFAMILIARWITHTHEVARIETY")] <- NA
	# the crop code identifies the variety of most groundnut and rice
	i <- !is.na(d$crop_variety)
	d$variety[i] <- d$crop_variety[i]
	d$variety_type <- ifelse(is.na(d$crop_type), d$seed_type, d$crop_type)

	parts <- c("maize" = "grain", "rice" = "grain", "wheat" = "grain", "sorghum" = "grain", "finger millet" = "grain", "pearl millet" = "grain",
		"groundnut" = "seed", "bambara groundnut" = "seed", "common bean" = "seed", "lima bean" = "seed", "soybean" = "seed", "pigeon pea" = "seed", "pea" = "seed", "cowpea" = "seed", "chickpea" = "seed", "lablab" = "seed", "velvet bean" = "seed", "sunflower" = "seed", "sesame" = "seed", "mustard" = "seed", "coffee" = "seed", "cocoa" = "seed", "macadamia nut" = "seed",
		"tobacco" = "leaves", "tea" = "leaves", "cabbage" = "leaves", "chinese cabbage" = "leaves", "tanaposi" = "leaves", "pumpkin leaves" = "leaves", "amaranth" = "leaves", "lettuce" = "leaves", "spinach" = "leaves",
		"cotton" = "bolls", "sugarcane" = "stems", "sweetpotato" = "tubers", "potato" = "tubers", "yam" = "tubers", "taro" = "tubers", "cassava" = "roots", "carrot" = "roots", "onion" = "bulbs", "garlic" = "bulbs",
		"okra" = "fruit", "tomato" = "fruit", "eggplant" = "fruit", "bell pepper" = "fruit", "chili pepper" = "fruit", "cucumber" = "fruit", "pumpkin" = "fruit", "bottle gourd" = "fruit", "watermelon" = "fruit",
		"mango" = "fruit", "orange" = "fruit", "papaya" = "fruit", "banana" = "fruit", "avocado" = "fruit", "guava" = "fruit", "lemon" = "fruit", "tangerine" = "fruit", "peach" = "fruit", "custard apple" = "fruit", "masuku" = "fruit", "indian jujube" = "fruit", "pineapple" = "fruit", "apple" = "fruit", "plum" = "fruit", "java plum" = "fruit", "mulberry" = "fruit", "passion fruit" = "fruit", "jackfruit" = "fruit", "tamarind" = "fruit", "baobab" = "fruit", "strawberry" = "fruit", "lychee" = "fruit", "apricot" = "fruit", "coconut" = "fruit", "blackberry" = "fruit")
	d$yield_part <- unname(parts[d$crop])
	d$yield_part[is.na(d$yield_part)] <- "none"

	## harvest in kg
	d <- merge(d, hh, by = "hhid", all.x = TRUE)
	unit_txt <- toupper(gsub("[^[:alnum:]]", "", d$unit_other))
	is_other <- which(d$unit == 13)
	nominal <- c("1" = 1, "2" = 50, "3" = 90)[as.character(d$unit)]
	i <- is_other[grepl("^[0-9]+KGS?(BAGS?)?$", unit_txt[is_other])]
	nominal[i] <- as.numeric(gsub("[^0-9]", "", unit_txt[i]))
	i <- is_other[unit_txt[is_other] %in% c("TONE", "TONES", "TONNE", "TAN", "TANS", "TORNES")]
	nominal[i] <- 1000
	d$unit[is_other] <- c("50KGBAG" = 2, "90KGBAG" = 3, "90KG" = 3, "90KGBAGS" = 3, "90KGS" = 3, "PAILSMALL" = 4, "SMALLPAIL" = 4, "PAILLARGE" = 5, "LARGEPAIL" = 5, "PAILMEDIUM" = 14, "BASKETDENGU" = 11, "DENGU" = 11, "OXCART" = 12, "PIECE" = 9, "PIECES" = 9)[unit_txt[is_other]]
	# weight of the unit by region, crop and condition (shelled or not); the weight for "not applicable" is used if there is none for the condition
	key <- paste(conv$region, conv$code, conv$unit, conv$condition)
	i <- match(paste(d$region, d$code, d$unit, d$condition), key)
	j <- match(paste(d$region, d$code, d$unit, 3), key)
	weight <- ifelse(is.na(i), conv$kg[j], conv$kg[i])
	weight[which(d$unit == 1)] <- 1
	weight <- ifelse(is.na(weight), nominal, weight)
	d$harvest_kg <- d$harvest * weight
	# Unshelled harvests (e.g. maize on the cob) are not the weight of grain. Groundnut, bambara groundnut and rice (paddy) are normally weighed unshelled.
	d$harvest_kg[which(d$condition == 2 & d$crop %in% c("maize", "sorghum", "finger millet", "pearl millet", "common bean", "pigeon pea", "pea", "soybean", "cowpea", "chickpea", "lablab", "velvet bean", "lima bean"))] <- NA

	## area
	d <- merge(d, r, by = c("hhid", "season", "field_id"), all.x = TRUE)
	# dry season crops on plots of the rainy season
	i <- which(d$season == "dry" & is.na(d$acre) & is.na(d$area))
	w <- r[r$season == "wet", ]
	j <- match(paste(d$hhid, d$field_id)[i], paste(w$hhid, w$field_id))
	d[i, c("acre", "area", "area_unit")] <- w[j, c("acre", "area", "area_unit")]
	# area of permanent crops is only asked for plantations
	i <- d$season == "permanent"
	d$area[i] <- d$plantation[i]
	d$area_unit[i] <- d$plantation_unit[i]
	# measured (GPS) area in acres, or else the estimate of the farmer in acres, hectares or m2
	d$field_size <- ifelse(is.na(d$acre), d$area * c("1" = 0.40468564224, "2" = 1, "3" = 0.0001)[as.character(d$area_unit)], d$acre * 0.40468564224)
	d$field_size[which(d$field_size <= 0)] <- NA
	# part of the plot with the crop: 1 if it is a pure stand or if it was planted in the entire plot, otherwise the midpoint of the class
	share <- c(0.125, 0.25, 0.5, 0.75, 0.875)[d$share]
	share[which(d$entire == 1 | d$stand == 1 | d$season == "permanent")] <- 1
	# several crops that were each a pure stand on the same plot were on separate parts of an unknown size
	n <- table(paste(d$hhid, d$season, d$field_id))
	i <- d$stand %in% 1 & !(d$entire %in% 1) & n[paste(d$hhid, d$season, d$field_id)] > 1 & d$season != "permanent"
	share[i] <- NA
	d$crop_area <- d$field_size * share
	d$yield <- d$harvest_kg / d$crop_area
	d$seed_rate <- d$seed * c("1" = 0.001, "2" = 1, "3" = 2, "4" = 3, "5" = 3.7, "6" = 5, "7" = 10, "8" = 50)[as.character(d$seed_unit)] / d$crop_area

	## fertilizer: two applications
	f <- data.frame(type = c(x$type1, x$type2), other = c(x$other1, x$other2), kg = c(x$total1, x$total2), quantity = c(x$quantity1, x$quantity2), unit = c(x$unit1, x$unit2))
	# the reported total (kg), or else the quantity and unit
	i <- is.na(f$kg)
	f$kg[i] <- f$quantity[i] * c("1" = 0.001, "2" = 1, "3" = 2, "4" = 3, "5" = 5, "6" = 10, "7" = 50)[as.character(f$unit[i])]
	f$product <- c("NPS", "DAP", "CAN", "urea", "D-compound", "unknown")[f$type]
	i <- which(f$type == 6)
	f$product[i] <- c("NPK" = "NPK", "UPK" = "NPK", "2020" = "NPK", "141818NPK" = "NPK", "AMMONIUMSULPHATE" = "DAS", "SA" = "DAS", "UREA" = "urea", "CAN" = "CAN",
		"CHITOWEANDUREA" = "NPS;urea", "UREAANDCHITOWE" = "NPS;urea", "MIXTUREOFCHITOWEANDUREA" = "NPS;urea", "MIXOFUREAANDCHITOWE" = "NPS;urea", "2321ANDUREA" = "NPS;urea", "2321ANDUREAMIX" = "NPS;urea", "MIXOF2321ANDUREA" = "NPS;urea", "CHITOWEMIXWITHUREA" = "NPS;urea", "UREA23210O4S" = "NPS;urea",
		"UREAANDNPK" = "urea;NPK", "NPKANDUREA" = "urea;NPK", "DAPANDUREA" = "DAP;urea", "CANANDUREA" = "CAN;urea", "UREAANDCAN" = "CAN;urea", "UREAANDCANFERTILIZER" = "CAN;urea", "MIXTUREOFUREAANDCAN" = "CAN;urea", "232104SCAN" = "NPS;CAN", "CHITOWEANDCAN" = "NPS;CAN", "CANANDNPK" = "CAN;NPK")[toupper(gsub("[^[:alnum:]]", "", f$other[i]))]
	f$product[i][is.na(f$product[i])] <- "unknown"
	# chitowe is 23:21:0+4S; the 21 is taken to be P2O5
	n <- data.frame(product = c("NPS", "DAP", "CAN", "urea", "DAS"), N = c(23, 18, 26, 46, 21), P = c(21 / 2.29, 20.1, 0, 0, 0), K = 0, S = c(4, 0, 0, 0, 24))
	n <- n[match(f$product, n$product), c("N", "P", "K", "S")] * f$kg / 100
	n$amount <- f$kg
	# no (second) application
	n[is.na(f$type) & is.na(f$kg), ] <- 0
	one <- 1:nrow(x)
	n <- n[one, ] + n[-one, ]
	n[!(x$fertilized %in% 1), ] <- NA
	n[x$fertilized %in% 2, ] <- 0
	n[which(is.na(x$type1) & is.na(x$total1) & x$fertilized == 1), ] <- NA
	x[, c("N_kg", "P_kg", "K_kg", "S_kg", "fertilizer_kg")] <- n
	both <- !is.na(f$product[-one])
	product <- f$product[one]
	product[both] <- paste(product[both], f$product[-one][both], sep = ";")
	x$fertilizer_type <- sapply(strsplit(product, ";"), \(p) paste(unique(p[!(p %in% c("NA", NA))]), collapse = ";"))
	x$fertilizer_type[x$fertilizer_type == ""] <- NA
	x$fertilizer_type[which(x$fertilized == 2)] <- "none"

	## plot management
	x$OM_used <- c(TRUE, FALSE)[x$organic]
	x$biocide_used <- c(TRUE, FALSE)[x$pesticide]
	x$irrigated <- x$irrigation != 7
	x$irrigation_lifting <- c("gravity", "manual", "hand pump", "treadle pump", "motorized pump", "gravity")[x$irrigation]
	x$irrigation_source <- c("groundwater", "groundwater", "lake", "river")[x$water]
	x$irrigation_source[which(!x$irrigated)] <- NA
	x$soil_texture <- c("sand", "loam", "clay")[x$soil]
	x$slope_class <- c("flat", "gentle slope", "moderate slope", "steep slope")[x$slope]
	x$land_prep_method <- c("ridge tillage", "tied ridges", "basins", "none", "ripping", "minimum tillage")[x$landprep]
	x$land_prep_traction <- c("manual", "animal", "animal", "animal", "tractor", "tractor", "tractor")[x$traction]
	x <- x[, c("hhid", "season", "field_id", "N_kg", "P_kg", "K_kg", "S_kg", "fertilizer_kg", "fertilizer_type", "OM_used", "biocide_used", "irrigated", "irrigation_lifting", "irrigation_source", "soil_texture", "slope_class", "land_prep_method", "land_prep_traction", "weeding_times")]
	d <- merge(d, x, by = c("hhid", "season", "field_id"), all.x = TRUE)
	d$fertilizer_amount <- d$fertilizer_kg / d$field_size
	d$N_fertilizer <- d$N_kg / d$field_size
	d$P_fertilizer <- d$P_kg / d$field_size
	d$K_fertilizer <- d$K_kg / d$field_size
	d$S_fertilizer <- d$S_kg / d$field_size

	# reason for harvesting a smaller area than was planted
	d$season_constraint <- c("drought", "weather-related", "fire", "pests", "other", "theft", "disease", "other", "other", "other", "weather-related", "flood")[d$reason]

	## dates
	# The rainy season crops were planted between September 2017 and June 2019.
	# The year is corrected if the month shows that it is wrong; other dates outside this period are not used.
	wet <- d$season == "wet"
	i <- which(wet & d$plant_year == 2019 & d$plant_month >= 9)
	d$plant_year[i] <- 2019 - 1
	i <- which(wet & d$plant_year == 2017 & d$plant_month <= 4)
	d$plant_year[i] <- 2017 + 1
	month <- d$plant_year * 12 + d$plant_month
	ok <- d$plant_month %in% 1:12 & ((wet & month >= 2017 * 12 + 9 & month <= 2019 * 12 + 6) | (d$season == "dry" & d$plant_year %in% 2018:2019))
	d$planting_date <- ifelse(ok, sprintf("%d-%02d", d$plant_year, d$plant_month), NA)
	# the harvest is in the year of planting, or in the next year if the month is earlier than the month of planting
	harvest_year <- d$plant_year + (d$harvest_month < d$plant_month)
	d$harvest_date <- ifelse(ok & d$harvest_month %in% 1:12, sprintf("%d-%02d", harvest_year, d$harvest_month), NA)

	## other crops on the same plot in the same season
	d$intercrops <- NA_character_
	d$intercropped <- FALSE
	i <- which(d$season != "permanent")
	for (j in split(i, paste(d$hhid, d$season, d$field_id)[i])) {
		u <- unique(d$crop[j])
		if (length(u) > 1) {
			d$intercropped[j] <- TRUE
			d$intercrops[j] <- sapply(d$crop[j], \(k) paste(setdiff(u, k), collapse = ";"))
		}
	}

	## limits
	d$yield[which(d$yield == 0)] <- NA
	# no values per ha for crop areas smaller than 0.005 ha (50 m2)
	i <- which(d$crop_area < 0.005)
	d[i, c("yield", "seed_rate", "fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer")] <- NA
	# clear errors
	d$yield[which(d$yield > 10000 & d$yield_part %in% c("grain", "seed", "leaves", "bolls") & d$crop != "cabbage")] <- NA
	d$yield[which(d$yield > 100000)] <- NA
	i <- which(d$fertilizer_amount > 1000)
	d[i, c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer")] <- NA
	# seed rate only for grain and seed crops; other crops are planted with cuttings, tubers or seedlings
	d$seed_rate[!(d$yield_part %in% c("grain", "seed")) | d$season == "permanent"] <- NA
	d$seed_rate[which(d$seed_rate > 1000)] <- NA

	d$plot_id <- paste(d$hhid, d$season, d$field_id, sep = "_")
	d$season[d$season == "permanent"] <- NA
	# GADM 4.1: districts are adm1; the four cities are adm2
	district <- data.frame(district = sort(unique(d$district)))
	district$adm1 <- gsub(" City| Non-City", "", district$district)
	district$adm1[district$adm1 == "Nkhatabay"] <- "Nkhata Bay"
	district$adm1[district$adm1 == "Mzuzu"] <- "Mzimba"
	district$adm2 <- ifelse(grepl(" City$", district$district), district$district, NA)
	d <- merge(d, district, by = "district", all.x = TRUE)
	d$country <- "Malawi"
	d$geo_from_source <- !is.na(d$longitude)
	d$geo_uncertainty <- ifelse(d$reside == 1, 2000, 10000)
	d$geo_uncertainty[!d$geo_from_source] <- NA
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$crop_cut <- FALSE
	d$trial_id <- "1"
	d <- d[, c("trial_id", "hhid", "plot_id", "field_id", "country", "adm1", "adm2", "longitude", "latitude", "elevation", "geo_from_source", "geo_uncertainty", "on_farm", "is_survey", "survey_year", "season", "crop", "variety", "variety_type", "yield_part", "intercropped", "intercrops", "planting_date", "harvest_date", "field_size", "yield", "crop_cut", "seed_rate", "season_constraint", "fertilizer_type", "fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer", "OM_used", "biocide_used", "irrigated", "irrigation_lifting", "irrigation_source", "soil_texture", "slope_class", "land_prep_method", "land_prep_traction", "weeding_times")]

	# identical records, mostly trees of the same species that were listed twice for a plot
	d <- unique(d)

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}
