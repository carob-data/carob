# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: tanaposi, masuku, custard apple, pine

## NEW VARIABLES
# slope_class: slope of the plot as a class (flat, gentle slope, moderate slope, steep slope)

carob_script <- function(path) {

"
Malawi - Fourth Integrated Household Survey 2016-2017

The Integrated Household Survey is one of the primary instruments implemented by the Government of Malawi through the National Statistical Office (NSO) roughly every 5 years to monitor and evaluate the changing conditions of Malawian households. The IHS data have, among other insights, provided benchmark poverty and vulnerability indicators to foster evidence-based policy formulation and monitor the progress of meeting the Millennium Development Goals (MDGs), the goals listed as part of the Malawi Growth and Development Strategy (MGDS) and now the Sustainable Development Goals (SDGs).
"

	issues <- "
	Yield of an intercrop uses the midpoint of the class for the part of the plot with the crop (e.g. 0.125 for less than 1/4).
	Chitowe is 23:21:0+4S; the 21 is taken to be P2O5, but the questionnaire does not say so. The grades of D compound and of the other compound fertilizers are not given.
	The weights of local units are from later survey rounds (collected between 2010 and 2019), not from the farms in this survey.
	BEANS is taken to be common bean; the crop list does not name the species.
	The list with names for the variety codes is not in the dataset. The names agree with the names in the 2019 data (doi:10.48529/mpyk-ds48) and with the crop for which they are used. Codes 114, 126 and 154 are nearly always local maize in this survey, which does not agree with the name (e.g. AFRIC 1), and are NA.
	For 205 records of groundnut the variety in the crop name is not the variety that was reported separately (e.g. crop CG7 and variety Chalimbana). The variety in the crop name was used.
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
	There are no households in this dataset that are also in the panel survey of 2016 (doi:10.48529/j88n-m216).
	The survey asks about the last completed rainy season, 2014/2015 or 2015/2016.
	Planting years of the rainy season were corrected where the month shows that the year is wrong (507 records); other dates outside September 2014 to June 2016 are NA.
	Land tenure is for the garden (a group of plots).
	Per-ha values are NA if the area with the crop is smaller than 0.005 ha (50 m2; 82 harvests). Other clear errors were set to NA: yields above 10,000 kg/ha for grains, seeds, leaves and cotton (75 records, e.g. maize 106,255 kg/ha) and above 100,000 kg/ha for other crops (3), fertilizer above 1,000 kg/ha (228) and seed rates above 1,000 kg/ha (23).
	29 records without a crop name, or with a name that could not be identified were removed. The names of 'other' crops are in the plot tables.
	There is no weight for 1,505 harvests, e.g. baskets of mango, bunches of banana, large pails of tanaposi and bales of tobacco other than burley.
	MISSING: harvest moisture.
	NOT PROCESSED: number of trees and harvest period of permanent crops, organic fertilizer amounts, pesticide types and amounts, labour, expected harvest, crop value, sales, storage, coupons, previous crops, crop residue use, soil quality, erosion and erosion control, fallow history, irrigation application method, livestock, fisheries, consumption, roster.
"

	uri <- "doi:10.48529/g2p9-9r19"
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
		related_to = "survey:doi_10.48529_w1jq-qh85;survey:doi_10.48529_mpyk-ds48",
		data_citation = "National Statistical Office. Malawi - Fourth Integrated Household Survey 2016-2017. World Bank. https://doi.org/10.48529/g2p9-9r19"
	)

	fgeo <- ff[basename(ff) == "householdgeovariablesihs4.csv"]
	fhh <- ff[basename(ff) == "hh_mod_a_filt.csv"]
	fb <- ff[basename(ff) == "ag_mod_b2.csv"]
	fi <- ff[basename(ff) == "ag_mod_i2.csv"]
	fc <- ff[basename(ff) == "ag_mod_c.csv"]
	fd <- ff[basename(ff) == "ag_mod_d.csv"]
	fg <- ff[basename(ff) == "ag_mod_g.csv"]
	fj <- ff[basename(ff) == "ag_mod_j.csv"]
	fk <- ff[basename(ff) == "ag_mod_k.csv"]
	fm <- ff[basename(ff) == "ag_mod_m.csv"]
	fp <- ff[basename(ff) == "ag_mod_p.csv"]

	rgeo <- read.csv(fgeo)
	rhh <- read.csv(fhh)
	rb <- read.csv(fb)
	ri <- read.csv(fi)
	rc <- read.csv(fc)
	rd <- read.csv(fd)
	rg <- read.csv(fg)
	rj <- read.csv(fj)
	rk <- read.csv(fk)
	rm <- read.csv(fm)
	rp <- read.csv(fp)

	rb$hhid <- as.character(rb$case_id)
	ri$hhid <- as.character(ri$case_id)
	rc$hhid <- as.character(rc$case_id)
	rd$hhid <- as.character(rd$case_id)
	rg$hhid <- as.character(rg$case_id)
	rj$hhid <- as.character(rj$case_id)
	rk$hhid <- as.character(rk$case_id)
	rm$hhid <- as.character(rm$case_id)
	rp$hhid <- as.character(rp$case_id)

	hh <- data.frame(hhid = as.character(rhh$case_id), district = rhh$district, region = rhh$region, reside = rhh$reside, survey_year = as.integer(substr(rhh$interviewDate, 1, 4)))
	geo <- data.frame(hhid = as.character(rgeo$case_id), longitude = rgeo$lon_modified, latitude = rgeo$lat_modified, elevation = rgeo$srtm_1k)
	hh <- merge(hh, geo, by = "hhid", all.x = TRUE)

	rb$tenure <- rb$ag_b203
	ri$tenure <- ri$ag_i203
	# land tenure is asked for each garden. Labels from https://microdata.worldbank.org/catalog/2936/variable/F35/V1113?name=ag_b203
	tenure <- c("granted by local leaders", "inherited", "bride price", "purchased", "purchased", "leasehold", "rent short-term", "farming as a tenant", "borrowed for free", "moved in w/o permission", NA, "allocated by family member", "gift from non-household member")
	gardens <- rbind(rb[, c("hhid", "gardenid", "tenure")], ri[, c("hhid", "gardenid", "tenure")])
	stopifnot(!anyDuplicated(gardens[, c("hhid", "gardenid")]))
	gardens$land_tenure <- tenure[gardens$tenure]
	rd <- merge(rd, gardens[, c("hhid", "gardenid", "land_tenure")], by = c("hhid", "gardenid"), all.x = TRUE)
	rk <- merge(rk, gardens[, c("hhid", "gardenid", "land_tenure")], by = c("hhid", "gardenid"), all.x = TRUE)

	# variety codes. The list with names is not in the dataset. These names were in earlier versions of this script; they agree with the names in the IHS5 data (doi:10.48529/mpyk-ds48)
	varieties <- data.frame(
		code = c(101:117, 119:178, 501:531, 1201:1210, 2801:2817, 2819, 3401:3415, 3501:3515),
		name = c("SC 719", "PAN 53", "PAN 4M-21", "DKC 80-53", "PHB 30D79", "PAN 6777", "PAN 4M-19", "PAN 5M-35", "PHB 30V33", "PHB 30G19", "PAN 57", "DKC 80-73", "PAN 63", "AFRIC 1", "PAN 77", "PAN 33", "DKC 8033", "CZR 8", "CZR 4", "CZR 3",
			"QPM", "DK 8051", "DK 8031", "ZM 521", "ZM 421", "MR 1734", "MR 1724", "PHB 30G97", "SC 627", "SC 515", "SC 501", "SC 407", "ZM 621", "DK 8041", "SC 709", "GV 702", "MM 604", "SC 621", "SC 403", "PAN 85",
			"PAN 67", "NSCM 31", "MH 23", "NSCM 91", "MH 24", "MH 25", "PAN 6363", "PAN 6343", "PHB 3253", "CX 5005", "PHB 3043", "NSCM 51", "White Pool", "MH 22", "Sensako 2151", "MH 21", "Sensako 2265", "MH 20", "PAN 6479", "MH 19",
			"PAN 6195", "PAN 6193", "MH 17", "MH 18", "NSCM 41", "MH 16", "MH 15", "MH 12", "LH 11", "LH 17", "MH 26", "MH 27", "MH 28", "MH 29", "MH 30", "MH 31", "MH 32", "KBM 20", "KBM 33", "Mnkanachitosi",
			"ABH 12", "ABH 31", "ABH 43", "BRK 2", "BRK 4", "BRK 7", "MTR 88", "MTR 92", "ABL 109", "ABL 34", "KABL 3209", "AFH 1", "AFH 2", "AFH 3", "AFH 4", "KRK 26", "KRK 30", "CC 33", "CC 35", "CC 37",
			"CC 67", "PVH 2259", "NDDF or Malawi Western", "MW 86", "MW 57", "AWL 10", "AWL 32", "AWL 28", "Chitala", "Chalimbana", "Baka", "Kakoma", "Nsinjiro", "CG7", "Chetembana", "Mawanga", "Manipinta", "RG1", "Njuli", "Bembeke",
			"Zikomo", "Lady Rosetta", "Thandizo", "Violet", "Chuma", "Mwai", "Pimpernel", "Rosita", "Desiree", "Van der Plank", "Roslin Castle", "Roslin Eburu", "Spartan", "Roslin Tsangano", "Arka", "Roslin Bvumbwe", "NUA 45", "NUA 59", "VTTT924/4-4", "BCMV-B2",
			"BC-D/O (19)", "BCMV-B4", "Kabalabala", "Kalima", "Kholophethe", "Mkhalira", "Napilira", "Sapatsika", "Maluwa", "Nagaga", "Kambidzi", "PAN 1867", "Serenade", "Tikolore", "Makwacha", "Soprano", "Solitaire", "Nasoko", "Santarosa", "Duocrop",
			"Ocepara-4", "Davis", "Kudu", "Impala", "Bossier", "Magoye")
	)
	# codes 114, 126 and 154 are nearly always reported as local maize in 2016, and do not seem to have the same meaning as in 2019
	varieties <- varieties[!(varieties$code %in% c(114, 126, 154)), ]
	# "primary_variety" has the names of varieties without a code
	rg$variety <- varieties$name[match(rg$ag_g0e_1, varieties$code)]
	rg$variety <- ifelse(is.na(rg$variety), rg$primary_variety, rg$variety)
	rm$variety <- varieties$name[match(rm$ag_m0e, varieties$code)]
	rm$variety <- ifelse(is.na(rm$variety), rm$ag_m0e_oth, rm$variety)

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
	g <- merge(rg, rd[, c("hhid", "field_id", "ag_d20_oth")], by = c("hhid", "field_id"), all.x = TRUE)
	m <- merge(rm, rk[, c("hhid", "field_id", "ag_k21_oth")], by = c("hhid", "field_id"), all.x = TRUE)
	g <- data.frame(hhid = g$hhid, field_id = g$field_id, season = "wet", code = g$crop_code, other = g$ag_d20_oth, variety = g$variety, seed_type = c("local", "improved")[g$ag_g0f],
		stand = g$ag_g01, entire = g$ag_g02, share = g$ag_g03, seed = g$ag_g04a, seed_unit = g$ag_g04b, plant_month = g$ag_g05a, plant_year = g$ag_g05b, reason = g$ag_g11a, harvest_month = g$ag_g12a,
		harvest = g$ag_g13a, unit = g$ag_g13b, unit_other = g$ag_g13b_oth, condition = g$ag_g13c)
	m <- data.frame(hhid = m$hhid, field_id = m$field_id, season = "dry", code = m$crop_code, other = m$ag_k21_oth, variety = m$variety, seed_type = c("local", "OPV", "hybrid")[m$ag_m0f],
		stand = m$ag_m01, entire = m$ag_m02, share = m$ag_m03, seed = m$ag_m04a, seed_unit = m$ag_m04b, plant_month = m$ag_m05a, plant_year = m$ag_m05b, reason = m$ag_m10a, harvest_month = m$ag_m12a,
		harvest = m$ag_m11a, unit = m$ag_m11b, unit_other = m$ag_m11b_oth, condition = m$ag_m11c)
	# codes above 1000 are used for permanent crops; cassava is 1001
	p <- data.frame(hhid = rp$hhid, field_id = rp$field_id, season = "permanent", code = ifelse(rp$ag_p0c == 100, 1001, 1000 + rp$ag_p0c), other = ifelse(rp$ag_p0c_oth %in% c("", NA), rp$ag_p0_crops, rp$ag_p0c_oth),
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
			pesticide = rd$ag_d40, irrigation = rd$ag_d28a, water = rd$ag_d30, soil = rd$ag_d21, slope = rd$ag_d26, landprep = rd$ag_d62, traction = rd$ag_d63a, weeding_times = rd$ag_d39_1, land_tenure = rd$land_tenure),
		data.frame(hhid = rk$hhid, field_id = rk$field_id, season = "dry", organic = rk$ag_k37, fertilized = rk$ag_k39,
			type1 = rk$ag_k40a, other1 = rk$ag_k40a_oth, quantity1 = rk$ag_k40b, unit1 = rk$ag_k40c, total1 = rk$ag_k40d,
			type2 = rk$ag_k40f, other2 = rk$ag_k40f_oth, quantity2 = rk$ag_k40g, unit2 = rk$ag_k40h, total2 = rk$ag_k40i,
			pesticide = rk$ag_k41, irrigation = rk$ag_k29a, water = rk$ag_k31, soil = rk$ag_k22, slope = rk$ag_k27, weeding_times = rk$ag_k40_1, land_tenure = rk$land_tenure)
	)

	# weight (kg) of local units in the north, central and south region, for the crop codes from 'first' to 'last'. Codes above 1000 are permanent crops.
	# condition: 1 shelled, 2 unshelled, 3 not applicable. Units: 2 bag of 50 kg, 3 bag of 90 kg, 4, 14, 5 small, medium and large pail, 8 bunch, 9 piece, 10 bale, 11 basket, 12 ox-cart.
	# Source: Malawi Integrated Household Survey, ihs_seasonalcropconversion_factor_2020.csv and ihs_treeconversion_factor_2020.csv (World Bank, in dataset doi:10.48529/j88n-m216).
	w <- read.csv(text = "first,last,unit,condition,north,central,south
1,4,2,1,51.6,50,51
1,4,2,2,46.06,44.23,44.27
1,4,3,1,99.9,95.92,96.02
1,4,3,2,82.92,79.62,79.69
1,4,4,1,4.44,5.29,5.25
1,4,4,2,,3.83,
1,4,5,1,18.7,16.68,18
1,4,5,2,14.98,14.39,14.73
1,4,12,1,468,468,468
1,4,12,2,388.44,682,388.44
1,4,14,1,10,8.04,8.94
5,5,2,3,20,20,20
5,5,3,3,36,36,36
5,5,10,3,100,100,100
11,15,2,1,43,49.62,50
11,15,2,2,23.9,24.98,22
11,16,3,1,70.8,73.2,74.79
11,16,3,2,48.85,50.51,51.6
11,15,4,1,4.1,4.33,4.1
11,15,4,2,2.2,2.13,2.01
11,15,5,1,16.65,13.7,14.46
11,15,5,2,10.2,7.61,6.43
11,15,14,1,8.32,6.48,7.1
11,15,14,2,4.6,3.44,3.33
16,16,2,1,39.33,40.67,41.55
16,16,2,2,27.14,28.06,28.67
16,16,5,1,15.27,13.83,14.02
16,16,5,2,10.53,9.54,9.67
17,25,2,1,52.75,51,58
17,17,2,2,34.54,29.04,31.7
17,26,3,1,94.2,,
17,26,3,2,62.17,52.27,57.06
17,25,4,1,4.41,5.57,5.52
17,25,4,2,3.4,4.2,4.09
17,25,5,1,19,17.35,18.98
17,25,5,2,12.2,13.13,14
17,25,14,1,10.12,8.45,9.48
17,25,14,2,6.41,6.29,7.01
18,25,2,2,36.55,49,52
26,26,2,1,52.33,44,48.03
26,26,2,2,34.54,29.04,31.7
26,26,5,1,18.7,15.72,15.81
26,26,5,2,12.34,10.38,
27,27,2,1,51.5,48,52.5
27,27,2,2,,18.81,
27,27,4,1,4.39,5.24,5.38
27,27,5,1,18.94,16.5,18
27,27,5,2,7.15,,
27,27,14,1,10,7.92,9.06
28,28,2,3,56,56,63.4
28,28,3,3,,80.61,87.41
28,28,4,3,4.37,4.2,5.65
28,28,5,3,20.6,15.2,15
28,28,11,3,9.9,9.9,9.9
28,28,12,3,365.4,365.4,365.4
28,28,14,3,9.22,7.07,7.36
29,29,2,3,53.45,54.89,57
29,29,3,3,,80.1,85.5
29,29,5,3,19,15.56,16
29,29,11,3,8.77,8.77,
29,29,12,3,,358,
29,29,14,3,9.99,7.58,8.25
30,30,5,2,17,16.56,17
30,30,14,2,9,7.78,9.28
31,31,2,1,45.8,50,58
31,31,2,2,,47.24,
31,31,2,3,52.33,52.33,52.33
31,31,3,3,,94.2,
31,31,4,1,4.22,5.09,5.12
31,31,4,2,,4.3,5.66
31,31,4,3,4.25,4.7,4.47
31,31,5,1,17,16.19,17.88
31,31,5,2,,16.75,
31,31,5,3,17.21,18,17.6
31,31,14,1,8.63,7.71,8.87
31,31,14,2,,7.65,
32,32,2,1,44.25,50,54
32,32,2,3,,52,52
32,32,3,3,,,93.6
32,32,4,1,4.24,5.16,5.46
32,32,4,3,,,4.55
32,32,5,1,16.88,16.2,18
32,32,5,3,,,17.58
32,32,14,1,8.21,7.75,9.45
33,33,2,1,,,51
33,33,2,3,,59.2,59.2
33,33,3,3,,,106.56
33,33,5,1,,,17.57
34,34,2,1,53,56.33,55.79
34,34,2,2,20.14,21.41,21.2
34,34,4,1,4.4,5.26,5.26
34,34,4,2,,1.66,
34,34,5,1,18.6,16.75,18
34,34,5,2,6.88,6.4,
34,34,14,1,10.3,7.96,9.03
35,35,2,1,51.6,50,53.5
35,35,2,2,22.52,22.52,22.52
35,35,3,1,,106.65,
35,35,4,1,4.34,5.03,5.06
35,35,4,2,,1.63,
35,35,5,1,18.25,16.1,17
35,35,5,2,,6.51,
35,35,14,1,9.62,7.61,8.63
36,36,2,1,51,51.75,54.5
36,36,2,2,,38.43,38.09
36,36,3,1,,,112.39
36,36,4,1,4.37,5.22,5.41
36,36,4,2,,2.67,2.75
36,36,5,1,18.1,17.09,18
36,36,5,2,,,11.03
36,36,14,1,10.38,8.06,9.36
37,37,2,3,,29,18.02
37,37,3,3,52.2,,52.2
37,37,10,3,,80,91
38,38,2,1,28,33.66,36
38,38,4,1,2.95,3.29,2.91
38,38,5,1,11.13,9.87,9.39
38,38,14,1,5.47,4.39,5.09
39,39,9,3,1.61,1.72,1.7
39,39,12,3,,610,631.4
40,40,2,3,47.96,35,38
40,40,9,3,1.8,1.65,1.65
40,40,11,3,,,13.25
41,41,11,3,,,16.14
42,42,2,3,23.7,13,13.5
42,42,3,3,,,21.34
42,42,4,3,0.98,1.2,0.98
42,42,5,3,7.45,3.76,3.09
42,42,8,3,0.12,0.32,0.18
42,42,9,3,0.04,0.04,0.16
42,42,11,3,9.81,11.23,8.39
42,42,14,3,3.24,1.82,1.72
43,43,2,3,29.55,39.7,39.5
43,43,4,3,2.64,2.73,2.4
43,43,5,3,10.33,9.78,8.3
43,43,11,3,,6.88,6.36
43,43,14,3,6.12,3.79,4.1
44,44,4,3,4.33,4.68,4.53
44,44,5,3,17.4,14.76,15
44,44,11,3,11.44,7.83,10.55
44,44,14,3,8.66,7.15,7.58
45,45,2,3,44,47.25,38
45,45,3,3,90.65,75,93
45,45,4,3,4.2,4.14,3.46
45,45,5,3,16.4,13.68,9.68
45,45,14,3,8,6.09,5.32
46,46,2,3,36.5,36.2,35
46,46,4,3,4.06,2.91,5.16
46,46,5,3,12.5,8.9,9.41
46,46,14,3,5.51,4.31,4.92
1001,1001,2,3,54.8,53.7,66
1001,1001,5,3,20.1,15.29,14.65
1001,1001,9,3,0.5,0.36,0.35
1001,1001,14,3,10.32,7.4,7.53
1002,1002,2,3,,42.75,25.25
1004,1004,2,3,52.9,48.5,48
1004,1004,4,3,4.55,5.12,4.97
1004,1004,5,3,19.6,15.7,17
1004,1004,9,3,0.28,0.24,0.24
1004,1004,14,3,10.23,7.89,8.21
1005,1005,2,3,45.3,47.88,55
1005,1005,4,3,4.21,4.32,4.29
1005,1005,5,3,16.43,14.53,14
1005,1005,14,3,8.31,6.38,7.25
1006,1006,2,3,45.5,53,36.83
1006,1006,5,3,13.43,18.5,14
1006,1006,9,3,1.43,1.13,1.28
1006,1006,14,3,6.89,9.75,6.94
1008,1008,2,3,54,58.25,35
1008,1008,5,3,19.8,14.31,15
1008,1008,9,3,0.37,0.36,0.43
1008,1008,14,3,10.02,7.06,7.5
1009,1009,2,3,47,51.25,
1009,1009,4,3,4.26,4.46,4.44
1009,1009,5,3,17,14.37,15
1009,1009,14,3,8.96,6.45,7.41
1010,1010,2,3,43,50.21,38
1010,1010,4,3,4.14,4.15,4.01
1010,1010,5,3,16.1,13.96,14
1010,1010,14,3,8.4,6.22,6.81
1011,1011,2,3,44,42.5,52
1011,1011,4,3,4.3,4.45,4.29
1011,1011,5,3,17,13.33,14
1011,1011,12,3,,18.9,
1011,1011,14,3,8.25,6.43,7.25
1012,1012,2,3,,,40
1012,1012,4,3,5.46,4.62,4.09
1012,1012,5,3,,16.14,14
1012,1012,14,3,,7.87,7.29
1013,1013,2,3,,,30
1013,1013,4,3,4.82,5.9,3.6
1013,1013,5,3,18.5,,15
1013,1013,9,3,0.41,0.25,0.18
1013,1013,14,3,8.24,7.68,7.25
1014,1014,2,3,48.5,,55.5
1014,1014,4,3,4.29,,4.21
1014,1014,5,3,17.2,11.83,14.5
1014,1014,9,3,0.16,0.12,0.16
1014,1014,14,3,8.76,,7.82
1015,1015,2,3,,60,49
1015,1015,4,3,5.2,4.39,4.32
1015,1015,5,3,18,12.56,14.5
1015,1015,14,3,10,6.42,7.5")
	w <- w[rep(1:nrow(w), w$last - w$first + 1), ]
	w$code <- w$first + ave(w$first, w$first, w$last, w$unit, w$condition, FUN = seq_along) - 1
	conv <- data.frame(region = rep(1:3, each = nrow(w)), code = w$code, unit = w$unit, condition = w$condition, kg = c(w$north, w$central, w$south))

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
		"COWPEAS" = "cowpea", "COWPEAS(NSEULA)" = "cowpea",
		"LABLAB (DOLICHOS BEANS)" = "lablab",
		"MUCUNA" = "velvet bean",
		"SESAME" = "sesame",
		"SOYA" = "soybean",
		"TCHANA" = "chickpea", "CHICK PEA" = "chickpea",
		"MAIZE" = "maize", "ENGLISHMAIZE" = "maize",
		"RICE" = "rice",
		"SORGHUM" = "sorghum",
		"SUGARCANE" = "sugarcane",
		"CASSAVA" = "cassava",
		"IRISH POTATOES" = "potato",
		"COCOYAM" = "taro",
		"CUCUMBER" = "cucumber", "CUCUMBERS" = "cucumber",
		"PUMPKIN" = "pumpkin",
		"WATERMELON" = "watermelon",
		"OKRA" = "okra",
		"TOMATOES" = "tomato",
		"EGG PLANTS" = "eggplant",
		"NALI" = "chili pepper",
		"GARLIC" = "garlic",
		"RAPE" = "tanaposi",
		"MUSTARD" = "mustard",
		"CHINESE CABBAGE" = "chinese cabbage",
		"BONONGWE" = "amaranth",
		"LETTUCE" = "lettuce",
		"TEA" = "tea",
		"COCOA" = "cocoa",
		"MANGO" = "mango",
		"GUAVA" = "guava",
		"PINEAPPLE" = "pineapple",
		"MEXICAN APPLE" = "masuku",
		"APPLES" = "apple",
		"PEACHES" = "peach",
		"PLUM" = "plum",
		"MULBERRY" = "mulberry",
		"TAMARIND" = "tamarind",
		"BOABAB" = "baobab", "MALAMBE" = "baobab",
		"JACKFRUIT" = "jackfruit",
		"LICHESI" = "lychee",
		"STRAWBERRY" = "strawberry",
		"ACACIA" = "acacia", "ACCACIA" = "acacia",
		"MSANGU" = "white acacia",
		"PINE" = "pine",
		"MSEKESE" = "camel's foot tree"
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
	x <- x[, c("hhid", "season", "field_id", "N_kg", "P_kg", "K_kg", "S_kg", "fertilizer_kg", "fertilizer_type", "OM_used", "biocide_used", "irrigated", "irrigation_lifting", "irrigation_source", "soil_texture", "slope_class", "land_prep_method", "land_prep_traction", "weeding_times", "land_tenure")]
	d <- merge(d, x, by = c("hhid", "season", "field_id"), all.x = TRUE)
	d$fertilizer_amount <- d$fertilizer_kg / d$field_size
	d$N_fertilizer <- d$N_kg / d$field_size
	d$P_fertilizer <- d$P_kg / d$field_size
	d$K_fertilizer <- d$K_kg / d$field_size
	d$S_fertilizer <- d$S_kg / d$field_size

	# reason for harvesting a smaller area than was planted
	d$season_constraint <- c("drought", "weather-related", "fire", "pests", "other", "theft", "disease", "other", "other", "other", "weather-related", "flood")[d$reason]

	## dates
	# The rainy season crops were planted between September 2014 and June 2016.
	# The year is corrected if the month shows that it is wrong; other dates outside this period are not used.
	wet <- d$season == "wet"
	i <- which(wet & d$plant_year == 2016 & d$plant_month >= 9)
	d$plant_year[i] <- 2016 - 1
	i <- which(wet & d$plant_year == 2014 & d$plant_month <= 4)
	d$plant_year[i] <- 2014 + 1
	month <- d$plant_year * 12 + d$plant_month
	ok <- d$plant_month %in% 1:12 & ((wet & month >= 2014 * 12 + 9 & month <= 2016 * 12 + 6) | (d$season == "dry" & d$plant_year %in% 2015:2016))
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
	district <- data.frame(
		district = c(101:107, 201:210, 301:315),
		adm1 = c("Chitipa", "Karonga", "Nkhata Bay", "Rumphi", "Mzimba", "Likoma", "Mzimba", "Kasungu", "Nkhotakota", "Ntchisi", "Dowa", "Salima", "Lilongwe", "Mchinji", "Dedza", "Ntcheu", "Lilongwe", "Mangochi", "Machinga", "Zomba", "Chiradzulu", "Blantyre", "Mwanza", "Thyolo", "Mulanje", "Phalombe", "Chikwawa", "Nsanje", "Balaka", "Neno", "Zomba", "Blantyre"),
		adm2 = c(rep(NA, 6), "Mzuzu City", rep(NA, 9), "Lilongwe City", rep(NA, 13), "Zomba City", "Blantyre City")
	)
	d <- merge(d, district, by = "district", all.x = TRUE)
	d$country <- "Malawi"
	d$geo_from_source <- !is.na(d$longitude)
	d$geo_uncertainty <- ifelse(d$reside == 1, 2000, 10000)
	d$geo_uncertainty[!d$geo_from_source] <- NA
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$crop_cut <- FALSE
	d$trial_id <- "1"
	d <- d[, c("trial_id", "hhid", "plot_id", "field_id", "country", "adm1", "adm2", "longitude", "latitude", "elevation", "geo_from_source", "geo_uncertainty", "on_farm", "is_survey", "survey_year", "season", "crop", "variety", "variety_type", "yield_part", "intercropped", "intercrops", "planting_date", "harvest_date", "field_size", "yield", "crop_cut", "seed_rate", "season_constraint", "fertilizer_type", "fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer", "OM_used", "biocide_used", "irrigated", "irrigation_lifting", "irrigation_source", "soil_texture", "slope_class", "land_prep_method", "land_prep_traction", "weeding_times", "land_tenure")]

	# identical records, mostly trees of the same species that were listed twice for a plot
	d <- unique(d)

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}
