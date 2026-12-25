# R script for "carob"
# license: GPL (>=3)

## DUPLICATE
# The 2010 files are a part of IHS3, processed as doi:10.48529/w1jq-qh85.
# The 2013 files are a part of the panel survey processed as doi:10.48529/4q9f-2288.
# doi:10.48529/r5t3-j215 is an earlier release with the 2010, 2013 and 2016 files.
# This script uses the 2016 and 2019 files.

## NEW VALUES
# crop: tanaposi, masuku, custard apple, pine

## NEW VARIABLES
# slope_class: slope of the plot as a class (flat, gentle slope, moderate slope, steep slope)

carob_script <- function(path) {

"
Malawi - Integrated Household Panel Survey 2010-2013-2016-2019 (Long-Term Panel, 102 EAs)

The 2016 Integrated Household Panel Survey (IHPS) was launched in April 2016 as part of the Malawi Fourth Integrated Household Survey fieldwork operation. The IHPS 2016 targeted 1,989 households that were interviewed in the IHPS 2013 and that could be traced back to half of the 204 enumeration areas that were originally sampled as part of the Third Integrated Household Survey (IHS3) 2010/11. The 2019 IHPS was launched in April 2019 as part of the Malawi Fifth Integrated Household Survey fieldwork operations targeting the 2,508 households that were interviewed in 2016. The panel sample expanded each wave through the tracking of split-off individuals and the new households that they formed. Available as part of this project is the IHPS 2019 data, the IHPS 2016 data as well as the rereleased IHPS 2010 & 2013 data including only the subsample of 102 EAs with updated panel weights. Additionally, the IHPS 2016 was the first survey that received complementary financial and technical support from the Living Standards Measurement Study – Plus (LSMS+) initiative, which has been established with grants from the Umbrella Facility for Gender Equality Trust Fund, the World Bank Trust Fund for Statistical Capacity Building, and the International Fund for Agricultural Development, and is implemented by the World Bank Living Standards Measurement Study (LSMS) team, in collaboration with the World Bank Gender Group and partner national statistical offices. The LSMS+ aims to improve the availability and quality of individual-disaggregated household survey data, and is, at start, a direct response to the World Bank IDA18 commitment to support 6 IDA countries in collecting intra-household, sex-disaggregated household survey data on 1) ownership of and rights to selected physical and financial assets, 2) work and employment, and 3) entrepreneurship – following international best practices in questionnaire design and minimizing the use of proxy respondents while collecting personal information.
"

	issues <- "
	Yield of an intercrop uses the midpoint of the class for the part of the plot with the crop (e.g. 0.125 for less than 1/4).
	Chitowe is 23:21:0+4S; the 21 is taken to be P2O5, but the questionnaire does not say so. The grades of D compound and of the other compound fertilizers are not given.
	The weights of local units are from later survey rounds (collected between 2010 and 2019), not from the farms in this survey.
	BEANS is taken to be common bean; the crop list does not name the species.
	The list with names for the variety codes is not in the dataset. The names agree with the names in the 2019 data (doi:10.48529/mpyk-ds48) and with the crop for which they are used. Codes 114, 126 and 154 are nearly always local maize in 2016, which does not agree with the name (e.g. AFRIC 1), and are NA for that year.
"

	notes <- "
	Only the 2016 and 2019 waves are used. The households of 2016 and 2019 are not in the national surveys of these years (doi:10.48529/g2p9-9r19 and doi:10.48529/mpyk-ds48).
	trial_id is the survey wave. hhid is the household id of the wave (y3_hhid in 2016 and y4_hhid in 2019).
	In both waves the finished harvest was reported in the second visit; the harvest in the first visit is used if there is no second report and it was complete. Unfinished harvests of the dry season are NA.
	The names and rules are the same as in the scripts for the other rounds of the survey (doi:10.48529/w1jq-qh85, 4q9f-2288, g2p9-9r19, mpyk-ds48, j88n-m216).
	Harvests in pails, bags, baskets, bunches, pieces, bales and ox-carts were converted to kg with the factors of the survey by crop, condition (shelled or not) and region. A bag of 50 kg is a size, and not the weight for all crops: e.g. 22 to 25 kg for unshelled groundnut, 20 kg for burley tobacco and 13 to 24 kg for nkhwani (pumpkin leaves). The nominal weight of a bag is used if there is no factor.
	Yield is NA for unshelled maize, sorghum, millets and pulses, because that is not the weight of grain. Unshelled groundnut, bambara groundnut and rice (paddy) were kept.
	Crop area is the plot area times the part of the plot with the crop. That part is 1 for a pure stand, and if the crop was planted in the entire plot.
	Plot area is the measured (GPS) area, or else the estimate of the farmer. field_size is the size of the plot, not the area with the crop. Fertilizer amounts are per ha of plot.
	The reported total amount of fertilizer (kg) is used, or else the quantity and unit. N, P, K and S are NA if the grade is not known.
	The harvest_date is the first month of harvest.
	The soil type 'between sandy and clay' is loam. Diverting a stream is gravity irrigation.
	Yield of permanent crops is only given for plantations, because there is no area for scattered trees.
	In 233 records there was more than one crop on a plot, and each was a pure stand. They were on separate parts of the plot of unknown size, and their yield is NA.
	The survey asks about the rainy seasons of 2015/2016 and 2018/2019. Planting years were corrected where the month shows that the year is wrong (325 records); other dates outside these seasons are NA (191 records, mostly November and December 2014).
	Land tenure is for the garden (a group of plots), and is only available for 2016.
	Per-ha values are NA if the area with the crop is smaller than 0.005 ha (50 m2; 147 harvests). Other clear errors were set to NA: yields above 10,000 kg/ha for grains, seeds, leaves and cotton (71 records, e.g. maize 3.8 million kg/ha) and above 100,000 kg/ha for other crops (4), fertilizer above 1,000 kg/ha (181) and seed rates above 1,000 kg/ha (18).
	471 harvests of 0 kg are NA.
	45 records without a crop name, or with a name that could not be identified were removed. The names of 'other' crops are in the plot tables.
	There is no weight for 805 harvests, e.g. baskets of mango, bunches of banana and large pails of tanaposi.
	MISSING: harvest moisture.
	NOT PROCESSED: number of trees and harvest period of permanent crops, organic fertilizer amounts, pesticide types and amounts, labour, expected harvest, crop value, sales, storage, coupons, previous crops, crop residue use, soil quality, erosion and erosion control, fallow history, irrigation application method, livestock, fisheries, consumption, roster.
"

	uri <- "doi:10.48529/j88n-m216"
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
		related_to = "overlaps:doi_10.48529_r5t3-j215;survey:doi_10.48529_w1jq-qh85;survey:doi_10.48529_4q9f-2288",
		data_citation = "National Statistical Office. Malawi - Integrated Household Panel Survey 2010-2013-2016-2019. World Bank. https://doi.org/10.48529/j88n-m216"
	)

	fgeo16 <- ff[basename(ff) == "householdgeovariablesihpsy3.csv"]
	fgeo19 <- ff[basename(ff) == "householdgeovariables_y4.csv"]
	fhh16 <- ff[basename(ff) == "hh_mod_a_filt_16.csv"]
	fhh19 <- ff[basename(ff) == "hh_mod_a_filt_19.csv"]
	fb <- ff[basename(ff) == "ag_mod_b2_16.csv"]
	fi <- ff[basename(ff) == "ag_mod_i2_16.csv"]
	fc16 <- ff[basename(ff) == "ag_mod_c_16.csv"]
	fc19 <- ff[basename(ff) == "ag_mod_c_19.csv"]
	fd16 <- ff[basename(ff) == "ag_mod_d_16.csv"]
	fd19 <- ff[basename(ff) == "ag_mod_d_19.csv"]
	fg16 <- ff[basename(ff) == "ag_mod_g_16.csv"]
	fg19 <- ff[basename(ff) == "ag_mod_g_19.csv"]
	fj16 <- ff[basename(ff) == "ag_mod_j_16.csv"]
	fj19 <- ff[basename(ff) == "ag_mod_j_19.csv"]
	fk16 <- ff[basename(ff) == "ag_mod_k_16.csv"]
	fk19 <- ff[basename(ff) == "ag_mod_k_19.csv"]
	fm16 <- ff[basename(ff) == "ag_mod_m_16.csv"]
	fm19 <- ff[basename(ff) == "ag_mod_m_19.csv"]
	fp16 <- ff[basename(ff) == "ag_mod_p_16.csv"]
	fp19 <- ff[basename(ff) == "ag_mod_p_19.csv"]

	rgeo16 <- read.csv(fgeo16)
	rgeo19 <- read.csv(fgeo19)
	rhh16 <- read.csv(fhh16)
	rhh19 <- read.csv(fhh19)
	rb <- read.csv(fb)
	ri <- read.csv(fi)
	rc16 <- read.csv(fc16)
	rc19 <- read.csv(fc19)
	rd16 <- read.csv(fd16)
	rd19 <- read.csv(fd19)
	rg16 <- read.csv(fg16)
	rg19 <- read.csv(fg19)
	rj16 <- read.csv(fj16)
	rj19 <- read.csv(fj19)
	rk16 <- read.csv(fk16)
	rk19 <- read.csv(fk19)
	rm16 <- read.csv(fm16)
	rm19 <- read.csv(fm19)
	rp16 <- read.csv(fp16)
	rp19 <- read.csv(fp19)

	# household ids are used in both waves; the year is added to get unique ids, and removed below
	rb$hhid <- paste0("2016_", rb$y3_hhid)
	ri$hhid <- paste0("2016_", ri$y3_hhid)
	rc16$hhid <- paste0("2016_", rc16$y3_hhid)
	rc19$hhid <- paste0("2019_", rc19$y4_hhid)
	rd16$hhid <- paste0("2016_", rd16$y3_hhid)
	rd19$hhid <- paste0("2019_", rd19$y4_hhid)
	rg16$hhid <- paste0("2016_", rg16$y3_hhid)
	rg19$hhid <- paste0("2019_", rg19$y4_hhid)
	rj16$hhid <- paste0("2016_", rj16$y3_hhid)
	rj19$hhid <- paste0("2019_", rj19$y4_hhid)
	rk16$hhid <- paste0("2016_", rk16$y3_hhid)
	rk19$hhid <- paste0("2019_", rk19$y4_hhid)
	rm16$hhid <- paste0("2016_", rm16$y3_hhid)
	rm19$hhid <- paste0("2019_", rm19$y4_hhid)
	rp16$hhid <- paste0("2016_", rp16$y3_hhid)
	rp19$hhid <- paste0("2019_", rp19$y4_hhid)

	hh <- rbind(
		data.frame(hhid = paste0("2016_", rhh16$y3_hhid), district = rhh16$district, region = rhh16$region, reside = rhh16$reside, survey_year = 2016L),
		data.frame(hhid = paste0("2019_", rhh19$y4_hhid), district = rhh19$district, region = rhh19$region / 100, reside = rhh19$reside, survey_year = 2019L)
	)
	geo <- rbind(
		data.frame(hhid = paste0("2016_", rgeo16$y3_hhid), longitude = rgeo16$lon_modified, latitude = rgeo16$lat_modified, elevation = rgeo16$srtm_1k),
		data.frame(hhid = paste0("2019_", rgeo19$y4_hhid), longitude = rgeo19$lon_mod, latitude = rgeo19$lat_mod, elevation = rgeo19$srtm_1k)
	)
	hh <- merge(hh, geo, by = "hhid", all.x = TRUE)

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
	varieties16 <- varieties[!(varieties$code %in% c(114, 126, 154)), ]
	# "primary_variety" has the names of varieties without a code
	rg16$variety <- varieties16$name[match(rg16$ag_g0e, varieties16$code)]
	rg16$variety <- ifelse(is.na(rg16$variety), rg16$primary_variety, rg16$variety)
	rg19$variety <- varieties$name[match(rg19$ag_g0e_1, varieties$code)]
	rg19$variety <- ifelse(is.na(rg19$variety), rg19$ag_g0e_1_oth, rg19$variety)
	rm16$variety <- varieties16$name[match(rm16$ag_m0e, varieties16$code)]
	rm16$variety <- ifelse(is.na(rm16$variety), rm16$ag_m0e_oth, rm16$variety)
	rm19$variety <- varieties$name[match(rm19$ag_m0e, varieties$code)]
	rm19$variety <- ifelse(is.na(rm19$variety), rm19$ag_m0e_oth, rm19$variety)

	# the variables used below have the same names in both waves
	rc <- carobiner::bindr(rc16, rc19)
	rd <- carobiner::bindr(rd16, rd19)
	rg <- carobiner::bindr(rg16, rg19)
	rj <- carobiner::bindr(rj16, rj19)
	rk <- carobiner::bindr(rk16, rk19)
	rm <- carobiner::bindr(rm16, rm19)
	rp <- carobiner::bindr(rp16, rp19)

	rb$tenure <- rb$ag_b203
	ri$tenure <- ri$ag_i203
	# land tenure is asked for each garden, but not in 2019. Labels from https://microdata.worldbank.org/catalog/2936/variable/F35/V1113?name=ag_b203
	tenure <- c("granted by local leaders", "inherited", "bride price", "purchased", "purchased", "leasehold", "rent short-term", "farming as a tenant", "borrowed for free", "moved in w/o permission", NA, "allocated by family member", "gift from non-household member")
	gardens <- rbind(rb[, c("hhid", "gardenid", "tenure")], ri[, c("hhid", "gardenid", "tenure")])
	stopifnot(!anyDuplicated(gardens[, c("hhid", "gardenid")]))
	gardens$land_tenure <- tenure[gardens$tenure]
	rd <- merge(rd, gardens[, c("hhid", "gardenid", "land_tenure")], by = c("hhid", "gardenid"), all.x = TRUE)
	rk <- merge(rk, gardens[, c("hhid", "gardenid", "land_tenure")], by = c("hhid", "gardenid"), all.x = TRUE)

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
	rp <- rp[!is.na(rp$crop_code), ]
	# the names of "other" crops are in the plot tables
	g <- merge(rg, rd[, c("hhid", "field_id", "ag_d20_oth")], by = c("hhid", "field_id"), all.x = TRUE)
	m <- merge(rm, rk[, c("hhid", "field_id", "ag_k21_oth")], by = c("hhid", "field_id"), all.x = TRUE)
	# The second visit has the finished harvest of the rainy season. The harvest reported in the first visit is used only if it was complete
	i <- which(is.na(g$ag_g13a) & g$ag_g07 == 1)
	g[i, c("ag_g13a", "ag_g13b", "ag_g13c")] <- g[i, c("ag_g09a", "ag_g09b", "ag_g09c")]
	# the harvest of dry season crops was not complete
	m$ag_m11a[which(m$ag_m07 == 2)] <- NA
	g <- data.frame(hhid = g$hhid, field_id = g$field_id, season = "wet", code = g$crop_code, other = g$ag_d20_oth, variety = g$variety, seed_type = c("local", "improved")[g$ag_g0f],
		stand = g$ag_g01, entire = g$ag_g02, share = g$ag_g03, seed = g$ag_g04a, seed_unit = g$ag_g04b, plant_month = g$ag_g05a, plant_year = g$ag_g05b, reason = g$ag_g11a, harvest_month = g$ag_g12a,
		harvest = g$ag_g13a, unit = g$ag_g13b, unit_other = g$ag_g13b_oth, condition = g$ag_g13c)
	m <- data.frame(hhid = m$hhid, field_id = m$field_id, season = "dry", code = m$crop_code, other = m$ag_k21_oth, variety = m$variety, seed_type = c("local", "OPV", "hybrid")[m$ag_m0f],
		stand = m$ag_m01, entire = m$ag_m02, share = m$ag_m03, seed = m$ag_m04a, seed_unit = m$ag_m04b, plant_month = m$ag_m05a, plant_year = m$ag_m05b, reason = m$ag_m10a, harvest_month = m$ag_m12a,
		harvest = m$ag_m11a, unit = m$ag_m11b, unit_other = m$ag_m11b_oth, condition = m$ag_m11c)
	# codes above 1000 are used for permanent crops; cassava is 1001
	p <- data.frame(hhid = rp$hhid, field_id = rp$field_id, season = "permanent", code = ifelse(rp$crop_code == 100, 1001, 1000 + rp$crop_code), other = ifelse(rp$ag_p0d_oth %in% c("", NA), rp$ag_p0_crops, rp$ag_p0d_oth),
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
		"COWPEAS" = "cowpea", "COW PEAS" = "cowpea", "KHOBWE" = "cowpea", "NSEULA" = "cowpea",
		"LABLAB" = "lablab", "NKHUNGUDZU" = "lablab",
		"MUCUNA" = "velvet bean",
		"SESAME" = "sesame", "CHITOWE" = "sesame",
		"NZAMA" = "bambara groundnut", "MZAMA" = "bambara groundnut",
		"PIGEON PEAS" = "pigeon pea",
		"TCHANA" = "chickpea",
		"SAWAWA" = "pea",
		"HYBRIDMAIZE" = "maize", "LOCALMAIZE" = "maize",
		"SORGHUM" = "sorghum", "MISALE" = "sorghum",
		"TOBBACO" = "tobacco",
		"SUGARCANE" = "sugarcane", "SUGAR CANE" = "sugarcane",
		"CASSAVA" = "cassava",
		"SWEETPOTATO" = "sweetpotato",
		"YUMMS" = "yam",
		"COCO YAM" = "taro",
		"CUCUMBER" = "cucumber",
		"PUMPKIN" = "pumpkin",
		"NKHWANI" = "pumpkin leaves",
		"MPHONDA" = "bottle gourd",
		"WATER MELON" = "watermelon",
		"OKRA" = "okra",
		"TOMATOES" = "tomato",
		"EGGPLANT" = "eggplant", "EGGPLANTS" = "eggplant", "EGG PLANT" = "eggplant", "EGG PLANTS" = "eggplant",
		"KAMBUZI PEPPER" = "chili pepper", "KAPIRIPIRI" = "chili pepper",
		"CARROT" = "carrot",
		"TANAPOSE" = "tanaposi", "RAPE" = "tanaposi", "MPIRU" = "tanaposi",
		"MUSTARD" = "mustard",
		"CHINESE CABBAGE" = "chinese cabbage", "CHINESE" = "chinese cabbage", "CHENESE" = "chinese cabbage",
		"BONONGWE" = "amaranth",
		"HIBISCUS" = "roselle",
		"MANGO" = "mango",
		"BANANA" = "banana",
		"MPHOZA" = "custard apple",
		"APPLE" = "apple",
		"JAMBULA" = "java plum",
		"MABULOSI" = "mulberry",
		"GRANADILLA" = "passion fruit",
		"MALAMBE" = "baobab",
		"ACACIA" = "acacia", "ACACIAS" = "acacia",
		"NSANGU" = "white acacia",
		"EUCALYPTUS" = "eucalyptus", "EUCALYPTUS GLOBUS" = "eucalyptus", "BLUEGUM" = "eucalyptus", "BLUGUM" = "eucalyptus",
		"MALAINA" = "gmelina",
		"PINE" = "pine",
		"JACARANDA" = "jacaranda",
		"MVUNGUTI" = "sausage tree"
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
	# The rainy season crops were planted between September of the year before the survey and June of the year of the survey.
	# The year is corrected if the month shows that it is wrong; other dates outside this period are not used.
	wave <- as.integer(substr(d$hhid, 1, 4))
	wet <- d$season == "wet"
	i <- which(wet & d$plant_year == wave & d$plant_month >= 9)
	d$plant_year[i] <- wave[i] - 1
	i <- which(wet & d$plant_year == wave - 1 & d$plant_month <= 4)
	d$plant_year[i] <- wave[i]
	month <- d$plant_year * 12 + d$plant_month
	ok <- d$plant_month %in% 1:12 & ((wet & month >= (wave - 1) * 12 + 9 & month <= wave * 12 + 6) | (d$season == "dry" & (wave - d$plant_year) %in% 0:1))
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
	# a trial is a survey wave
	d$trial_id <- substr(d$hhid, 1, 4)
	d$hhid <- substr(d$hhid, 6, nchar(d$hhid))
	d <- d[, c("trial_id", "hhid", "plot_id", "field_id", "country", "adm1", "adm2", "longitude", "latitude", "elevation", "geo_from_source", "geo_uncertainty", "on_farm", "is_survey", "survey_year", "season", "crop", "variety", "variety_type", "yield_part", "intercropped", "intercrops", "planting_date", "harvest_date", "field_size", "yield", "crop_cut", "seed_rate", "season_constraint", "fertilizer_type", "fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer", "OM_used", "biocide_used", "irrigated", "irrigation_lifting", "irrigation_source", "soil_texture", "slope_class", "land_prep_method", "land_prep_traction", "weeding_times", "land_tenure")]

	# identical records, mostly trees of the same species that were listed twice for a plot
	d <- unique(d)

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}
