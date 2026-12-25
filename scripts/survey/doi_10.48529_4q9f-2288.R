# R script for "carob"
# license: GPL (>=3)

## DUPLICATE
# The 2010 files in this release are the IHS3 panel subsample already processed as doi:10.48529/w1jq-qh85.
# This script uses only the 2013 files.

## NEW VALUES
# crop: tanaposi, masuku, custard apple

## NEW VARIABLES
# slope_class: slope of the plot as a class (flat, gentle slope, moderate slope, steep slope)

carob_script <- function(path) {

"
Malawi - Integrated Household Panel Survey 2010-2013 (Short-Term Panel, 204 EAs)

The Integrated Household Survey (IHS) is one of the primary instruments implemented by the Government of Malawi through the National Statistical Office (NSO; www.nso.malawi.net) roughly every 5 years to monitor and evaluate the changing conditions of Malawian households. The IHS data have, among other insights, provided benchmark poverty and vulnerability indicators to foster evidence-based policy formulation and monitor the progress of meeting the Millennium Development Goals (MDGs) as well as the goals listed as part of the Malawi Growth and Development Strategy (MGDS).

The First Integrated Household Survey (IHS1) was implemented with technical assistance from the International Food Policy Research Institute (IFPRI) and the World Bank (WB). The IHS1 was conducted in Malawi from November 1997 through October 1998 and provided for a broad set of applications on policy issues regarding households' behavior and welfare, distribution of income, employment, health and education. The Second Integrated Household Survey (IHS2; http://go.worldbank.org/JABABM36V0) was implemented with technical assistance from the World Bank in order to compare the current situation with the situation in 1997-98, and to collect more detailed information in specific areas. The IHS2 fieldwork took placed from March 2004 through February 2005.

The Third Integrated Household Survey (IHS3) expanded on the agricultural content of the IHS2 and was implemented from March 2010 to March 2011 under the umbrella of the World Bank Living Standards Measurement Study – Integrated Surveys on Agriculture (LSMS-ISA) initiative, whose primary objective is to provide financial and technical support to governments in sub-Saharan Africa in the design and implementation of nationally-representative multi-topic panel household surveys with a strong focus on agriculture.

A sub-sample of IHS3 sample enumeration areas (EAs) (i.e. 204 EAs out of 768 EAs) was selected prior to the start of the IHS3 field work with the intention to (i) to track and resurvey these households in 2013 in accordance with the IHS3 fieldwork timeline and as part of the Integrated Household Panel Survey (IHPS) and (ii) visit a total of 3,246 households in these EAs twice to reduce recall associated with different aspects of agricultural data collection. The LSMS-ISA initiative provided technical and financial assistance to the design and implementation of the IHPS, alongside DFID, Norway and Government of Malawi funding for the exercise. The IHPS main fieldwork took place during the period of April-October 2013, with residual tracking operations in November-December 2013.
"

	issues <- "
	2010 files duplicate IHS3 doi:10.48529/w1jq-qh85 and are not processed here.
	Rainy and permanent other-specify crop names are absent from the public files.
	Dry other-specify names: nsawawa and msawawa are mapped to pea, bonongwe to amaranth and khobwe to cowpea. Seula could not be interpreted.
	The 259 crop records without a usable crop name ('other' crops without a name in the public files, and seula) were removed.
	BEANS is mapped to common bean; the crop list does not name the species.
	GREEN PEPPER is mapped to bell pepper; the crop list does not separate chili.
	NKHWANI is mapped to pumpkin leaves; the crop list names the leaves crop.
	Mixed fertilizer records only the main product and the summed kilograms.
	Chitowe grade 23:21:0+4S treats 21 as P2O5; the questionnaire does not say oxide.
	D compound grade is not stated; its nutrients are left missing.
	DAP grade is not stated; N and P use the terminag DAP grade.
	Visit-2 harvest is used when present; visit-1 and visit-2 harvests disagree on some rows.
	Intercrop yield uses midpoints of plot-share classes.
	Yield and fertilizer rates are NA if the area with the crop is smaller than 0.005 ha (152 records, 46 with a yield); such small areas give extreme values (e.g. 18 million kg/ha for mango).
	Yields above 10,000 kg/ha for grains, seeds, leaves and cotton (81 records, e.g. maize 57,378 kg/ha), yields of other crops above 100,000 kg/ha (1 record), fertilizer amounts above 1,000 kg/ha (164 records) and seed rates above 1,000 kg/ha (18 records) were set to NA. One harvest of 0 kg was set to NA.
	The share of the plot with the crop is only asked for mixed stands. The earlier version of this script had no crop area, and so no yield, for pure stands; they now have a share of 1.
	Planting years of the 2012/2013 rainy season were corrected where the month shows that the year is wrong: September to December 2013 was set to 2012 (185 records) and January to April 2012 to 2013 (76 records).
	The reason for harvesting less area than planted is used as season_constraint; 'animals', 'lack of hired labor' and 'other' are 'other', and 'irregular rains' is 'weather-related'.
	Unshelled harvests of maize, sorghum, millet, beans, pigeon pea, pea and soybean (906 records, mostly maize on the cob in ox-carts and pails) are not used for yield, because that is not the weight of grain. Unshelled groundnut (742 records), bambara groundnut and rice (paddy) were kept.
	The soil type 'between sandy and clay' is mapped to loam.
	Irrigation by diverting a stream is mapped to gravity (irrigation_lifting).
	Harvests in pails, ox-carts, bales, baskets, bunches and pieces were converted to kg with the factors of the Malawi Integrated Household Survey (ihs_seasonalcropconversion_factor_2020.csv, World Bank, in dataset doi:10.48529/j88n-m216), by crop, condition (shelled or not) and region (2,261 rainy-season and 63 dry-season harvests). These factors are from a later survey round. There is no factor for 189 harvests in local units (e.g. nkhwani in ox-carts, 'other' crops), and none for plates and 'other' units; their yield is NA.
	Weeding counts above 10 are kept as reported.
"

	notes <- "
	Only 2013 modules are read. The 2010 modules are the IHS3 overlap.
	Public coordinates are offset household averages, up to 2 km urban and 10 km rural.
	Plot area uses the recorded acre area, otherwise the farmer estimate.
	Yield uses kilograms, 50 kg bags and the local units for which there is a conversion factor (see issues). Permanent crops use kilograms and 50 and 90 kg bags only.
	A bag of 50 kg is a size, and not the weight for all crops: e.g. 22 to 25 kg for unshelled groundnut, 20 kg for burley tobacco and 13 to 24 kg for nkhwani (pumpkin leaves). The factors of the Malawi Integrated Household Survey are used, by crop, condition and region (5,161 of 5,216 rainy-season harvests in bags, 43 of 49 in the dry season, and 1,189 of 1,309 of permanent crops). It is 50 kg if there is no factor.
	Harvest moisture is not reported.
	Finished harvest uses the visit-2 quantity, otherwise the completed visit-1 quantity.
	Crop area is the plot area times the planted share.
	Fertilizer kilograms use the enumerator total, otherwise the stated bag and gram units.
	Chitowe uses grade 23:21:0+4S and is NPS in fertilizer_type. Urea, CAN, and DAP use the terminag grades.
	field_size is the size of the plot, not the area with the crop.
	City codes are GADM adm2; other districts are GADM adm1.
	Planting years outside 2011-2013 are set to missing.
	Harvest year is the planting year, or the next year when the harvest month is earlier.
	Permanent-crop yield needs a plantation area.
	MISSING: harvest moisture, other-specify crop names, other fertilizer names.
	Seed rate is only given for grain and seed crops (seed in grams, kilograms and bags of a stated weight).
	Land preparation: traditional ridging is 'ridge tillage', tied or box ridging is 'tied ridges', planting pits is 'basins', zero tillage is 'none'. Traction is from the first implement (hand hoe, animal or tractor plough or ripper).
	NOT PROCESSED: local-unit harvests of permanent crops, organic-fertilizer amounts in local units, pesticide amounts and types, labour, sales, storage, coupons, expected harvest, number of trees.
	NOT PROCESSED: crop residue use, soil quality, erosion and erosion control, fallow history, irrigation application method, livestock, consumption, roster.
"

	uri <- "doi:10.48529/4q9f-2288"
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
		carob_LLM = "Composer;Claude Opus 5.6",
		carob_date = "2026-12-22",
		carob_completion = 70,
		carob_effort = 0
	)

	fgeo <- ff[basename(ff) == "HouseholdGeovariables_IHPS_13.dta"]
	fhh <- ff[basename(ff) == "HH_MOD_A_FILT_13.dta"]
	fc <- ff[basename(ff) == "AG_MOD_C_13.dta"]
	fd <- ff[basename(ff) == "AG_MOD_D_13.dta"]
	fg <- ff[basename(ff) == "AG_MOD_G_13.dta"]
	fj <- ff[basename(ff) == "AG_MOD_J_13.dta"]
	fk <- ff[basename(ff) == "AG_MOD_K_13.dta"]
	fm <- ff[basename(ff) == "AG_MOD_M_13.dta"]
	fp <- ff[basename(ff) == "AG_MOD_P_13.dta"]

	rgeo <- carobiner::read.dta(fgeo, unlabel = TRUE)
	rhh <- carobiner::read.dta(fhh, unlabel = TRUE)
	rc <- carobiner::read.dta(fc, unlabel = TRUE)
	rd <- carobiner::read.dta(fd, unlabel = TRUE)
	rg <- carobiner::read.dta(fg, unlabel = TRUE)
	rj <- carobiner::read.dta(fj, unlabel = TRUE)
	rk <- carobiner::read.dta(fk, unlabel = TRUE)
	rm <- carobiner::read.dta(fm, unlabel = TRUE)
	rp <- carobiner::read.dta(fp, unlabel = TRUE)

	lab <- function(x) as.character(haven::as_factor(x))

	# Convert harvest units whose kilogram weight is stated on the questionnaire.
	to_kg <- function(qty, unit, allow90 = FALSE) {
		unit <- lab(unit)
		kg <- rep(NA_real_, length(qty))
		kg[!is.na(unit) & unit == "KILOGRAM"] <- qty[!is.na(unit) & unit == "KILOGRAM"]
		kg[!is.na(unit) & unit == "50 KG BAG"] <- qty[!is.na(unit) & unit == "50 KG BAG"] * 50
		if (allow90) {
			kg[!is.na(unit) & unit == "90 KG BAG"] <- qty[!is.na(unit) & unit == "90 KG BAG"] * 90
		}
		kg
	}

	# Recorded area is in acres. Farmer units are acre, hectare, and square metres.
	plot_ha <- function(acre, farmer_area, farmer_unit) {
		farmer_unit <- lab(farmer_unit)
		ha <- acre * 0.40468564224
		miss <- is.na(ha)
		i1 <- miss & !is.na(farmer_unit) & farmer_unit == "ACRE"
		i2 <- miss & !is.na(farmer_unit) & farmer_unit == "HECTARE"
		i3 <- miss & !is.na(farmer_unit) & farmer_unit == "SQUARE METERS"
		ha[i1] <- farmer_area[i1] * 0.40468564224
		ha[i2] <- farmer_area[i2]
		ha[i3] <- farmer_area[i3] / 10000
		ha[!is.na(ha) & ha <= 0] <- NA
		ha
	}

	ym <- function(year, month) {
		month_n <- match(lab(month), toupper(month.name))
		if (is.numeric(month)) month_n <- month
		ok <- !is.na(year) & year %in% 2011:2013 & !is.na(month_n) & month_n %in% 1:12
		out <- rep(NA_character_, length(year))
		out[ok] <- sprintf("%d-%02d", year[ok], month_n[ok])
		out
	}

	share_mid <- function(stand, entire, share) {
		stand <- lab(stand)
		entire <- lab(entire)
		share <- lab(share)
		f <- rep(NA_real_, length(entire))
		# the share is only asked for mixed stands
		f[!is.na(stand) & stand == "PURE STAND"] <- 1
		f[!is.na(entire) & entire == "YES"] <- 1
		f[!is.na(share) & share == "LESS THAN 1/4"] <- 0.125
		f[!is.na(share) & share == "1/4"] <- 0.25
		f[!is.na(share) & share == "1/2"] <- 0.5
		f[!is.na(share) & share == "3/4"] <- 0.75
		f[!is.na(share) & share == "MORE THAN 3/4"] <- 0.875
		f
	}

	crop_from_label <- function(code, other) {
		code <- toupper(trimws(lab(code)))
		other <- toupper(trimws(lab(other)))
		crop <- rep(NA_character_, length(code))
		crop[code %in% c("MAIZE LOCAL", "MAIZE HYBRID", "MAIZE HYBRID RECYCLED", "MAIZE COMPOSITE/OPV", "LOCAL MAIZE", "HYBRID MAIZE")] <- "maize"
		crop[code %in% c("TOBACCO BURLEY", "TOBACCO FLUE CURED", "TOBACCO NNDF", "TOBACCO")] <- "tobacco"
		crop[grepl("^GROUNDNUT", code) | code == "GROUNDNUTS"] <- "groundnut"
		crop[grepl("^RICE", code) | code == "CHANGU RICE"] <- "rice"
		crop[code == "GROUND BEAN(NZAMA)"] <- "bambara groundnut"
		crop[code %in% c("SWEET POTATO", "SWEETPOTATO", "SWEET POTATOE", "SWEET POTATOES", "S/POTATO", "S.POTATO", "MBATATA")] <- "sweetpotato"
		crop[code %in% c("IRISH [MALAWI] POTATO", "IRISH POTATO", "IRISH", "POTATO", "POTATOES", "IRISH POTATOE", "IRISH POTATOES", "I/POTATO", "I POTATO", "IRISHPOTATO")] <- "potato"
		crop[code == "FINGER MILLET(MAWERE)"] <- "finger millet"
		crop[code == "SORGHUM"] <- "sorghum"
		crop[code == "PEARL MILLET(MCHEWERE)"] <- "pearl millet"
		crop[code %in% c("BEANS")] <- "common bean"
		crop[code %in% c("SOYABEAN", "SOYBEAN")] <- "soybean"
		crop[code %in% c("PIGEONPEA(NANDOLO)", "PIGEON PEA")] <- "pigeon pea"
		crop[code == "COTTON"] <- "cotton"
		crop[code == "SUNFLOWER"] <- "sunflower"
		crop[code %in% c("SUGAR CANE", "SUGARCANE", "SUGARCAN")] <- "sugarcane"
		crop[code == "CABBAGE"] <- "cabbage"
		crop[code %in% c("TANAPOSI", "TANAPOS", "TANIPOSI", "RAPE", "MPIRU", "MPILU")] <- "tanaposi"
		crop[code %in% c("NKHWANI", "KHWANI")] <- "pumpkin leaves"
		crop[code %in% c("THERERE/OKRA", "OKRA", "OCRA", "OKRA/THERERE", "THERERE")] <- "okra"
		crop[code %in% c("TOMATO", "TOMATOES", "TOMATOE")] <- "tomato"
		crop[code %in% c("ONION", "ONIONS")] <- "onion"
		crop[code %in% c("PEA", "PEAS")] <- "pea"
		crop[code == "PAPRIKA"] <- "bell pepper"
		crop[code %in% c("COWPEA", "COW PEA")] <- "cowpea"
		crop[code %in% c("EGGPLANT", "EGG PLANT", "EGG PLANTS", "EGGPLANTS")] <- "eggplant"
		crop[code %in% c("CHINESE CABBAGE", "CHINESE", "CHINESSE", "CHINISE", "CHINESSE CABAGE")] <- "chinese cabbage"
		crop[code == "CARROT"] <- "carrot"
		crop[code == "GARLIC"] <- "garlic"
		crop[code == "GREEN PEPPER"] <- "bell pepper"
		crop[code %in% c("MUSTARD", "MASTERD")] <- "mustard"
		crop[code %in% c("NSAWAWA", "MSAWAWA")] <- "pea"
		crop[code == "BONONGWE"] <- "amaranth"
		crop[code == "KHOBWE"] <- "cowpea"
		use_other <- is.na(crop) & code %in% c("OTHER (SPECIFY)", "OTHER RICE (SPECIFY)", "OTHER GROUNDNUT (SPECIFY)", "OTHER TOBACCO (SPECIFY)")
		use_other[is.na(use_other)] <- FALSE
		if (any(use_other) && length(other) == length(code)) {
			crop[use_other] <- crop_from_label(other[use_other], rep(NA_character_, sum(use_other)))
		}
		crop
	}

	variety_from_label <- function(code) {
		code <- toupper(trimws(lab(code)))
		v <- rep(NA_character_, length(code))
		v[code == "GROUNDNUT CHALIMBANA"] <- "Chalimbana"
		v[code == "GROUNDNUT CG7"] <- "CG7"
		v[code == "GROUNDNUT MANIPINTA"] <- "Manipinta"
		v[code == "GROUNDNUT MAWANGA"] <- "Mawanga"
		v[code == "GROUNDNUT JL24"] <- "JL24"
		v[code == "RICE FAYA"] <- "Faya"
		v[code == "RICE PUSSA"] <- "Pusa"
		v[code == "RICE TCG10"] <- "TCG10"
		v[code == "RICE IET4094 (SENGA)"] <- "IET4094"
		v[code == "RICE WAMBONE"] <- "Wambone"
		v[code == "RICE KILOMBERO"] <- "Kilombero"
		v[code == "RICE MTUPATUPA"] <- "Mtupatupa"
		v
	}

	vtype_from_label <- function(code) {
		code <- toupper(trimws(lab(code)))
		v <- rep(NA_character_, length(code))
		v[code %in% c("MAIZE LOCAL", "LOCAL MAIZE", "RICE LOCAL")] <- "local"
		v[code == "MAIZE COMPOSITE/OPV"] <- "OPV"
		v[code %in% c("MAIZE HYBRID", "HYBRID MAIZE")] <- "hybrid"
		v[code %in% c("MAIZE HYBRID RECYCLED")] <- "hybrid recycled"
		v[code == "TOBACCO BURLEY"] <- "burley"
		v[code == "TOBACCO FLUE CURED"] <- "flue cured"
		v[code == "TOBACCO NNDF"] <- "NNDF"
		v
	}

	part_from_crop <- function(crop) {
		part <- rep(NA_character_, length(crop))
		part[crop %in% c("maize", "rice", "sorghum", "pearl millet", "finger millet")] <- "grain"
		part[crop %in% c("groundnut", "common bean", "soybean", "pigeon pea", "bambara groundnut", "pea", "cowpea", "sunflower", "mustard")] <- "seed"
		part[crop == "tobacco"] <- "leaves"
		part[crop == "cotton"] <- "bolls"
		part[crop %in% c("sweetpotato", "potato")] <- "tubers"
		part[crop == "sugarcane"] <- "stems"
		part[crop %in% c("cabbage", "tanaposi")] <- "leaves"
		part[crop == "pumpkin leaves"] <- "leaves"
		part[crop %in% c("okra", "tomato", "eggplant", "bell pepper", "bell pepper")] <- "fruit"
		part[crop %in% c("onion", "garlic")] <- "bulbs"
		part[crop == "carrot"] <- "roots"
		part[crop == "chinese cabbage"] <- "leaves"
		part
	}

	fert_kg <- function(total, qty, unit) {
		unit <- lab(unit)
		kg <- total
		miss <- is.na(kg)
		kg[miss & !is.na(unit) & unit == "KILOGRAM"] <- qty[miss & !is.na(unit) & unit == "KILOGRAM"]
		kg[miss & !is.na(unit) & unit == "GRAM"] <- qty[miss & !is.na(unit) & unit == "GRAM"] / 1000
		kg[miss & !is.na(unit) & unit == "2 KG BAG"] <- qty[miss & !is.na(unit) & unit == "2 KG BAG"] * 2
		kg[miss & !is.na(unit) & unit == "3 KG BAG"] <- qty[miss & !is.na(unit) & unit == "3 KG BAG"] * 3
		kg[miss & !is.na(unit) & unit == "5 KG BAG"] <- qty[miss & !is.na(unit) & unit == "5 KG BAG"] * 5
		kg[miss & !is.na(unit) & unit == "10 KG BAG"] <- qty[miss & !is.na(unit) & unit == "10 KG BAG"] * 10
		kg[miss & !is.na(unit) & unit == "50 KG BAG"] <- qty[miss & !is.na(unit) & unit == "50 KG BAG"] * 50
		kg
	}

	# Nutrient fractions. Chitowe follows the questionnaire grade; 21 is treated as P2O5.
	fert_one <- function(type, kg) {
		type <- lab(type)
		n <- p <- k <- s <- rep(NA_real_, length(type))
		flab <- rep(NA_character_, length(type))
		i <- which(type == "23:21:0+4S/CHITOWE" & !is.na(kg))
		n[i] <- kg[i] * 0.23; p[i] <- kg[i] * 0.21 / 2.29; k[i] <- 0; s[i] <- kg[i] * 0.04
		flab[type == "23:21:0+4S/CHITOWE"] <- "NPS"
		i <- which(type == "DAP" & !is.na(kg))
		n[i] <- kg[i] * 0.18; p[i] <- kg[i] * 0.201; k[i] <- 0; s[i] <- 0
		flab[type == "DAP"] <- "DAP"
		i <- which(type == "CAN" & !is.na(kg))
		n[i] <- kg[i] * 0.26; p[i] <- 0; k[i] <- 0; s[i] <- 0
		flab[type == "CAN"] <- "CAN"
		i <- which(type == "UREA" & !is.na(kg))
		n[i] <- kg[i] * 0.46; p[i] <- 0; k[i] <- 0; s[i] <- 0
		flab[type == "UREA"] <- "urea"
		flab[type == "D COMPOUND"] <- "D-compound"
		flab[type == "OTHER FERTILIZER (SPECIFY)"] <- "unknown"
		data.frame(n = n, p = p, k = k, s = s, lab = flab, kg = kg, stringsAsFactors = FALSE)
	}

	fert_plot <- function(used, t1, kg1, t2, kg2) {
		a <- fert_one(t1, kg1)
		b <- fert_one(t2, kg2)
		amt <- rowSums(cbind(a$kg, b$kg), na.rm = TRUE)
		amt[is.na(a$kg) & is.na(b$kg)] <- NA
		known <- (is.na(a$kg) | !is.na(a$n)) & (is.na(b$kg) | !is.na(b$n))
		N <- ifelse(known, rowSums(cbind(a$n, b$n), na.rm = TRUE), NA)
		P <- ifelse(known, rowSums(cbind(a$p, b$p), na.rm = TRUE), NA)
		K <- ifelse(known, rowSums(cbind(a$k, b$k), na.rm = TRUE), NA)
		S <- ifelse(known, rowSums(cbind(a$s, b$s), na.rm = TRUE), NA)
		flab <- ifelse(!is.na(a$lab) & !is.na(b$lab) & a$lab != b$lab, paste(a$lab, b$lab, sep = ";"), ifelse(!is.na(a$lab), a$lab, b$lab))
		none <- !is.na(lab(used)) & lab(used) == "NO"
		amt[none] <- 0
		N[none] <- 0
		P[none] <- 0
		K[none] <- 0
		S[none] <- 0
		flab[none] <- "none"
		data.frame(fertilizer_amount_kg = amt, N_kg = N, P_kg = P, K_kg = K, S_kg = S, fertilizer_type = flab, stringsAsFactors = FALSE)
	}

	irr_method <- function(x) {
		x <- lab(x)
		out <- rep(NA_character_, length(x))
		out[x == "RAINFED/NO IRRIGATION"] <- "none"
		out[x == "BUCKET"] <- "manual"
		out[x == "DIVERT STREAM"] <- "gravity"
		out[x == "GRAVITY"] <- "gravity"
		out[x == "HAND PUMP"] <- "hand pump"
		out[x == "TREADLE PUMP"] <- "treadle pump"
		out[x == "MOTOR PUMP"] <- "motorized pump"
		out
	}

	irr_source <- function(x) {
		x <- lab(x)
		out <- rep(NA_character_, length(x))
		out[x == "RIVER / STREAM"] <- "river"
		out[x == "LAKE / POND"] <- "lake"
		out[x %in% c("WELL", "BOREHOLE")] <- "groundwater"
		out
	}

	soil_tex <- function(x) {
		x <- lab(x)
		out <- rep(NA_character_, length(x))
		out[x == "SANDY"] <- "sand"
		out[x == "CLAY"] <- "clay"
		out[x == "BETWEEN SANDY & CLAY"] <- "loam"
		out
	}

	dgeo <- data.frame(
		hhid = as.character(rgeo$y2_hhid),
		longitude = as.numeric(rgeo$LON_DD_MOD),
		latitude = as.numeric(rgeo$LAT_DD_MOD),
		elevation = as.numeric(rgeo$srtm_1k),
		stringsAsFactors = FALSE
	)
	stopifnot(!anyDuplicated(dgeo$hhid))

	# GADM 4.1 Malawi: districts are adm1; the four cities are adm2. Codes match the 2013 labels.
	dist <- data.frame(
		code = c(101, 102, 103, 104, 105, 107, 201, 202, 203, 204, 205, 206, 207, 208, 209, 210, 301, 302, 303, 304, 305, 306, 307, 308, 309, 310, 311, 312, 313, 314, 315),
		adm1 = c("Chitipa", "Karonga", "Nkhata Bay", "Rumphi", "Mzimba", "Mzimba", "Kasungu", "Nkhotakota", "Ntchisi", "Dowa", "Salima", "Lilongwe", "Mchinji", "Dedza", "Ntcheu", "Lilongwe", "Mangochi", "Machinga", "Zomba", "Chiradzulu", "Blantyre", "Mwanza", "Thyolo", "Mulanje", "Phalombe", "Chikwawa", "Nsanje", "Balaka", "Neno", "Zomba", "Blantyre"),
		adm2 = c(rep(NA, 5), "Mzuzu City", rep(NA, 9), "Lilongwe City", rep(NA, 13), "Zomba City", "Blantyre City"),
		stringsAsFactors = FALSE
	)
	rhh_code <- carobiner::read.dta(fhh, unlabel = FALSE)
	dhh <- data.frame(
		hhid = as.character(rhh$y2_hhid),
		adm1 = dist$adm1[match(as.numeric(rhh_code$district), dist$code)],
		adm2 = dist$adm2[match(as.numeric(rhh_code$district), dist$code)],
		urban = lab(rhh$reside) == "urban",
		stringsAsFactors = FALSE
	)
	stopifnot(!any(is.na(dhh$adm1)))

	rc <- rc[!is.na(rc$ag_c00) & rc$ag_c00 != "", ]
	dc <- data.frame(
		hhid = as.character(rc$y2_hhid),
		field_id = as.character(rc$ag_c00),
		field_size = plot_ha(rc$ag_c04c, rc$ag_c04a, rc$ag_c04b),
		stringsAsFactors = FALSE
	)
	stopifnot(!anyDuplicated(paste(dc$hhid, dc$field_id)))

	fert_r <- fert_plot(rd$ag_d38, rd$ag_d39a, fert_kg(rd$ag_d39d, rd$ag_d39b, rd$ag_d39c), rd$ag_d39f, fert_kg(rd$ag_d39i, rd$ag_d39g, rd$ag_d39h))
	dd <- data.frame(
		hhid = as.character(rd$y2_hhid),
		field_id = as.character(rd$ag_d00),
		OM_used = ifelse(lab(rd$ag_d36) == "YES", TRUE, ifelse(lab(rd$ag_d36) == "NO", FALSE, NA)),
		biocide_used = ifelse(lab(rd$ag_d40) == "YES", TRUE, ifelse(lab(rd$ag_d40) == "NO", FALSE, NA)),
		irrigated = ifelse(is.na(lab(rd$ag_d28a)), NA, lab(rd$ag_d28a) != "RAINFED/NO IRRIGATION"),
		irrigation_lifting = irr_method(rd$ag_d28a),
		irrigation_source = irr_source(rd$ag_d30),
		soil_texture = soil_tex(rd$ag_d21),
		slope_class = c("flat", "gentle slope", "moderate slope", "steep slope")[match(lab(rd$ag_d26), c("FLAT", "SLIGHT SLOPE", "MODERATE SLOPE", "STEEP, HILLY"))],
		land_prep_method = c("ridge tillage", "tied ridges", "basins", "none", "ripping", "minimum tillage")[match(lab(rd$ag_d62), c("TRADITIONAL RIDGING", "TIED OR BOX RIDGING", "PLANTING PITS", "ZERO TILLAGE", "RIPPING", "MINIMUM TILLAGE (ONLY PART OF FIELD TILLED )"))],
		land_prep_traction = c("manual", "animal", "animal", "animal", "tractor", "tractor", "tractor")[match(lab(rd$ag_d63a), c("HAND HOE", "ANIMAL MOULDBOARD PLOUGH", "ANIMAL DISC PLOUGH", "ANIMAL RIPPER", "TRACTOR MOULDBOARD PLOUGH", "TRACTOR DISC PLOUGH", "TRCTOR RIPPER"))],
		weeding_times = as.integer(rd$ag_d39_1),
		land_tenure = tolower(lab(rd$ag_d03)),
		fert_r,
		stringsAsFactors = FALSE
	)
	stopifnot(!anyDuplicated(paste(dd$hhid, dd$field_id)))

	rg <- rg[!is.na(lab(rg$ag_g0b)) & lab(rg$ag_g0b) != "", ]
	# Visit 2 records the finished rainy-season harvest. Visit 1 is used only when visit 2 is missing and harvest was complete.
	harv_qty <- rg$ag_g13a
	harv_unit <- rg$ag_g13b
	use9 <- is.na(harv_qty) & lab(rg$ag_g07) == "YES" & !is.na(rg$ag_g09a)
	harv_qty[use9] <- rg$ag_g09a[use9]
	harv_unit[use9] <- rg$ag_g09b[use9]
	complete <- !is.na(rg$ag_g13a) | lab(rg$ag_g07) == "YES"
	prod <- to_kg(harv_qty, harv_unit)

	# kg per local unit, by crop, condition (shelled or not) and region. Source: Malawi Integrated Household Survey,
	# ihs_seasonalcropconversion_factor_2020.csv (World Bank, in dataset doi:10.48529/j88n-m216).
	# Only the combinations that occur in this survey are listed.
	ihs <- data.frame(
		crop = c("MAIZE LOCAL", "MAIZE LOCAL", "MAIZE LOCAL", "MAIZE LOCAL", "MAIZE LOCAL", "MAIZE COMPOSITE/OPV", "MAIZE COMPOSITE/OPV", "MAIZE COMPOSITE/OPV", "MAIZE HYBRID", "MAIZE HYBRID", "MAIZE HYBRID", "MAIZE HYBRID", "MAIZE HYBRID", "MAIZE HYBRID RECYCLED", "MAIZE HYBRID RECYCLED", "MAIZE HYBRID RECYCLED", "MAIZE HYBRID RECYCLED", "MAIZE HYBRID RECYCLED", "TOBACCO BURLEY", "GROUNDNUT CHALIMBANA", "GROUNDNUT CHALIMBANA", "GROUNDNUT CHALIMBANA", "GROUNDNUT CHALIMBANA", "GROUNDNUT CG7", "GROUNDNUT CG7", "GROUNDNUT CG7", "GROUNDNUT CG7", "GROUNDNUT MANIPINTA", "GROUNDNUT MANIPINTA", "GROUNDNUT MANIPINTA", "GROUNDNUT MAWANGA", "GROUNDNUT JL24", "OTHER GROUNDNUT (SPECIFY)", "RICE FAYA", "RICE PUSSA", "RICE TCG10", "RICE IET4094 (SENGA)", "RICE KILOMBERO", "OTHER RICE (SPECIFY)", "OTHER RICE (SPECIFY)", "GROUND BEAN(NZAMA)", "GROUND BEAN(NZAMA)", "SWEET POTATO", "SWEET POTATO", "SWEET POTATO", "IRISH [MALAWI] POTATO", "IRISH [MALAWI] POTATO", "FINGER MILLET(MAWERE)", "FINGER MILLET(MAWERE)", "FINGER MILLET(MAWERE)", "SORGHUM", "SORGHUM", "SORGHUM", "SORGHUM", "PEARL MILLET(MCHEWERE)", "BEANS", "BEANS", "BEANS", "BEANS", "SOYABEAN", "SOYABEAN", "SOYABEAN", "SOYABEAN", "PIGEONPEA(NANDOLO)", "PIGEONPEA(NANDOLO)", "COTTON", "SUNFLOWER", "SUGAR CANE", "SUGAR CANE", "NKHWANI", "NKHWANI", "NKHWANI", "NKHWANI", "NKHWANI", "THERERE/OKRA", "THERERE/OKRA", "TOMATO", "TOMATO", "ONION", "PEA"),
		unit = c("PAIL (SMALL)", "PAIL (LARGE)", "PAIL (LARGE)", "OX-CART", "OX-CART", "PAIL (SMALL)", "PAIL (LARGE)", "OX-CART", "PAIL (SMALL)", "PAIL (LARGE)", "PAIL (LARGE)", "OX-CART", "OX-CART", "PAIL (SMALL)", "PAIL (LARGE)", "PAIL (LARGE)", "OX-CART", "OX-CART", "BALE", "PAIL (SMALL)", "PAIL (SMALL)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (SMALL)", "PAIL (SMALL)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (SMALL)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (SMALL)", "PAIL (LARGE)", "OX-CART", "PAIL (LARGE)", "OX-CART", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (SMALL)", "PAIL (SMALL)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (SMALL)", "PAIL (SMALL)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (SMALL)", "PAIL (SMALL)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (SMALL)", "PAIL (LARGE)", "BALE", "PAIL (LARGE)", "PIECE", "OX-CART", "PAIL (SMALL)", "PAIL (LARGE)", "BUNCH", "PIECE", "BASKET (DENGU)", "PAIL (SMALL)", "PAIL (LARGE)", "PAIL (SMALL)", "PAIL (LARGE)", "PAIL (LARGE)", "PAIL (LARGE)"),
		condition = c("SHELLED", "SHELLED", "UNSHELLED", "SHELLED", "UNSHELLED", "SHELLED", "SHELLED", "UNSHELLED", "SHELLED", "SHELLED", "UNSHELLED", "SHELLED", "UNSHELLED", "SHELLED", "SHELLED", "UNSHELLED", "SHELLED", "UNSHELLED", "NOT APPLICABLE", "SHELLED", "UNSHELLED", "SHELLED", "UNSHELLED", "SHELLED", "UNSHELLED", "SHELLED", "UNSHELLED", "SHELLED", "SHELLED", "UNSHELLED", "UNSHELLED", "UNSHELLED", "UNSHELLED", "UNSHELLED", "UNSHELLED", "UNSHELLED", "UNSHELLED", "UNSHELLED", "SHELLED", "UNSHELLED", "SHELLED", "UNSHELLED", "NOT APPLICABLE", "NOT APPLICABLE", "NOT APPLICABLE", "NOT APPLICABLE", "NOT APPLICABLE", "SHELLED", "UNSHELLED", "NOT APPLICABLE", "SHELLED", "NOT APPLICABLE", "SHELLED", "NOT APPLICABLE", "SHELLED", "SHELLED", "UNSHELLED", "SHELLED", "UNSHELLED", "SHELLED", "UNSHELLED", "SHELLED", "UNSHELLED", "SHELLED", "SHELLED", "NOT APPLICABLE", "SHELLED", "NOT APPLICABLE", "NOT APPLICABLE", "NOT APPLICABLE", "NOT APPLICABLE", "NOT APPLICABLE", "NOT APPLICABLE", "NOT APPLICABLE", "NOT APPLICABLE", "NOT APPLICABLE", "NOT APPLICABLE", "NOT APPLICABLE", "NOT APPLICABLE", "NOT APPLICABLE"),
		North = c(4.445, 18.7, 14.982, 468, 388.44, 4.445, 18.7, 388.44, 4.445, 18.7, 14.982, 468, 388.44, 4.445, 18.7, 14.982, 468, 388.44, 100, 4.1, 2.2, 16.65, 10.2, 4.1, 2.2, 16.65, 10.2, 4.1, 16.65, 10.2, 10.2, 10.2, 10.534, 12.2, 12.2, 12.2, 12.2, 12.2, 18.7, 12.342, 18.939, 7.146, 4.373, 20.6, 365.4, 19, NA, 17, NA, 17.208, 4.236, NA, 16.88, NA, NA, 4.4, NA, 18.6, 6.878, 4.336, NA, 18.25, NA, 4.366, 18.1, NA, 11.128, 1.606, NA, 0.984, 7.446, 0.118, 0.044, 9.811, 2.642, 10.33, 4.33, 17.4, 16.4, 12.5),
		Central = c(5.29, 16.685, 14.387, 468, 682, 5.29, 16.685, 682, 5.29, 16.685, 14.387, 468, 682, 5.29, 16.685, 14.387, 468, 682, 100, 4.33, 2.135, 13.7, 7.613, 4.33, 2.135, 13.7, 7.613, 4.33, 13.7, 7.613, 7.613, 7.613, 9.545, 13.135, 13.135, 13.135, 13.135, 13.135, 15.722, 10.377, 16.5, NA, 4.195, 15.2, 365.4, 15.565, 358, 16.188, 16.745, 18, 5.155, NA, 16.2, NA, NA, 5.26, 1.657, 16.75, 6.403, 5.034, 1.63, 16.1, 6.507, 5.222, 17.085, 80, 9.868, 1.723, 610, 1.2, 3.755, 0.316, 0.04, 11.232, 2.73, 9.78, 4.681, 14.755, 13.675, 8.9),
		South = c(5.25, 18, 14.733, 468, 388.44, 5.25, 18, 388.44, 5.25, 18, 14.733, 468, 388.44, 5.25, 18, 14.733, 468, 388.44, 100, 4.096, 2.012, 14.46, 6.432, 4.096, 2.012, 14.46, 6.432, 4.096, 14.46, 6.432, 6.432, 6.432, 9.674, 14, 14, 14, 14, 14, 15.806, NA, 18, NA, 5.647, 15, 365.4, 16, NA, 17.88, NA, 17.604, 5.464, 4.549, 18, 17.583, 17.574, 5.258, NA, 18, NA, 5.059, NA, 17, NA, 5.406, 18, 91, 9.386, 1.699, 631.4, 0.976, 3.093, 0.179, 0.16, 8.39, 2.4, 8.3, 4.526, 15, 9.682, 9.409)
	)
	# weight (kg) of the harvest in a "50 kg bag" (from the same source); the bag is a size, not a weight
	bags <- data.frame(
		crop = c("MAIZE LOCAL", "MAIZE COMPOSITE/OPV", "MAIZE HYBRID", "MAIZE HYBRID RECYCLED", "GROUNDNUT CHALIMBANA", "GROUNDNUT CG7", "GROUNDNUT MANIPINTA", "GROUNDNUT MAWANGA", "GROUNDNUT JL24", "OTHER GROUNDNUT (SPECIFY)", "RICE LOCAL", "RICE FAYA", "RICE PUSSA", "RICE TCG10", "RICE IET4094 (SENGA)", "RICE WAMBONE", "RICE KILOMBERO", "RICE MTUPATUPA", "OTHER RICE (SPECIFY)", "GROUND BEAN(NZAMA)", "FINGER MILLET(MAWERE)", "SORGHUM", "PEARL MILLET(MCHEWERE)", "BEANS", "SOYABEAN", "PIGEONPEA(NANDOLO)", "SUNFLOWER", "MAIZE LOCAL", "MAIZE COMPOSITE/OPV", "MAIZE HYBRID", "MAIZE HYBRID RECYCLED", "GROUNDNUT CHALIMBANA", "GROUNDNUT CG7", "GROUNDNUT MANIPINTA", "GROUNDNUT MAWANGA", "GROUNDNUT JL24", "OTHER GROUNDNUT (SPECIFY)", "RICE LOCAL", "RICE FAYA", "RICE PUSSA", "RICE TCG10", "RICE IET4094 (SENGA)", "RICE WAMBONE", "RICE KILOMBERO", "RICE MTUPATUPA", "OTHER RICE (SPECIFY)", "GROUND BEAN(NZAMA)", "FINGER MILLET(MAWERE)", "BEANS", "SOYABEAN", "PIGEONPEA(NANDOLO)", "TOBACCO BURLEY", "SWEET POTATO", "IRISH [MALAWI] POTATO", "FINGER MILLET(MAWERE)", "SORGHUM", "PEARL MILLET(MCHEWERE)", "COTTON", "CABBAGE", "NKHWANI", "THERERE/OKRA", "ONION", "PEA"),
		unit = "50 KG BAG",
		condition = c(rep("SHELLED", 27), rep("UNSHELLED", 24), rep("NOT APPLICABLE", 12)),
		North = c(51.6, 51.6, 51.6, 51.6, 43, 43, 43, 43, 43, 39.33, 52.75, 52.75, 52.75, 52.75, 52.75, 52.75, 52.75, 52.75, 52.33, 51.5, 45.8, 44.25, NA, 53, 51.6, 51, 28, 46.06, 46.06, 46.06, 46.06, 23.9, 23.9, 23.9, 23.9, 23.9, 27.14, 34.54, 36.55, 36.55, 36.55, 36.55, 36.55, 36.55, 36.55, 34.54, NA, NA, 20.14, 22.51, NA, 20, 56, 53.45, 52.33, NA, NA, NA, 47.96, 23.7, 29.55, 44, 36.5),
		Central = c(50, 50, 50, 50, 49.62, 49.62, 49.62, 49.62, 49.62, 40.67, 51, 51, 51, 51, 51, 51, 51, 51, 44, 48, 50, 50, NA, 56.33, 50, 51.75, 33.66, 44.23, 44.23, 44.23, 44.23, 24.98, 24.98, 24.98, 24.98, 24.98, 28.06, 29.04, 49, 49, 49, 49, 49, 49, 49, 29.04, 18.81, 47.24, 21.41, 22.51, 38.43, 20, 56, 54.89, 52.33, 52, 59.2, 29, 35, 13, 39.7, 47.25, 36.2),
		South = c(51, 51, 51, 51, 50, 50, 50, 50, 50, 41.55, 58, 58, 58, 58, 58, 58, 58, 58, 48.03, 52.5, 58, 54, 51, 55.79, 53.5, 54.5, 36, 44.27, 44.27, 44.27, 44.27, 22, 22, 22, 22, 22, 28.67, 31.7, 52, 52, 52, 52, 52, 52, 52, 31.7, NA, NA, 21.2, 22.51, 38.09, 20, 63.4, 57, 52.33, 52, 59.2, 18.02, 38, 13.5, 39.5, 38, 35)
	)
	ihs <- rbind(ihs, bags)
	ihs_key <- paste(ihs$crop, ihs$unit, ihs$condition)
	cond <- lab(rg$ag_g13c)
	cond[use9] <- lab(rg$ag_g09c)[use9]
	unit <- lab(harv_unit)
	unit[which(unit == "OXCART")] <- "OX-CART"
	region <- lab(rhh$region)[match(rg$y2_hhid, rhh$y2_hhid)]
	i <- match(paste(lab(rg$ag_g0b), unit, cond), ihs_key)
	# the weight for "not applicable" is used if there is none for the condition of the harvest
	j <- which(is.na(i) & unit == "50 KG BAG")
	i[j] <- match(paste(lab(rg$ag_g0b), unit, "NOT APPLICABLE"), ihs_key)[j]
	fac <- ifelse(region == "North", ihs$North[i], ifelse(region == "Central", ihs$Central[i], ihs$South[i]))
	i <- which((is.na(prod) | unit == "50 KG BAG") & !is.na(fac))
	prod[i] <- harv_qty[i] * fac[i]
	prod[!complete] <- NA
	# The rainy season of 2012/2013: planting between September and December was in 2012, and between January and April in 2013.
	plant_year <- rg$ag_g05b
	plant_month <- match(lab(rg$ag_g05a), toupper(month.name))
	plant_year[which(plant_year == 2013 & plant_month >= 9)] <- 2012
	plant_year[which(plant_year == 2012 & plant_month <= 4)] <- 2013
	dg <- data.frame(
		hhid = as.character(rg$y2_hhid),
		field_id = as.character(rg$ag_g00),
		season = "wet",
		crop = crop_from_label(rg$ag_g0b, NA),
		variety = variety_from_label(rg$ag_g0b),
		variety_type = vtype_from_label(rg$ag_g0b),
		planting_date = ym(plant_year, rg$ag_g05a),
		harvest_month = match(lab(rg$ag_g12a), toupper(month.name)),
		plant_year = plant_year,
		share = share_mid(rg$ag_g01, rg$ag_g02, rg$ag_g03),
		seed_kg = rg$ag_g04a * c(0.001, 1, 2, 3, 3.7, 5, 10, 50)[match(lab(rg$ag_g04b), c("GRAM", "KILOGRAM", "2 KG BAG", "3 KG BAG", "3.7 KG BAG", "5 KG BAG", "10 KG BAG", "50 KG BAG"))],
		season_constraint = c("drought", "fire", "pests", "other", "theft", "disease", "other", "other", "weather-related", "flood")[match(lab(rg$ag_g11a), c("DROUGHT", "FIRE", "INSECTS", "ANIMALS", "CROP THEFT", "DISEASES", "LACK OF HIRED LABOR", "OTHER (SPECIFY)", "IRREGULAR RAINS", "FLOODING"))],
		prod_kg = prod,
		stringsAsFactors = FALSE
	)
	dg$yield_part <- part_from_crop(dg$crop)
	# Unshelled harvests (e.g. maize on the cob) are not the weight of grain. Groundnut, bambara groundnut and rice (paddy) are normally weighed unshelled.
	dg$prod_kg[which(cond == "UNSHELLED" & dg$crop %in% c("maize", "sorghum", "finger millet", "pearl millet", "common bean", "pigeon pea", "pea", "soybean", "cowpea"))] <- NA

	rj <- rj[!is.na(rj$ag_j00) & rj$ag_j00 != "", ]
	dj <- data.frame(
		hhid = as.character(rj$y2_hhid),
		field_id = as.character(rj$ag_j00),
		field_size = plot_ha(rj$ag_j05c, rj$ag_j05a, rj$ag_j05b),
		stringsAsFactors = FALSE
	)
	stopifnot(!anyDuplicated(paste(dj$hhid, dj$field_id)))

	fert_d <- fert_plot(rk$ag_k39, rk$ag_k40a, fert_kg(rk$ag_k40d, rk$ag_k40b, rk$ag_k40c), rk$ag_k40f, fert_kg(rk$ag_k40i, rk$ag_k40g, rk$ag_k40h))
	dk <- data.frame(
		hhid = as.character(rk$y2_hhid),
		field_id = as.character(rk$ag_k00),
		OM_used = ifelse(lab(rk$ag_k37) == "YES", TRUE, ifelse(lab(rk$ag_k37) == "NO", FALSE, NA)),
		biocide_used = ifelse(lab(rk$ag_k41) == "YES", TRUE, ifelse(lab(rk$ag_k41) == "NO", FALSE, NA)),
		irrigated = ifelse(is.na(lab(rk$ag_k29a)), NA, lab(rk$ag_k29a) != "RAINFED/NO IRRIGATION"),
		irrigation_lifting = irr_method(rk$ag_k29a),
		irrigation_source = irr_source(rk$ag_k31),
		soil_texture = soil_tex(rk$ag_k22),
		slope_class = c("flat", "gentle slope", "moderate slope", "steep slope")[match(lab(rk$ag_k27), c("FLAT", "SLIGHT SLOPE", "MODERATE SLOPE", "STEEP, HILLY"))],
		weeding_times = as.integer(rk$ag_k40_1),
		land_tenure = tolower(lab(rk$ag_k04)),
		fert_d,
		stringsAsFactors = FALSE
	)
	stopifnot(!anyDuplicated(paste(dk$hhid, dk$field_id)))

	rm <- rm[!is.na(lab(rm$ag_m0c)) & lab(rm$ag_m0c) != "", ]
	prod_m <- to_kg(rm$ag_m11a, rm$ag_m11b)
	unit <- lab(rm$ag_m11b)
	unit[which(unit == "OXCART")] <- "OX-CART"
	region <- lab(rhh$region)[match(rm$y2_hhid, rhh$y2_hhid)]
	i <- match(paste(lab(rm$ag_m0c), unit, lab(rm$ag_m11c)), ihs_key)
	j <- which(is.na(i) & unit == "50 KG BAG")
	i[j] <- match(paste(lab(rm$ag_m0c), unit, "NOT APPLICABLE"), ihs_key)[j]
	fac <- ifelse(region == "North", ihs$North[i], ifelse(region == "Central", ihs$Central[i], ihs$South[i]))
	i <- which((is.na(prod_m) | unit == "50 KG BAG") & !is.na(fac))
	prod_m[i] <- rm$ag_m11a[i] * fac[i]
	prod_m[lab(rm$ag_m07) != "YES" | is.na(lab(rm$ag_m07))] <- NA
	dm <- data.frame(
		hhid = as.character(rm$y2_hhid),
		field_id = as.character(rm$ag_m00),
		season = "dry",
		crop = crop_from_label(rm$ag_m0c, rm$ag_m0b),
		variety = variety_from_label(rm$ag_m0c),
		variety_type = vtype_from_label(rm$ag_m0c),
		planting_date = ym(rm$ag_m05b, rm$ag_m05a),
		harvest_month = match(lab(rm$ag_m12a), toupper(month.name)),
		plant_year = rm$ag_m05b,
		share = share_mid(rm$ag_m01, rm$ag_m02, rm$ag_m03),
		seed_kg = rm$ag_m04a * c(0.001, 1, 2, 3, 3.7, 5, 10, 50)[match(lab(rm$ag_m04b), c("GRAM", "KILOGRAM", "2 KG BAG", "3 KG BAG", "3.7 KG BAG", "5 KG BAG", "10 KG BAG", "50 KG BAG"))],
		season_constraint = c("drought", "fire", "pests", "other", "theft", "disease", "other", "other", "weather-related", "flood")[match(lab(rm$ag_m10a), c("DROUGHT", "FIRE", "INSECTS", "ANIMALS", "CROP THEFT", "DISEASES", "LACK OF HIRED LABOR", "OTHER (SPECIFY)", "IRREGULAR RAINS", "FLOODING"))],
		prod_kg = prod_m,
		stringsAsFactors = FALSE
	)
	dm$yield_part <- part_from_crop(dm$crop)
	dm$prod_kg[which(lab(rm$ag_m11c) == "UNSHELLED" & dm$crop %in% c("maize", "sorghum", "finger millet", "pearl millet", "common bean", "pigeon pea", "pea", "soybean", "cowpea"))] <- NA

	rp <- rp[!is.na(lab(rp$ag_p0c)) & lab(rp$ag_p0c) != "", ]
	perm <- lab(rp$ag_p0c)
	crop_p <- rep(NA_character_, length(perm))
	crop_p[perm == "CASSAVA"] <- "cassava"
	crop_p[perm == "TEA"] <- "tea"
	crop_p[perm == "MANGO"] <- "mango"
	crop_p[perm == "ORANGE"] <- "orange"
	crop_p[perm == "PAWPAW/PAPAYA"] <- "papaya"
	crop_p[perm == "BANANA"] <- "banana"
	crop_p[perm == "AVOCADO"] <- "avocado"
	crop_p[perm == "GUAVA"] <- "guava"
	crop_p[perm == "LEMON"] <- "lemon"
	crop_p[perm == "NAARTJE (TANGERINE)"] <- "tangerine"
	crop_p[perm == "PEACH"] <- "peach"
	crop_p[perm == "[CUSTADE APPLE] POZA"] <- "custard apple"
	crop_p[perm == "MEXICAN APPLE [MASUKU]"] <- "masuku"
	crop_p[perm == "MASAU"] <- "indian jujube"
	crop_p[perm == "PINEAPPLE"] <- "pineapple"
	prod_p <- to_kg(rp$ag_p09a, rp$ag_p09b, allow90 = TRUE)
	# weight (kg) of a 50 kg bag, from ihs_treeconversion_factor_2020.csv (World Bank, in dataset doi:10.48529/j88n-m216)
	treebags <- data.frame(
		crop = c("cassava", "tea", "mango", "orange", "papaya", "avocado", "guava", "lemon", "tangerine", "peach", "custard apple", "masuku", "indian jujube"),
		North = c(54.8, NA, 52.9, 45.3, 45.5, 54, 47, 43, 44, NA, NA, 48.5, NA),
		Central = c(53.7, 42.75, 48.5, 47.88, 53, 58.25, 51.25, 50.21, 42.5, NA, NA, NA, 60),
		South = c(66, 25.25, 48, 55, 36.83, 35, NA, 38, 52, 40, 30, 55.5, 49)
	)
	region <- lab(rhh$region)[match(rp$y2_hhid, rhh$y2_hhid)]
	i <- match(crop_p, treebags$crop)
	fac <- ifelse(region == "North", treebags$North[i], ifelse(region == "Central", treebags$Central[i], treebags$South[i]))
	i <- which(lab(rp$ag_p09b) == "50 KG BAG" & !is.na(fac))
	prod_p[i] <- rp$ag_p09a[i] * fac[i]
	dp <- data.frame(
		hhid = as.character(rp$y2_hhid),
		field_id = as.character(rp$ag_p00),
		season = NA_character_,
		crop = crop_p,
		variety = NA_character_,
		variety_type = NA_character_,
		planting_date = NA_character_,
		harvest_month = NA_integer_,
		plant_year = NA_real_,
		share = 1,
		prod_kg = prod_p,
		field_size = ifelse(lab(rp$ag_p01) == "PLANTATION", plot_ha(NA, rp$ag_p02a, rp$ag_p02b), NA),
		stringsAsFactors = FALSE
	)
	dp$yield_part <- part_from_crop(dp$crop)
	dp$yield_part[dp$crop == "cassava"] <- "roots"
	dp$yield_part[dp$crop == "tea"] <- "leaves"
	dp$yield_part[dp$crop %in% c("mango", "orange", "papaya", "banana", "avocado", "guava", "lemon", "tangerine", "peach", "custard apple", "masuku", "indian jujube", "pineapple")] <- "fruit"

	dr <- merge(dg, dc, by = c("hhid", "field_id"), all.x = TRUE)
	dr <- merge(dr, dd, by = c("hhid", "field_id"), all.x = TRUE)
	# Dry-season plots first use the dimba roster, then the rainy roster for reused plot ids.
	dm <- merge(dm, dj, by = c("hhid", "field_id"), all.x = TRUE)
	miss_area <- is.na(dm$field_size)
	dm$field_size[miss_area] <- dc$field_size[match(paste(dm$hhid, dm$field_id), paste(dc$hhid, dc$field_id))][miss_area]
	dm <- merge(dm, dk, by = c("hhid", "field_id"), all.x = TRUE)

	season_rows <- function(x) {
		x$crop_area <- x$field_size * x$share
		x$yield <- x$prod_kg / x$crop_area
		x$seed_rate <- x$seed_kg / x$crop_area
		x$fertilizer_amount <- x$fertilizer_amount_kg / x$field_size
		x$N_fertilizer <- x$N_kg / x$field_size
		x$P_fertilizer <- x$P_kg / x$field_size
		x$K_fertilizer <- x$K_kg / x$field_size
		x$S_fertilizer <- x$S_kg / x$field_size
		hy <- x$plant_year
		hy[!is.na(hy) & !(hy %in% 2011:2013)] <- NA
		later <- !is.na(x$harvest_month) & !is.na(x$planting_date) & x$harvest_month < as.integer(substr(x$planting_date, 6, 7))
		hy[later] <- hy[later] + 1
		x$harvest_date <- ym(hy, x$harvest_month)
		x
	}
	dr <- season_rows(dr)
	dm <- season_rows(dm)
	dp$yield <- dp$prod_kg / dp$field_size
	dp$crop_area <- dp$field_size

	dr$plot_id <- paste(dr$hhid, "wet", dr$field_id, sep = "_")
	dm$plot_id <- paste(dm$hhid, "dry", dm$field_id, sep = "_")
	dp$plot_id <- paste(dp$hhid, "permanent", dp$field_id, sep = "_")
	keep <- c("hhid", "plot_id", "field_id", "crop_area", "season", "crop", "variety", "variety_type", "yield_part", "planting_date", "harvest_date", "field_size", "yield", "fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer", "fertilizer_type", "OM_used", "biocide_used", "irrigated", "irrigation_lifting", "irrigation_source", "soil_texture", "weeding_times", "land_tenure", "seed_rate", "season_constraint", "slope_class", "land_prep_method", "land_prep_traction")
	d <- carobiner::bindr(dr[, keep], dm[, keep[keep %in% names(dm)]], dp[, keep[keep %in% names(dp)]])

	d$intercrops <- NA_character_
	d$intercropped <- FALSE
	key <- paste(d$hhid, d$field_id, d$season)
	for (k in unique(key[!is.na(d$season)])) {
		i <- which(key == k)
		crops <- unique(d$crop[i])
		crops <- crops[!is.na(crops)]
		if (length(crops) > 1) {
			d$intercropped[i] <- TRUE
			for (j in i) {
				d$intercrops[j] <- paste(setdiff(crops, d$crop[j]), collapse = ";")
			}
		}
	}

	d <- merge(d, dhh, by = "hhid", all.x = TRUE)
	d <- merge(d, dgeo, by = "hhid", all.x = TRUE)
	d$country <- "Malawi"
	d$geo_from_source <- TRUE
	d$geo_uncertainty <- ifelse(d$urban, 2000, 10000)
	d$urban <- NULL
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$trial_id <- "1"
	d$yield_part[is.na(d$yield_part)] <- "none"
	d$survey_year <- 2013L
	d$crop_cut <- FALSE
	d$irrigation_lifting[which(d$irrigation_lifting == "none")] <- NA
	d$land_tenure[which(d$land_tenure == "other (specify)")] <- NA
	# 'other' crops without a name, and seula
	d <- d[!is.na(d$crop), ]

	# harvests of 0 kg
	d$yield[which(d$yield == 0)] <- NA
	# no values per ha for crop areas smaller than 0.005 ha (50 m2)
	i <- which(d$crop_area < 0.005)
	d$yield[i] <- d$fertilizer_amount[i] <- d$N_fertilizer[i] <- d$P_fertilizer[i] <- d$K_fertilizer[i] <- d$S_fertilizer[i] <- NA
	# clear errors
	i <- which(d$yield > 10000 & d$yield_part %in% c("grain", "seed", "leaves", "bolls") & d$crop != "cabbage")
	d$yield[i] <- NA
	i <- which(d$yield > 100000)
	d$yield[i] <- NA
	# seed rate only for grain and seed crops; other crops are planted with cuttings, tubers or seedlings
	d$seed_rate[!(d$yield_part %in% c("grain", "seed"))] <- NA
	d$seed_rate[which(d$seed_rate > 1000 | d$crop_area < 0.005)] <- NA
	i <- which(d$fertilizer_amount > 1000)
	d$fertilizer_amount[i] <- d$N_fertilizer[i] <- d$P_fertilizer[i] <- d$K_fertilizer[i] <- d$S_fertilizer[i] <- NA
	d$crop_area <- NULL

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}
