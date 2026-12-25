# R script for "carob"
# license: GPL (>=3)

## REJECTED
# All survey rounds in this dataset are also in other datasets
# 2010: all 1,619 households are in doi:10.48529/w1jq-qh85, with the same crop records
# 2013: all households are in doi:10.48529/4q9f-2288
# 2016: in doi:10.48529/j88n-m216, which also has the 2019 round. 275 data files are identical.
# The script below was not revised.

## NEW VALUES
# crop: custard apple, bluegam, cindirela, cot, deffferentkinds, fertilizer tree, fuelwood tree, fungu, kamwamadzi, kantchidwi trees, lokoti, luzi, m'bale, mbimbe, mkhobo, mphambuzi, mpundu trees, nkhobo, palm, palm fruit, pine, sanga, sendeleya, sisol, topito, waterberry, chimanga ntchire, gonkhomwala, kabowa, kadali, kamphangale, kamphona, kamphoni, kamphoni trees, kanamphangale, khocho, mbwambwa, mkulo, mpakasa, msisya, mtenthanyelere, nafungwe, nkhalapachulu, suluwisi, t01 paina
# yield_part: bolls
# fertilizer_type: chitowe (23:21:0+4S), D compound (grade not stated), super D
# irrigation_method: divert, hand pump, treadle pump, motor pump, gravity, can
# land_tenure: allocated by family member, gift from non-household member
# crop: wild loquat

## NEW VARIABLES
# none

carob_script <- function(path) {

"
Malawi - Integrated Household Panel Survey 2010-2013-2016 (Long-Term Panel, 102 EAs)

The 2016 Integrated Household Panel Survey (IHPS) was launched in April 2016 as part of the Malawi Fourth Integrated Household Survey fieldwork operation. The IHPS 2016 targeted 1,989 households that were interviewed in the IHPS 2013 and that could be traced back to half of the 204 enumeration areas that were originally sampled as part of the Third Integrated Household Survey (IHS3) 2010/11. The panel sample expanded each wave through the tracking of split-off individuals and the new households that they formed. Available as part of this project is the IHPS 2016 data as well as the rereleased IHPS 2010 & 2013 data including only the subsample of 102 EAs with updated panel weights. Additionally, the IHPS 2016 was the first survey that received complementary financial and technical support from the Living Standards Measurement Study – Plus (LSMS+) initiative, which has been established with grants from the Umbrella Facility for Gender Equality Trust Fund, the World Bank Trust Fund for Statistical Capacity Building, and the International Fund for Agricultural Development, and is implemented by the World Bank Living Standards Measurement Study (LSMS) team, in collaboration with the World Bank Gender Group and partner national statistical offices. The LSMS+ aims to improve the availability and quality of individual-disaggregated household survey data, and is, at start, a direct response to the World Bank IDA18 commitment to support 6 IDA countries in collecting intra-household, sex-disaggregated household survey data on 1) ownership of and rights to selected physical and financial assets, 2) work and employment, and 3) entrepreneurship – following international best practices in questionnaire design and minimizing the use of proxy respondents while collecting personal information.
"

issues <- "
	Crop codes 48 and 49 have no other-specify name in the public files.
	BEANS is mapped to common bean; the questionnaire does not name the species.
	D compound and super D grades are not stated; their nutrients are left missing.
	Intercrop yield uses midpoints of plot-share classes.
	Shelled and unshelled harvests are mixed; yield is not adjusted.
	Local harvest units other than kg and bags with a stated kg weight are not converted.
	Very small GPS areas give extreme yields and fertilizer rates; kept as reported.
	Fertilizer applications up to 50000 kg on one plot are kept as reported.
	Offset coordinates place some households outside Malawi; kept as published.
"

notes <- "
	Only 2016 modules are read. The 2010 and 2013 modules duplicate earlier scripts.
	Public coordinates are offset EA averages, up to 2 km urban and 10 km rural.
	Rainy plot area uses GPS acres, otherwise the farmer estimate. Dry plots have only GPS acres.
	Yield uses kg, 50 kg bags, 90 kg bags, and other bags with a stated kg weight.
	Harvest moisture is not reported.
	Chitowe uses grade 23:21:0+4S, with 21 treated as P2O5.
	Fertilizer kilograms use the enumerator totals for each application.
	City codes are GADM adm2; other districts are GADM adm1.
	Garden tenure is attached from the garden roster.
	Permanent-crop yield needs a plantation area.
	Empty rainy-season garden rows with no crop are dropped.
	Five households have no public coordinates.
	MISSING: harvest moisture; other-crop names for codes 48 and 49.
	NOT PROCESSED: local-unit harvests, seed, labour, sales, storage, coupons.
	NOT PROCESSED: livestock, fisheries, consumption, roster.
	NOT PROCESSED: organic-fertilizer amounts in local units.
"

	uri <- "doi:10.48529/r5t3-j215"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, protocol = "LSMS")
	if (is.null(ff)) return(TRUE)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "WB",
		publication = NA,
		project = "LSMS-ISA",
		design = NA,
		data_type = "survey",
		treatment_vars = NA,
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "GPT-6 Luna",
		carob_date = "202?-??-??",
		carob_completion = 45,
		carob_effort = 0,
		data_citation = "National Statistical Office. Malawi - Integrated Household Panel Survey 2010-2013-2016. World Bank. https://doi.org/10.48529/r5t3-j215"
	)

	fgeo <- ff[basename(ff) == "HouseholdGeovariablesIHPSY3.csv"]
	fhh <- ff[basename(ff) == "hh_mod_a_filt_16.csv"]
	fb <- ff[basename(ff) == "ag_mod_b2_16.csv"]
	fc <- ff[basename(ff) == "ag_mod_c_16.csv"]
	fd <- ff[basename(ff) == "ag_mod_d_16.csv"]
	fg <- ff[basename(ff) == "ag_mod_g_16.csv"]
	fj <- ff[basename(ff) == "ag_mod_j_16.csv"]
	fk <- ff[basename(ff) == "ag_mod_k_16.csv"]
	fm <- ff[basename(ff) == "ag_mod_m_16.csv"]
	fp <- ff[basename(ff) == "ag_mod_p_16.csv"]

	rgeo <- read.csv(fgeo, stringsAsFactors = FALSE)
	rhh <- read.csv(fhh, stringsAsFactors = FALSE)
	rb <- read.csv(fb, stringsAsFactors = FALSE)
	rc <- read.csv(fc, stringsAsFactors = FALSE)
	rd <- read.csv(fd, stringsAsFactors = FALSE)
	rg <- read.csv(fg, stringsAsFactors = FALSE)
	rj <- read.csv(fj, stringsAsFactors = FALSE)
	rk <- read.csv(fk, stringsAsFactors = FALSE)
	rm <- read.csv(fm, stringsAsFactors = FALSE)
	rp <- read.csv(fp, stringsAsFactors = FALSE)

	# Convert kg and bags whose kilogram weight is stated by the unit code or the specify text.
	to_kg <- function(qty, unit, other) {
		kg <- rep(NA_real_, length(qty))
		kg[!is.na(unit) & unit == 1] <- qty[!is.na(unit) & unit == 1]
		kg[!is.na(unit) & unit == 2] <- qty[!is.na(unit) & unit == 2] * 50
		kg[!is.na(unit) & unit == 3] <- qty[!is.na(unit) & unit == 3] * 90
		oth <- toupper(trimws(ifelse(is.na(other), "", other)))
		bag <- !is.na(unit) & unit == 13 & grepl("^[0-9]+ ?KG BAG$", oth)
		kg[bag] <- qty[bag] * as.numeric(sub(" ?KG BAG$", "", oth[bag]))
		kg
	}

	# GPS area is in acres. Farmer units: 1 acre, 2 hectare, 3 square metres.
	plot_ha <- function(gps_acre, farmer_area, farmer_unit) {
		ha <- gps_acre * 0.40468564224
		miss <- is.na(ha)
		i1 <- miss & !is.na(farmer_unit) & farmer_unit == 1
		i2 <- miss & !is.na(farmer_unit) & farmer_unit == 2
		i3 <- miss & !is.na(farmer_unit) & farmer_unit == 3
		ha[i1] <- farmer_area[i1] * 0.40468564224
		ha[i2] <- farmer_area[i2]
		ha[i3] <- farmer_area[i3] / 10000
		ha[ha <= 0] <- NA
		ha
	}

	ym <- function(year, month) {
		ok <- !is.na(year) & !is.na(month) & year %in% 2014:2017 & month %in% 1:12
		out <- rep(NA_character_, length(year))
		out[ok] <- sprintf("%d-%02d", year[ok], month[ok])
		out
	}

	crop_from_code <- function(code) {
		out <- rep(NA_character_, length(code))
		out[code %in% 1:4] <- "maize"
		out[code %in% 5:10] <- "tobacco"
		out[code %in% 11:16] <- "groundnut"
		out[code %in% 17:26] <- "rice"
		out[code == 27] <- "bambara groundnut"
		out[code == 28] <- "sweetpotato"
		out[code == 29] <- "potato"
		out[code == 30] <- "wheat"
		out[code == 31] <- "finger millet"
		out[code == 32] <- "sorghum"
		out[code == 33] <- "pearl millet"
		out[code == 34] <- "common bean"
		out[code == 35] <- "soybean"
		out[code == 36] <- "pigeon pea"
		out[code == 37] <- "cotton"
		out[code == 38] <- "sunflower"
		out[code == 39] <- "sugarcane"
		out[code == 40] <- "cabbage"
		out[code == 41] <- "tanaposi"
		out[code == 42] <- "pumpkin"
		out[code == 43] <- "okra"
		out[code == 44] <- "tomato"
		out[code == 45] <- "onion"
		out[code == 46] <- "pea"
		out[code == 47] <- "bell pepper"
		out
	}

	yield_part_from_crop <- function(crop) {
		out <- rep(NA_character_, length(crop))
		out[crop %in% c("maize", "rice", "wheat", "finger millet", "sorghum", "pearl millet")] <- "grain"
		out[crop == "tobacco"] <- "leaves"
		out[crop %in% c("groundnut", "bambara groundnut", "common bean", "soybean", "pigeon pea", "sunflower", "pea")] <- "seed"
		out[crop == "sweetpotato"] <- "roots"
		out[crop == "potato"] <- "tubers"
		out[crop == "cotton"] <- "bolls"
		out[crop == "sugarcane"] <- "stems"
		out[crop %in% c("cabbage", "tanaposi", "pumpkin")] <- "leaves"
		out[crop %in% c("okra", "tomato", "bell pepper")] <- "fruit"
		out[crop == "onion"] <- "bulbs"
		out
	}

	share_mid <- function(entire, share) {
		f <- rep(NA_real_, length(entire))
		f[!is.na(entire) & entire == 1] <- 1
		f[share == 1] <- 0.125
		f[share == 2] <- 0.25
		f[share == 3] <- 0.5
		f[share == 4] <- 0.75
		f[share == 5] <- 0.875
		f
	}

	# Nutrient fractions. DAP, CAN and urea follow terminag. Chitowe follows the questionnaire grade.
	fert_one <- function(type, kg, other) {
		n <- p <- k <- s <- rep(NA_real_, length(type))
		lab <- rep(NA_character_, length(type))
		i <- which(type == 1 & !is.na(kg))
		n[i] <- kg[i] * 0.23; p[i] <- kg[i] * 0.21 / 2.29; k[i] <- 0; s[i] <- kg[i] * 0.04
		lab[type == 1] <- "chitowe"
		i <- which(type == 2 & !is.na(kg))
		n[i] <- kg[i] * 0.18; p[i] <- kg[i] * 0.201; k[i] <- 0; s[i] <- 0
		lab[type == 2] <- "DAP"
		i <- which(type == 3 & !is.na(kg))
		n[i] <- kg[i] * 0.26; p[i] <- 0; k[i] <- 0; s[i] <- 0
		lab[type == 3] <- "CAN"
		i <- which(type == 4 & !is.na(kg))
		n[i] <- kg[i] * 0.46; p[i] <- 0; k[i] <- 0; s[i] <- 0
		lab[type == 4] <- "urea"
		lab[type == 5] <- "D compound"
		oth <- toupper(trimws(ifelse(is.na(other), "", other)))
		i <- which(type == 6 & grepl("AMMONIUM SULPHATE|AMMONIUM SULFATE", oth) & !is.na(kg))
		n[i] <- kg[i] * 0.21; p[i] <- 0; k[i] <- 0; s[i] <- kg[i] * 0.24
		lab[type == 6 & grepl("AMMONIUM SULPHATE|AMMONIUM SULFATE", oth)] <- "DAS"
		i <- which(type == 6 & grepl("UREA", oth) & !grepl("AND", oth) & !is.na(kg))
		n[i] <- kg[i] * 0.46; p[i] <- 0; k[i] <- 0; s[i] <- 0
		lab[type == 6 & grepl("UREA", oth) & !grepl("AND", oth)] <- "urea"
		lab[type == 6 & oth == "NPK"] <- "NPK"
		lab[type == 6 & oth == "SUPER D"] <- "super D"
		lab[type == 6 & is.na(lab)] <- "unknown"
		kg_na <- is.na(type)
		lab[kg_na] <- NA
		data.frame(n = n, p = p, k = k, s = s, lab = lab, kg = kg, stringsAsFactors = FALSE)
	}

	fert_plot <- function(used, t1, kg1, o1, t2, kg2, o2) {
		a <- fert_one(t1, kg1, o1)
		b <- fert_one(t2, kg2, o2)
		amt <- rowSums(cbind(a$kg, b$kg), na.rm = TRUE)
		amt[is.na(a$kg) & is.na(b$kg)] <- NA
		known <- (is.na(a$kg) | !is.na(a$n)) & (is.na(b$kg) | !is.na(b$n))
		N <- ifelse(known, rowSums(cbind(a$n, b$n), na.rm = TRUE), NA)
		P <- ifelse(known, rowSums(cbind(a$p, b$p), na.rm = TRUE), NA)
		K <- ifelse(known, rowSums(cbind(a$k, b$k), na.rm = TRUE), NA)
		S <- ifelse(known, rowSums(cbind(a$s, b$s), na.rm = TRUE), NA)
		lab <- ifelse(!is.na(a$lab) & !is.na(b$lab) & a$lab != b$lab, paste(a$lab, b$lab, sep = "; "), ifelse(!is.na(a$lab), a$lab, b$lab))
		none <- !is.na(used) & used == 2
		amt[none] <- 0
		N[none] <- 0
		P[none] <- 0
		K[none] <- 0
		S[none] <- 0
		lab[none] <- "none"
		data.frame(fertilizer_amount_kg = amt, N_kg = N, P_kg = P, K_kg = K, S_kg = S, fertilizer_type = lab, stringsAsFactors = FALSE)
	}

	clean_variety <- function(x) {
		x <- trimws(x)
		x[x %in% c("", "N/A", "NONE", "NA")] <- NA
		x
	}

	perm_from_text <- function(x) {
		x <- toupper(trimws(gsub("\"", "", x)))
		out <- rep(NA_character_, length(x))
		out[grepl("CASSAVA", x)] <- "cassava"
		out[grepl("MANGO", x)] <- "mango"
		out[grepl("BANANA", x)] <- "banana"
		out[grepl("GUAVA", x)] <- "guava"
		out[grepl("PAWPAW|PAPAYA|POWPOW", x)] <- "papaya"
		out[grepl("AVOCADO", x)] <- "avocado"
		out[grepl("ORANGE", x)] <- "orange"
		out[grepl("LEMON", x)] <- "lemon"
		out[grepl("NAARTJE|TANGERINE|NANCHE", x)] <- "tangerine"
		out[grepl("PEACH", x)] <- "peach"
		out[grepl("PINEAPPLE|PINE APPLE", x)] <- "pineapple"
		out[grepl("MASUKU|MEXICAN APPLE", x)] <- "masuku"
		out[grepl("MASAU|MASUA", x)] <- "masau"
		out[grepl("POZA|MPOZA|CUSTA", x)] <- "custard apple"
		out[grepl("COFFEE", x)] <- "coffee"
		out[x == "TEA" | grepl("TEA ", x)] <- "tea"
		out[grepl("MACADAMIA", x)] <- "macadamia nut"
		out[grepl("SUGAR ?CANE", x)] <- "sugarcane"
		out[grepl("PLUM", x)] <- "plum"
		out[grepl("APPLE", x) & is.na(out)] <- "apple"
		out[grepl("JACKFRUIT|JACFRUIT", x)] <- "jackfruit"
		out[grepl("TAMARIND", x)] <- "tamarind"
		out[grepl("MULBERRY", x)] <- "mulberry"
		out[grepl("STRAWBERRY", x)] <- "strawberry"
		out[grepl("LICHESI|LITCHI|LYCHEE", x)] <- "lychee"
		out[grepl("^ACACIA|^CACIA$", x)] <- "acacia"
		out[grepl("EUCALYPTUS", x)] <- "eucalyptus"
		out[x %in% c("SISOL", "SISAL")] <- "sisal"
		miss <- is.na(out) & x != ""
		out[miss] <- tolower(x[miss])
		out
	}

	dgeo <- data.frame(
		hhid = as.character(rgeo$y3_hhid),
		longitude = rgeo$lon_modified,
		latitude = rgeo$lat_modified,
		elevation = rgeo$srtm_1k,
		stringsAsFactors = FALSE
	)
	# GADM 4.1 Malawi: districts are adm1; the four cities are adm2.
	dist <- data.frame(
		code = c(101, 102, 103, 104, 105, 106, 107, 201, 202, 203, 204, 205, 206, 207, 208, 209, 210, 301, 302, 303, 304, 305, 306, 307, 308, 309, 310, 311, 312, 313, 314, 315),
		adm1 = c("Chitipa", "Karonga", "Nkhata Bay", "Rumphi", "Mzimba", "Likoma", "Mzimba", "Kasungu", "Nkhotakota", "Ntchisi", "Dowa", "Salima", "Lilongwe", "Mchinji", "Dedza", "Ntcheu", "Lilongwe", "Mangochi", "Machinga", "Zomba", "Chiradzulu", "Blantyre", "Mwanza", "Thyolo", "Mulanje", "Phalombe", "Chikwawa", "Nsanje", "Balaka", "Neno", "Zomba", "Blantyre"),
		adm2 = c(rep(NA, 6), "Mzuzu City", rep(NA, 9), "Lilongwe City", rep(NA, 13), "Zomba City", "Blantyre City"),
		stringsAsFactors = FALSE
	)
	dhh <- data.frame(
		hhid = as.character(rhh$y3_hhid),
		adm1 = dist$adm1[match(rhh$district, dist$code)],
		adm2 = dist$adm2[match(rhh$district, dist$code)],
		urban = rhh$reside == 1,
		stringsAsFactors = FALSE
	)
	tenure_lab <- c("granted by local leaders", "inherited", "bride price", "purchased", NA, "leasehold", "rent short-term", "farming as a tenant", "borrowed for free", "moved in without permission", "other", "allocated by family member", "gift from non-household member")
	db <- data.frame(
		hhid = as.character(rb$y3_hhid),
		gardenid = rb$gardenid,
		land_tenure = tenure_lab[rb$ag_b203],
		stringsAsFactors = FALSE
	)

	rc <- rc[!is.na(rc$plotid) & rc$plotid != "", ]
	dc <- data.frame(
		hhid = as.character(rc$y3_hhid),
		gardenid = rc$gardenid,
		plotid = rc$plotid,
		field_size = plot_ha(rc$ag_c04c, rc$ag_c04a, rc$ag_c04b),
		stringsAsFactors = FALSE
	)
	fert_r <- fert_plot(rd$ag_d38, rd$ag_d39a, rd$ag_d39d, rd$ag_d39a_oth, rd$ag_d39g, rd$ag_d39j, rd$ag_d39g_oth)
	dd <- data.frame(
		hhid = as.character(rd$y3_hhid),
		gardenid = rd$gardenid,
		plotid = rd$plotid,
		OM_used = ifelse(rd$ag_d36 == 1, TRUE, ifelse(rd$ag_d36 == 2, FALSE, NA)),
		biocide_used = ifelse(rd$ag_d40 == 1, TRUE, ifelse(rd$ag_d40 == 2, FALSE, NA)),
		irrigated = ifelse(is.na(rd$ag_d28a), NA, rd$ag_d28a != 7),
		irrigation_method = c("divert", "manual", "hand pump", "treadle pump", "motor pump", "gravity", "none", "unknown", "can")[rd$ag_d28a],
		fert_r,
		stringsAsFactors = FALSE
	)

	rg <- rg[!is.na(rg$crop_code), ]
	dg <- data.frame(
		hhid = as.character(rg$y3_hhid),
		gardenid = rg$gardenid,
		plotid = rg$plotid,
		season = "wet",
		crop = crop_from_code(rg$crop_code),
		variety = clean_variety(rg$primary_variety),
		variety_type = c("local", "composite/OPV", "hybrid", "hybrid recycled")[ifelse(rg$crop_code %in% 1:4, rg$crop_code, NA)],
		planting_date = ym(rg$ag_g05b, rg$ag_g05a),
		harvest_month = rg$ag_g12a,
		plant_year = rg$ag_g05b,
		share = share_mid(rg$ag_g02, rg$ag_g03),
		prod_kg = to_kg(rg$ag_g13a, rg$ag_g13b, rg$ag_g13b_oth),
		stringsAsFactors = FALSE
	)
	dg$yield_part <- yield_part_from_crop(dg$crop)
	dg$variety_type[rg$crop_code %in% 5:9] <- c("burley", "flue cured", "NDDF", "SDF", "oriental")[rg$crop_code[rg$crop_code %in% 5:9] - 4]

	rj <- rj[!is.na(rj$plotid) & rj$plotid != "", ]
	dj <- data.frame(
		hhid = as.character(rj$y3_hhid),
		gardenid = rj$gardenid,
		plotid = rj$plotid,
		field_size = plot_ha(rj$ag_j05c, NA, NA),
		stringsAsFactors = FALSE
	)
	rk <- rk[!is.na(rk$plotid) & rk$plotid != "", ]
	fert_d <- fert_plot(rk$ag_k39, rk$ag_k40a, rk$ag_k40d, rk$ag_k40a_oth, rk$ag_k40f, rk$ag_k40i, rk$ag_k40f_oth)
	dk <- data.frame(
		hhid = as.character(rk$y3_hhid),
		gardenid = rk$gardenid,
		plotid = rk$plotid,
		OM_used = ifelse(rk$ag_k37 == 1, TRUE, ifelse(rk$ag_k37 == 2, FALSE, NA)),
		biocide_used = ifelse(rk$ag_k41 == 1, TRUE, ifelse(rk$ag_k41 == 2, FALSE, NA)),
		irrigated = ifelse(is.na(rk$ag_k29a), NA, rk$ag_k29a != 7),
		irrigation_method = c("divert", "manual", "hand pump", "treadle pump", "motor pump", "gravity", "none", "unknown", "can")[rk$ag_k29a],
		fert_d,
		stringsAsFactors = FALSE
	)
	rm <- rm[!is.na(rm$crop_code), ]
	var_code <- c(101, 102, 103, 104, 105, 106, 107, 108, 109, 110, 111, 112, 113, 114, 115, 116, 117, 119, 120, 121, 122, 123, 124, 125, 126, 127, 128, 129, 130, 131, 132, 133, 134, 135, 136, 137, 138, 139, 140, 141, 142, 143, 144, 145, 146, 147, 148, 149, 150, 151, 152, 153, 154, 155, 156, 157, 158, 159, 160, 161, 162, 163, 164, 165, 166, 167, 168, 169, 170, 171, 172, 173, 174, 175, 176, 177, 178, 501, 502, 503, 504, 505, 506, 507, 508, 509, 510, 511, 512, 513, 514, 515, 516, 517, 518, 519, 520, 521, 522, 523, 524, 525, 526, 527, 528, 529, 530, 531, 1201, 1202, 1203, 1204, 1205, 1206, 1207, 1208, 1209, 1210, 2801, 2802, 2803, 2804, 2805, 2806, 2807, 2808, 2809, 2810, 2811, 2812, 2813, 2814, 2815, 2816, 2817, 2819, 3401, 3402, 3403, 3404, 3405, 3406, 3407, 3408, 3409, 3410, 3411, 3412, 3413, 3414, 3415, 3501, 3502, 3503, 3504, 3505, 3506, 3507, 3508, 3509, 3510, 3511, 3512, 3513, 3514, 3515)
	var_name <- c("SC 719", "PAN 53", "PAN 4M-21", "DKC 80-53", "PHB 30D79", "PAN 6777", "PAN 4m-19", "PAN 5M-35", "PHB 30V33", "PHB 30G19", "PAN 57", "DKC 80-73", "PAN 63", "AFRIC 1", "PAN 77", "PAN 33", "DKC 8033", "CZR8", "CZR4", "CZR3", "QPM", "DK 8051", "DK8031", "ZM 521", "ZM 421", "MR 1734", "MR1724", "PHB 30G97", "SC 627", "SC 515", "SC 501", "SC 407", "ZM621", "DK8041", "SC 709", "GV 702", "mm 604", "SC 621", "SC 403", "Pan 85", "Pan 67", "NSCM 31", "MH 23", "NSCM 91", "MH 24", "MH 25", "Pan 6363", "Pan 6343", "PHB 3253", "CX 5005", "PHB 3043", "NSCM 51", "White Pool", "MH 22", "Sensako 2151", "MH 21", "Sensako 2265", "MH 20", "Pan 6479", "MH 19", "Pan 6195", "Pan 6193", "MH 17", "MH 18", "NSCM 41", "MH 16", "MH 15", "MH 12", "LH 11", "LH 17", "MH26", "MH27", "MH28", "MH29", "MH30", "MH31", "MH32", "KBM 20", "KBM 33", "Mnkanachitosi", "ABH 12", "ABH 31", "ABH43", "BRK 2", "BRK 4", "BRK 7", "MTR 88", "MTR 92", "ABL 109", "ABL 34", "KABL 3209", "AFH 1", "AFH2", "AFH3", "AFH4", "KRK 26", "KRK 30", "CC 33", "CC 35", "CC 37", "CC67", "PVH 2259", "NDDF or Malawi Western", "MW 86", "MW 57", "AWL 10", "AWL 32", "AWL 28", "Chitala", "Chalimbana", "Baka", "Kakoma", "Nsinjiro", "CG 7", "Chetembana", "Mawanga", "Mani Pintar", "RG1", "Njuli", "Bembeke", "Zikomo", "Lady rosetta", "Thandizo", "Violet", "Chuma", "Mwai", "Pimpernel", "Rosita", "Desiree", "Van der Plank", "Roslin Castle", "Roslin Eburu", "Spartan", "Roslin Tsangano", "Arka", "Roslin Bvumbwe", "NUA 45", "NUA 59", "VTTT924/4-4", "BCMV-B2", "BC-D/O (19)", "BCMV-B4", "Kabalabala", "Kalima", "Kholophethe", "Mkhalira", "Napilira", "Sapatsika", "Maluwa", "Nagaga", "Kambidzi", "Pan 1867", "Serenade", "Tikolore", "Makwacha", "Soprano", "Solitaire", "Nasoko", "Santarosa", "Duocrop", "Ocepara-4", "Davis", "Kudu", "Impala", "Bossier", "Magoye")
	var_m <- var_name[match(rm$ag_m0e, var_code)]
	var_m[!is.na(rm$ag_m0e_oth) & trimws(rm$ag_m0e_oth) != ""] <- clean_variety(rm$ag_m0e_oth[!is.na(rm$ag_m0e_oth) & trimws(rm$ag_m0e_oth) != ""])
	dm <- data.frame(
		hhid = as.character(rm$y3_hhid),
		gardenid = rm$gardenid,
		plotid = rm$plotid,
		season = "dry",
		crop = crop_from_code(rm$crop_code),
		variety = var_m,
		variety_type = NA_character_,
		planting_date = ym(rm$ag_m05b, rm$ag_m05a),
		harvest_month = rm$ag_m12a,
		plant_year = rm$ag_m05b,
		share = share_mid(rm$ag_m02, rm$ag_m03),
		prod_kg = to_kg(rm$ag_m11a, rm$ag_m11b, rm$ag_m11b_oth),
		stringsAsFactors = FALSE
	)
	dm$yield_part <- yield_part_from_crop(dm$crop)

	rp <- rp[!is.na(rp$plotid) & rp$plotid != "", ]
	perm_code <- rp$crop_code
	crop_p <- rep(NA_character_, length(perm_code))
	crop_p[perm_code == 100] <- "cassava"
	crop_p[perm_code == 2] <- "tea"
	crop_p[perm_code == 3] <- "coffee"
	crop_p[perm_code == 4] <- "mango"
	crop_p[perm_code == 5] <- "orange"
	crop_p[perm_code == 6] <- "papaya"
	crop_p[perm_code == 7] <- "banana"
	crop_p[perm_code == 8] <- "avocado"
	crop_p[perm_code == 9] <- "guava"
	crop_p[perm_code == 10] <- "lemon"
	crop_p[perm_code == 11] <- "tangerine"
	crop_p[perm_code == 12] <- "peach"
	crop_p[perm_code == 13] <- "custard apple"
	crop_p[perm_code == 14] <- "masuku"
	crop_p[perm_code == 15] <- "masau"
	crop_p[perm_code == 16] <- "pineapple"
	crop_p[perm_code == 17] <- "macadamia nut"
	crop_p[perm_code == 1900] <- "fertilizer tree"
	crop_p[perm_code == 2000] <- "fuelwood tree"
	need_text <- is.na(crop_p)
	crop_p[need_text] <- perm_from_text(ifelse(!is.na(rp$ag_p0d_oth) & rp$ag_p0d_oth != "", rp$ag_p0d_oth, rp$ag_p0_crops)[need_text])
	yp <- rep("fruit", length(crop_p))
	yp[crop_p == "cassava"] <- "roots"
	yp[crop_p == "tea"] <- "leaves"
	yp[crop_p %in% c("coffee", "macadamia nut")] <- "seed"
	yp[crop_p == "sugarcane"] <- "stems"
	yp[crop_p %in% c("fertilizer tree", "fuelwood tree")] <- NA
	dp <- data.frame(
		hhid = as.character(rp$y3_hhid),
		gardenid = rp$gardenid,
		plotid = rp$plotid,
		season = NA_character_,
		crop = crop_p,
		variety = NA_character_,
		variety_type = NA_character_,
		yield_part = yp,
		planting_date = NA_character_,
		harvest_month = rp$ag_p06c,
		plant_year = rp$ag_p06d,
		share = 1,
		prod_kg = to_kg(rp$ag_p09a, rp$ag_p09b, rp$ag_p09b_oth),
		field_size = ifelse(!is.na(rp$ag_p01) & rp$ag_p01 == 1, plot_ha(NA, rp$ag_p02a, rp$ag_p02b), NA),
		stringsAsFactors = FALSE
	)

	dr <- merge(dg, dc, by = c("hhid", "gardenid", "plotid"), all.x = TRUE)
	dr <- merge(dr, dd, by = c("hhid", "gardenid", "plotid"), all.x = TRUE)
	dr <- merge(dr, db, by = c("hhid", "gardenid"), all.x = TRUE)
	dm <- merge(dm, dj, by = c("hhid", "gardenid", "plotid"), all.x = TRUE)
	miss_area <- is.na(dm$field_size)
	add <- dc$field_size[match(paste(dm$hhid, dm$gardenid, dm$plotid), paste(dc$hhid, dc$gardenid, dc$plotid))]
	dm$field_size[miss_area] <- add[miss_area]
	dm <- merge(dm, dk, by = c("hhid", "gardenid", "plotid"), all.x = TRUE)
	dm <- merge(dm, db, by = c("hhid", "gardenid"), all.x = TRUE)

	season_rows <- function(x) {
		x$crop_area <- x$field_size * x$share
		x$yield <- x$prod_kg / x$crop_area
		x$fertilizer_amount <- x$fertilizer_amount_kg / x$field_size
		x$N_fertilizer <- x$N_kg / x$field_size
		x$P_fertilizer <- x$P_kg / x$field_size
		x$K_fertilizer <- x$K_kg / x$field_size
		x$S_fertilizer <- x$S_kg / x$field_size
		hy <- x$plant_year
		later <- !is.na(x$harvest_month) & !is.na(x$planting_date) & x$harvest_month < as.integer(substr(x$planting_date, 6, 7))
		hy[later] <- hy[later] + 1
		x$harvest_date <- ym(hy, x$harvest_month)
		x
	}
	dr <- season_rows(dr)
	dm <- season_rows(dm)
	dp$yield <- dp$prod_kg / dp$field_size
	dp$fertilizer_amount <- NA_real_
	dp$N_fertilizer <- NA_real_
	dp$P_fertilizer <- NA_real_
	dp$K_fertilizer <- NA_real_
	dp$S_fertilizer <- NA_real_
	dp$fertilizer_type <- NA_character_
	dp$OM_used <- NA
	dp$biocide_used <- NA
	dp$irrigated <- NA
	dp$irrigation_method <- NA_character_
	dp$land_tenure <- NA_character_
	dp$harvest_date <- ym(dp$plant_year, dp$harvest_month)

	dr$plot_id <- paste(dr$gardenid, dr$plotid, sep = "_")
	dm$plot_id <- paste(dm$gardenid, dm$plotid, sep = "_")
	dp$plot_id <- paste(dp$gardenid, dp$plotid, sep = "_")
	dr$field_id <- dr$plot_id
	dm$field_id <- dm$plot_id
	dp$field_id <- dp$plot_id

	d <- carobiner::bindr(dr, dm, dp)
	d[c("gardenid", "plotid", "share", "prod_kg", "harvest_month", "plant_year", "fertilizer_amount_kg", "N_kg", "P_kg", "K_kg", "S_kg")] <- NULL

	# Harmonize documented spelling variants and local crop names.
	# Malawi fruit names follow https://onlinelibrary.wiley.com/doi/10.1155/2023/2621434
	crop_alias <- c(
		"masuku" = "wild loquat", "masau" = "indian jujube", "tanaposi" = "rapeseed",
		"boabab tree" = "baobab", "englishmaize" = "maize"
	)
	alias <- match(d$crop, names(crop_alias))
	d$yield_part[d$crop %in% "tanaposi"] <- "leaves"
	d$crop[!is.na(alias)] <- unname(crop_alias[alias[!is.na(alias)]])
	# Crop names checked against regional references.
	# https://apps.worldagroforestry.org/usefultrees/pdflib/Pericopsis_angolensis_TZA.pdf
	# https://cales.arizona.edu/OALS/malawi/PLUS/appe.pdf
	# https://library.cepa.org.mw/wp-content/uploads/tainacan-items/201/6095/Protected-Tree-Species-in-Malawi.pdf
	# https://mafoods.luanar.ac.mw/files/Malawian%20Food%20Composition%20Table%202019.pdf
	# https://mpns.science.kew.org/mpns-portal/drugDetail?drugName=musekese
	# https://onlinelibrary.wiley.com/doi/10.1155/2023/2621434
	# https://wellsforzoe.org/portfolio/piliostigma-thonningii-msekese/
	# https://www.frim.org.mw/wp-content/uploads/2023/09/Wood-Crop-Combination-Draft-Report-Copy.pdf
	# https://cales.arizona.edu/OALS/malawi/PLUS/appe.pdf
	crop_translation <- c(
		"kachere" = "fig",
		"mbale" = "abyssinian coral tree",
		"kadale" = "velvet bush willow",
		"kawidzi" = "wild seringa",
		"m'banga" = "east african afrormosia",
		"malambe" = "baobab",
		"matowo" = "african chewing gum",
		"mbanga" = "east african afrormosia",
		"mitowo" = "african chewing gum",
		"mpasa" = "bridelia",
		"mphakasa" = "apple-leaf",
		"msangu" = "white acacia",
		"msekese" = "camel's foot tree",
		"mthethe" = "whitethorn acacia",
		"mthuthu" = "vogel's tephrosia",
		"musekese" = "camel's foot tree",
		"mvunguti" = "sausage tree",
		"nsangu" = "white acacia",
		"pichesi" = "peach",
		"thombozi" = "horn-pod tree"
	)
	translated_crop <- match(d$crop, names(crop_translation))
	d$crop[!is.na(translated_crop)] <- unname(crop_translation[translated_crop[!is.na(translated_crop)]])
	d$intercrops <- NA_character_
	d$intercropped <- FALSE
	key <- paste(d$hhid, d$plot_id, d$season)
	for (i in split(which(!is.na(d$season)), key[!is.na(d$season)])) {
		crops <- unique(d$crop[i])
		crops <- crops[!is.na(crops)]
		if (length(crops) > 1) {
			d$intercropped[i] <- TRUE
			for (j in i) {
				others <- setdiff(crops, d$crop[j])
				d$intercrops[j] <- paste(others, collapse = ";")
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
	d$yield_isfresh <- NA
	season_id <- ifelse(is.na(d$season), "permanent", d$season)
	d$trial_id <- make.unique(paste(d$hhid, season_id, d$plot_id, d$crop, sep = "_"))

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}
