# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: custard apple
# crop: mastafela, matoh, mponza, stafera
# yield_part: bolls
# fertilizer_type: chitowe (23:21:0+4S), D compound (grade not stated)
# irrigation_method: divert, hand pump, treadle pump, motor pump, gravity
# crop: wild loquat

## NEW VARIABLES
# crop_area: area allocated to the crop, in hectares.

carob_script <- function(path) {

"
Malawi - Third Integrated Household Survey 2010-2011

The Integrated Household Survey is one of the primary instruments implemented by the Government of Malawi through the National Statistical Office (NSO) roughly every 5 years to monitor and evaluate the changing conditions of Malawian households. The IHS data have, among other insights, provided benchmark poverty and vulnerability indicators to foster evidence-based policy formulation and monitor the progress of meeting the Millennium Development Goals (MDGs) as well as the goals listed as part of the Malawi Growth and Development Strategy (MGDS).
"

issues <- "
	Mixed fertilizer records only the main product and the summed kilograms.
	D compound grade is not stated; its nutrients are left missing.
	Intercrop yield uses midpoints of plot-share classes.
	BEANS is mapped to common bean; the questionnaire does not name the species.
	Visit-2 ag_g09 and ag_g13 harvests disagree; ag_g13 is used when present.
	Local harvest units other than kg and the 50 and 90 kg bags are not converted.
	Repeated plot-crop keys with different harvests are kept.
	Very small GPS areas give extreme yields and fertilizer rates; kept as reported.
"

notes <- "
	Used Full_Sample files; Panel files are the panel subset.
	Public coordinates are offset EA averages, up to 2 km urban and 10 km rural.
	Plot area uses GPS acres, otherwise the farmer estimate.
	Yield uses kg, 50 kg bags and 90 kg bags. Moisture is not reported.
	Chitowe uses grade 23:21:0+4S, with 21 treated as P2O5.
	City codes are GADM adm2; other districts are GADM adm1.
	Permanent-crop yield needs a plantation area.
	IHS3 consumption conversion factors were not applied to harvest units.
	MISSING: harvest moisture.
	NOT PROCESSED: local-unit harvests, seed, labour, sales, storage, coupons.
	NOT PROCESSED: livestock, fisheries, consumption, roster, 2008/2009 crop recall.
	NOT PROCESSED: organic-fertilizer amounts in local units.
"

	uri <- "doi:10.48529/w1jq-qh85"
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
		carob_completion = 40,
		carob_effort = 0,
		data_citation = "National Statistical Office. Malawi - Third Integrated Household Survey 2010-2011. World Bank. https://doi.org/10.48529/w1jq-qh85"
	)

	full <- grepl("Full_Sample", ff)
	fgeo <- ff[full & basename(ff) == "householdgeovariables.csv"]
	fhh <- ff[full & basename(ff) == "hh_mod_a_filt.csv"]
	fc <- ff[full & basename(ff) == "ag_mod_c.csv"]
	fd <- ff[full & basename(ff) == "ag_mod_d.csv"]
	fg <- ff[full & basename(ff) == "ag_mod_g.csv"]
	fj <- ff[full & basename(ff) == "ag_mod_j.csv"]
	fk <- ff[full & basename(ff) == "ag_mod_k.csv"]
	fm <- ff[full & basename(ff) == "ag_mod_m.csv"]
	fp <- ff[full & basename(ff) == "ag_mod_p.csv"]

	rgeo <- read.csv(fgeo, stringsAsFactors = FALSE)
	rhh <- read.csv(fhh, stringsAsFactors = FALSE)
	rc <- read.csv(fc, stringsAsFactors = FALSE)
	rd <- read.csv(fd, stringsAsFactors = FALSE)
	rg <- read.csv(fg, stringsAsFactors = FALSE)
	rj <- read.csv(fj, stringsAsFactors = FALSE)
	rk <- read.csv(fk, stringsAsFactors = FALSE)
	rm <- read.csv(fm, stringsAsFactors = FALSE)
	rp <- read.csv(fp, stringsAsFactors = FALSE)

	# Convert only harvest units whose kilogram weight is stated on the questionnaire.
	to_kg <- function(qty, unit) {
		kg <- rep(NA_real_, length(qty))
		kg[!is.na(unit) & unit == 1] <- qty[!is.na(unit) & unit == 1]
		kg[!is.na(unit) & unit == 2] <- qty[!is.na(unit) & unit == 2] * 50
		kg[!is.na(unit) & unit == 3] <- qty[!is.na(unit) & unit == 3] * 90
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
		ok <- !is.na(year) & !is.na(month) & year %in% 2007:2011 & month %in% 1:12
		out <- rep(NA_character_, length(year))
		out[ok] <- sprintf("%d-%02d", year[ok], month[ok])
		out
	}

	crop_key <- data.frame(
		code = c(1:48),
		crop = c(
			"maize", "maize", "maize", "maize",
			"tobacco", "tobacco", "tobacco", "tobacco", "tobacco", "tobacco",
			"groundnut", "groundnut", "groundnut", "groundnut", "groundnut", "groundnut",
			"rice", "rice", "rice", "rice", "rice", "rice", "rice", "rice", "rice", "rice",
			"bambara groundnut", "sweetpotato", "potato", "wheat", "finger millet",
			"sorghum", "pearl millet", "common bean", "soybean", "pigeon pea", "cotton",
			"sunflower", "sugarcane", "cabbage", "tanaposi", "pumpkin", "okra", "tomato",
			"onion", "pea", "bell pepper", NA
		),
		variety = c(
			NA, NA, NA, NA,
			NA, NA, NA, NA, NA, NA,
			"Chalimbana", "CG7", "Mani-Pintar", "Mawanga", "JL24", NA,
			"local", "Faya", "Pusa", "TCG10", "IET4094", "Wambone", "Kilombero", "ITA", "Mtupatupa", NA,
			rep(NA, 22)
		),
		variety_type = c(
			"local", "composite/OPV", "hybrid", "hybrid recycled",
			"burley", "flue cured", "NDDF", "SDF", "oriental", NA,
			rep(NA, 38)
		),
		yield_part = c(
			rep("grain", 4),
			rep("leaves", 6),
			rep("seed", 6),
			rep("grain", 10),
			"seed", "roots", "tubers", "grain", "grain",
			"grain", "grain", "seed", "seed", "seed", "bolls",
			"seed", "stems", "leaves", "leaves", "leaves", "fruit", "fruit",
			"bulbs", "seed", "fruit", NA
		),
		stringsAsFactors = FALSE
	)

	perm_key <- data.frame(
		code = 1:18,
		crop = c(
			"cassava", "tea", "coffee", "mango", "orange", "papaya", "banana",
			"avocado", "guava", "lemon", "tangerine", "peach", "custard apple",
			"masuku", "masau", "pineapple", "macadamia nut", NA
		),
		yield_part = c(
			"roots", "leaves", "seed", rep("fruit", 13), "seed", NA
		),
		stringsAsFactors = FALSE
	)

	other_crop <- function(x) {
		x <- toupper(trimws(x))
		out <- rep(NA_character_, length(x))
		out[x %in% c("COWPEAS", "COWPEA")] <- "cowpea"
		out[x == "CUCUMBER"] <- "cucumber"
		out[x == "EGGPLANT"] <- "eggplant"
		out[x == "RICE"] <- "rice"
		out[x %in% c("GROUNDNUTS", "GROUNDNUT")] <- "groundnut"
		out[x == "TOBACCO"] <- "tobacco"
		out[x %in% c("KIDNEY BEANS", "KIDNEY BEAN")] <- "kidney bean"
		out[x %in% c("FINGERMILLET", "FINGER MILLET")] <- "finger millet"
		out[x %in% c("GREEN PAPER", "GREEN PEPPER")] <- "bell pepper"
		out[x == "TANAPOSI"] <- "tanaposi"
		out[x == "NKHWANI"] <- "pumpkin"
		out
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
		i <- which(type == 6 & grepl("20:20:10|20-20-10", oth) & !is.na(kg))
		n[i] <- kg[i] * 0.20; p[i] <- kg[i] * 0.20 / 2.29; k[i] <- kg[i] * 0.10 / 1.2051; s[i] <- 0
		lab[type == 6 & grepl("20:20:10|20-20-10", oth)] <- "NPK"
		lab[type == 6 & is.na(lab)] <- "unknown"
		data.frame(n = n, p = p, k = k, s = s, lab = lab, kg = kg, stringsAsFactors = FALSE)
	}

	fert_plot <- function(used, t1, kg1, o1, t2, kg2, o2) {
		a <- fert_one(t1, kg1, o1)
		b <- fert_one(t2, kg2, o2)
		amt <- rowSums(cbind(a$kg, b$kg), na.rm = TRUE)
		amt[is.na(a$kg) & is.na(b$kg)] <- NA
		# Nutrients stay missing when any applied product has an unknown grade.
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

	dgeo <- data.frame(
		hhid = as.character(rgeo$case_id),
		longitude = rgeo$lon_modified,
		latitude = rgeo$lat_modified,
		elevation = rgeo$srtm_eaf,
		stringsAsFactors = FALSE
	)
	# GADM 4.1 Malawi: districts are adm1; the four cities are adm2.
	dist <- data.frame(
		code = c(101, 102, 103, 104, 105, 107, 201, 202, 203, 204, 205, 206, 207, 208, 209, 210, 301, 302, 303, 304, 305, 306, 307, 308, 309, 310, 311, 312, 313, 314, 315),
		adm1 = c("Chitipa", "Karonga", "Nkhata Bay", "Rumphi", "Mzimba", "Mzimba", "Kasungu", "Nkhotakota", "Ntchisi", "Dowa", "Salima", "Lilongwe", "Mchinji", "Dedza", "Ntcheu", "Lilongwe", "Mangochi", "Machinga", "Zomba", "Chiradzulu", "Blantyre", "Mwanza", "Thyolo", "Mulanje", "Phalombe", "Chikwawa", "Nsanje", "Balaka", "Neno", "Zomba", "Blantyre"),
		adm2 = c(rep(NA, 5), "Mzuzu City", rep(NA, 9), "Lilongwe City", rep(NA, 13), "Zomba City", "Blantyre City"),
		stringsAsFactors = FALSE
	)
	dhh <- data.frame(
		hhid = as.character(rhh$case_id),
		adm1 = dist$adm1[match(rhh$hh_a01, dist$code)],
		adm2 = dist$adm2[match(rhh$hh_a01, dist$code)],
		urban = rhh$reside == 1,
		stringsAsFactors = FALSE
	)

	rc <- rc[!is.na(rc$ag_c00) & rc$ag_c00 != "", ]
	dc <- data.frame(
		hhid = as.character(rc$case_id),
		field_id = rc$ag_c00,
		field_size = plot_ha(rc$ag_c04c, rc$ag_c04a, rc$ag_c04b),
		stringsAsFactors = FALSE
	)
	fert_r <- fert_plot(rd$ag_d38, rd$ag_d39a, rd$ag_d39d, rd$ag_d39a_os, rd$ag_d39f, rd$ag_d39i, rd$ag_d39f_os)
	dd <- data.frame(
		hhid = as.character(rd$case_id),
		field_id = rd$ag_d00,
		OM_used = ifelse(rd$ag_d36 == 1, TRUE, ifelse(rd$ag_d36 == 2, FALSE, NA)),
		biocide_used = ifelse(rd$ag_d40 == 1, TRUE, ifelse(rd$ag_d40 == 2, FALSE, NA)),
		irrigated = ifelse(is.na(rd$ag_d28a), NA, rd$ag_d28a != 7),
		irrigation_method = c("divert", "manual", "hand pump", "treadle pump", "motor pump", "gravity", "none", "unknown")[rd$ag_d28a],
		land_tenure = c("granted by local leaders", "inherited", "bride price", "purchased with title", "purchased without title", "leasehold", "rent short-term", "farming as a tenant", "borrowed for free", "moved in without permission", "other")[rd$ag_d03],
		fert_r,
		stringsAsFactors = FALSE
	)

	rg <- rg[!is.na(rg$ag_g0d), ]
	# Visit 1 records the completed cross-section harvest in ag_g13. Visit 2 uses ag_g13, then ag_g09.
	harv_qty <- rg$ag_g13a
	harv_unit <- rg$ag_g13b
	use9 <- !is.na(rg$visit) & rg$visit == 2 & is.na(harv_qty) & !is.na(rg$ag_g09a)
	harv_qty[use9] <- rg$ag_g09a[use9]
	harv_unit[use9] <- rg$ag_g09b[use9]
	complete <- rg$visit == 1 | (!is.na(rg$ag_g07) & rg$ag_g07 == 1)
	prod <- to_kg(harv_qty, harv_unit)
	prod[!complete] <- NA
	exp_kg <- to_kg(rg$ag_g08a, rg$ag_g08b)
	crop_g <- crop_key$crop[match(rg$ag_g0d, crop_key$code)]
	crop_g[rg$ag_g0d == 48] <- other_crop(rg$ag_g0d_os[rg$ag_g0d == 48])
	dg <- data.frame(
		hhid = as.character(rg$case_id),
		field_id = rg$ag_g0b,
		season = "wet",
		crop = crop_g,
		variety = crop_key$variety[match(rg$ag_g0d, crop_key$code)],
		variety_type = crop_key$variety_type[match(rg$ag_g0d, crop_key$code)],
		yield_part = crop_key$yield_part[match(rg$ag_g0d, crop_key$code)],
		planting_date = ym(rg$ag_g05b, rg$ag_g05a),
		harvest_month = rg$ag_g12a,
		plant_year = rg$ag_g05b,
		share = share_mid(rg$ag_g02, rg$ag_g03),
		prod_kg = prod,
		exp_kg = exp_kg,
		stringsAsFactors = FALSE
	)
	dg$yield_part[dg$crop == "pumpkin"] <- "leaves"
	dg$yield_part[dg$crop == "tanaposi"] <- "leaves"

	rj <- rj[!is.na(rj$ag_j00) & rj$ag_j00 != "", ]
	dj <- data.frame(
		hhid = as.character(rj$case_id),
		field_id = rj$ag_j00,
		field_size = plot_ha(rj$ag_j05c, rj$ag_j05a, rj$ag_j05b),
		stringsAsFactors = FALSE
	)
	rk <- rk[!is.na(rk$ag_k0a) & rk$ag_k0a != "", ]
	fert_d <- fert_plot(rk$ag_k39, rk$ag_k40a, rk$ag_k40d, rk$ag_k40a_os, rk$ag_k40f, rk$ag_k40i, rk$ag_k40f_os)
	dk <- data.frame(
		hhid = as.character(rk$case_id),
		field_id = rk$ag_k0a,
		OM_used = ifelse(rk$ag_k37 == 1, TRUE, ifelse(rk$ag_k37 == 2, FALSE, NA)),
		biocide_used = ifelse(rk$ag_k41 == 1, TRUE, ifelse(rk$ag_k41 == 2, FALSE, NA)),
		irrigated = ifelse(is.na(rk$ag_k29a), NA, rk$ag_k29a != 7),
		irrigation_method = c("divert", "manual", "hand pump", "treadle pump", "motor pump", "gravity", "none", "unknown")[rk$ag_k29a],
		land_tenure = c("granted by local leaders", "inherited", "bride price", "purchased with title", "purchased without title", "leasehold", "rent short-term", "farming as a tenant", "borrowed for free", "moved in without permission", "other")[rk$ag_k04],
		fert_d,
		stringsAsFactors = FALSE
	)
	rm <- rm[!is.na(rm$ag_m0d), ]
	complete_m <- rm$visit == 1 | (!is.na(rm$ag_m07) & rm$ag_m07 == 1)
	prod_m <- to_kg(rm$ag_m11a, rm$ag_m11b)
	prod_m[!complete_m] <- NA
	crop_m <- crop_key$crop[match(rm$ag_m0d, crop_key$code)]
	crop_m[rm$ag_m0d == 48] <- other_crop(rm$ag_m0d_os[rm$ag_m0d == 48])
	dm <- data.frame(
		hhid = as.character(rm$case_id),
		field_id = rm$ag_m0b,
		season = "dry",
		crop = crop_m,
		variety = crop_key$variety[match(rm$ag_m0d, crop_key$code)],
		variety_type = crop_key$variety_type[match(rm$ag_m0d, crop_key$code)],
		yield_part = crop_key$yield_part[match(rm$ag_m0d, crop_key$code)],
		planting_date = ym(rm$ag_m05b, rm$ag_m05a),
		harvest_month = rm$ag_m12a,
		plant_year = rm$ag_m05b,
		share = share_mid(rm$ag_m02, rm$ag_m03),
		prod_kg = prod_m,
		exp_kg = to_kg(rm$ag_m08a, rm$ag_m08b),
		stringsAsFactors = FALSE
	)
	dm$yield_part[dm$crop == "pumpkin"] <- "leaves"
	dm$yield_part[dm$crop == "tanaposi"] <- "leaves"

	rp <- rp[!is.na(rp$ag_p0d), ]
	crop_p <- perm_key$crop[match(rp$ag_p0d, perm_key$code)]
	dp <- data.frame(
		hhid = as.character(rp$case_id),
		field_id = rp$ag_p0b,
		season = NA_character_,
		crop = crop_p,
		variety = NA_character_,
		variety_type = NA_character_,
		yield_part = perm_key$yield_part[match(rp$ag_p0d, perm_key$code)],
		planting_date = NA_character_,
		harvest_month = rp$ag_p06c,
		plant_year = rp$ag_p06d,
		share = 1,
		prod_kg = to_kg(rp$ag_p09a, rp$ag_p09b),
		exp_kg = NA_real_,
		field_size = ifelse(!is.na(rp$ag_p01) & rp$ag_p01 == 1, plot_ha(NA, rp$ag_p02a, rp$ag_p02b), NA),
		stringsAsFactors = FALSE
	)
	# Other permanent crops keep the reported name when it is not in the code list.
	dp$crop[rp$ag_p0d == 18] <- tolower(trimws(rp$ag_p0d_os[rp$ag_p0d == 18]))
	dp$crop[dp$crop %in% c("peaches", "peach")] <- "peach"
	dp$crop[dp$crop %in% c("plums", "plum")] <- "plum"
	dp$crop[dp$crop %in% c("granadilla", "granadillas")] <- "sweet granadilla"
	dp$crop[dp$crop %in% c("poza", "mpoza")] <- "custard apple"
	dp$crop[dp$crop == "masawu"] <- "masau"
	dp$crop[dp$crop == "lemons"] <- "lemon"
	dp$crop[dp$crop == "pineapple"] <- "pineapple"
	dp$crop[dp$crop == "apple"] <- "apple"
	dp$crop[dp$crop == ""] <- NA

	dr <- merge(dg, dc, by = c("hhid", "field_id"), all.x = TRUE)
	dr <- merge(dr, dd, by = c("hhid", "field_id"), all.x = TRUE)
	# Dry-season plots first use the dimba roster, then the rainy roster for reused plot ids.
	dm <- merge(dm, dj, by = c("hhid", "field_id"), all.x = TRUE)
	miss_area <- is.na(dm$field_size)
	if (any(miss_area)) {
		add <- dc$field_size[match(paste(dm$hhid, dm$field_id), paste(dc$hhid, dc$field_id))]
		dm$field_size[miss_area] <- add[miss_area]
	}
	dm <- merge(dm, dk, by = c("hhid", "field_id"), all.x = TRUE)

	season_rows <- function(x) {
		x$crop_area <- x$field_size * x$share
		x$yield <- x$prod_kg / x$crop_area
		x$expected_yield <- x$exp_kg / x$crop_area
		x$fertilizer_amount <- x$fertilizer_amount_kg / x$field_size
		x$N_fertilizer <- x$N_kg / x$field_size
		x$P_fertilizer <- x$P_kg / x$field_size
		x$K_fertilizer <- x$K_kg / x$field_size
		x$S_fertilizer <- x$S_kg / x$field_size
		hy <- x$plant_year
		hy[!is.na(x$harvest_month) & !is.na(x$plant_year) & x$harvest_month < 1] <- NA
		# Harvest month before the planting month is taken as the following year.
		later <- !is.na(x$harvest_month) & !is.na(x$planting_date) & x$harvest_month < as.integer(substr(x$planting_date, 6, 7))
		hy[later] <- hy[later] + 1
		x$harvest_date <- ym(hy, x$harvest_month)
		x
	}
	dr <- season_rows(dr)
	dm <- season_rows(dm)
	dp$crop_area <- dp$field_size
	dp$yield <- dp$prod_kg / dp$crop_area
	dp$expected_yield <- NA_real_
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

	dr$plot_id <- dr$field_id
	dm$plot_id <- dm$field_id
	dp$plot_id <- dp$field_id
	d <- carobiner::bindr(dr, dm, dp)
	d[c("share", "prod_kg", "harvest_month", "plant_year", "fertilizer_amount_kg", "N_kg", "P_kg", "K_kg", "S_kg", "exp_kg", "field_id")] <- NULL

	# Companion crops on the same household plot and season.
	# Malawi crop names follow the reported species and use.
	# https://apps.worldagroforestry.org/treedb2/AFTPDFS/Uapaca_kirkiana.PDF
	# https://onlinelibrary.wiley.com/doi/10.1155/2023/2621434
	crop_alias <- c(masuku = "wild loquat", masau = "indian jujube", tanaposi = "rapeseed")
	alias <- match(d$crop, names(crop_alias))
	d$yield_part[d$crop %in% "tanaposi"] <- "leaves"
	d$crop[!is.na(alias)] <- unname(crop_alias[alias[!is.na(alias)]])
	# Crop names checked against regional references.
	# https://mafoods.luanar.ac.mw/files/Malawian%20Food%20Composition%20Table%202019.pdf
	# https://mafoods.luanar.ac.mw/files/Malawian%20Food%20Composition%20Table%202019.pdf (spelling variant of mabulosi)
	# https://www.newvision.co.ug/news/1457112/jambula-multipurpose-tree
	crop_translation <- c(
		"bwemba" = "tamarind",
		"jambula" = "java plum",
		"mablose" = "mulberry",
		"mapulesi" = "mulberry"
	)
	translated_crop <- match(d$crop, names(crop_translation))
	d$crop[!is.na(translated_crop)] <- unname(crop_translation[translated_crop[!is.na(translated_crop)]])
	d$intercrops <- NA_character_
	d$intercropped <- FALSE
	key <- paste(d$hhid, d$field_id, d$season)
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
	d$geo_from_source <- !is.na(d$longitude) & !is.na(d$latitude)
	d$geo_uncertainty <- ifelse(d$urban, 2000, 10000)
	d$urban <- NULL
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- NA
	season_id <- ifelse(is.na(d$season), "permanent", d$season)
	d$trial_id <- make.unique(paste(d$hhid, season_id, d$field_id, d$crop, sep = "_"))

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}
