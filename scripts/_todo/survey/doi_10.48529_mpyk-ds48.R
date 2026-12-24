# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# crop: custard apple, fertilizer tree, fuelwood tree, fodder tree, albizia lebeck, alcasia, alexia lameck, boaboa, calcius, cassius, celcius, chisale, gonafant, gradelizas, jakaranda, kachere tree, lokoti, magagadeya, magagadeya and mizimbe, magaladadeya, majambula, malliner, mandalena, manthunya, maples, mkhuthe, mkhuthe trees, mnyowe, molinga, mthopa, mtsanya, muimbi, naches, namphini, njaya, nsewa trees, ntawa, ntombozi, nyungu, peneza, rockot, thopethope, thopithopi, topitopi, topotopo, tsamba, unthopa
# yield_part: bolls
# fertilizer_type: chitowe (23:21:0+4S), D compound (grade not stated)
# irrigation_method: divert, hand pump, treadle pump, motor pump, gravity
# crop: wild loquat

## NEW VARIABLES
# none

carob_script <- function(path) {

"
Malawi - Fifth Integrated Household Survey 2019-2020

The Integrated Household Survey is one of the primary instruments implemented by the Government of Malawi through the National Statistical Office (NSO) roughly every 3-5 years to monitor and evaluate the changing conditions of Malawian households. The IHS data have, among other insights, provided benchmark poverty and vulnerability indicators to foster evidence-based policy formulation and monitor the progress of meeting the Millennium Development Goals (MDGs), the goals listed as part of the Malawi Growth and Development Strategy (MGDS) and now the Sustainable Development Goals (SDGs).
"

	issues <- "
	Other-specify and code 49 rows have no crop name in the public files.
	BEANS is mapped to common bean; the questionnaire does not name the species.
	D compound grade is not stated; its nutrients are left missing.
	Intercrop yield uses midpoints of plot-share classes.
	Shelled and unshelled harvests are mixed; yield is not adjusted.
	Local harvest units other than kg and bags with a stated kg weight are not converted.
	Very small GPS areas give extreme yields and fertilizer rates; kept as reported.
	Garden tenure code ag_b202 is not labelled in the public file.
"

	notes <- "
	Public coordinates are offset EA averages, up to 2 km urban and 10 km rural.
	Plot area uses GPS acres, otherwise the farmer estimate.
	Yield uses kg, 50 kg bags, 90 kg bags, and other bags with a stated kg weight.
	Chitowe uses grade 23:21:0+4S, with 21 treated as P2O5.
	Fertilizer kilograms use the enumerator totals for each application.
	City names are GADM adm2; other districts are GADM adm1.
	Nkhatabay is stored as Nkhata Bay; Zomba Non-City is stored as Zomba.
	NKHWANI is stored as pumpkin leaves.
	Bluegum spellings are stored as eucalyptus.
	Sungarcane is stored as sugarcane; tomato fruit is stored as tomato.
	Permanent other-specify answers don't know, local, and other specify are left without a crop.
	Permanent-crop yield needs a plantation area.
	Eight households have no public coordinates.
	MISSING: harvest moisture; other-crop names; garden tenure labels.
	NOT PROCESSED: local-unit harvests, seed, labour, sales, storage, coupons.
	NOT PROCESSED: livestock, fisheries, consumption, roster.
	NOT PROCESSED: organic-fertilizer amounts in local units.
	get_metadata returns HTML, not the abstract; the catalog abstract is copied above.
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
		treatment_vars = NA,
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "GPT-6 Luna",
		carob_date = "202?-??-??",
		carob_completion = 45,
		carob_effort = 0,
		data_citation = "National Statistical Office. Malawi - Fifth Integrated Household Survey 2019-2020. World Bank. https://doi.org/10.48529/mpyk-ds48"
	)

	fgeo <- ff[tolower(basename(ff)) == "householdgeovariables_ihs5.csv"]
	fhh <- ff[tolower(basename(ff)) == "hh_mod_a_filt.csv"]
	fc <- ff[tolower(basename(ff)) == "ag_mod_c.csv"]
	fd <- ff[tolower(basename(ff)) == "ag_mod_d.csv"]
	fg <- ff[tolower(basename(ff)) == "ag_mod_g.csv"]
	fj <- ff[tolower(basename(ff)) == "ag_mod_j.csv"]
	fk <- ff[tolower(basename(ff)) == "ag_mod_k.csv"]
	fm <- ff[tolower(basename(ff)) == "ag_mod_m.csv"]
	fp <- ff[tolower(basename(ff)) == "ag_mod_p.csv"]

	rgeo <- read.csv(fgeo, stringsAsFactors = FALSE)
	rhh <- read.csv(fhh, stringsAsFactors = FALSE)
	rc <- read.csv(fc, stringsAsFactors = FALSE)
	rd <- read.csv(fd, stringsAsFactors = FALSE)
	rg <- read.csv(fg, stringsAsFactors = FALSE)
	rj <- read.csv(fj, stringsAsFactors = FALSE)
	rk <- read.csv(fk, stringsAsFactors = FALSE)
	rm <- read.csv(fm, stringsAsFactors = FALSE)
	rp <- read.csv(fp, stringsAsFactors = FALSE)

	# Convert kg and bags whose kilogram weight is stated by the unit label or the specify text.
	to_kg <- function(qty, unit, other) {
		kg <- rep(NA_real_, length(qty))
		kg[!is.na(unit) & unit == "KILOGRAM"] <- qty[!is.na(unit) & unit == "KILOGRAM"]
		kg[!is.na(unit) & unit == "50 KG BAG"] <- qty[!is.na(unit) & unit == "50 KG BAG"] * 50
		kg[!is.na(unit) & unit == "90 KG BAG"] <- qty[!is.na(unit) & unit == "90 KG BAG"] * 90
		oth <- toupper(trimws(ifelse(is.na(other), "", other)))
		bag <- !is.na(unit) & grepl("OTHER", unit) & grepl("^[0-9]+ ?KG BAG$", oth)
		kg[bag] <- qty[bag] * as.numeric(sub(" ?KG BAG$", "", oth[bag]))
		kg
	}

	# GPS area is in acres. Farmer units are acre, hectare, and square metres.
	plot_ha <- function(gps_acre, farmer_area, farmer_unit) {
		ha <- gps_acre * 0.40468564224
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

	month_num <- c(JANUARY = 1, FEBRUARY = 2, MARCH = 3, APRIL = 4, MAY = 5, JUNE = 6, JULY = 7, AUGUST = 8, SEPTEMBER = 9, OCTOBER = 10, NOVEMBER = 11, DECEMBER = 12)
	ym <- function(year, month) {
		m <- unname(month_num[toupper(trimws(month))])
		ok <- !is.na(year) & !is.na(m) & year %in% 2014:2020
		out <- rep(NA_character_, length(year))
		out[ok] <- sprintf("%d-%02d", year[ok], m[ok])
		out
	}

	crop_from_label <- function(code) {
		x <- toupper(trimws(code))
		out <- rep(NA_character_, length(x))
		out[grepl("^MAIZE", x)] <- "maize"
		out[grepl("^TOBACCO", x)] <- "tobacco"
		out[grepl("^GROUNDNUT", x)] <- "groundnut"
		out[grepl("^RICE", x)] <- "rice"
		out[x == "GROUND BEAN(NZAMA)"] <- "bambara groundnut"
		out[x == "SWEET POTATO"] <- "sweetpotato"
		out[x == "IRISH [MALAWI] POTATO"] <- "potato"
		out[x == "WHEAT"] <- "wheat"
		out[grepl("FINGER MILLET", x)] <- "finger millet"
		out[x == "SORGHUM"] <- "sorghum"
		out[grepl("PEARL MILLET", x)] <- "pearl millet"
		out[x == "BEANS"] <- "common bean"
		out[x == "SOYABEAN"] <- "soybean"
		out[grepl("PIGEONPEA", x)] <- "pigeon pea"
		out[x == "COTTON"] <- "cotton"
		out[x == "SUNFLOWER"] <- "sunflower"
		out[x == "SUGAR CANE"] <- "sugarcane"
		out[x == "CABBAGE"] <- "cabbage"
		out[x == "TANAPOSI"] <- "tanaposi"
		out[x == "NKHWANI"] <- "pumpkin"
		out[x == "THERERE/OKRA"] <- "okra"
		out[x == "TOMATO"] <- "tomato"
		out[x == "ONION"] <- "onion"
		out[x == "PEA"] <- "pea"
		out[x == "PAPRIKA"] <- "bell pepper"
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
		f[!is.na(entire) & entire == "YES"] <- 1
		f[share == "Less than 1/4"] <- 0.125
		f[share == "1/4"] <- 0.25
		f[share == "1/2"] <- 0.5
		f[share == "3/4"] <- 0.75
		f[share == "More than 3/4"] <- 0.875
		f
	}

	fert_one <- function(type, kg, other) {
		n <- p <- k <- s <- rep(NA_real_, length(type))
		lab <- rep(NA_character_, length(type))
		i <- which(type == "23:21:0+4S/CHITOWE" & !is.na(kg))
		n[i] <- kg[i] * 0.23; p[i] <- kg[i] * 0.21 / 2.29; k[i] <- 0; s[i] <- kg[i] * 0.04
		lab[type == "23:21:0+4S/CHITOWE"] <- "chitowe"
		i <- which(type == "DAP" & !is.na(kg))
		n[i] <- kg[i] * 0.18; p[i] <- kg[i] * 0.201; k[i] <- 0; s[i] <- 0
		lab[type == "DAP"] <- "DAP"
		i <- which(type == "CAN" & !is.na(kg))
		n[i] <- kg[i] * 0.26; p[i] <- 0; k[i] <- 0; s[i] <- 0
		lab[type == "CAN"] <- "CAN"
		i <- which(type == "UREA" & !is.na(kg))
		n[i] <- kg[i] * 0.46; p[i] <- 0; k[i] <- 0; s[i] <- 0
		lab[type == "UREA"] <- "urea"
		lab[type == "D COMPOUND"] <- "D compound"
		oth <- toupper(trimws(ifelse(is.na(other), "", other)))
		i <- which(type == "OTHER FERTILIZER (SPECIFY)" & grepl("AMMONIUM SULPHATE|AMMONIUM SULFATE", oth) & !is.na(kg))
		n[i] <- kg[i] * 0.21; p[i] <- 0; k[i] <- 0; s[i] <- kg[i] * 0.24
		lab[type == "OTHER FERTILIZER (SPECIFY)" & grepl("AMMONIUM SULPHATE|AMMONIUM SULFATE", oth)] <- "DAS"
		i <- which(type == "OTHER FERTILIZER (SPECIFY)" & grepl("UREA", oth) & !grepl("AND", oth) & !is.na(kg))
		n[i] <- kg[i] * 0.46; p[i] <- 0; k[i] <- 0; s[i] <- 0
		lab[type == "OTHER FERTILIZER (SPECIFY)" & grepl("UREA", oth) & !grepl("AND", oth)] <- "urea"
		lab[type == "OTHER FERTILIZER (SPECIFY)" & oth == "NPK"] <- "NPK"
		lab[type == "OTHER FERTILIZER (SPECIFY)" & is.na(lab)] <- "unknown"
		lab[is.na(type) | type == ""] <- NA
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
		none <- !is.na(used) & used == "NO"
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
		x[x %in% c("", "N/A", "NONE", "NA", "Local", "Don't Know", "Other (Specify)")] <- NA
		x
	}

	irr_method <- function(x) {
		out <- rep(NA_character_, length(x))
		out[x == "Divert stream"] <- "divert"
		out[x == "Bucket"] <- "manual"
		out[x == "Hand pump"] <- "hand pump"
		out[x == "Treadle pump"] <- "treadle pump"
		out[x == "Motor pump"] <- "motor pump"
		out[x == "Gravity"] <- "gravity"
		out[x == "Rainfed/No irrigation"] <- "none"
		out[x == "Other (Specify)"] <- "unknown"
		out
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
		out[grepl("NAARTJE|TANGERINE", x)] <- "tangerine"
		out[grepl("PEACH", x)] <- "peach"
		out[grepl("PINEAPPLE|PINE APPLE", x)] <- "pineapple"
		out[grepl("MASUKU|MEXICAN APPLE", x)] <- "masuku"
		out[grepl("MASAU", x)] <- "masau"
		out[grepl("POZA|MPOZA|CUSTA", x)] <- "custard apple"
		out[grepl("COFFEE", x)] <- "coffee"
		out[x == "TEA" | grepl("TEA ", x)] <- "tea"
		out[grepl("MACADAMIA", x)] <- "macadamia nut"
		out[grepl("SUGAR ?CANE|SUNGARCANE", x)] <- "sugarcane"
		out[x == "TOMATO FRUIT"] <- "tomato"
		out[x %in% c("DON'T KNOW", "LOCAL", "OTHER SPECIFY")] <- NA
		out[grepl("PLUM", x)] <- "plum"
		out[grepl("APPLE", x) & is.na(out)] <- "apple"
		out[grepl("JACKFRUIT", x)] <- "jackfruit"
		out[grepl("TAMARIND", x)] <- "tamarind"
		out[grepl("MULBERR", x)] <- "mulberry"
		out[grepl("ACACIA|ALCACIA|ACECIA|ACCIA", x)] <- "acacia"
		out[grepl("BLUEGUM|BLUE GUM|BLUEGAM|BLUEGOM|BLUGUEM|BLUGUM|BRUEGAM|BRUGUM|EUCALYPTUS", x)] <- "eucalyptus"
		out[grepl("FERTILISER TREE|FERTILIZER TREE", x)] <- "fertilizer tree"
		out[grepl("FUEL WOOD|FUELWOOD", x)] <- "fuelwood tree"
		out[grepl("FODDER TREE", x)] <- "fodder tree"
		miss <- is.na(out) & x != "" & !(x %in% c("DON'T KNOW", "LOCAL", "OTHER SPECIFY"))
		out[miss] <- tolower(x[miss])
		out
	}

	dgeo <- data.frame(
		hhid = as.character(rgeo$case_id),
		longitude = rgeo$ea_lon_mod,
		latitude = rgeo$ea_lat_mod,
		elevation = rgeo$srtm_1k,
		stringsAsFactors = FALSE
	)
	dist_name <- rhh$district
	city <- dist_name %in% c("Lilongwe City", "Blantyre City", "Mzuzu City", "Zomba City")
	adm1 <- dist_name
	adm1[dist_name == "Nkhatabay"] <- "Nkhata Bay"
	adm1[dist_name == "Zomba Non-City"] <- "Zomba"
	adm1[dist_name == "Lilongwe City"] <- "Lilongwe"
	adm1[dist_name == "Blantyre City"] <- "Blantyre"
	adm1[dist_name == "Mzuzu City"] <- "Mzimba"
	adm1[dist_name == "Zomba City"] <- "Zomba"
	dhh <- data.frame(
		hhid = as.character(rhh$case_id),
		adm1 = adm1,
		adm2 = ifelse(city, dist_name, NA),
		urban = rhh$reside == "URBAN",
		stringsAsFactors = FALSE
	)

	rc <- rc[!is.na(rc$plotid) & rc$plotid != "", ]
	dc <- data.frame(
		hhid = as.character(rc$case_id),
		gardenid = rc$gardenid,
		plotid = rc$plotid,
		field_size = plot_ha(rc$ag_c04c, rc$ag_c04a, rc$ag_c04b),
		stringsAsFactors = FALSE
	)
	fert_r <- fert_plot(rd$ag_d38, rd$ag_d39a, rd$ag_d39d, rd$ag_d39a_oth, rd$ag_d39g, rd$ag_d39j, rd$ag_d39g_oth)
	dd <- data.frame(
		hhid = as.character(rd$case_id),
		gardenid = rd$gardenid,
		plotid = rd$plotid,
		OM_used = ifelse(rd$ag_d36 == "YES", TRUE, ifelse(rd$ag_d36 == "NO", FALSE, NA)),
		biocide_used = ifelse(rd$ag_d40 == "YES", TRUE, ifelse(rd$ag_d40 == "NO", FALSE, NA)),
		irrigated = ifelse(is.na(rd$ag_d28a) | rd$ag_d28a == "", NA, rd$ag_d28a != "Rainfed/No irrigation"),
		irrigation_method = irr_method(rd$ag_d28a),
		fert_r,
		stringsAsFactors = FALSE
	)

	rg <- rg[!is.na(rg$crop_code) & rg$crop_code != "", ]
	var_g <- clean_variety(rg$ag_g0e_1)
	oth_g <- !is.na(rg$ag_g0e_1_oth) & trimws(rg$ag_g0e_1_oth) != ""
	var_g[oth_g] <- clean_variety(rg$ag_g0e_1_oth[oth_g])
	dg <- data.frame(
		hhid = as.character(rg$case_id),
		gardenid = rg$gardenid,
		plotid = rg$plotid,
		season = "wet",
		crop = crop_from_label(rg$crop_code),
		variety = var_g,
		variety_type = NA_character_,
		planting_date = ym(rg$ag_g05b, rg$ag_g05a),
		harvest_month = unname(month_num[toupper(trimws(rg$ag_g12a))]),
		plant_year = rg$ag_g05b,
		share = share_mid(rg$ag_g02, rg$ag_g03),
		prod_kg = to_kg(rg$ag_g13a, rg$ag_g13b, rg$ag_g13b_oth),
		stringsAsFactors = FALSE
	)
	lab <- toupper(trimws(rg$crop_code))
	dg$variety_type[lab == "MAIZE LOCAL"] <- "local"
	dg$variety_type[lab == "MAIZE COMPOSITE/OPV"] <- "composite/OPV"
	dg$variety_type[lab == "MAIZE HYBRID"] <- "hybrid"
	dg$variety_type[lab == "MAIZE HYBRID RECYCLED"] <- "hybrid recycled"
	dg$variety_type[lab == "TOBACCO BURLEY"] <- "burley"
	dg$variety_type[lab == "TOBACCO FLUE CURED"] <- "flue cured"
	dg$variety_type[lab == "TOBACCO NNDF"] <- "NDDF"
	dg$variety_type[lab == "TOBACCO SDF"] <- "SDF"
	dg$variety_type[lab == "TOBACCO ORIENTAL"] <- "oriental"
	dg$yield_part <- yield_part_from_crop(dg$crop)

	rj <- rj[!is.na(rj$plotid) & rj$plotid != "", ]
	dj <- data.frame(
		hhid = as.character(rj$case_id),
		gardenid = rj$gardenid,
		plotid = rj$plotid,
		field_size = plot_ha(rj$ag_j05c, rj$ag_j05a, rj$ag_j05b),
		stringsAsFactors = FALSE
	)
	rk <- rk[!is.na(rk$plotid) & rk$plotid != "", ]
	fert_d <- fert_plot(rk$ag_k39, rk$ag_k40a, rk$ag_k40d, rk$ag_k40a_oth, rk$ag_k40f, rk$ag_k40i, rk$ag_k40f_oth)
	dk <- data.frame(
		hhid = as.character(rk$case_id),
		gardenid = rk$gardenid,
		plotid = rk$plotid,
		OM_used = ifelse(rk$ag_k37 == "YES", TRUE, ifelse(rk$ag_k37 == "NO", FALSE, NA)),
		biocide_used = ifelse(rk$ag_k41 == "YES", TRUE, ifelse(rk$ag_k41 == "NO", FALSE, NA)),
		irrigated = ifelse(is.na(rk$ag_k29a) | rk$ag_k29a == "", NA, rk$ag_k29a != "Rainfed/No irrigation"),
		irrigation_method = irr_method(rk$ag_k29a),
		fert_d,
		stringsAsFactors = FALSE
	)
	rm <- rm[!is.na(rm$crop_code) & rm$crop_code != "", ]
	var_m <- clean_variety(rm$ag_m0e)
	oth_m <- !is.na(rm$ag_m0e_oth) & trimws(rm$ag_m0e_oth) != ""
	var_m[oth_m] <- clean_variety(rm$ag_m0e_oth[oth_m])
	dm <- data.frame(
		hhid = as.character(rm$case_id),
		gardenid = rm$gardenid,
		plotid = rm$plotid,
		season = "dry",
		crop = crop_from_label(rm$crop_code),
		variety = var_m,
		variety_type = NA_character_,
		planting_date = ym(rm$ag_m05b, rm$ag_m05a),
		harvest_month = unname(month_num[toupper(trimws(rm$ag_m12a))]),
		plant_year = rm$ag_m05b,
		share = share_mid(rm$ag_m02, rm$ag_m03),
		prod_kg = to_kg(rm$ag_m11a, rm$ag_m11b, rm$ag_m11b_oth),
		stringsAsFactors = FALSE
	)
	labm <- toupper(trimws(rm$crop_code))
	dm$variety_type[labm == "MAIZE LOCAL"] <- "local"
	dm$variety_type[labm == "MAIZE COMPOSITE/OPV"] <- "composite/OPV"
	dm$variety_type[labm == "MAIZE HYBRID"] <- "hybrid"
	dm$variety_type[labm == "MAIZE HYBRID RECYCLED"] <- "hybrid recycled"
	dm$yield_part <- yield_part_from_crop(dm$crop)

	rp <- rp[!is.na(rp$plotid) & rp$plotid != "", ]
	crop_p <- perm_from_text(rp$ag_p0c)
	need_text <- is.na(crop_p) | grepl("OTHER", toupper(rp$ag_p0c))
	crop_p[need_text] <- perm_from_text(ifelse(!is.na(rp$ag_p0c_oth) & rp$ag_p0c_oth != "", rp$ag_p0c_oth, rp$ag_p0_crops)[need_text])
	yp <- rep("fruit", length(crop_p))
	yp[crop_p == "cassava"] <- "roots"
	yp[crop_p == "tea"] <- "leaves"
	yp[crop_p %in% c("coffee", "macadamia nut")] <- "seed"
	yp[crop_p == "sugarcane"] <- "stems"
	yp[crop_p %in% c("fertilizer tree", "fuelwood tree", "fodder tree")] <- NA
	dp <- data.frame(
		hhid = as.character(rp$case_id),
		gardenid = rp$gardenid,
		plotid = rp$plotid,
		season = NA_character_,
		crop = crop_p,
		variety = NA_character_,
		variety_type = NA_character_,
		yield_part = yp,
		planting_date = NA_character_,
		harvest_month = unname(month_num[toupper(trimws(rp$ag_p06c))]),
		plant_year = rp$ag_p06d,
		share = 1,
		prod_kg = to_kg(rp$ag_p09a, rp$ag_p09b, rp$ag_p09b_oth),
		field_size = ifelse(!is.na(rp$ag_p01) & rp$ag_p01 == "PLANTATION", plot_ha(NA, rp$ag_p02a, rp$ag_p02b), NA),
		stringsAsFactors = FALSE
	)

	dr <- merge(dg, dc, by = c("hhid", "gardenid", "plotid"), all.x = TRUE)
	dr <- merge(dr, dd, by = c("hhid", "gardenid", "plotid"), all.x = TRUE)
	dm <- merge(dm, dj, by = c("hhid", "gardenid", "plotid"), all.x = TRUE)
	miss_area <- is.na(dm$field_size)
	add <- dc$field_size[match(paste(dm$hhid, dm$gardenid, dm$plotid), paste(dc$hhid, dc$gardenid, dc$plotid))]
	dm$field_size[miss_area] <- add[miss_area]
	dm <- merge(dm, dk, by = c("hhid", "gardenid", "plotid"), all.x = TRUE)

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
		x$harvest_date <- ym(hy, names(month_num)[x$harvest_month])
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
	dp$harvest_date <- ym(dp$plant_year, names(month_num)[dp$harvest_month])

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
		"accacia" = "acacia"
	)
	alias <- match(d$crop, names(crop_alias))
	d$yield_part[d$crop %in% "tanaposi"] <- "leaves"
	d$crop[!is.na(alias)] <- unname(crop_alias[alias[!is.na(alias)]])
	# Crop names checked against regional references.
	# https://cales.arizona.edu/OALS/malawi/PLUS/appe.pdf
	# https://mafoods.luanar.ac.mw/files/Malawian%20Food%20Composition%20Table%202019.pdf
	# https://onlinelibrary.wiley.com/doi/10.1155/2023/2621434
	# https://research.unima.ac.mw/research-theses/theses/Munthali%20J.Y.%202020.pdf
	# https://wellsforzoe.org/portfolio/piliostigma-thonningii-msekese/
	# https://www.frim.org.mw/wp-content/uploads/2023/09/FRIM-Newsletter-Issue103-September-2022.pdf
	# https://www.frim.org.mw/wp-content/uploads/2023/09/Wood-Crop-Combination-Draft-Report-Copy.pdf
	# https://www.newvision.co.ug/news/1457112/jambula-multipurpose-tree
	# https://cales.arizona.edu/OALS/malawi/PLUS/appe.pdf
	# https://mafoods.luanar.ac.mw/files/Malawian%20Food%20Composition%20Table%202019.pdf (spelling variant of bwemba)
	# https://mafoods.luanar.ac.mw/files/Malawian%20Food%20Composition%20Table%202019.pdf (mabulosi as specified in the label)
	# https://scholar.ufs.ac.za/server/api/core/bitstreams/3bc684d9-d9ae-4737-ab9a-e0db810b087b/content
	crop_translation <- c(
		"malben (mabulosi)" = "mulberry",
		"masimbi" = "taro",
		"mbwemba" = "tamarind",
		"mwimbi" = "quinine",
		"bwemba" = "tamarind",
		"chammwamba" = "moringa",
		"chitimbe" = "camel's foot tree",
		"dates" = "date",
		"granadillas" = "sweet granadilla",
		"jambula" = "java plum",
		"kadale trees" = "velvet bush willow",
		"kalama trees" = "velvet bush willow",
		"mabulosi" = "mulberry",
		"malaina" = "gmelina",
		"malambe" = "baobab",
		"matowo" = "african chewing gum",
		"maula" = "mobola plum",
		"mauringa (chammwamba)" = "moringa",
		"mauringa tree (chammwamba)" = "moringa",
		"mphakasa" = "apple-leaf",
		"msewa" = "golden bean tree",
		"mthethe" = "whitethorn acacia",
		"mulambe" = "baobab",
		"nsungwi" = "bamboo",
		"ntonongoli" = "chocolate berry",
		"pichesi" = "peach"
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
