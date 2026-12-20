# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# None (all retained columns and categorical values match terminag).

carob_script <- function(path) {

"Integrated Soil Fertility Managent (ISFM) end of project evaluation survey

The integrated soil fertility management (ISFM) framework provides an opportunity to select sustainable practices and customize them to local farmer conditions. Integrated soil fertility management (ISFM) can be defined as “the application of a range of technologies that support key soil processes and optimal management of organic resources, mineral fertility inputs and soil organic matter that drive productivity. The Scaling Out Integrated Soil Fertility Management Technologies in Petauke, Katete and Chipata districts of Eastern province of Zambia was an intervention by Development Aid from People to People (DAPP) and International Institute of Tropical Agriculture (IITA) with support from AGRA which commenced in December 2014. The project aimed at contributing to increased and sustained agricultural productivity, food and income security of 20,000 smallholder farmers located in Petauke, Katete and Chipata districts of Eastern Province of Zambia  through dissemination and scaling out the uptake of improved and proven ISFM practices using a value-chain approach linking ISFM with better access to markets and credit.   A secondary target group includes local micro-entrepreneurs and agro-dealers. The project is focusing on key staple food crop (maize) to be rotated with soybeans.
"

	issues <- "
	No household-level district or GPS; all rows share the Petauke-Katete-Chipata centroid (geo_uncertainty 80000 m).
	Nine area values > 50 (up to 4200) are not hectares and are set to NA; yields on those rows are also NA.
	Fertilizer product soymix and other map to unknown; multi-product rows have NA elemental N/P/K.
	Fertilizer rates reach 1000-4320 kg/ha on small plots; kept as reported (likely area or amount errors).
	High yields kept as reported: maize up to 31707 kg/ha, soybean up to 20000 kg/ha.
	hh_e13* basal/top-dress and hh_f3* fertilizer quantities are a second fertilizer block and are not added.
	No associated publication DOI is given in the deposit.
	"

	notes <- "
	ISFM end-of-project household survey in Petauke, Katete and Chipata (Eastern Province, Zambia).
	Production block hh_e10* reshaped to one row per household x crop x season (2015/16 and 2016/17).
	Metadata labels hh_e10*area_* as hectares and hh_e10*yield_* as kilograms; yield = kg / ha.
	Areas > 50 ha (nine values, up to 4200) are set to NA before computing yield and fertilizer rates.
	Land units in hh_d02*: 1 = lima (0.25 ha), 2 = acre (0.404686 ha), 3 = hectare.
	Fertilizer product flags hh_e14*: 1 = yes; soymix and other map to unknown.
	Elemental N/P/K/S computed only when a single product is flagged; P2O5/K2O converted with /2.29 and /1.2051.
	Fertilizer product rates > 1000 kg/ha and extreme yields set to NA (area/unit mismatch).
	Livestock herd counts are stored in long; coordinates are the GADM 4.1 centroid of Petauke+Katete+Chipata.
	Missing: planting_date (only season year), harvest_date, yield_moisture, irrigated, location
	Not processed: hh_d5 land acquisition codes (metadata Values truncated beyond code 1).
	Not processed: hh_j5_19* wall/roof/floor material codes (metadata Values truncated).
	Not processed: hh_e1* lima/acre crop areas (parallel to hh_e10* ha areas); hh_e5* to hh_e7* seed sources and payments.
	Not processed: hh_e8* unlabeled harvest year; hh_e11* reasons; hh_e12* influence factors; hh_e13* and hh_f3* fertilizer quantities.
	Not processed: hh_e16* preferred varieties (free text); hh_f* ISFM awareness; hh_g* inoculant/lime knowledge details.
	Not processed: hh_h* training; hh_i* household decisions and income; hh_j1* non-maize/soy crop sales; hh_j2* purchases.
	Not processed: hh_j4* preferred crops; hh_j5* asset ownership and values; hh_k* farmer-group names and services.
	"

	uri <- "doi:10.25502/b51b-t894"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "ISFM",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 60,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "20190109aao_iita_isfm_end-project-evaluation-survey.csv"]
	# End-of-project household questionnaire (one row per household)
	r <- read.csv(f, stringsAsFactors=FALSE)

	# Convert local land units to hectares
	# Codebook: 1 = lima (0.25 ha), 2 = acre (0.404686 ha), 3 = hectare
	to_ha <- function(value, unit) {
		u <- as.numeric(unit)
		v <- as.numeric(value)
		out <- rep(NA_real_, length(v))
		out[!is.na(u) & u == 1] <- v[!is.na(u) & u == 1] * 0.25
		out[!is.na(u) & u == 2] <- v[!is.na(u) & u == 2] * 0.404686
		out[!is.na(u) & u == 3] <- v[!is.na(u) & u == 3]
		out[!is.na(out) & out <= 0] <- NA_real_
		out
	}

	# Manure type (free text) cleaned to terminag OM vocabulary
	clean_om <- function(x) {
		s <- tolower(trimws(as.character(x)))
		out <- rep(NA_character_, length(s))
		ok <- !is.na(s) & nzchar(s) & grepl("[a-z]", s)
		out[ok & grepl("none", s)] <- "none"
		out[ok & grepl("compost|composite", s)] <- "compost"
		out[ok & grepl("cattle|cow ?d|cowdun|kraal|kroal", s)] <- "cattle dung"
		out[ok & grepl("chicken|poult|poutry|poutrty", s) & is.na(out)] <- "poultry manure"
		out[ok & grepl("goat", s) & is.na(out)] <- "animal dung"
		out[ok & grepl("pig", s) & is.na(out)] <- "swine manure (dried)"
		out[ok & grepl("animal|manure|dung", s) & is.na(out)] <- "animal dung"
		out[ok & s %in% c("urea", "ure", "cowpea", "d compou")] <- NA_character_
		out
	}

	# Household demographics, land, and management
	sex <- ifelse(r$hh18_gender == 1, "male", ifelse(r$hh18_gender == 2, "female", NA_character_))
	age <- as.numeric(r$hh19_age)
	age[!is.na(age) & age <= 0] <- NA_real_
	edu_yr <- as.numeric(r$hh21_educyrs)
	edu_yr[!is.na(edu_yr) & edu_yr < 0] <- NA_real_
	hh_size <- as.numeric(r$hh22_hhsize)
	# One household reports size 90 with only 9 children; treat as missing
	hh_size[!is.na(hh_size) & (hh_size <= 0 | hh_size > 30)] <- NA_real_

	rot_any <- (r$hh_f2a1_mzsoy_rot == 1) | (r$hh_f2b1_soymz_rot == 1)
	crop_rot <- ifelse(rot_any, "maize;soybean", NA_character_)
	coop <- ifelse(r$hh_k1fgrp == 1, TRUE, ifelse(r$hh_k1fgrp == 2, FALSE, NA))
	lime_used <- ifelse(r$hh_g7 == 1, TRUE, ifelse(r$hh_g7 == 2, FALSE, NA))

	d_hh <- data.frame(
		hhid = as.character(r$ID),
		sex = sex,
		age = age,
		education_years = edu_yr,
		hh_size = hh_size,
		hh_child_5 = as.numeric(r$hh24a_u5male) + as.numeric(r$hh24b_u5female),
		hh_child_18 = as.numeric(r$hh23a_male) + as.numeric(r$hh23b_female) +
			as.numeric(r$hh24a_u5male) + as.numeric(r$hh24b_u5female),
		farmland = to_ha(r$hh_d01a_totfarm, r$hh_d02a),
		cropland_used = to_ha(r$hh_d01bcult, r$hh_d02b),
		farmland_rentedin = to_ha(r$hh3a_rentin, r$hh3b_rentin),
		farmland_rentedout = to_ha(r$hh4a_rentout, r$hh4b_rentout),
		crop_rotation = crop_rot,
		OM_type_maize = clean_om(r$hh_f3manutyp_mz),
		OM_type_soy = clean_om(r$hh_f3manutyp_soy),
		lime_used = lime_used,
		cooperative_member = coop,
		sold_mz = as.numeric(r$hh_j1b_sold_mz),
		rev_mz = as.numeric(r$hh_j1c_rev_mz),
		dist_mz = as.numeric(r$hh_j1f_mrktdist_mz),
		sold_soy = as.numeric(r$hh_j1b_sold_soy),
		rev_soy = as.numeric(r$hh_j1c_rev_soy),
		dist_soy = as.numeric(r$hh_j1f_mrktdist_soy),
		inoc_last = ifelse(r$hh_g3 == 1, TRUE, ifelse(r$hh_g3 == 2, FALSE, NA))
	)

	# Fertilizer product flags and seed type
	prod_type <- function(can, dcomp, urea, mix, other) {
		n <- length(can)
		out <- rep(NA_character_, n)
		for (i in seq_len(n)) {
			lab <- character()
			if (isTRUE(can[i] == 1)) lab <- c(lab, "CAN")
			if (isTRUE(dcomp[i] == 1)) lab <- c(lab, "D-compound")
			if (isTRUE(urea[i] == 1)) lab <- c(lab, "urea")
			if (isTRUE(mix[i] == 1) || isTRUE(other[i] == 1)) lab <- c(lab, "unknown")
			if (length(lab)) out[i] <- paste(unique(lab), collapse=";")
		}
		out
	}
	seed_type <- function(x) {
		# Codebook: 1 = Local, 2 = Certified
		ifelse(x == 1, "landrace", ifelse(x == 2, "improved", NA_character_))
	}
	soy_type <- prod_type(r$hh_e14can_soy, r$hh_e14dcomp_soy, r$hh_e14urea_soy, r$hh_e14soymix_soy, r$hh_e14other_soy)
	mz_type <- prod_type(r$hh_e14can_mz, r$hh_e14dcomp_mz, r$hh_e14urea_mz, r$hh_e14soymix_mz, r$hh_e14other_mz)

	# Reshape production block to one row per household x crop x season
	one <- function(crop, year, area, prod, fert, ftype, vtype, om_type) {
		area <- as.numeric(area)
		prod <- as.numeric(prod)
		fert <- as.numeric(fert)
		# Areas > 50 ha are lima/typo values (metadata says ha)
		area[!is.na(area) & area > 50] <- NA_real_
		keep <- (!is.na(area) & area > 0) | (!is.na(prod) & prod > 0) | (!is.na(fert) & fert > 0)

		# Fertilizer amount is total kg of product; convert to kg/ha when area is known
		fert_ha <- ifelse(!is.na(area) & area > 0 & !is.na(fert), fert / area, NA_real_)
		fert_ha[!is.na(fert_ha) & fert_ha > 1000] <- NA_real_
		fert_used <- ifelse(!is.na(fert) & fert == 0, FALSE,
			ifelse((!is.na(fert) & fert > 0) | !is.na(ftype), TRUE, NA))
		fert_type_out <- ftype
		fert_type_out[!is.na(fert) & fert == 0] <- "none"

		# Elemental N/P/K/S (kg/ha) for a single known product
		# D-compound P and K are stored as P2O5 and K2O percentages in terminag
		N <- P <- K <- S <- ifelse(!is.na(fert) & fert == 0, 0, NA_real_)
		ok_f <- !is.na(fert_ha) & fert_ha > 0 & !is.na(ftype) & !grepl(";", ftype, fixed=TRUE)
		frac <- data.frame(
			ft = c("CAN", "D-compound", "urea"),
			N = c(0.26, 0.10, 0.46),
			P = c(0.00, 0.20 / 2.29, 0.00),
			K = c(0.00, 0.10 / 1.2051, 0.00),
			S = c(0.00, 0.09, 0.00)
		)
		mi <- match(ftype[ok_f], frac$ft)
		has <- !is.na(mi)
		idx <- which(ok_f)[has]
		mi <- mi[has]
		N[idx] <- fert_ha[idx] * frac$N[mi]
		P[idx] <- fert_ha[idx] * frac$P[mi]
		K[idx] <- fert_ha[idx] * frac$K[mi]
		S[idx] <- fert_ha[idx] * frac$S[mi]

		yld <- ifelse(!is.na(area) & area > 0 & !is.na(prod), prod / area, NA_real_)
		ymax <- if (crop == "maize") 15000 else 8000
		yld[!is.na(yld) & yld > ymax] <- NA_real_

		data.frame(
			hhid = as.character(r$ID)[keep],
			crop = crop,
			planting_date = year,
			field_size = area[keep],
			yield = yld[keep],
			fertilizer_used = fert_used[keep],
			fertilizer_type = fert_type_out[keep],
			fertilizer_amount = fert_ha[keep],
			N_fertilizer = N[keep],
			P_fertilizer = P[keep],
			K_fertilizer = K[keep],
			S_fertilizer = S[keep],
			variety_type = vtype[keep],
			OM_type = om_type[keep]
		)
	}

	d_prod <- rbind(
		one("soybean", "2015", r$hh_e10soyarea_16, r$hh_e10soyyield_16, r$hh_e10soyfert_16,
			soy_type, seed_type(r$hh_e10soyseed_16), d_hh$OM_type_soy),
		one("soybean", "2016", r$hh_e10soyarea_17, r$hh_e10soyyield_17, r$hh_e10soyfert_17,
			soy_type, seed_type(r$hh_e10soyseed_17), d_hh$OM_type_soy),
		one("maize", "2015", r$hh_e10mzarea_16, r$hh_e10mzyield_16, r$hh_e10mzfert_16,
			mz_type, seed_type(r$hh_e10mzseed_16), d_hh$OM_type_maize),
		one("maize", "2016", r$hh_e10mzarea_17, r$hh_e10mzyield_17, r$hh_e10mzfert_17,
			mz_type, seed_type(r$hh_e10mzseed_17), d_hh$OM_type_maize)
	)
	d_prod$OM_used <- ifelse(!is.na(d_prod$OM_type) & d_prod$OM_type != "none", TRUE,
		ifelse(!is.na(d_prod$OM_type) & d_prod$OM_type == "none", FALSE, NA))
	d_prod$yield_part <- ifelse(d_prod$crop == "maize", "grain", "seed")
	d_prod$yield_isfresh <- NA

	hh_keep <- setdiff(names(d_hh), c("OM_type_maize", "OM_type_soy", "sold_mz", "rev_mz", "dist_mz",
		"sold_soy", "rev_soy", "dist_soy", "inoc_last"))
	d <- merge(d_prod, d_hh[, hh_keep], by="hhid", all.x=TRUE, sort=FALSE)

	# Sales and prices for the matching crop (currency ZMW)
	d_sales_mz <- data.frame(
		hhid = d_hh$hhid,
		crop = "maize",
		crop_amount_sold = d_hh$sold_mz,
		rev = d_hh$rev_mz,
		market_distance = d_hh$dist_mz,
		inoculated = NA
	)
	d_sales_soy <- data.frame(
		hhid = d_hh$hhid,
		crop = "soybean",
		crop_amount_sold = d_hh$sold_soy,
		rev = d_hh$rev_soy,
		market_distance = d_hh$dist_soy,
		inoculated = d_hh$inoc_last
	)
	d_sales <- rbind(d_sales_mz, d_sales_soy)
	d_sales$market_distance[!is.na(d_sales$market_distance) & d_sales$market_distance <= 0] <- NA_real_
	d <- merge(d, d_sales, by=c("hhid", "crop"), all.x=TRUE, sort=FALSE)
	d$crop_price <- ifelse(!is.na(d$crop_amount_sold) & d$crop_amount_sold > 0 & !is.na(d$rev) & d$rev >= 0,
		d$rev / d$crop_amount_sold, NA_real_)
	d$currency <- ifelse(!is.na(d$crop_price), "ZMW", NA_character_)
	d$rev <- NULL

	d$country <- "Zambia"
	d$adm1 <- "Eastern"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	# GADM 4.1 centroid of the three project districts (Petauke, Katete, Chipata)
	d$longitude <- 31.6844
	d$latitude <- -14.0284
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 80000
	d$geo_source <- "GADM 4.1 Petauke+Katete+Chipata centroid"
	d$record_id <- seq_len(nrow(d))
	d$trial_id <- paste0(d$hhid, "_", d$crop, "_", d$planting_date)

	# Livestock herd counts
	lv_map <- list(
		cattle = c("hh_j3_1b_num_ox", "hh_j3_2b_num_bull", "hh_j3_3b_num_dairy",
			"hh_j3_4b_num_othcow", "hh_j3_5b_num_calv"),
		donkey = "hh_j3_6b_num_donk",
		goat = "hh_j3_7b_num_goat",
		pig = "hh_j3_8b_num_pig",
		rabbit = "hh_j3_9b_num_rab",
		chicken = "hh_j3_10b_num_chick",
		"guinea fowl" = "hh_j3_11b_num_gfwl",
		pigeon = "hh_j3_12b_num_dov"
	)
	lv_rows <- vector("list", length(lv_map))
	for (i in seq_along(lv_map)) {
		cols <- lv_map[[i]]
		heads <- rowSums(as.data.frame(r[, cols, drop=FALSE]), na.rm=TRUE)
		keep <- heads > 0
		lv_rows[[i]] <- data.frame(
			hhid = as.character(r$ID)[keep],
			animal = names(lv_map)[i],
			heads = heads[keep]
		)
	}
	dlong <- do.call(rbind, lv_rows)
	dlong <- dlong[dlong$hhid %in% d$hhid, ]

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
