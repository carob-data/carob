# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# field_share_code_: ODK fieldshare class (1=all, 2=3/4, 3=1/2, 4=1/4, 5=<1/4), class code (checked field_size, plot_area)
# is_focal_plot_: whether the plot is the household focal plot with detailed agronomic module, logical (checked plot_id)
# fertilizer_type value "Minjingu Mazao": Tanzanian phosphate-blend fertilizer product not yet in values_fertilizer_type.csv

carob_script <- function(path) {

"
TAMASA Tanzania.  Agronomy Panel Survey (APS) 2017. Household data

The 2017 Agronomy Panel Survey (APS) for Tanzania is the second wave of a yearly farm household panel dataset collected under the BMGF-funded project Taking Maize Agronomy to Scale in Africa (TAMASA), in collaboration with the Sustainable Intensification Innovation Lab (SIIL). The APS is a detailed farm household survey with agronomic, yield and soils components for a focal field. This is a yearly panel survey, i.e. data are collected on the same households and fields every year for the duration of the project.
The purpose of the data collection is severalfold:
1. To better document spatio-temporal variability in agronomic management and yield outcomes
2. To facilitate research on
a. drivers of yield outcomes (i.e. role of alternative agronomic practices), and
b. the determinants of farmer decision-making (i.e. in adopting particular agronomic practices) that contribute to observed yield outcomes
3. To test the hypothesis that farm-level socioeconomic data adds value to our understanding of yield outcomes (and, thus, our ability to predict such outcomes in the future, using geospatially explicit approaches)
4. To serve as a baseline for the evaluation of site-specific nutrient management tools, using randomized control experimental approaches, combined with econometric analysis of panel survey data
"

	issues <- "
	All GPS coordinates and GPS plot areas are masked as 999 in the public data; GADM v4.1 district centroids used instead.
	Non-mass harvest units (debe, buckets, crates, bunches, pieces) and fieldshare code 5 (< 1/4) cannot be converted to kg/ha; yield/expected_yield left NA.
	Four focal plots have N_fertilizer > 2800 kg/ha (likely kg entered as 50 kg bags); kept as reported.
	Three focal-plot inputs (Minjingu Mazao, foliar feeds, manure carts/pickups) lack exact nutrient fractions or kg weights; elemental rates left NA where affected.
	Some main-season plots in plotmc (24 of 2142) lack a matching plot record; 3 orphan hh_index values (6, 91, 528; 12 rows) lack a TZAPS17_hh record and have NA geography.
	"

	notes <- "
	TAMASA Tanzania Agronomy Panel Survey (APS) 2017 (second wave): 580 households, 2118 plots, 2999 plot x season x crop records across 9 regions and 25 districts.
	Merges household (TZAPS17_hh), roster (TZAPS17_hh_mroster), plot (TZAPS17_hh_plot), main/short season plot-crop (plotmc/plotmcc, plotsc/plotscc), and 578 focal-plot management tables (fp, fp_othinp, fp_weed).
	Region (rcode) and district (dcode) codes decoded from TZAPS17_ODK_fp.xlsx; all raw GPS fields are masked as 999, so GADM v4.1 district centroids are used (geo_from_source = FALSE).
	Harvest quantities where harvesting was completed (mc10/sc10 == 1) map to yield; uncompleted estimates (mc10/sc10 == 0) map to expected_yield; -99 sentinel recoded to NA.
	Crop areas equal plot area (acres x 0.4046863 or m2 / 10000) multiplied by fieldshare fraction (1, 0.75, 0.5, 0.25); code 5 (\"< 1/4\") left NA.
	Focal-plot fertilizer rates (N, P, K, S in kg/ha) sum primary (fp) and additional (fp_othinp) applications divided by focal-plot area (ha).
	Missing: Field coordinates (anonymized to 999), yield_moisture, exact planting/harvest day, and non-focal-plot fertilizer/weeding inputs are unavailable.
	Not processed: TZAPS17_cmty.dta (community-level survey), TZAPS17_hh_cropsales.dta, TZAPS17_hh_fertavail.dta, TZAPS17_hh_groupmemb.dta, TZAPS17_hh_plotml.dta, TZAPS17_hh_plotsl.dta (labour/sales/group modules).
	Not processed: TZAPS17_fp_seed.dta (focal-plot seed types/quantities in mixed packet/debe units) and multi-year recall crop-history flags in TZAPS17_fp.dta.
	Not processed: TZAPS17_metadata.xlsx, TZAPS17_ODK_*.xls*, TZAPS17_questionnaires.pdf, TZAPS_description_and_SOPs.pdf: codebooks and questionnaires.
	"

	uri <- "hdl:11529/10548038"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=5,
		data_organization = "CIMMYT; MSU; WUR; TARI",
		publication = NA,
		project = "TAMASA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield;expected_yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 60,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "TZAPS17_hh.dta"]
	f2 <- ff[basename(ff) == "TZAPS17_hh_mroster.dta"]
	f3 <- ff[basename(ff) == "TZAPS17_hh_plot.dta"]
	f4 <- ff[basename(ff) == "TZAPS17_hh_plotmc.dta"]
	f5 <- ff[basename(ff) == "TZAPS17_hh_plotmcc.dta"]
	f6 <- ff[basename(ff) == "TZAPS17_hh_plotsc.dta"]
	f7 <- ff[basename(ff) == "TZAPS17_hh_plotscc.dta"]
	f8 <- ff[basename(ff) == "TZAPS17_fp.dta"]
	f9 <- ff[basename(ff) == "TZAPS17_fp_othinp.dta"]
	f10 <- ff[basename(ff) == "TZAPS17_fp_weed.dta"]

	# Household, roster, plot, main/short season crop, and focal-plot tables
	r1 <- carobiner::read.dta(f1)
	r2 <- carobiner::read.dta(f2)
	r3 <- carobiner::read.dta(f3)
	r4 <- carobiner::read.dta(f4)
	r5 <- carobiner::read.dta(f5)
	r6 <- carobiner::read.dta(f6)
	r7 <- carobiner::read.dta(f7)
	r8 <- carobiner::read.dta(f8)
	r9 <- carobiner::read.dta(f9)
	r10 <- carobiner::read.dta(f10)

	# ODK choice mappings (from TZAPS17_ODK_hh.xls and TZAPS17_ODK_fp.xlsx)
	crop_map <- c(
		maize = "maize", paddy = "rice", sorghum = "sorghum",
		pearl_millet = "pearl millet", bulrush_millet = "pearl millet", finger_millet = "finger millet",
		wheat = "wheat", barley = "barley", cassava = "cassava",
		sweet_potatoes = "sweetpotato", irish_potatoes = "potato", yams = "yam",
		cocoyams = "taro", onions = "onion", ginger = "ginger",
		beans = "common bean", cowpeas = "cowpea", pigeon_pea = "pigeon pea",
		green_gram = "mung bean", chick_peas = "chickpea", bambara_nuts = "bambara groundnut",
		field_peas = "pea", sunflower = "sunflower", sesame = "sesame",
		groundnut = "groundnut", soyabeans = "soybean", fiwi = "lablab",
		pineapple = "pineapple", passion_fruit = "passion fruit", banana = "banana",
		avocado = "avocado", mango = "mango", orange = "orange",
		peaches = "peach", pears = "pear", tomatoes = "tomato",
		pumpkins = "pumpkin", spinach = "spinach", okra = "okra",
		amaranths = "amaranth", egg_plant = "eggplant", cabbage = "cabbage",
		carrot = "carrot", coffee = "coffee", pyrethrum = "pyrethrum",
		sugar_cane = "sugarcane", tobacco = "tobacco", timber = "timber",
		bamboo = "bamboo"
	)
	ypart_map <- c(
		maize = "grain", rice = "grain", sorghum = "grain", "pearl millet" = "grain",
		"finger millet" = "grain", wheat = "grain", barley = "grain",
		cassava = "roots", sweetpotato = "roots", potato = "tubers", yam = "tubers",
		taro = "tubers", onion = "bulbs", ginger = "rhizome", carrot = "roots",
		"common bean" = "seed", cowpea = "seed", "pigeon pea" = "seed", "mung bean" = "seed",
		chickpea = "seed", "bambara groundnut" = "seed", pea = "seed", sunflower = "seed",
		sesame = "seed", groundnut = "seed", soybean = "seed", lablab = "seed",
		pineapple = "fruit", "passion fruit" = "fruit", banana = "fruit", avocado = "fruit",
		mango = "fruit", orange = "fruit", peach = "fruit", pear = "fruit",
		tomato = "fruit", pumpkin = "fruit", okra = "fruit", eggplant = "fruit",
		spinach = "leaves", amaranth = "leaves", cabbage = "leaves", tobacco = "leaves",
		coffee = "seed", pyrethrum = "flowers", sugarcane = "stems",
		timber = "wood", bamboo = "stems"
	)
	kg_unit <- c("0"=120, "1"=100, "2"=70, "3"=50, "4"=25, "5"=10, "6"=5, "8"=1, "9"=1000, "16"=0.001)
	share_map <- c("1"=1, "2"=0.75, "3"=0.5, "4"=0.25)
	tenure_map <- c(
		"1" = "owned", "2" = "owned", "3" = "owned",
		"4" = "rented", "5" = "sharecropped", "6" = "borrowed", "7" = "shared", "99" = "other"
	)
	sex_map <- c("1"="male", "2"="female")
	marital_map <- c(
		"1"="single", "2"="married", "3"="married",
		"4"="divorced", "5"="widowed", "6"="separated", "99"="other"
	)
	edu_map <- c(
		"0"="none", "1"="pre-school", "2"="primary", "3"="primary", "4"="primary",
		"5"="primary", "6"="primary", "7"="primary", "8"="primary", "9"="primary",
		"10"="secondary", "11"="secondary", "12"="secondary", "13"="secondary",
		"14"="secondary", "15"="secondary", "16"="college", "17"="college",
		"18"="college", "19"="college", "20"="university", "21"="university",
		"22"="university", "23"="university", "24"="university", "25"="postgraduate"
	)

	# d1: household table (580 households)
	vil <- trimws(as.character(r1$village))
	use_alt <- (vil == "OTHER" | !nzchar(vil)) & !is.na(r1$village_alt) & nzchar(trimws(as.character(r1$village_alt)))
	vil[use_alt] <- trimws(as.character(r1$village_alt[use_alt]))
	vil[vil %in% c("OTHER", "")] <- NA_character_

	d1 <- data.frame(
		hh_index = as.integer(r1$hh_index),
		hhid = trimws(as.character(r1$hhid)),
		dcode = trimws(as.character(r1$dcode)),
		location = carobiner::fix_name(vil, "title"),
		interview_date = as.character(as.Date(r1$enum_date)),
		survey_year = 2017L
	)

	# d2: household size and head demographics from roster
	hh_counts <- stats::aggregate(mroster_index ~ hh_index, data=r2, FUN=length)
	names(hh_counts) <- c("hh_index", "hh_size")
	r2_head <- r2[!is.na(r2$dem3) & r2$dem3 == 1, ]
	r2_head <- r2_head[!duplicated(r2_head$hh_index), ]
	d2_head <- data.frame(
		hh_index = as.integer(r2_head$hh_index),
		is_head = TRUE,
		sex = unname(sex_map[as.character(r2_head$dem2)]),
		age = as.numeric(r2_head$dem1),
		civil_status = unname(marital_map[as.character(r2_head$dem4)]),
		education = unname(edu_map[as.character(r2_head$dem6)])
	)
	d2_head$age[!is.na(d2_head$age) & d2_head$age < 12] <- NA_real_
	d2 <- merge(hh_counts, d2_head, by="hh_index", all.x=TRUE, sort=FALSE)

	# d3: household plot areas, distance, and tenure
	u_area <- as.character(r3$plot_area_u)
	plot_ha <- ifelse(u_area == "1", as.numeric(r3$plot_area_a) * 0.4046863,
		ifelse(u_area == "2", as.numeric(r3$plot_area_a),
			ifelse(u_area == "3", as.numeric(r3$plot_area_a) / 10000, NA_real_)))
	d3 <- data.frame(
		hh_index = as.integer(r3$hh_index),
		field_id = as.character(r3$plot_id),
		plot_ha = plot_ha,
		field_distance = as.numeric(r3$p1),
		land_tenure = unname(tenure_map[as.character(r3$p6)])
	)
	d3 <- d3[!duplicated(d3[, c("hh_index", "field_id")]), ]

	# d4 & d5: main-season plot-crop table
	d4 <- data.frame(
		pmc_index = as.integer(r4$pmc_index),
		hh_index = as.integer(r4$hh_index),
		field_id = as.character(r4$mc1)
	)
	d5 <- data.frame(
		pmc_index = as.integer(r5$pmc_index),
		season = "long rains",
		crop = unname(crop_map[trimws(as.character(r5$mc8))]),
		field_share_code_ = as.integer(r5$mc9),
		share_frac = unname(share_map[as.character(r5$mc9)]),
		harv_done = as.integer(r5$mc10),
		harv_qty = ifelse(!is.na(r5$mc11) & r5$mc11 < 0, NA_real_, as.numeric(r5$mc11)),
		harv_kg = ifelse(!is.na(r5$mc11) & r5$mc11 < 0, NA_real_, as.numeric(r5$mc11)) * unname(kg_unit[as.character(r5$mc12)])
	)
	d_main <- merge(d5, d4, by="pmc_index", all.x=TRUE, sort=FALSE)
	d_main$pmc_index <- NULL

	# d6 & d7: short-season plot-crop table
	d6 <- data.frame(
		psc_index = as.integer(r6$psc_index),
		hh_index = as.integer(r6$hh_index),
		field_id = as.character(r6$sc1)
	)
	d7 <- data.frame(
		psc_index = as.integer(r7$psc_index),
		season = "short rains",
		crop = unname(crop_map[trimws(as.character(r7$sc8))]),
		field_share_code_ = as.integer(r7$sc9),
		share_frac = unname(share_map[as.character(r7$sc9)]),
		harv_done = as.integer(r7$sc10),
		harv_qty = ifelse(!is.na(r7$sc11) & r7$sc11 < 0, NA_real_, as.numeric(r7$sc11)),
		harv_kg = ifelse(!is.na(r7$sc11) & r7$sc11 < 0, NA_real_, as.numeric(r7$sc11)) * unname(kg_unit[as.character(r7$sc12)])
	)
	d_short <- merge(d7, d6, by="psc_index", all.x=TRUE, sort=FALSE)
	d_short$psc_index <- NULL

	d_crops <- rbind(d_main, d_short)
	d_crops <- merge(d_crops, d3, by=c("hh_index", "field_id"), all.x=TRUE, sort=FALSE)
	d_crops <- merge(d_crops, d1, by="hh_index", all.x=TRUE, sort=FALSE)
	d_crops <- merge(d_crops, d2, by="hh_index", all.x=TRUE, sort=FALSE)

	d_crops$field_size <- d_crops$plot_ha * d_crops$share_frac
	d_crops$yield <- ifelse(d_crops$harv_done == 1L & !is.na(d_crops$field_size) & d_crops$field_size > 0,
		d_crops$harv_kg / d_crops$field_size, NA_real_)
	d_crops$expected_yield <- ifelse(d_crops$harv_done == 0L & !is.na(d_crops$field_size) & d_crops$field_size > 0,
		d_crops$harv_kg / d_crops$field_size, NA_real_)
	d_crops$yield_part <- unname(ypart_map[d_crops$crop])

	# Populate intercrops from companion crops on the same plot x season
	plot_key <- paste(d_crops$hhid, d_crops$field_id, d_crops$season, sep="|")
	crop_lists <- split(d_crops$crop, plot_key)
	d_crops$intercrops <- vapply(seq_len(nrow(d_crops)), function(i) {
		others <- setdiff(unique(na.omit(crop_lists[[plot_key[i]]])), d_crops$crop[i])
		if (length(others) == 0L) NA_character_ else paste(sort(others), collapse=";")
	}, character(1))

	# d8, d9, d10: focal-plot agronomic management (main season 2016/17)
	irr_map <- c("1"="drip", "2"="furrow", "3"="surface", "4"="manual", "99"="unknown")
	pos_map <- c("1"="upland", "2"="midslope", "3"="lowland")
	till_map <- c("1"="hoeing", "2"="basins", "3"="none", "4"="ploughing", "5"="ripping", "6"="ridge tillage", "7"="bunding", "8"="mounding")
	parse_till <- function(x) {
		vapply(as.character(x), function(s) {
			if (is.na(s) || !nzchar(trimws(s))) return(NA_character_)
			toks <- strsplit(trimws(s), "\\s+")[[1]]
			vals <- unique(na.omit(unname(till_map[toks])))
			if (length(vals) == 0L) NA_character_ else paste(vals, collapse="; ")
		}, character(1), USE.NAMES=FALSE)
	}
	fmt_mo <- function(m, is_plant=TRUE) {
		m <- suppressWarnings(as.integer(m))
		yr <- if (is_plant) ifelse(!is.na(m) & m >= 8L, 2016L, 2017L) else rep(2017L, length(m))
		ifelse(is.na(m) | m < 1L | m > 12L, NA_character_, sprintf("%04d-%02d", yr, m))
	}

	# Combine primary (r8) and additional (r9) focal-plot inputs per fp_index
	inp1 <- data.frame(
		fp_index = as.integer(r8$fp_index),
		code = as.integer(r8$amnd0),
		npk = as.integer(r8$amnd0b),
		qty = as.numeric(r8$amnd4),
		unit = as.character(r8$amnd5)
	)
	inp2 <- data.frame(
		fp_index = as.integer(r9$fp_index),
		code = as.integer(r9$ramnd0),
		npk = as.integer(r9$ramnd0b),
		qty = as.numeric(r9$ramnd4),
		unit = as.character(r9$ramnd5)
	)
	inps <- rbind(inp1, inp2)
	inps <- inps[!is.na(inps$code) & inps$code != 0L, ]
	inps$kg <- inps$qty * unname(kg_unit[inps$unit])

	# Nutrient fractions for inorganic fertilizers in TZAPS17
	ftype_map <- c(
		"15"="DAP", "16"="CAN", "17"="urea", "25"="DAS",
		"51"="Minjingu Mazao", "52"="NPK", "53"="urea", "54"="NPK", "1"="NPK"
	)
	nf <- c("15"=0.18, "16"=0.26, "17"=0.46, "25"=0.21, "52"=0.23, "53"=0.40, "54"=0.15, "1"=0.23)
	pf <- c("15"=0.201, "16"=0, "17"=0, "25"=0, "52"=10 / 2.29 / 100, "53"=0, "54"=9 / 2.29 / 100, "1"=23 / 2.29 / 100)
	kf <- c("15"=0, "16"=0, "17"=0, "25"=0, "52"=5 / 1.2051 / 100, "53"=0, "54"=20 / 1.2051 / 100, "1"=23 / 1.2051 / 100)
	sf <- c("15"=0, "16"=0, "17"=0, "25"=0.24, "52"=0, "53"=0.055, "54"=0, "1"=0)
	om_map <- c("38"="poultry manure", "39"="farmyard manure", "40"="animal dung", "41"="poultry manure", "42"="compost", "43"="compost")

	# Summarize inputs per fp_index
	fp_ids <- as.integer(r8$fp_index)
	fp_ha <- as.numeric(r8$area_est) * 0.4046863
	fp_ha_map <- stats::setNames(fp_ha, as.character(fp_ids))

	summ_fp_inp <- function(id) {
		sub <- inps[inps$fp_index == id, ]
		area <- fp_ha_map[[as.character(id)]]
		ft <- unique(na.omit(unname(ftype_map[as.character(sub$code)])))
		ot <- unique(na.omit(unname(om_map[as.character(sub$code)])))
		fert_sub <- sub[as.character(sub$code) %in% names(nf), ]
		has_unknown_fert <- any(sub$code %in% c(51L, 26L)) || any(is.na(fert_sub$kg))
		N_val <- P_val <- K_val <- S_val <- NA_real_
		if (nrow(fert_sub) > 0 && !has_unknown_fert && !is.na(area) && area > 0) {
			cc <- as.character(fert_sub$code)
			N_val <- sum(fert_sub$kg * unname(nf[cc])) / area
			P_val <- sum(fert_sub$kg * unname(pf[cc])) / area
			K_val <- sum(fert_sub$kg * unname(kf[cc])) / area
			S_val <- sum(fert_sub$kg * unname(sf[cc])) / area
		}
		data.frame(
			fp_index = id,
			fertilizer_type = if (length(ft)) paste(ft, collapse="; ") else NA_character_,
			N_fertilizer = N_val,
			P_fertilizer = P_val,
			K_fertilizer = K_val,
			S_fertilizer = S_val,
			OM_used = length(ot) > 0L,
			OM_type = if (length(ot)) paste(ot, collapse="; ") else NA_character_,
			herbicide_used = any(sub$code == 36L),
			insecticide_used = any(sub$code == 35L)
		)
	}
	d9 <- do.call(rbind, lapply(fp_ids, summ_fp_inp))

	# Weeding counts and method from r10
	w_cnt <- stats::aggregate(fpweed_index ~ fp_index, data=r10, FUN=length)
	names(w_cnt) <- c("fp_index", "weeding_times")
	w_meth_map <- c("1"="manual", "2"="chemical")
	w_meth <- stats::aggregate(weeding_typ ~ fp_index, data=r10, FUN=function(z) {
		vals <- unique(na.omit(unname(w_meth_map[as.character(z)])))
		if (length(vals) == 0L) NA_character_ else paste(vals, collapse="; ")
	})
	names(w_meth) <- c("fp_index", "weeding_method")
	d10 <- merge(w_cnt, w_meth, by="fp_index", all=TRUE, sort=FALSE)

	d8 <- data.frame(
		fp_index = as.integer(r8$fp_index),
		hhid = trimws(as.character(r8$hhid)),
		field_id = as.character(r8$plotid),
		season = "long rains",
		is_focal_plot_ = TRUE,
		planting_date = fmt_mo(r8$mc_pmo, is_plant=TRUE),
		harvest_date = fmt_mo(r8$mc_hmo, is_plant=FALSE),
		fertilizer_used = as.integer(r8$fertilizer_bin) == 1L,
		irrigated = as.integer(r8$irrig_bin) == 1L,
		irrigation_method = unname(irr_map[as.character(r8$irrig_typ)]),
		landscape_position = unname(pos_map[as.character(r8$position)]),
		land_prep_method = parse_till(r8$till_),
		striga_infected = ifelse(r8$striga_bin == 1, TRUE, ifelse(r8$striga_bin == 2, FALSE, NA)),
		seed_cost = ifelse(!is.na(r8$seedexp) & r8$seedexp >= 0 & !is.na(fp_ha) & fp_ha > 0, as.numeric(r8$seedexp) / fp_ha, NA_real_)
	)
	d8 <- merge(d8, d9, by="fp_index", all.x=TRUE, sort=FALSE)
	d8 <- merge(d8, d10, by="fp_index", all.x=TRUE, sort=FALSE)
	d8$weeding_times[is.na(d8$weeding_times)] <- 0L
	d8$weeding_done <- d8$weeding_times > 0L
	# No inorganic fertilizer applied -> elemental rates are 0
	no_fert <- !is.na(d8$fertilizer_used) & !d8$fertilizer_used
	d8$N_fertilizer[no_fert] <- 0
	d8$P_fertilizer[no_fert] <- 0
	d8$K_fertilizer[no_fert] <- 0
	d8$S_fertilizer[no_fert] <- 0
	d8$fertilizer_type[no_fert] <- "none"
	d8$fp_index <- NULL
	d8 <- d8[!duplicated(d8[, c("hhid", "field_id", "season")]), ]

	# GADM v4.1 Tanzania district lookup (25 districts; raw GPS anonymized to 999)
	dgeo <- data.frame(
		dcode = c(
			"N0101", "N0102", "N0103", "N0301", "N0302", "N0303", "N0304", "N0305",
			"N0401", "N0402", "N0403", "N0404", "S0201", "S0202", "S0203", "S0501",
			"S0601", "S0602", "S0603", "S0701", "S0702", "S0801", "S0802", "S0901", "S0902"
		),
		adm1 = c(
			"Arusha", "Arusha", "Arusha", "Kilimanjaro", "Kilimanjaro", "Kilimanjaro", "Kilimanjaro", "Kilimanjaro",
			"Manyara", "Manyara", "Manyara", "Manyara", "Iringa", "Iringa", "Iringa", "Mbeya",
			"Njombe", "Njombe", "Njombe", "Rukwa", "Rukwa", "Ruvuma", "Ruvuma", "Songwe", "Songwe"
		),
		adm2 = c(
			"Meru", "Karatu", "Monduli", "Hai", "Moshi Rural", "Mwanga", "Rombo", "Siha",
			"Babati", "Hanang", "Kiteto", "Mbulu", "Iringa Rural", "Kilolo", "Mufindi", "Mbeya Rural",
			"Ludewa", "Njombe Urban", "Wanging'ombe", "Nkasi", "Sumbawanga Rural", "Namtumbo", "Songea Rural", "Mbozi", "Momba"
		),
		latitude = c(
			-3.3256, -3.4902, -3.4549, -3.2425, -3.3831, -3.6836, -3.1280, -3.1108,
			-4.0256, -4.5620, -5.1963, -3.9419, -7.5662, -7.7859, -8.5720, -8.9735,
			-10.0250, -9.4693, -9.0559, -7.5894, -8.0873, -10.6655, -10.4315, -8.9741, -8.6927
		),
		longitude = c(
			36.9043, 35.5683, 36.2368, 37.1842, 37.4839, 37.6026, 37.5174, 37.0464,
			35.9115, 35.3522, 36.8266, 35.2790, 35.0745, 36.3134, 35.2804, 33.3915,
			34.8704, 34.8847, 34.5686, 31.0456, 31.8925, 36.1881, 35.4418, 32.9516, 32.3786
		),
		geo_uncertainty = c(
			35000, 68000, 89600, 33100, 35200, 47800, 37400, 37500,
			67900, 49400, 104300, 58900, 145300, 89900, 93200, 62700,
			68700, 56800, 56200, 93900, 97200, 158700, 141900, 54500, 60700
		),
		geo_source = "GADM v4.1 adm2 centroid"
	)

	d <- merge(d_crops, d8, by=c("hhid", "field_id", "season"), all.x=TRUE, sort=FALSE)
	d <- merge(d, dgeo, by="dcode", all.x=TRUE, sort=FALSE)
	d$is_focal_plot_[is.na(d$is_focal_plot_)] <- FALSE
	# 12 plotmcc rows belong to 3 hh_index values (6, 91, 528) absent from TZAPS17_hh
	d$hhid[is.na(d$hhid)] <- paste0("orphan_", d$hh_index[is.na(d$hhid)])
	d$currency <- ifelse(!is.na(d$seed_cost), "TZS", NA_character_)
	d$country <- "Tanzania"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$trial_id <- as.character(seq_len(nrow(d)))

	# Drop helper columns
	d$hh_index <- NULL
	d$dcode <- NULL
	d$plot_ha <- NULL
	d$share_frac <- NULL
	d$harv_done <- NULL
	d$harv_qty <- NULL
	d$harv_kg <- NULL

	stopifnot(nrow(d) == nrow(d_crops), !anyDuplicated(d$trial_id), sum(is.na(d$latitude)) == 12L)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
