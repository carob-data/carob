# R script for "carob"
# license: GPL (>=3)

## NOTES
# Associated paper (cites this dataset): Menkir et al. 2022, Frontiers in Genetics 13:1023318, doi:10.3389/fgene.2022.1023318.
# Regional collaborative hybrid trials conducted for 8 years (2012-2019) across five files: full irrigation (WW), managed drought stress (MDS), Striga infested/non-infested (STRIN/STRNO), and rainfed multi-environment trials (MET, plus Kadawa 2017 in m28multiloc-data-ii.csv).
# Paper Methods: MDS and WW were conducted at IITA Ikenne (6 deg 53 min N, 3 deg 42 min E, 60 m; two 4 m x 0.75 m rows, 0.25 m intra-row; 60 kg N/ha basal + 60 kg N/ha at 4 WAP; paraquat + atrazine pre-emergence + manual weeding; MDS irrigated weekly until 35 DAP then withheld).
# Paper Methods: Striga trials at Abuja (Kubwa) and Mokwa used two 5 m x 0.75 m rows (0.25 m intra-row; 30 kg N/ha at planting + 30 kg N/ha at 4 WAP; manual weeding of non-Striga weeds). MET trials used two 5 m x 0.75 m rows (0.50 m intra-row, rainfed).
# Paper Methods: grain yield in all five environments was adjusted to 15% moisture (yield_moisture = 15, yield_isfresh = FALSE).
# m28fulli_irrigation-data.csv has 336,953 trailing empty rows (dropped); its unnamed column between REP and PLOT is identical to BLK in m28drought_stress-data.csv and is mapped to block_id.
# ENTRY (1-143) is a consistent hybrid ID across all 8 years; the 44 hybrid names in m28multiloc-data-ii.csv (including Entry 34 = "Local check") were mapped across all five files (unnamed entries retain their entry number as variety).
# In m28multiloc-data-ii.csv, SD satisfies SD - AD == ASI on all 176 rows (mapped to silking_days), and NP <= PL with EPP * NP integer (harvested plants per 7.5 m2 plot, converted to plant_density).
# Repeated/in-season observations are stored in long: leaf_senescence (drought file plus SENES1/SENES2 with order = 1, 2 in Kadawa), Striga weed_severity (1-9) and weed_density (plants/ha) at 8 and 10 WAP (DAP = 56, 70), and MSV / Curvularia leaf spot disease_severity from MET.
# Missing-value codes verified in raw CSVs and recoded to NA: anthesis_days = 0 (19 rows in 2014 Ejiba, with silking_days = 0 and normal yield), silking_days = 0 (19 rows in Ejiba + 3 rows in 2017 Mokwa Striga, also recoding their asi to NA), plant_height = 0 (2 rows), ear_height = 0 (3 rows), ear_aspect = 0 (1 row), and aspect = -9 or 0 (3 rows in MET).

## ISSUES
# Paper reports 60 kg/ha each of P and K at Ikenne and Striga sites without clarifying elements vs oxides; P_fertilizer and K_fertilizer left NA.
# In m28striga-data.csv, 2015 Abuja (ENV 7) Plant aspect non-infested contains values 0-29 across all 96 rows (median ~9, whereas all other 15 ENVs are 1-8), indicating a different trait/scale was entered; recoded ENV 7 aspect to NA.
# Striga counts (STRCO) in m28striga-data.csv were converted to weed_density using the 2-row infested plot area (7.5 m2); paper wording ("counted in each infested row") should be confirmed (7.5 vs 3.75 m2).
# Some 2014 NARS MET sites (Gandajika, Kalenda, Kashile, Nalweyo) record husk cover up to 30 (and 0) and MSV up to 14, likely counts of affected ears/plants rather than 1-5 scores; left as recorded.
# One MET plot (2014 Ejiba, ENV 68, Plot 91) has silking_days = 3 alongside anthesis_days = 58 and asi = 3 (likely ASI entered in the silking column); left as recorded.
# Estimated coordinates (geo_from_source = FALSE) for MET sites and Abuja/Mokwa were assigned from place names and station records (including Angwan Malami, Dalabani, Jangeme, Kalenda-Kashila, Magada, Panda, Tanina, Yamtake, and Gambia country centroid); verify exact trial stations.
# Hybrid names are missing for 99 of the 143 entries (only the 44 entries in Kadawa 2017 have names); entries without names use their ENTRY number.
# m28multiloc-data.csv has 217 rows with missing yield (and 2 in Kadawa 2017) that contain other agronomic measurements; kept as recorded.

## NEW VARIABLES
# ear_plant: ears harvested per plant (dimensionless).
# leaf_senescence: leaf senescence rating (1-10 scale in drought trials; scale unstated for SENES1/SENES2 in Kadawa 2017), stored in long.

## MISSING
# harvest_date, P_fertilizer, K_fertilizer (and N_fertilizer, on_farm for MET partner trials).

## NOT PROCESSED
# m28fulli_irrigation-data.csv, blank trailing rows: 336,953 empty export rows.
# m28multiloc-data.csv, trailing unnamed column: empty.
# m28multiloc-data-ii.csv, MOI: harvest grain moisture (0-17.7%, with 32 zeros in Kadawa_1); grain yield is already adjusted to 15% moisture (paper).
# m28multiloc-data-ii.csv, PL: plant stand count per plot (29-36); harvested plant density is stored in plant_density from NP.
# m28multiloc-data-ii.csv, PS, MSV, HM, CUR, ER: entirely missing.
# Herbicide application rate 5 L/ha of paraquat + atrazine product at Ikenne (paper): herbicide_amount requires kg a.i./ha and concentrations are not stated.


carob_script <- function(path) {

"
Regional trials of Striga resistant and drought tolerant maize hybrids conducted for eight years

Breeding for stress resilient maize varieties and hybrids
"

	uri <- "doi:10.25502/4xv7-bc93/d"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ABU;CSIR;IER;INRAB",
		publication = "doi:10.3389/fgene.2022.1023318",
		project = "Drought Tolerant Maize for Africa (DTMA); Stress Tolerant Maize for Africa (STMA)",
		design = "alpha lattice",
		data_type = "experiment",
		treatment_vars = "variety;striga_infected",
		response_vars = "yield;anthesis_days;silking_days;asi;plant_height;ear_height;plant_density;ear_plant;husk;aspect;ear_aspect;root_lodging;stalk_lodging;disease_severity;weed_severity;weed_density;leaf_senescence",
		carob_contributor = NA,
		carob_date = "2026-12-10",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0,
		notes = NA
	)

	# canonical station names prevent duplicate coordinates across numbered site codes (trial_id keeps raw LOC)
	loc_map <- data.frame(
		loc_code = c(
			"AKURE", "AGWAN_MALAMI", "ASKIRA", "BAGAUDA", "BAGAUDA_2", "BIRNI_KUDU", "DANSADAU", "DUSU", "DUTSIMA",
			"EJIBA", "ERUWA", "IFE", "IFE_1", "IFE_2", "IKENNE", "ILE-IFE", "ILORIN", "JANGEME",
			"KADAWA", "KADAWA_1", "KADAWA_2", "KANO", "KISHI", "KUDU", "LAPAI", "LERE", "MAGADAS",
			"MOKWA", "MOKWA_2", "MOK", "OMU-ARAN", "PANDA", "SABONGARI", "SAMARU", "SAMINAKA", "SHEDA",
			"YAMTAKE", "ZAMFARA", "ZARIA", "ZARIA_2", "ABJ", "ABUJA",
			"DAMONGO", "EJURA", "EJURA_2", "FUMESUA", "FUMESUA_1", "FUMESUA_2", "KPEVE", "NYANKPALA", "TANIINA", "WA", "YENDI",
			"ANGARADEBOU", "BAGOU", "INA",
			"BOUGOUMI", "DALABANI", "KITA", "SAMANKO", "SOTUBA",
			"BANI_SUEF", "MANGA", "GAMBIA", "GANDAJIKA", "KALENDA", "KASHILE",
			"KILISSI", "GBEDIN_19", "CARI_14", "CARI_15", "CARI_16", "CARI_18", "CARI_20", "NALWEYO"
		),
		location = c(
			"Akure", "Angwan Malami", "Askira", "Bagauda", "Bagauda", "Birnin Kudu", "Dansadau", "Dusu", "Dutsin-Ma",
			"Ejiba", "Eruwa", "Ile-Ife", "Ile-Ife", "Ile-Ife", "Ikenne", "Ile-Ife", "Ilorin", "Jangeme",
			"Kadawa", "Kadawa", "Kadawa", "Kano", "Kishi", "Kudu", "Lapai", "Lere", "Magada",
			"Mokwa", "Mokwa", "Mokwa", "Omu-Aran", "Panda", "Sabon Gari", "Samaru", "Saminaka", "Sheda",
			"Yamtake", "Zamfara", "Zaria", "Zaria", "Abuja", "Abuja",
			"Damongo", "Ejura", "Ejura", "Fumesua", "Fumesua", "Fumesua", "Kpeve", "Nyankpala", "Tanina", "Wa", "Yendi",
			"Angaradebou", "Bagou", "Ina",
			"Bougouni", "Dalabani", "Kita", "Samanko", "Sotuba",
			"Beni Suef", "Manga", "Gambia", "Gandajika", "Kalenda", "Kalenda-Kashila",
			"Kilissi", "Gbedin", "Suakoko", "Suakoko", "Suakoko", "Suakoko", "Suakoko", "Nalweyo"
		)
	)

	# Ikenne coordinates and elevation from paper (6 deg 53 min N, 3 deg 42 min E, 60 m); other stations estimated
	geo <- data.frame(
		location = c(
			"Akure", "Angwan Malami", "Askira", "Bagauda", "Birnin Kudu", "Dansadau", "Dusu", "Dutsin-Ma",
			"Ejiba", "Eruwa", "Ile-Ife", "Ikenne", "Ilorin", "Jangeme", "Kadawa", "Kano",
			"Kishi", "Kudu", "Lapai", "Lere", "Magada", "Mokwa", "Omu-Aran", "Panda",
			"Sabon Gari", "Samaru", "Saminaka", "Sheda", "Yamtake", "Zamfara", "Zaria", "Abuja",
			"Damongo", "Ejura", "Fumesua", "Kpeve", "Nyankpala", "Tanina", "Wa", "Yendi",
			"Angaradebou", "Bagou", "Ina",
			"Bougouni", "Dalabani", "Kita", "Samanko", "Sotuba",
			"Beni Suef", "Manga", "Gambia", "Gandajika", "Kalenda", "Kalenda-Kashila",
			"Kilissi", "Gbedin", "Suakoko", "Nalweyo"
		),
		country = c(
			rep("Nigeria", 32),
			rep("Ghana", 8),
			rep("Benin", 3),
			rep("Mali", 5),
			"Egypt", "Burkina Faso", "Gambia", "Democratic Republic of the Congo",
			"Democratic Republic of the Congo", "Democratic Republic of the Congo",
			"Guinea", "Liberia", "Liberia", "Uganda"
		),
		latitude = c(
			7.257, 10.6329, 10.651, 11.570, 11.452, 11.296, 8.817, 12.454,
			8.296, 7.534, 7.483, 6 + 53/60, 8.497, 12.1844, 11.645, 12.002,
			9.083, 9.276, 9.044, 10.386, 11.1868, 9.296, 8.139, 9.2624,
			11.158, 11.160, 10.412, 8.882, 11.370, 12.122, 11.025, 9.1538,
			9.083, 7.383, 6.714, 6.685, 9.400, 9.9092, 10.060, 9.443,
			11.323, 10.805, 9.967,
			11.418, 11.3824, 13.035, 12.531, 12.660,
			29.066, 11.667, 13.443, -6.745, -7.050, -7.1333,
			9.983, 7.269, 6.993, 1.000
		),
		longitude = c(
			5.206, 8.6913, 12.909, 8.385, 9.478, 6.519, 12.367, 7.497,
			5.643, 3.418, 4.560, 3 + 42/60, 4.542, 6.2376, 8.433, 8.592,
			3.852, 4.922, 6.571, 8.573, 7.8509, 5.054, 5.103, 7.8385,
			7.721, 7.637, 8.687, 7.053, 13.380, 6.224, 7.652, 7.3220,
			-1.817, -1.367, -1.512, 0.333, -0.981, -2.4574, -2.502, -0.010,
			3.041, 2.711, 2.733,
			-7.483, -7.4614, -9.490, -8.068, -7.921,
			31.099, -1.072, -15.310, 23.953, 23.517, 23.5333,
			-12.667, -8.817, -9.581, 31.117
		),
		elevation = c(
			rep(NA_real_, 11), 60, rep(NA_real_, 46)
		),
		geo_from_source = c(
			rep(FALSE, 11), TRUE, rep(FALSE, 46)
		),
		geo_uncertainty = c(
			rep(10000, 11), NA_real_, rep(10000, 17), 50000, rep(10000, 20), 150000, rep(10000, 7)
		),
		geo_source = c(
			rep("GeoNames / IITA station lookup", 11), NA_character_, rep("GeoNames / IITA station lookup", 46)
		)
	)

	chr_num <- function(x) {
		ifelse(is.na(x), NA_character_, as.character(x))
	}

	# read Kadawa file first to build verified ENTRY -> NAME lookup for the 44 named hybrids
	f3 <- ff[basename(ff) == "m28multiloc-data-ii.csv"]
	r3 <- read.csv(f3, na.strings = c("NA", "", "."))
	vmap <- unique(data.frame(
		entry = as.character(r3$ENTRY),
		name = trimws(as.character(r3$NAME))
	))
	var_name <- function(entry) {
		ec <- as.character(entry)
		m <- match(ec, vmap$entry)
		ifelse(is.na(m), ec, vmap$name[m])
	}

	# 1. Full irrigation at Ikenne (WW, paper)
	f1 <- ff[basename(ff) == "m28fulli_irrigation-data.csv"]
	r1 <- read.csv(f1, na.strings = c("NA", "", "."))
	r1 <- r1[!is.na(r1$YEAR), ]
	v1 <- var_name(r1$ENTRY)
	d1 <- data.frame(
		planting_date = as.character(r1$YEAR),
		location = "Ikenne",
		rep = as.integer(r1$REP),
		block_id = as.character(r1$X),
		plot_num = as.character(r1$PLOT),
		variety_code = as.character(r1$ENTRY),
		variety = v1,
		treatment = v1,
		yield = as.numeric(r1$YIELD..kg.ha.),
		anthesis_days = as.numeric(r1$Antheis.Day),
		silking_days = as.numeric(r1$Silking.date),
		asi = as.numeric(r1$ASI),
		plant_height = as.numeric(r1$Plant.height),
		ear_height = as.numeric(r1$Eear.height),
		ear_plant = as.numeric(r1$Ears.per.plant),
		husk = chr_num(r1$Husk.cover),
		ear_aspect = as.numeric(r1$Ear.aspect),
		aspect = as.numeric(r1$Plant.aspect),
		irrigated = TRUE,
		stress = "none",
		striga_trial = FALSE,
		striga_infected = FALSE,
		on_farm = FALSE,
		plot_length = 4,
		plot_width = 1.5,
		plot_area = 6,
		row_spacing = 75,
		plant_spacing = 25,
		N_fertilizer = 120,
		fertilizer_dap = "0;28",
		weeding_done = TRUE,
		weeding_method = "herbicide;manual",
		herbicide_used = TRUE,
		herbicide_product = "paraquat dichloride;atrazine"
	)
	d1$trial_id <- paste("Ikenne_WW", d1$planting_date, sep = "_")

	# 2. Multi-environment rainfed trials (MET, paper)
	f2 <- ff[basename(ff) == "m28multiloc-data.csv"]
	r2 <- read.csv(f2, na.strings = c("NA", "", "."))
	loc2 <- trimws(as.character(r2$LOC))
	v2 <- var_name(r2$ENTRY)
	# recode verified missing-value codes (0 or -9) to NA
	ad2 <- as.numeric(r2$Antheis.Day)
	sd2 <- as.numeric(r2$Silking.date)
	asi2 <- as.numeric(r2$ASI)
	asi2[(!is.na(ad2) & ad2 == 0) | (!is.na(sd2) & sd2 == 0)] <- NA_real_
	ad2[ad2 == 0] <- NA_real_
	sd2[sd2 == 0] <- NA_real_
	pht2 <- as.numeric(r2$Plant.height)
	pht2[pht2 == 0] <- NA_real_
	eht2 <- as.numeric(r2$Eear.height)
	eht2[eht2 == 0] <- NA_real_
	ea2 <- as.numeric(r2$Ear.aspect)
	ea2[ea2 == 0] <- NA_real_
	pa2 <- as.numeric(r2$Plant.aspect)
	pa2[pa2 %in% c(-9, 0)] <- NA_real_
	d2 <- data.frame(
		planting_date = as.character(r2$YEAR),
		location = loc_map$location[match(loc2, loc_map$loc_code)],
		rep = as.integer(r2$REP),
		block_id = as.character(r2$BLK),
		plot_num = as.character(r2$PLOT),
		variety_code = as.character(r2$ENTRY),
		variety = v2,
		treatment = v2,
		yield = as.numeric(r2$YIELD..kg.ha.),
		anthesis_days = ad2,
		silking_days = sd2,
		asi = asi2,
		plant_height = pht2,
		ear_height = eht2,
		ear_plant = as.numeric(r2$Ears.per.plant),
		husk = chr_num(r2$Husk.cover),
		ear_aspect = ea2,
		aspect = pa2,
		irrigated = FALSE,
		striga_trial = FALSE,
		striga_infected = FALSE,
		on_farm = NA,
		plot_length = 5,
		plot_width = 1.5,
		plot_area = 7.5,
		row_spacing = 75,
		plant_spacing = 50,
		msv_raw = as.numeric(r2$MSV),
		curv_raw = as.numeric(r2$Curvularia.leaf.spot)
	)
	d2$trial_id <- paste("MET", loc2, d2$planting_date, r2$ENV, sep = "_")

	# 3. Kadawa 2017 multi-environment trials (m28multiloc-data-ii.csv)
	loc3 <- trimws(as.character(r3$LOC))
	v3 <- trimws(as.character(r3$NAME))
	d3 <- data.frame(
		planting_date = as.character(r3$YEAR),
		location = loc_map$location[match(loc3, loc_map$loc_code)],
		rep = as.integer(r3$REP),
		block_id = as.character(r3$BLK),
		plot_num = as.character(r3$PLOT),
		variety_code = as.character(r3$ENTRY),
		variety = v3,
		treatment = v3,
		yield = as.numeric(r3$YIELD),
		anthesis_days = as.numeric(r3$AD),
		# verified SD - AD == ASI on all 176 rows
		silking_days = as.numeric(r3$SD),
		asi = as.numeric(r3$ASI),
		plant_height = as.numeric(r3$PH),
		ear_height = as.numeric(r3$EH),
		# NP = harvested plants per 7.5 m2 plot (verified NP <= PL and EPP * NP integer)
		plant_density = as.numeric(r3$NP) / 7.5 * 10000,
		root_lodging = chr_num(r3$RL),
		stalk_lodging = chr_num(r3$SL),
		ear_plant = as.numeric(r3$EPP),
		husk = chr_num(r3$HC),
		ear_aspect = as.numeric(r3$EA),
		aspect = as.numeric(r3$PA),
		irrigated = FALSE,
		striga_trial = FALSE,
		striga_infected = FALSE,
		on_farm = NA,
		plot_length = 5,
		plot_width = 1.5,
		plot_area = 7.5,
		row_spacing = 75,
		plant_spacing = 50,
		senes1_raw = as.numeric(r3$SENES1),
		senes2_raw = as.numeric(r3$SENES2)
	)
	d3$trial_id <- paste("MET", loc3, d3$planting_date, r3$ENV, sep = "_")

	# 4. Striga-infested and non-infested paired strips at Abuja (Kubwa) and Mokwa (paper)
	f4 <- ff[basename(ff) == "m28striga-data.csv"]
	r4 <- read.csv(f4, na.strings = c("NA", "", "."))
	loc4 <- trimws(as.character(r4$LOC))
	loc4_name <- loc_map$location[match(loc4, loc_map$loc_code)]
	v4 <- var_name(r4$ENTRY)
	# recode 0 silking days (3 rows in 2017 Mokwa ENV 12) and corresponding ASI to NA
	sd4i <- as.numeric(r4$Silking.days.infested)
	asi4i <- as.numeric(r4$ASI.Infested)
	asi4i[!is.na(sd4i) & sd4i == 0] <- NA_real_
	sd4i[sd4i == 0] <- NA_real_
	d4i <- data.frame(
		planting_date = as.character(r4$YEAR),
		location = loc4_name,
		rep = as.integer(r4$REP),
		plot_num = as.character(r4$PLOT),
		variety_code = as.character(r4$ENTRY),
		variety = v4,
		treatment = v4,
		yield = as.numeric(r4$Yield.infested),
		silking_days = sd4i,
		anthesis_days = as.numeric(r4$Anthesis.days.infested),
		plant_height = as.numeric(r4$Plant.height.infested),
		ear_aspect = as.numeric(r4$Eear.aspect.infested),
		asi = asi4i,
		ear_plant = as.numeric(r4$Ears.per.plant.infested),
		stress = "striga",
		striga_trial = TRUE,
		striga_infected = TRUE,
		on_farm = FALSE,
		plot_length = 5,
		plot_width = 1.5,
		plot_area = 7.5,
		row_spacing = 75,
		plant_spacing = 25,
		N_fertilizer = 60,
		fertilizer_dap = "0;28",
		weeding_done = TRUE,
		weeding_method = "manual",
		str_rat1 = as.numeric(r4$Striga.rating.8.WAP),
		str_rat2 = as.numeric(r4$Striga.rating.10.WAP),
		str_co1 = as.numeric(r4$Striga.count.8.WAP),
		str_co2 = as.numeric(r4$Striga.counet.10.WAP)
	)
	d4i$trial_id <- paste("STRIN", loc4_name, d4i$planting_date, r4$ENV, sep = "_")

	# 2015 Abuja ENV 7 Plant aspect non-infested has values 0-29 across all 96 rows (wrong trait/scale); set to NA
	pa4u <- as.numeric(r4$Plant.aspect.non.infested)
	pa4u[r4$ENV == 7] <- NA_real_
	d4u <- data.frame(
		planting_date = as.character(r4$YEAR),
		location = loc4_name,
		rep = as.integer(r4$REP),
		plot_num = as.character(r4$PLOT),
		variety_code = as.character(r4$ENTRY),
		variety = v4,
		treatment = v4,
		yield = as.numeric(r4$Yield.non.infested),
		silking_days = as.numeric(r4$Silking.days.non.infested),
		anthesis_days = as.numeric(r4$Anthesis.days.non.infested),
		plant_height = as.numeric(r4$Plant.height.non.infested),
		ear_height = as.numeric(r4$Ear.height.non.infested),
		aspect = pa4u,
		husk = chr_num(r4$Husk.cover.non.infested),
		ear_aspect = as.numeric(r4$Eear.aspect.non.infested),
		stress = "none",
		striga_trial = TRUE,
		striga_infected = FALSE,
		on_farm = FALSE,
		plot_length = 5,
		plot_width = 1.5,
		plot_area = 7.5,
		row_spacing = 75,
		plant_spacing = 25,
		N_fertilizer = 60,
		fertilizer_dap = "0;28",
		weeding_done = TRUE,
		weeding_method = "manual"
	)
	d4u$trial_id <- paste("STRNO", loc4_name, d4u$planting_date, r4$ENV, sep = "_")

	# 5. Managed drought stress at Ikenne (MDS, paper: irrigated until 35 DAP then withheld)
	f5 <- ff[basename(ff) == "m28drought_stress-data.csv"]
	r5 <- read.csv(f5, na.strings = c("NA", "", "."))
	r5 <- r5[!is.na(r5$YEAR), ]
	v5 <- var_name(r5$ENTRY)
	eht5 <- as.numeric(r5$Eear.height)
	eht5[eht5 == 0] <- NA_real_
	d5 <- data.frame(
		planting_date = as.character(r5$YEAR),
		location = "Ikenne",
		rep = as.integer(r5$REP),
		block_id = as.character(r5$BLK),
		plot_num = as.character(r5$PLOT),
		variety_code = as.character(r5$ENTRY),
		variety = v5,
		treatment = v5,
		yield = as.numeric(r5$YIELD..kg.ha.),
		anthesis_days = as.numeric(r5$Antheis.Day),
		silking_days = as.numeric(r5$Silking.date),
		asi = as.numeric(r5$ASI),
		plant_height = as.numeric(r5$Plant.height),
		ear_height = eht5,
		ear_plant = as.numeric(r5$Ears.per.plant),
		husk = chr_num(r5$Husk.cover),
		ear_aspect = as.numeric(r5$Ear.aspect),
		aspect = as.numeric(r5$Plant.aspect),
		irrigated = TRUE,
		stress = "drought",
		striga_trial = FALSE,
		striga_infected = FALSE,
		on_farm = FALSE,
		plot_length = 4,
		plot_width = 1.5,
		plot_area = 6,
		row_spacing = 75,
		plant_spacing = 25,
		N_fertilizer = 120,
		fertilizer_dap = "0;28",
		weeding_done = TRUE,
		weeding_method = "herbicide;manual",
		herbicide_used = TRUE,
		herbicide_product = "paraquat dichloride;atrazine",
		senes_raw = as.numeric(r5$Leaf.senescence)
	)
	d5$trial_id <- paste("Ikenne_MDS", d5$planting_date, sep = "_")

	d <- carobiner::bindr(d1, d2, d3, d4i, d4u, d5)
	d <- merge(d, geo, by = "location", all.x = TRUE)
	d$crop <- "maize"
	d$yield_part <- "grain"
	# paper: all yields adjusted to 15% moisture
	d$yield_moisture <- 15
	d$yield_isfresh <- FALSE
	# Entry 34 is "Local check"; remaining 142 entries are hybrids (paper)
	d$variety_type <- ifelse(d$variety_code == "34", "local", "hybrid")
	d$borer_trial <- FALSE
	d$is_survey <- FALSE
	d$plot_id <- paste(d$trial_id, d$plot_num, sep = "_")
	d$record_id <- as.integer(seq_len(nrow(d)))

	# build long table: diseases (MET), Striga as weed (STRIN), and leaf senescence (MDS + Kadawa)
	parts <- list()
	k_msv <- !is.na(d$msv_raw)
	parts[[1L]] <- data.frame(
		record_id = d$record_id[k_msv],
		DAP = NA_integer_,
		order = NA_integer_,
		disease = "maize streak virus",
		disease_severity = as.character(d$msv_raw[k_msv]),
		severity_scale = NA_character_,
		weed_species = NA_character_,
		weed_severity = NA_character_,
		weed_density = NA_real_,
		leaf_senescence = NA_real_
	)
	k_curv <- !is.na(d$curv_raw)
	parts[[2L]] <- data.frame(
		record_id = d$record_id[k_curv],
		DAP = NA_integer_,
		order = NA_integer_,
		disease = "curvularia leaf spot",
		disease_severity = as.character(d$curv_raw[k_curv]),
		severity_scale = NA_character_,
		weed_species = NA_character_,
		weed_severity = NA_character_,
		weed_density = NA_real_,
		leaf_senescence = NA_real_
	)
	k_s8 <- !is.na(d$str_rat1) | !is.na(d$str_co1)
	parts[[3L]] <- data.frame(
		record_id = d$record_id[k_s8],
		DAP = 56L,
		order = NA_integer_,
		disease = NA_character_,
		disease_severity = NA_character_,
		severity_scale = ifelse(!is.na(d$str_rat1[k_s8]), "1-9", NA_character_),
		weed_species = "Striga hermonthica",
		weed_severity = ifelse(is.na(d$str_rat1[k_s8]), NA_character_, as.character(d$str_rat1[k_s8])),
		# 2-row infested plot = 7.5 m2 (paper)
		weed_density = d$str_co1[k_s8] / 7.5 * 10000,
		leaf_senescence = NA_real_
	)
	k_s10 <- !is.na(d$str_rat2) | !is.na(d$str_co2)
	parts[[4L]] <- data.frame(
		record_id = d$record_id[k_s10],
		DAP = 70L,
		order = NA_integer_,
		disease = NA_character_,
		disease_severity = NA_character_,
		severity_scale = ifelse(!is.na(d$str_rat2[k_s10]), "1-9", NA_character_),
		weed_species = "Striga hermonthica",
		weed_severity = ifelse(is.na(d$str_rat2[k_s10]), NA_character_, as.character(d$str_rat2[k_s10])),
		weed_density = d$str_co2[k_s10] / 7.5 * 10000,
		leaf_senescence = NA_real_
	)
	k_sen <- !is.na(d$senes_raw)
	parts[[5L]] <- data.frame(
		record_id = d$record_id[k_sen],
		DAP = NA_integer_,
		order = NA_integer_,
		disease = NA_character_,
		disease_severity = NA_character_,
		severity_scale = NA_character_,
		weed_species = NA_character_,
		weed_severity = NA_character_,
		weed_density = NA_real_,
		leaf_senescence = d$senes_raw[k_sen]
	)
	k_sen1 <- !is.na(d$senes1_raw)
	parts[[6L]] <- data.frame(
		record_id = d$record_id[k_sen1],
		DAP = NA_integer_,
		order = 1L,
		disease = NA_character_,
		disease_severity = NA_character_,
		severity_scale = NA_character_,
		weed_species = NA_character_,
		weed_severity = NA_character_,
		weed_density = NA_real_,
		leaf_senescence = d$senes1_raw[k_sen1]
	)
	k_sen2 <- !is.na(d$senes2_raw)
	parts[[7L]] <- data.frame(
		record_id = d$record_id[k_sen2],
		DAP = NA_integer_,
		order = 2L,
		disease = NA_character_,
		disease_severity = NA_character_,
		severity_scale = NA_character_,
		weed_species = NA_character_,
		weed_severity = NA_character_,
		weed_density = NA_real_,
		leaf_senescence = d$senes2_raw[k_sen2]
	)
	long <- do.call(rbind, parts)

	d[c("plot_num", "msv_raw", "curv_raw", "str_rat1", "str_rat2", "str_co1", "str_co2", "senes_raw", "senes1_raw", "senes2_raw")] <- NULL

	carobiner::write_files(path, meta, d, long = long)
}
