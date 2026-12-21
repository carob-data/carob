# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Data for the calibration of STICS and yield gap analysis for maize, groundnut cowpea and pigeon pea in Murehwa district, sub-humid Zimbabwe published in 'Identifying the drivers of yield gaps for maize and legumes in Zimbabwean smallholder farms using locally calibrated crop modelling'

The dataset contains data on the growth of maize, groundnut, cowpea and pigeon pea collected during two growing seasons in on-farm trials in the Murehwa district, sub-humid Zimbabwe. The observed climate data for the experimental seasons is provided, along with basic soil characteristics. Crop management (planting date, date of field operations) is also described, as well as initial conditions prior to planting. Eventually, observations of in-season leaf area index (when available), soil water (when available), biological nitrogen fixation (when available), crop nitrogen content (when available), aboveground biomass and grain yield at harvest (and biomass at flowering when available) are provided. Scores of weed infestation, pest and disease occurrence, waterlogging occurrence and phosphorus deficiency occurrence are included. 

There is one simulation unit for each combination of crop, soil and climate, identified by an unique key (see usms file)
"

issues <- "
	N_fertilizer is NA for 16 trials (15 farmer-named groundnut trials coded Qtot_N=999 in tec.csv and 2022_MKSH2_MZ_1_MZ absent from usms/tec).
	Two maize trials (2022_MJSH3_FNM0I0_3_MZ and 2022_MKSH2_MZ_1_MZ) have in-season measurements in obs.csv but no harvest yield.
"

notes <- "
	Weather station longitude is not provided in sta.csv; assigned Murehwa district centroid (longitude = 31.8388; latitude = -17.643 for 15 groundnut trials lacking sta.csv link; geo_from_source = FALSE).
	Recovered crop and planting_date for 15 farmer-named groundnut trials (*_GN_2_MTK) from tec.csv iplt0 and obs.csv 2023 harvest year, and crop/station for 2022_MKSH2_MZ_1_MZ from trial_id.
	Weed infestation score (0=low, 1=medium, 2=high) and binary stress flags (pest_disease_f, waterlog_f, p_def_f) from score.csv are mapped to weed_severity and stress.
	Soil HCCF, HMINF, and DAF are uniform across all 5 STICS layers; organic N (norg) converted from % to mg/kg (* 10000) as soil_N_total.
	In-season dmy_total, LAI, and N_fixation are stored in long; weather data in wth (RADIATION MJ/m2 -> kJ/m2).
	MISSING: P_fertilizer and K_fertilizer are not reported.
	NOT PROCESSED: ini.csv (STICS model initialization parameters) and STICS model-only columns in soil.csv, sta.csv, and tec.csv.
"

	uri <- "doi:10.18167/DVN1/BDKC6D"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIRAD",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "N_fertilizer",
		response_vars = "yield;dmy_total;LAI;harvest_index;N_fixation",
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-07-13",
		carob_completion = 70,
		carob_effort = 3
	)

	f1 <- ff[basename(ff) == "obs.csv"]
	f2 <- ff[basename(ff) == "score.csv"]
	f3 <- ff[basename(ff) == "tec.csv"]
	f4 <- ff[basename(ff) == "soil.csv"]
	f5 <- ff[basename(ff) == "sta.csv"]
	f6 <- ff[basename(ff) == "usms.csv"]
	f7 <- ff[basename(ff) == "climate_for_stics.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	r3 <- read.csv(f3)
	r4 <- read.csv(f4)
	r5 <- read.csv(f5)
	r6 <- read.csv(f6)
	r7 <- read.csv(f7)

	# Crop growth and harvest observations
	r1[r1 == -999] <- NA

	d1 <- data.frame(
		trial_id = r1$usm_name,
		date = as.character(as.Date(paste(r1$ian, r1$mo, r1$jo, sep = "-"))),
		yield = round(r1$mafruit * 1000, 1),
		dmy_total = round(r1$masec_n * 1000, 1),
		seed_weight = round(r1$p1000grain, 1),
		harvest_index = round(r1$ircarb.n. * 100, 1),
		grain_N = r1$CNgrain * 10,
		LAI = round(r1$lai_n, 3),
		flowering_date = r1$iflos,
		maturity_date = r1$imats,
		N_fixation = round(r1$Qfix, 2)
	)
	d1 <- d1[d1$trial_id != "test", ]
	d1$flowering_date <- ifelse(is.na(d1$flowering_date), NA_character_, d1$date)
	d1$maturity_date <- ifelse(is.na(d1$maturity_date), NA_character_, d1$date)
	d1$harvest_date <- ifelse(is.na(d1$yield), NA_character_, d1$date)
	d1 <- d1[rowSums(!is.na(d1)) > 2, ]

	vL <- c("trial_id", "date", "dmy_total", "LAI", "N_fixation")
	dlong <- d1[, vL]
	dlong <- dlong[rowSums(!is.na(dlong)) > 2, ]
	dlong <- dlong[order(dlong$trial_id, dlong$date), ]

	v <- names(d1)
	d1 <- d1[, c("trial_id", v[!v %in% vL])]
	d1 <- aggregate(d1[, -1], d1[1], \(x) if (all(is.na(x))) NA else x[!is.na(x)][1])

	# Biotic and abiotic stress scores
	d2 <- data.frame(
		trial_id = r2$usm_name,
		weed_severity = c("low", "medium", "high")[r2$weed_f + 1]
	)
	s <- apply(cbind(
		ifelse(r2$pest_disease_f == 1, "pests;disease", NA_character_),
		ifelse(r2$waterlog_f == 1, "excess water", NA_character_),
		ifelse(r2$p_def_f == 1, "phosphorus deficiency", NA_character_)
	), 1, \(x) paste0(x[!is.na(x)], collapse = ";"))
	s[s == ""] <- "none"
	d2$stress <- s

	# Farm management data
	d3 <- data.frame(
		trial_id = r3$usm_name,
		seed_density = r3$densitesem * 10000,
		N_fertilizer = ifelse(r3$Qtot_N == 999, NA_real_, as.numeric(r3$Qtot_N)),
		# engrais == 1 is ammonium nitrate for all N-fertilized trials
		fertilizer_type = ifelse(r3$Qtot_N == 999, NA_character_,
			ifelse(r3$Qtot_N > 0, "AN", "none")),
		# coderes_1 == 3 is manure on surface (qres_1 in t/ha, 999 = none applied)
		OM_used = ifelse(r3$Qtot_N == 999, NA, r3$qres_1 != 999),
		OM_type = ifelse(r3$qres_1 != 999, "farmyard manure", NA_character_),
		OM_amount = ifelse(r3$Qtot_N == 999, NA_real_,
			ifelse(r3$qres_1 != 999, r3$qres_1 * 1000, 0)),
		emergence_days = r3$ilev - r3$iplt0,
		iplt0 = r3$iplt0
	)

	d4 <- data.frame(
		nomsol = r4$nomsol,
		soil_clay = r4$argi,
		soil_pH = r4$pH,
		soil_N_total = r4$norg * 10000, # % organic N -> mg/kg
		soil_CaCO3 = r4$calc * 10, # % -> g/kg
		soil_bd = r4$DAF_1,
		soil_FC = r4$HCCF_1,
		soil_PWP = r4$HMINF_1
	)

	d5 <- data.frame(
		station_id = gsub("_sta.xml", "", r5$id_ws),
		latitude = r5$latitude,
		elevation = r5$altisimul,
		longitude = 31.8388,
		geo_from_source = FALSE
	)

	d6 <- data.frame(
		trial_id = r6$usm_name,
		nomsol = r6$nomsol,
		station_id = gsub("_sta.xml", "", r6$id_ws),
		crop = tolower(r6$crop),
		treatment = r6$ferti,
		year_harvest = r6$year_harvest
	)

	d <- merge(d1, d2, by = "trial_id", all.x = TRUE)
	d <- merge(d, d3, by = "trial_id", all.x = TRUE)
	dd <- merge(d6, d4, by = "nomsol", all.x = TRUE)
	d <- merge(d, dd, by = "trial_id", all.x = TRUE)

	# Recover crop, station_id, and harvest year for trials absent from usms.csv
	is_gn <- is.na(d$crop) & grepl("_GN_", d$trial_id)
	d$crop[is_gn] <- "groundnut"
	d$year_harvest[is_gn] <- as.integer(substr(d$harvest_date[is_gn], 1, 4))

	is_mz <- is.na(d$crop) & d$trial_id == "2022_MKSH2_MZ_1_MZ"
	d$crop[is_mz] <- "maize"
	d$station_id[is_mz] <- "MKSH2"
	d$year_harvest[is_mz] <- 2022L

	d <- merge(d, d5, by = "station_id", all.x = TRUE)

	# Fill Murehwa district centroid for the 15 groundnut trials without a sta.csv link
	miss_geo <- is.na(d$longitude) | is.na(d$latitude)
	d$longitude[miss_geo] <- 31.8388
	d$latitude[miss_geo] <- -17.643
	d$geo_from_source[miss_geo] <- FALSE

	d$planting_date <- as.character(as.Date(paste0(d$year_harvest - 2L, "-12-31")) + d$iplt0)
	d$iplt0 <- d$year_harvest <- d$nomsol <- NULL

	d$country <- "Zimbabwe"
	d$adm1 <- "Mashonaland East"
	d$adm2 <- "Murehwa"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	d$yield_part <- ifelse(d$crop == "maize", "grain", "seed")
	d$yield_moisture <- 0
	d$yield_isfresh <- FALSE

	# metadata.csv: RADIATION is MJ/m2 -> srad kJ/m2; ETP is Penman-Monteith potential evapotranspiration (mm)
	w <- data.frame(
		station_id = r7$id_ws,
		date = as.character(as.Date(paste0(r7$YEAR - 1L, "-12-31")) + r7$DOY),
		tmin = r7$T2M_MIN,
		tmax = r7$T2M_MAX,
		srad = r7$RADIATION * 1000,
		prec = r7$rainfall,
		wspd = r7$WIND,
		rhum = r7$HUMIDITY,
		ETP = r7$ETP
	)
	w <- merge(w, d5[, c("station_id", "longitude", "latitude", "elevation")], by = "station_id", all.x = TRUE)

	carobiner::write_files(path, meta, d, long = dlong, wth = w, issues=issues, notes=notes)
}
