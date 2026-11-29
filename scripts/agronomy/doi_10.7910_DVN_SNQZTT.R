# R script for "carob"
# license: GPL (>=3)

## NOTES
# Site-level compilation of IRRI drought breeding network trials (Bangladesh, India, Nepal), 2012-2014 wet seasons
#   (Singh et al. 2017, Plant and Soil 417:377-392, doi:10.1007/s11104-017-3265-2).
# Each site-year has up to two records: irrigated control (stress = "none", flooded = TRUE) and reproductive-stage
#   drought stress (stress = "drought", flooded = FALSE; irrigated ~1 month after transplanting then drained).
# Only sheet "all data for PCA" is used; sheet "Imputed" contains MICE-imputed values and is ignored.
# Per publication Methods & Table 2, on_farm = TRUE for Rajshahi (all years, both treatments) and Tripura 2014
#   irrigated control; all other site-years are research-station trials (on_farm = FALSE).
# Station coordinates and admin names are assigned from Table 1 of the publication (geo_from_source = FALSE).
# Wide-table soil chemistry and texture (soil_pH, soil_P, soil_K_exch, soil_clay, soil_silt, soil_sand) are from
#   0-15 cm composite samples in the stress trial field (depth_top/depth_bottom are omitted from d to avoid
#   duplicating column names with dlong).
# Long table (dlong) links via record_id to each site-year's drought-stress record and captures:
#   (1) daily reproductive-stage monitoring (60-100 DAS): prec (daily rainfall differenced from cumulative
#       Rainfall), field_water_depth (-Water.table, cm relative to soil surface), soil_water_tension at 30 cm;
#   (2) soil_bd at 5-10 cm and 25-30 cm;
#   (3) lab water retention soil_GWC (g/g) at 5-10 cm across soil_water_tension = 10, 300, 500, 1500 kPa;
#   (4) cone penetrometer depth profiles (0-78 cm every 2 cm) from penetrometer.csv.

## ISSUES
# Yields are site-year means across 32-70 advanced breeding lines and checks (3 reps, alpha-lattice, 2.4-3.2 m2
#   plots, 20 x 15-20 cm spacing, 21-25 day old seedlings); entry- and plot-level data are not provided.
# Inorganic NPK rates are omitted: Methods state "doses ranging up to 90-60-40 kg ha-1" without reporting
#   per-site rates or whether P and K are oxide vs elemental; fertilizer_used = TRUE and N_splits = 3L are set.
# Soil P extraction method (Olsen vs Bray) is not stated in the publication (soil_P_method omitted).
# In rainfall tensiom water table.csv, Rainfall is cumulative from 60 DAS (monotonically non-decreasing). Daily
#   prec is derived by differencing consecutive days; on the first non-NA day (usually 60 DAS), prec is set to 0
#   when cumulative Rainfall == 0 and NA when > 0 because prior cumulative rain may be included.
# Minor discrepancies exist between cumulative rainfall max in rainfall tensiom water table.csv and
#   "Rainfall 60-100 DAS" in the PCA sheet (e.g., Barwale 2012/2013, Faizabad 2013, Sabour 2013), and between
#   penetrometer.csv and PCA penetrometer summaries for Hazaribag and Raipur.

## MISSING
# N_fertilizer, P_fertilizer, K_fertilizer: per-site doses not reported (paper gives "ranging up to 90-60-40").
# yield_moisture: grain moisture content not stated in dataset or publication.
# harvest_date (and exact planting_date month/day): only Year is reported; drought-stress planting was delayed
#   0-26 days relative to control (Table 1).

## NEW
# soil_penetration_resistance_: soil mechanical resistance to penetration measured by cone penetrometer (kPa)
#   at depth (cm), from penetrometer.csv.

## NOT PROCESSED
# all data for PCA w imputed.xlsx (sheet "Imputed"): MICE-imputed values; ignored (measured data only).
# all data for PCA summary columns ("% yield reduction", "Rainfall 60-100 DAS", "ave tensiom 60-100",
#   "max tensiom 60-100", "aver water table 60-100 DAS", "max penetrom", "depth of max penetrom",
#   "penetrom 30 cm"): redundant summaries of yields and long-table daily/depth profiles (note: a few site-years
#   such as Coimbatore 2012/2013, Hardinath 2012, IIRR 2013/2014, Sabour 2013/2014, Raipur 2012 have PCA
#   summary values where daily series are missing or incomplete in rainfall tensiom water table.csv).
# soil texture.csv: duplicates % Clay, % Silt, % Sand in "all data for PCA" (except Paramakudi, which has no
#   yield rows in the raw data).
# rainfall tensiom water table.csv rows for Paramakudi (2012, 2013), Ranchi (2013), and Rewa (2013): no matching
#   yield records in "all data for PCA".
# penetrometer.csv profiles for Ranchi (Res. station) and 6 nearby on-farm comparison sites (Faizabad/Murcchipur,
#   Hardinath/Paraiya Siraha, Hardinath/Sahorwa, Hazaribag/Soan Pura Chotra, Nepalgunj/Mainapokhar,
#   Tripura/Mirza): no matching yield records in "all data for PCA".


carob_script <- function(path) {

"
Replication data for: Depth of soil compaction predominantly affects rice yield reduction by reproductive-stage drought at varietal screening sites in Bangladesh, India, and Nepal

Drought is the major constraint to rainfed rice productivity in South Asia, but few reports provide detailed characterization of the soil properties related to drought stress severity in the region. The aim of the study was to provide a compilation of drought breeding network sites and their respective levels of drought stress, and to relate soil parameters with yield reduction by drought. Methods This study characterized levels of drought stress and soil nutrient and physical properties at 18 geographically distributed research station sites.
"

	uri <- "doi:10.7910/DVN/SNQZTT"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "IRRI",
		publication = "doi:10.1007/s11104-017-3265-2",
		project = NA,
		design = "alpha-lattice",
		data_type = "compilation",
		treatment_vars = "stress",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-11-27",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 2
	)

	f <- ff[basename(ff) == "all data for PCA w imputed.xlsx"]
	r <- carobiner::read.excel(f, sheet="all data for PCA")
	r <- r[!is.na(r$location), ]

	f1 <- ff[basename(ff) == "rainfall tensiom water table.csv"]
	r1 <- read.csv(f1)

	f2 <- ff[basename(ff) == "penetrometer.csv"]
	r2 <- read.csv(f2)

	# 0-15 cm composite soil samples from stress trial field (Methods); Exch-K ppm -> cmol(+)/kg
	d0 <- data.frame(
		planting_date = as.character(r$Year),
		location = r$location,
		trial_id = paste(r$location, r$Year, sep="_"),
		soil_pH = r$pH,
		soil_P = r[["Avail-P ppm"]],
		soil_K_exch = r[["Exch-K ppm"]] / 390.983,
		soil_clay = r[["% Clay"]],
		soil_silt = r[["% Silt"]],
		soil_sand = r[["% Sand"]]
	)

	dc <- data.frame(d0,
		stress = "none",
		drought = FALSE,
		flooded = TRUE,
		treatment = "irrigated control",
		yield = r[["Ave yield control"]]
	)
	ds <- data.frame(d0,
		stress = "drought",
		drought = TRUE,
		flooded = FALSE,
		treatment = "reproductive-stage drought stress",
		yield = r[["Ave yield stress"]]
	)
	d <- rbind(dc, ds)
	d <- d[!is.na(d$yield), ]

	# Research station locations from Table 1 of Singh et al. (2017)
	geo <- data.frame(
		location = c("Barwale", "Sabour", "Cuttack", "IIRR", "Faizabad", "Hardinath", "Hazaribag", "Nepalgunj",
		             "Patna", "Raipur", "Rajshahi", "Rewa", "Tarahara", "Coimbatore", "Tripura", "Varanasi"),
		site = c("Maharajpet", NA, NA, "Patancheru", "Masodha", NA, NA, "Khajura",
		         NA, NA, "Paba", NA, NA, NA, "Lembucherra", NA),
		country = c("India", "India", "India", "India", "India", "Nepal", "India", "Nepal",
		            "India", "India", "Bangladesh", "India", "Nepal", "India", "India", "India"),
		adm1 = c("Telangana", "Bihar", "Odisha", "Telangana", "Uttar Pradesh", "Central", "Jharkhand", "Mid-Western",
		         "Bihar", "Chhattisgarh", "Rajshahi", "Madhya Pradesh", "East", "Tamil Nadu", "Tripura", "Uttar Pradesh"),
		latitude = c(17.406, 25.242, 20.454, 17.510, 26.775, 26.796, 23.960, 28.100,
		             25.595, 21.236, 24.375, 24.536, 26.705, 11.012, 23.907, 25.268),
		longitude = c(78.211, 87.043, 85.933, 78.275, 82.138, 85.964, 85.370, 81.617,
		              85.090, 81.701, 88.613, 81.304, 87.277, 76.935, 91.310, 82.991)
	)
	d <- merge(d, geo, by="location", all.x=TRUE)
	d$record_id <- seq_len(nrow(d))

	d$crop <- "rice"
	d$yield_part <- "grain"
	d$season <- "wet"
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE

	# Per Methods & Table 2: Rajshahi (all trials) and Tripura 2014 control were on-farm
	d$on_farm <- FALSE
	d$on_farm[d$location == "Rajshahi"] <- TRUE
	d$on_farm[d$location == "Tripura" & d$planting_date == "2014" & d$stress == "none"] <- TRUE

	# Uniform management across all 16 puddled transplanted sites (Methods; Paramakudi is absent)
	d$irrigated <- TRUE
	d$planting_method <- "transplanting"
	d$land_prep_method <- "puddled"
	d$row_spacing <- 20
	d$fertilizer_used <- TRUE
	d$N_splits <- 3L

	# Map each trial_id to its drought-stress record_id for dlong
	stress_key <- d[d$stress == "drought", c("record_id", "trial_id", "location")]

	# 1. Daily reproductive-stage drought monitoring (60-100 DAS) in stress treatments
	tid1 <- paste(r1$location, r1$Year, sep="_")
	keep1 <- tid1 %in% stress_key$trial_id
	d1 <- data.frame(
		trial_id = tid1[keep1],
		DAP = r1$DAS[keep1],
		depth = ifelse(is.na(r1$tensiom[keep1]), NA_real_, 30), # tensiometers installed at 30 cm
		rf_cum = r1$Rainfall[keep1],
		field_water_depth = -r1$Water.table[keep1],             # cm relative to soil surface (negative below surface)
		soil_water_tension = r1$tensiom[keep1]                  # kPa (0 = saturated; higher = drier)
	)
	d1 <- d1[order(d1$trial_id, d1$DAP), ]

	# Convert cumulative Rainfall from 60 DAS to daily precipitation (mm)
	d1$prec <- NA_real_
	for (tid in unique(d1$trial_id)) {
		idx <- which(d1$trial_id == tid)
		rf <- d1$rf_cum[idx]
		if (!all(is.na(rf))) {
			p <- c(NA_real_, diff(rf))
			first_ok <- which(!is.na(rf))[1]
			if (rf[first_ok] == 0) p[first_ok] <- 0
			d1$prec[idx] <- round(p, 3)
		}
	}
	d1$rf_cum <- NULL

	water_T <- d1[!(is.na(d1$prec) & is.na(d1$field_water_depth) & is.na(d1$soil_water_tension)), ]
	water_T <- merge(water_T, stress_key[, c("record_id", "trial_id")], by="trial_id")

	# 2. Soil bulk density at 5-10 cm and 25-30 cm (100 cm3 cores from stress trial field)
	tid_r <- paste(r$location, r$Year, sep="_")
	soil_bd_long <- data.frame(
		trial_id = c(tid_r, tid_r),
		depth_top = rep(c(5, 25), each=nrow(r)),
		depth_bottom = rep(c(10, 30), each=nrow(r)),
		soil_bd = c(r[["bd 5-10 cm"]], r[["bd 25-30 cm"]])
	)
	soil_bd_long <- soil_bd_long[!is.na(soil_bd_long$soil_bd), ]
	soil_bd_long <- merge(soil_bd_long, stress_key[, c("record_id", "trial_id")], by="trial_id")

	# 3. Lab water retention (gravimetric water content, g/g) at 5-10 cm across 4 matric potentials
	water_ret <- data.frame(
		trial_id = rep(tid_r, 4),
		depth_top = 5,
		depth_bottom = 10,
		soil_water_tension = rep(c(10, 300, 500, 1500), each=nrow(r)),
		soil_GWC = c(r[["0.1 bar 5-10 cm"]], r[["3 bar 5-10 cm"]], r[["5 bar 5-10 cm"]], r[["15 bar 5-10 cm"]])
	)
	water_ret <- water_ret[!is.na(water_ret$soil_GWC), ]
	water_ret <- merge(water_ret, stress_key[, c("record_id", "trial_id")], by="trial_id")

	# 4. Cone penetrometer depth profiles (0-78 cm every 2 cm) for matching trial sites
	keep_pen <- (r2$Stn_farm %in% c("", "Res. station")) |
	            (r2$Location == "Rajshahi" & r2$Stn_farm == "Paba, Rajshahi")
	rp <- r2[keep_pen & !is.na(r2$Penetrometer), ]
	pen_long <- data.frame(
		location = rp$Location,
		depth = rp$Depth,
		soil_penetration_resistance_ = rp$Penetrometer
	)
	pen_long <- merge(pen_long, stress_key, by="location")
	pen_long$location <- NULL

	dlong <- carobiner::bindr(water_T, soil_bd_long, water_ret, pen_long)

	carobiner::write_files(path, meta, d, long=dlong)
}
