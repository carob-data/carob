# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
   
"
Data from: High soil test phosphorus effect on corn yield

Phosphorus removal in crop harvest has increased as yields have increased.  Fertilizer P use guidelines are based on calibrations often developed for much  lower yield levels and may need recalibration. Corn yields may be greater  with higher than recommended soil test P when springs are relatively wet  and cool. Research was conducted across 12 irrigated and five rainfed siteyr  in Nebraska with initial Bray-1 P ≤ 11 mg kg–1 to evaluate P application  strategies for yield and P uptake of continuous corn (Zea mays L.) with and without tillage. The fertilizer P treatments were maintained on the same plots and included: (i) no P applied (0P); (ii) P applied according to the University  of Nebraska-Lincoln deficiency correction recommendation (UNL_P); (iii) P applied to replace P removed in the previous harvest (Replace_P); (iv) Bray-1 P increased and maintained at 25 mg kg–1 (Bray_25); and (v) Bray-1 P increased and maintained at 35 mg kg–1 (Bray_35). Interactions of P practice with other factors were not significant indicating consistency of P practice effects across varied climate conditions near planting and plant emergence. Grain yield was 9.3% and 0.89 Mg ha–1 more with the P-applied treatments compared with 0P. Grain yield was 3.3% more due to the additional 5.9 kg ha–1 yr–1 P applied with Replace_P compared with UNL_P. Grain yield did not differ for Replace-P, Bray_25, and Bray_35. Plant P uptake was on average linearly increased by 0.27 kg kg–1 P applied. Fertilizer P application for continuous corn should be by Replace_P.
"
issues <- "
	Per-plot annual P fertilizer rates for non-control treatments (UNL_P, Replace_P, Bray_25P, Bray_35P, and treatment 6) are not in the data file (left NA; Control 0_P = 0).
	Treatment code \"6\" at Haskell Agricultural Laboratory (40 plot-years) is undocumented in the Readme.
	WCREC 2011 in STP 5cm has two distinct sampling rounds per plot-depth (labeled timing = initial vs post-treatment in long); verify sampling timing.
"

notes <- "
	Treatment labels Bray_2Replace_PP and Bray_3Replace_PP (Excel find-and-replace artifact for 5 -> Replace_P) were restored to Bray_25P and Bray_35P per Readme.
	Crop data covers 2011-2015 (640 plot-years, 6 with NA yield kept); STP 5cm soil P profile data (2011, 2013, 2015; 5 cm layers to 20 cm despite column header typo 'depth, inches'; Bray1, Olsen, Mehlich3) and V6 biomass (V6DWkg_ha) are stored in long.
	StDMMg_ha is stover dry matter (dmy_residue), KerWt is 100-kernel weight (converted to 1000-seed seed_weight), Ear_ha is cob_density, and totPup is crop_P.
	Weather sheet daily data converted from imperial units (F, mi/hr, Langley, inches) to SI (C, m/s, kJ/m2, mm); station elevations from Weather sheet headers.
	Harvest dates, irrigation status by site-year, and blanket N/K fertilizer rates are not reported in the Excel file.
	NOT PROCESSED: StPupKg_h, GrPupKg, StDMMghHI, StPUpHI (derived/redundant with concentrations, yield, and HI), Soil Tmp and ET-NE in Weather, and Figures sheet.
"

	uri <- "doi:10.5061/dryad.95n3j32"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=NA,
		data_organization = "UNL", # University of Nebraska-Lincoln
		publication = "doi:10.2136/sssaj2018.02.0068",
		project = NA,
		carob_effort = NA,
		carob_date = "2025-07-10",
		design = NA,
		data_type = "experiment",
		treatment_vars = "treatment;land_prep_method",
		response_vars = "yield;dmy_residue;grain_P;residue_P;crop_P;harvest_index;seed_weight;cob_density",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 100
	)

	f1 <- ff[basename(ff) == "UNL STP data Oct 14 2018.xls"]

	r1 <- carobiner::read.excel(f1, sheet="Crop data", fix_names = TRUE)
	r2 <- carobiner::read.excel(f1, sheet="STP 5cm")
	r3 <- carobiner::read.excel(f1, sheet="Weather", fix_names = TRUE, col_types = "text")

	# clean Excel find-and-replace typo (5 -> Replace_P inside Bray_25P and Bray_35P)
	trt <- trimws(as.character(r1$P))
	trt[trt == "Bray_2Replace_PP"] <- "Bray_25P"
	trt[trt == "Bray_3Replace_PP"] <- "Bray_35P"

	loc1 <- ifelse(grepl("Haskell", r1$L), "Haskell Agricultural Laboratory",
		ifelse(grepl("WCREC", r1$L), "West Central Research and Extension Center",
		"Eastern Nebraska Research and Extension Center"))
	code1 <- ifelse(grepl("Haskell", r1$L), "HAL", ifelse(grepl("WCREC", r1$L), "WCREC", "ENREC"))

	d <- data.frame(
		record_id = seq_len(nrow(r1)),
		country = "United States",
		adm1 = "Nebraska",
		location = loc1,
		trial_id = paste(code1, r1$Y, sep = "_"),
		year = as.integer(r1$Y),
		plot_id = as.character(r1$Plot),
		rep = as.integer(r1$R),
		treatment = trt,
		P_fertilizer = ifelse(trt == "Control 0_P", 0, NA_real_),
		land_prep_method = ifelse(tolower(r1$T) == "no-till", "none", "disk tillage"),
		yield = as.numeric(r1$GrYdMgH) * 1000,         # Mg/ha @ 15.5% moisture -> kg/ha
		yield_moisture = 15.5,
		dmy_residue = as.numeric(r1$StDMMg_ha) * 1000, # stover DM, Mg/ha -> kg/ha
		grain_P = as.numeric(r1$Gr_P) * 10,            # % -> mg/g
		residue_P = as.numeric(r1$SPp) * 10,           # % -> mg/g
		crop_P = as.numeric(r1$totPup),                # total aboveground P uptake, kg/ha
		seed_weight = as.numeric(r1$KerWt) * 10,       # 100-kernel wt (g) -> 1000-seed wt (g)
		cob_density = as.numeric(r1$Ear_ha),           # ears/ha
		harvest_index = as.numeric(r1$HI) * 100        # fraction -> %
	)

	# planting dates from publication
	plt <- data.frame(
		year = rep(2011:2015, 3),
		month_day = c("05-07", "04-19", "05-13", "04-22", "05-16",
			"05-18", "05-08", "05-16", "05-20", "05-19",
			"05-17", "04-18", "05-14", "04-23", "04-14"),
		location = c(rep("Eastern Nebraska Research and Extension Center", 5),
			rep("Haskell Agricultural Laboratory", 5),
			rep("West Central Research and Extension Center", 5))
	)
	d <- merge(d, plt, by = c("year", "location"), all.x = TRUE)
	d$planting_date <- paste0(d$year, "-", d$month_day)
	d$month_day <- NULL

	# station coordinates and elevations (from Weather sheet headers / publication)
	geo <- data.frame(
		location = c("Eastern Nebraska Research and Extension Center",
			"Haskell Agricultural Laboratory",
			"West Central Research and Extension Center"),
		longitude = c(-96.4973, -96.9588, -100.768),
		latitude = c(41.14588, 42.38148, 41.0899),
		elevation = c(351, 445, 861),
		geo_from_source = TRUE
	)
	d <- merge(d, geo, by = "location", all.x = TRUE)

	d$crop <- "maize"
	d$yield_part <- "grain"
	d$is_survey <- FALSE
	d$on_farm <- FALSE

	# soil test P profile layers (STP 5cm: 5 cm increments to 20 cm, 3 extraction methods) -> long
	loc2 <- ifelse(grepl("HAL", r2$L), "Haskell Agricultural Laboratory",
		ifelse(grepl("WC", r2$L), "West Central Research and Extension Center",
		"Eastern Nebraska Research and Extension Center"))
	d2 <- data.frame(
		location = loc2,
		year = as.integer(r2$y),
		plot_id = as.character(r2$pl),
		rep = as.integer(r2$r),
		depth_bottom = as.numeric(r2[["depth, inches"]]), # Readme confirms 5 cm increments to 20 cm
		Bray1 = as.numeric(r2$Bray1),
		Olsen = as.numeric(r2$Olsen),
		Mehlich3 = as.numeric(r2$Mehlich3)
	)
	d2$depth_top <- d2$depth_bottom - 5
	# WCREC 2011 has two distinct sampling rounds per plot-depth (initial baseline vs post-treatment)
	key2 <- paste(d2$location, d2$year, d2$plot_id, d2$rep, d2$depth_bottom, sep = "_")
	is_dup2 <- duplicated(key2) | duplicated(key2, fromLast = TRUE)
	d2$timing <- ifelse(!is_dup2, NA_character_, ifelse(duplicated(key2), "post-treatment", "initial"))

	d2 <- merge(d[, c("record_id", "location", "year", "plot_id", "rep")], d2,
		by = c("location", "year", "plot_id", "rep"))

	dlong_stp <- data.frame(
		record_id = rep(d2$record_id, 3),
		depth_top = rep(d2$depth_top, 3),
		depth_bottom = rep(d2$depth_bottom, 3),
		timing = rep(d2$timing, 3),
		soil_P_method = rep(c("Bray1", "Olsen", "Mehlich3"), each = nrow(d2)),
		soil_P = c(d2$Bray1, d2$Olsen, d2$Mehlich3)
	)
	dlong_stp <- dlong_stp[!is.na(dlong_stp$soil_P), ]

	# V6 plant dry weight (kg/ha) -> long
	dlong_v6 <- data.frame(
		record_id = seq_len(nrow(r1)),
		growth_stage = "V6",
		dmy_total = as.numeric(r1$V6DWkg_ha)
	)
	dlong_v6 <- dlong_v6[!is.na(dlong_v6$dmy_total), ]

	dlong <- carobiner::bindr(dlong_stp, dlong_v6)
	d$year <- NULL

	### record weather data
	r3 <- r3[, !apply(is.na(r3), 2, all)]

	## Fixing header and reconstructing raw data
	i <- grep("d", r3$AGRO)
	W1 <- r3[1:(i[2] - 3), ]
	W2 <- r3[(i[2] - 2):(i[3] - 3), ]
	W3 <- r3[(i[3] - 2):(i[4] - 3), ]
	W4 <- r3[(i[4] - 2):nrow(r3), ]

	proc_wth <- function(r) {
		ii <- grep("T-High", r)
		cols <- c("T-High", "T-Low", "Rel Hum", "Soil Tmp", "Wind Spd", "Solar", "Precip", "ET-NE")
		if (length(ii) > 1) {
			new_names <- ifelse(r[grep("T-High", r[, ii[1]]), ] %in% cols, r[grep("T-High", r[, ii[1]]), ],
				ifelse(r[grep("T-High", r[, ii[2]]), ] %in% cols, r[grep("T-High", r[, ii[2]]), ],
				ifelse(r[grep("T-High", r[, ii[3]]), ] %in% cols, r[grep("T-High", r[, ii[3]]), ], names(r))))
			names(r) <- new_names
		} else {
			new_names <- ifelse(r[grep("T-High", r[, ii[1]]), ] %in% cols, r[grep("T-High", r[, ii[1]]), ], names(r))
			names(r) <- new_names
		}
		names(r) <- make.names(names(r), unique = TRUE)
		r
	}

	pr_wth <- function(date, d) {
		cols <- c("tmax", "tmin", "rhum", "wspd", "srad", "prec")
		d[cols] <- lapply(d[cols], function(x) {
			x <- trimws(gsub("W$", "", as.character(x))) # strip 'W' flag on precipitation
			x[x %in% c("", "NA", "N/A", "M", "T", "F", "%", ": 0", "30.895   1", "mi/hr", "Lang", "inches", "T-High", "T-Low", "Rel Hum", "Wind Spd", "Solar", "Precip")] <- NA
			x[!is.na(x) & grepl("[A-Za-z]", x)] <- NA
			as.numeric(x)
		})
		wth <- d[grepl(date, d$year), ]
		if (nrow(wth) == 0) return(NULL)
		if (date == "2012") {
			group <- rep(1:366, length.out = nrow(wth))
		} else {
			group <- rep(1:365, length.out = nrow(wth))
		}
		result <- lapply(cols, function(col) {
			tapply(wth[[col]], group, mean, na.rm = TRUE)
		})
		tt <- do.call(data.frame, result)
		names(tt) <- cols
		tt$year <- date
		tt$doy <- as.integer(1:nrow(tt))
		tt
	}

	w1 <- proc_wth(W1)
	w2 <- proc_wth(W2)
	w3 <- proc_wth(W3)
	w4 <- proc_wth(W4)

	date <- c("2010", "2011", "2012", "2013", "2014")

	# Location 1: Eastern Nebraska Research and Extension Center
	wth1 <- data.frame(
		day = w1$AGRO, year = w1$FARM,
		tmax = w1$T.High, tmin = w1$T.Low, rhum = w1$Rel.Hum,
		wspd = w1$Wind.Spd, srad = w1$Solar, prec = w1$Precip
	)[-c(1:2), ]

	wth11 <- data.frame(
		day = w4$AGRO, year = w4$FARM,
		tmax = w4$T.High, tmin = w4$T.Low, rhum = w4$Rel.Hum,
		wspd = w4$Wind.Spd, srad = w4$Solar, prec = w4$Precip
	)[-c(1:3), ]

	wthf <- rbind(wth1, wth11)
	wthf$year <- as.numeric(gsub("ate/t|ORD\\(N|HPLAT|AGROF|sed 0|a2560|a2553", NA, wthf$year))
	wthf$day <- as.numeric(gsub("d|ORT|ONC|ORT|EAD|e U", NA, wthf$day))
	wthf <- wthf[!is.na(wthf$year), ]

	wth_mean1 <- do.call(rbind, lapply(date, function(y) pr_wth(y, wthf)))
	wth_mean1$location <- "Eastern Nebraska Research and Extension Center"
	wth_mean1$longitude <- -96.4973
	wth_mean1$latitude <- 41.14588

	# Location 2: West Central Research and Extension Center
	wth2 <- data.frame(
		day = w1$X.26, year = w1$X.27,
		tmax = w1$T.High.1, tmin = w1$T.Low.1, rhum = w1$Rel.Hum.1,
		wspd = w1$Wind.Spd.1, srad = w1$Solar.1, prec = w1$Precip.1
	)[-c(1:5), ]

	wth21 <- data.frame(
		day = w2$AGRO, year = w2$FARM,
		tmax = w2$T.High.1, tmin = w2$T.Low.1, rhum = w2$Rel.Hum.1,
		wspd = w2$Wind.Spd.1, srad = w2$Solar.1, prec = w2$Precip.1
	)[-c(1:6), ]

	wth22 <- data.frame(
		day = w3$AGRO, year = w3$FARM,
		tmax = w3$T.High, tmin = w3$T.Low, rhum = w3$Rel.Hum,
		wspd = w3$Wind.Spd, srad = w3$Solar, prec = w3$Precip
	)[-c(1:3), ]

	wthf1 <- carobiner::bindr(wth2, wth21, wth22)
	wthf1$year <- as.numeric(gsub("ate/t|ORD\\(N|HPLAT|AGROF|sed 0|a2560", NA, wthf1$year))
	wthf1$day <- as.numeric(gsub("d|ORT|ONC|ORT|EAD|e U", NA, wthf1$day))
	wthf1 <- wthf1[!is.na(wthf1$year), ]

	date1 <- c("2010", "2011", "2012", "2013")
	wth_mean2 <- do.call(rbind, lapply(date1, function(y) pr_wth(y, wthf1)))
	wth_mean2$location <- "West Central Research and Extension Center"
	wth_mean2$longitude <- -100.768
	wth_mean2$latitude <- 41.0899

	# Location 3: Haskell Agricultural Laboratory
	# In W1 (top Concord block), headers T-High..Precip are shifted 1 column right relative to the data
	idx3 <- which(names(w1) == "T.High.2")
	wth3 <- data.frame(
		day = w1$CONCORD, year = w1$X.44,
		tmax = w1[[idx3 - 1]], tmin = w1[[idx3]], rhum = w1[[idx3 + 1]],
		wspd = w1[[idx3 + 3]], srad = w1[[idx3 + 4]], prec = w1[[idx3 + 5]]
	)[-c(1:2), ]

	wth31 <- data.frame(
		day = w2$AGRO, year = w2$FARM,
		tmax = w2$T.High, tmin = w2$T.Low, rhum = w2$Rel.Hum,
		wspd = w2$Wind.Spd, srad = w2$Solar, prec = w2$Precip
	)[-c(1:3), ]

	wth32 <- data.frame(
		day = w2$AGRO, year = w2$FARM,
		tmax = w2$T.High.2, tmin = w2$T.Low.2, rhum = w2$Rel.Hum.2,
		wspd = w2$Wind.Spd.2, srad = w2$Solar.2, prec = w2$Precip.2
	)[-c(1:3), ]

	wthf2 <- carobiner::bindr(wth3, wth31, wth32)
	wthf2$year <- as.numeric(gsub("ate/t|ORD\\(N|HPLAT|AGROF|sed 0|a2560", NA, wthf2$year))
	wthf2$day <- as.numeric(gsub("d|ORT|ONC|ORT|EAD|e U", NA, wthf2$day))
	wthf2 <- wthf2[!is.na(wthf2$year), ]

	wth_mean3 <- do.call(rbind, lapply(date1, function(y) pr_wth(y, wthf2)))
	wth_mean3$location <- "Haskell Agricultural Laboratory"
	wth_mean3$longitude <- -96.9588
	wth_mean3$latitude <- 42.38148

	wth <- carobiner::bindr(wth_mean1, wth_mean2, wth_mean3)
	# Convert Weather sheet imperial units to SI: F -> C, mi/hr -> m/s, Langley -> kJ/m2, inches -> mm
	wth$tmax <- (wth$tmax - 32) * 5 / 9
	wth$tmin <- (wth$tmin - 32) * 5 / 9
	wth$wspd <- wth$wspd * 0.44704
	wth$srad <- wth$srad * 41.84
	wth$prec <- wth$prec * 25.4
	wth$date <- as.character(as.Date(wth$doy - 1, origin = paste0(wth$year, "-01-01")))
	wth$geo_from_source <- TRUE
	wth$country <- "United States"
	wth$doy <- wth$year <- NULL

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues=issues, notes=notes)
}

