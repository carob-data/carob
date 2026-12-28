# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# CO2_concentration: CO2 concentration of the air during the day (umol/mol)
# ginning_outturn: lint as percentage of the seed cotton (%)


carob_script <- function(path) {

"
Cotton Response to CO2, Water, Nitrogen and Plant Density - A Repository of FACE, AgIIS and FISE Experiment Data

Several cotton experiments have been conducted at the University of Arizona’s Maricopa Agricultural Center from which datasets have been obtained documenting cotton responses to elevated CO2 concentrations, water supply, nitrogen fertilizer, and planting density. In particular, these experiments included FACE (free-air CO2 enrichment; CO2, water; 10 treatment-years), AgIIS (Agricultural Irrigation Imaging System, pronounced Ag Eyes; nitrogen fertilizer, water supply; 4 treatment-years), and FISE (FAO-56 Irrigation Scheduling Experiments; irrigation scheduling method, planting density, nitrogen fertilizer; 24 treatment-years). Besides achieving the experimental objectives of determining cotton’s response to the several variables, as well as testing remote sensing techniques, the comprehensive datasets are suitable for validating plant growth models because they include weather, soils, management, growth, yield and other data.
"

issues <- "
	FISE treatment FDL (low N) in 2002: plot 405 received 176 kg N/ha according to the fertilizer data, plot 403 received 36.
	P in the preplant diammonium phosphate of AgIIS is 69 kg/ha for 34 kg N/ha; about 38 is expected, perhaps it is P2O5.
	FACE total irrigation in 1989, 1990 and 1991 (1160, 1186 and 1039 mm if wet) is not the same as in the comments (1270, 1190 and 1048 mm).
	FISE plant height was not used because it is about 1.5 m on all dates, also three weeks after emergence.
	FISE fiber quality in 2003 is the same as in 2002 for all plots; it was not used.
	Zinc sulfate was given with the irrigation water in FACE 1990; the amount is not reported.
"

notes <- "
	Three cotton experiments: FACE (1989-1991; CO2, irrigation), AgIIS (1999; N, irrigation), and FISE (2002-2003; irrigation scheduling, plant density, N).
	Yield is seed cotton (lint plus seed), as dry matter; ginning_outturn can be used to compute the lint yield.
	Records with replicate 0 are means, and were removed.
	FISE: N in the fertilizer data includes the N in the irrigation water (2 ppm); this was subtracted.
	CO2 of the ambient air (AgIIS and FISE) is not reported, and is missing.
	Plant sampling dates were computed from the day of the year, because some of the dates are wrong.
	In 2002, FISE plant samples were only reported as treatment means, and were not used.
	FACE soil moisture is the mean of the two (or six) neutron access tubes in a plot.
	The latitude of the weather station has a typo (35.069), and was changed to that of the field.
	NOT PROCESSED: evapotranspiration, flowers and bolls, fiber quality, spectral reflectance, canopy temperature, and carbon isotopes.
"

	uri <- "doi:10.7910/DVN/ZGNU0O"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "USDA-ARS;COTTONINC;UWM;AGVIC;UCHILE;UAZ;BNL;WUR",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "N_fertilizer;irrigation_amount;CO2_concentration;plant_density",
		response_vars = "yield;dmy_total;LAI",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "FACE+Cotton+Growth+Management+Soil+ET.ods"]
	f2 <- ff[basename(ff) == "AgIIS+Cotton+Growth+Management+Soil.ods"]
	f3 <- ff[basename(ff) == "FISE+Cotton+Growth+Management+Soil+ET.ods"]
	f4 <- ff[basename(ff) == "Weather+Maricopa+AZMET.ods"]

	# the variable names are in the third or fourth row; unnamed columns get a name such as "...2"
	na <- c("", "-99")
	r1a <- readODS::read_ods(f1, "Plant_summary", skip=2, na=na)
	r1b <- readODS::read_ods(f1, "Treatment_Metadata", skip=2, na=na)
	r1c <- readODS::read_ods(f1, "Plantings", skip=2, na=na)
	r1d <- readODS::read_ods(f1, "Fertilizations", skip=2, na=na)
	r1e <- readODS::read_ods(f1, "Irrigations", skip=2, na=na)
	r1f <- readODS::read_ods(f1, "Plant_time_series", skip=3, na=na)
	r1g <- readODS::read_ods(f1, "Soil_moisture", skip=2, na=na)
	r1h <- readODS::read_ods(f1, "Soil_layers", skip=2, na=na)

	r2a <- readODS::read_ods(f2, "Plant_summary", skip=3, na=na)
	r2b <- readODS::read_ods(f2, "Treatment_Metadata", skip=2, na=na)
	r2c <- readODS::read_ods(f2, "Plantings", skip=2, na=na)
	r2d <- readODS::read_ods(f2, "Fertilizations", skip=2, na=na)
	r2e <- readODS::read_ods(f2, "Irrigations", skip=2, na=na)
	r2f <- readODS::read_ods(f2, "Plant_time_series", skip=3, na=na)
	r2h <- readODS::read_ods(f2, "Soil_layers", skip=2, na=na)

	r3a <- readODS::read_ods(f3, "Plant_Summary", skip=3, na=na)
	r3c <- readODS::read_ods(f3, "Plantings", skip=2, na=na)
	r3d <- readODS::read_ods(f3, "Fertilizations", skip=2, na=na)
	r3e <- readODS::read_ods(f3, "Irrigations", skip=2, na=na)
	r3f <- readODS::read_ods(f3, "Plant_Time_Series", skip=3, na=na)
	r3g <- readODS::read_ods(f3, "Soil__moisture", skip=2, na=na)
	r4 <- readODS::read_ods(f4, "AZMET_data", skip=7, na=na)

	# FACE; irrigation and fertilizer by treatment
	r1a <- r1a[which(r1a[["R#"]] > 0), ]
	x <- merge(r1a[, c("TRNO", "R#", "DAYR", "LIWAH", "GWAH")], r1b[, c("TRNO", "Trt_name", "CO2_day")], by="TRNO")
	x <- merge(x, r1c, by="TRNO")
	x <- merge(x, aggregate(cbind(irrigation=IRVAL) ~ TRNO, r1e, sum), by="TRNO")
	x <- merge(x, aggregate(cbind(N=FEAMN) ~ TRNO, r1d, sum), by="TRNO")
	x <- merge(x, aggregate(cbind(date=as.character(FEDATE)) ~ TRNO, r1d, paste, collapse=";"), by="TRNO")

	d1 <- data.frame(
		trial_id = paste0("FACE_", x$DAYR),
		plot_id = paste0("FACE_", x$TRNO, "_", x[["R#"]]),
		rep = as.integer(x[["R#"]]),
		treatment = x$Trt_name,
		CO2_concentration = x$CO2_day,
		variety = x$Cultivar_ID,
		planting_date = as.character(x$PDATE),
		emergence_date = as.character(x$PLDOE),
		harvest_date = c("1989"="1989-09-18", "1990"="1990-09-18", "1991"="1991-09-17")[as.character(x$DAYR)],
		previous_crop = ifelse(x$DAYR == 1989, "none", "cotton"),
		plant_density = x$PLPOE * 10000,
		planting_depth = x$PLDP / 10,
		irrigation_method = "drip",
		irrigation_amount = x$irrigation,
		fertilizer_type = "UAN",
		fertilizer_date = x$date,
		N_fertilizer = x$N,
		P_fertilizer = 0,
		lint = x$LIWAH,
		seed = x$GWAH,
		soil_texture = "clay loam"
	)

	# AgIIS; irrigation and fertilizer by plot
	r2a <- r2a[which(r2a[["R#"]] > 0), ]
	r2d$plot <- paste0("AgIIS_", r2d$TRNO, "_", r2d[["R#"]])
	r2e$plot <- paste0("AgIIS_", r2e$TRNO, "_", r2e[["R#"]])
	x <- merge(r2a[, c("TRNO", "R#", "LIWAH", "GWAH")], r2b[, c("TRNO", "Trt_name")], by="TRNO")
	x <- merge(x, r2c, by="TRNO")
	x$plot <- paste0("AgIIS_", x$TRNO, "_", x[["R#"]])
	x <- merge(x, aggregate(cbind(irrigation=IRVAL) ~ plot, r2e, sum), by="plot")
	x <- merge(x, aggregate(cbind(N=FEAMN, P=FEAMP) ~ plot, r2d, sum), by="plot")
	x <- merge(x, aggregate(cbind(date=as.character(FEDATE)) ~ plot, r2d, paste, collapse=";"), by="plot")

	d2 <- data.frame(
		trial_id = "AgIIS_1999",
		plot_id = x$plot,
		rep = as.integer(x[["R#"]]),
		treatment = x$Trt_name,
		variety = "Deltapine 90b",
		planting_date = as.character(x$PDATE),
		emergence_date = as.character(x$PLDOE),
		flowering_date = "1999-07-08",
		harvest_date = "1999-11-12",
		previous_crop = "none",
		plant_density = x$PLPOE * 10000,
		seed_rate = x$PLWT,
		planting_depth = x$PLDP / 10,
		irrigation_method = "sprinkler by lateral move",
		irrigation_amount = x$irrigation,
		fertilizer_type = "DAP;UAN",
		fertilizer_date = x$date,
		N_fertilizer = x$N,
		P_fertilizer = x$P,
		lint = x$LIWAH,
		seed = x$GWAH,
		soil_texture = "sandy loam"
	)

	# FISE; irrigation and fertilizer by plot
	names(r3a)[1:4] <- names(r3d)[1:4] <- names(r3e)[1:4] <- c("TRNO", "trt", "plot", "date")
	names(r3e)[4:5] <- c("DOY", "date")
	r3a$id <- paste(r3a$TRNO, r3a$plot)
	r3d$id <- paste(r3d$TRNO, r3d$plot)
	r3e$id <- paste(r3e$TRNO, r3e$plot)
	x <- merge(r3a[, c("id", "TRNO", "trt", "plot", "date", "LIWAH", "GWAH")], r3c, by="TRNO")
	x <- merge(x, aggregate(cbind(irrigation=IRVAL) ~ id, r3e, sum), by="id")
	x <- merge(x, aggregate(cbind(N=FEAMN, P=FEAMP) ~ id, r3d, sum), by="id")
	x$year <- substr(x$date, 1, 4)
	# 2 ppm N in the water is 0.02 kg/ha for each mm
	x$N <- pmax(0, round(x$N - 0.02 * x$irrigation))

	d3 <- data.frame(
		trial_id = paste0("FISE_", x$year),
		plot_id = paste0("FISE_", x$plot),
		rep = as.integer(ave(x$plot, x$TRNO, FUN=rank)),
		treatment = x$trt,
		variety = "Deltapine 458B/RR",
		planting_date = as.character(x$PDATE),
		emergence_date = as.character(x$PLDOE),
		harvest_date = as.character(x$date),
		previous_crop = ifelse(x$year == "2002", "none", "cotton"),
		plant_density = x$PLPOE * 10000,
		seed_rate = x$PLWT,
		planting_depth = x$PLDP / 10,
		irrigation_method = "furrow",
		irrigation_amount = x$irrigation,
		# ammonium polyphosphate for all plots in 2002
		fertilizer_type = ifelse(x$year == "2002", ifelse(x$N > 40, "Ammonium polyphosphate;UAN", "Ammonium polyphosphate"), ifelse(x$N > 5, "UAN", "none")),
		N_fertilizer = x$N,
		P_fertilizer = x$P,
		lint = x$LIWAH,
		seed = x$GWAH,
		soil_texture = "sandy loam"
	)

	d <- carobiner::bindr(d1, d2, d3)
	d$record_id <- 1:nrow(d)
	d$yield <- d$lint + d$seed
	d$ginning_outturn <- 100 * d$lint / d$yield
	d$lint <- d$seed <- NULL
	d$crop <- "cotton"
	d$yield_part <- "bolls"
	d$yield_moisture <- 0
	d$row_spacing <- 102
	d$irrigated <- TRUE
	d$K_fertilizer <- 0
	d$fertilizer_used <- d$fertilizer_type != "none"
	d$country <- "United States"
	d$adm1 <- "Arizona"
	d$adm2 <- "Pinal"
	d$location <- "Maricopa"
	d$site <- "Maricopa Agricultural Center"
	d$longitude <- -111.9826
	d$latitude <- 33.0628
	d$elevation <- 361
	d$geo_from_source <- TRUE
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	# plant samples
	r1f$plot_id <- paste0("FACE_", r1f$TRNO, "_", r1f[["R#"]])
	r1f$trial_id <- paste0("FACE_", r1f$Year)
	r2f$plot_id <- paste0("AgIIS_", r2f$TRNO, "_", r2f[["R#"]])
	r2f$trial_id <- "AgIIS_1999"
	r3f$plot_id <- paste0("FISE_", r3f[[3]])
	r3f$Year <- substr(r3f$DATE, 1, 4)
	r3f$trial_id <- paste0("FISE_", r3f$Year)
	names(r3f)[names(r3f) == "StemBM"] <- "SWAD"
	v <- c("trial_id", "plot_id", "Year", "DOY", "CWAD", "SWAD", "LWAD", "PWAD", "LAID", "CHTD")
	x <- rbind(r1f[, v], r2f[, v], r3f[, v])
	growth <- data.frame(
		x[, c("trial_id", "plot_id")],
		date = as.character(as.Date(paste0(x$Year, "-01-01")) + round(as.numeric(x$DOY)) - 1),
		dmy_total = as.numeric(x$CWAD),
		dmy_stems = as.numeric(x$SWAD),
		dmy_leaves = as.numeric(x$LWAD),
		# squares and bolls
		dmy_storage = as.numeric(x$PWAD),
		LAI = as.numeric(x$LAID),
		# from m
		plant_height = as.numeric(x$CHTD) * 100
	)

	# height in FISE is about 1.5 m from emergence to harvest
	growth$plant_height[grep("FISE", growth$trial_id)] <- NA

	# soil moisture; the depth in the FACE names is that of the center of a 20 cm layer
	depth1 <- seq(20, 200, 20)
	depth2 <- seq(40, 280, 20)
	x <- aggregate(r1g[, paste0("SW", depth1)], list(plot_id = paste0("FACE_", r1g$TRNO, "_", r1g$Rep), date = as.character(r1g$Date)), mean, na.rm=TRUE)
	n <- nrow(x)
	water1 <- data.frame(
		trial_id = paste0("FACE_", substr(x$date, 1, 4)),
		plot_id = x$plot_id,
		date = x$date,
		depth_top = rep(depth1 - 10, each=n),
		depth_bottom = rep(depth1 + 10, each=n),
		soil_VWC = unlist(x[, paste0("SW", depth1)])
	)
	n <- nrow(r3g)
	water2 <- data.frame(
		trial_id = paste0("FISE_", r3g$Year),
		plot_id = paste0("FISE_", r3g$Plot),
		date = as.character(as.Date(paste0(r3g$Year, "-01-01")) + round(r3g$DOY) - 1),
		depth_top = rep(c(0, depth2 - 10), each=n),
		depth_bottom = rep(c(30, depth2 + 10), each=n),
		soil_VWC = unlist(r3g[, paste0("SW", c(15, depth2))])
	)
	water <- rbind(water1, water2)
	water <- water[!is.na(water$soil_VWC), ]

	long <- carobiner::bindr(growth, water)
	# only the plots; not the means
	long <- merge(long, d[, c("trial_id", "plot_id", "record_id")], by=c("trial_id", "plot_id"))
	long$trial_id <- long$plot_id <- NULL
	# impossible values: water content of zero or less, no height or leaf area while there are leaves
	long$soil_VWC[which(long$soil_VWC <= 0)] <- NA
	long$plant_height[which(long$plant_height == 0)] <- NA
	long$LAI[which(long$LAI == 0)] <- NA
	# the total does not include the leaves if these are missing
	long$dmy_total[is.na(long$dmy_leaves)] <- NA
	# bolls of 124 t/ha
	i <- which(long$dmy_storage > 50000)
	long$dmy_storage[i] <- long$dmy_total[i] <- NA
	# leaf area index of 14 with 1 t/ha of stems
	i <- which(long$LAI > 14)
	long$LAI[i] <- long$dmy_leaves[i] <- long$dmy_total[i] <- NA
	i <- rowSums(!is.na(long[, c("dmy_total", "dmy_stems", "dmy_leaves", "dmy_storage", "LAI", "plant_height", "soil_VWC")])) > 0
	long <- long[i, ]

	# soil profiles of the FACE field (Trix series), and the AgIIS and FISE fields (Casa Grande series)
	r1h <- r1h[!is.na(r1h$sllb), ]
	soil1 <- data.frame(
		trial_id = "FACE_1989",
		depth_top = c(0, r1h$sllb[-nrow(r1h)]),
		depth_bottom = r1h$sllb,
		soil_bd = r1h$slbdm,
		soil_SOC = r1h$sloc,
		soil_clay = r1h$SLCL,
		soil_silt = r1h$SLSL,
		soil_FC = r1h$sldul,
		soil_PWP = r1h$slll
	)
	soil2 <- data.frame(
		trial_id = rep(c("AgIIS_1999", "FISE_2002"), each=nrow(r2h)),
		depth_top = c(0, r2h$sllb[-nrow(r2h)]),
		depth_bottom = r2h$sllb,
		soil_bd = r2h$slbdm,
		soil_SOC = r2h$sloc,
		soil_clay = r2h$SLCL,
		soil_silt = r2h$SLSL,
		soil_pH = r2h$SLPHW,
		soil_CEC = r2h$SLCEC,
		soil_FC = r2h$sldul,
		soil_PWP = r2h$slll
	)
	long <- carobiner::bindr(long, soil1, soil2)

	# Daily weather
	r4 <- r4[!is.na(r4$DATE), ]
	wth <- data.frame(
		country = "United States",
		location = "Maricopa",
		longitude = -111.9826,
		latitude = 33.0628,
		elevation = 361,
		geo_from_source = TRUE,
		date = as.character(r4$DATE),
		# from MJ/m2/day
		srad = as.numeric(r4$SRAD) * 1000,
		tmax = as.numeric(r4$TMAX),
		tmin = as.numeric(r4$TMIN),
		prec = as.numeric(r4$RAIN),
		dewp = as.numeric(r4$DEWP),
		# from km/day
		wspd = as.numeric(r4$WIND) / 86.4,
		# from kPa
		vapr = as.numeric(r4$AVP) * 10
	)

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
