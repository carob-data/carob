# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Oaxaca.

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Oaxaca.
"

issues <- "
	P and K rates (60 kg/ha 'super fosfato triple', 60 kg/ha KCl) are assumed to be P2O5 and K2O, not product.
	That is how the same rates are reported for these sites in hdl_11529_10548723.
	The P and K rates of Zaachila are left blank in the source; 60 kg/ha of P2O5 and K2O are from hdl_11529_10548723.
	In Zaachila, treatments 1 (N50) and 6 (N300) in rep 3 had to be replanted; the date is not reported.
	The plant densities in 2013 have a single value per site (50000 or 62500), so they may be the target.
	It is not reported if the trials were on farm or on a station.
"

notes <- "
	Phenology stages are in the long table, with the NDVI on the same date.
	sampled_plot_area is the harvested area ('Plot size' in the data sheets); plot_area is from the Map sheets.
	plant_density is the population at harvest.
	Coordinates are for the municipality; geo_uncertainty is the distance to its farthest border (GADM 4.1).
	The N product is not reported; it is 'unknown' in fertilizer_type.
	'Santa Catarina Quiane' had a randomized design according to the Variable Description sheet; the other sites RCBD.
	Treatment 8 of 2013 had no P and K; it had no N, or 160 kg N/ha (Sinaxtla and Zaachila).
	The letter O in the NDVI value 'O.81030' (Sinaxtla 2012) was read as zero.
	Weather for Ayoquezco, Quiané and Zaachila in 2013 is from the same station (Ciénega de Zimatlán).
	MISSING: harvest_date.
	NOT PROCESSED: the field maps.
"

	uri <- "hdl:11529/10548679"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "yield;NDVI",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 95
	)

	f2012 <- ff[basename(ff) == "GreenSeeker-Oaxaca 2012.xlsx"]
	f2013 <- ff[basename(ff) == "GreenSeeker-Oaxaca 2013.xlsx"]

	r1 <- carobiner::read.excel.hdr(f2012, sheet="Data-Huixtepec", hdr=1, skip=6)
	r2 <- carobiner::read.excel.hdr(f2012, sheet="Data- San Andres Sinaxtla", hdr=1, skip=3)
	r3 <- carobiner::read.excel.hdr(f2013, sheet="Data-Ayoquezco de Aldama", hdr=1, skip=2)
	r4 <- carobiner::read.excel.hdr(f2013, sheet="Data-Chocani,Tejupan", hdr=1, skip=3)
	r5 <- carobiner::read.excel.hdr(f2013, sheet="Data-Santa Catarina Quiane", hdr=1, skip=2)
	r6 <- carobiner::read.excel.hdr(f2013, sheet="Data-San Andrés Sinaxtla", hdr=1, skip=2)
	r7 <- carobiner::read.excel.hdr(f2013, sheet="Data-Zaachila", hdr=1, skip=2)

	# daily weather
	r1w <- carobiner::read.excel(f2012, sheet="Wheather", range="B5:E156", fix_names=TRUE)
	r2w <- carobiner::read.excel(f2012, sheet="Wheather", range="H5:K171", fix_names=TRUE)
	r3w <- carobiner::read.excel(f2013, sheet="Wheather", range="B5:D173", fix_names=TRUE)
	r4w <- carobiner::read.excel(f2013, sheet="Wheather", range="B5:D173", fix_names=TRUE)
	r5w <- carobiner::read.excel(f2013, sheet="Wheather", range="B5:D173", fix_names=TRUE)
	r6w <- carobiner::read.excel(f2013, sheet="Wheather", range="H5:J174", fix_names=TRUE)
	r7w <- carobiner::read.excel(f2013, sheet="Wheather", range="M5:O168", fix_names=TRUE)

	d1 <- data.frame(
		record_id = 1:24,
		trial_id = "San Pablo Huixtepec 2012",
		location = "San Pablo Huixtepec",
		planting_date = "2012-07-27",
		irrigated = FALSE,
		variety = "local criollo",
		plot_id = paste(r1$Rep_, r1$Plot_, sep="-"),
		rep = r1$Rep_,
		treatment = paste0("N", r1$N.at.Planting_kg.ha),
		N_fertilizer = r1$N.at.Planting_kg.ha,
		P_fertilizer = 40 / 2.29,
		K_fertilizer = 30 / 1.2051,
		plot_area = 72.0,
		plot_length = 12,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r1$Plot.size_m.2,
		plant_density = r1$Harvest.Pop._plants.m.2 * 10000,
		yield = r1$Yield.at.14pct.hum_kg.ha
	)

	d2 <- data.frame(
		record_id = 25:48,
		trial_id = "San Andrés Sinaxtla 2012",
		location = "San Andrés Sinaxtla",
		planting_date = "2012-07-05",
		irrigated = FALSE,
		variety = "local criollo",
		plot_id = paste(r2$Rep_, r2$Plot_, sep="-"),
		rep = r2$Rep_,
		treatment = paste0("N", r2$N.at.Planting_kg.ha),
		N_fertilizer = r2$N.at.Planting_kg.ha,
		P_fertilizer = 40 / 2.29,
		K_fertilizer = 30 / 1.2051,
		plot_area = 72.0,
		plot_length = 12,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r2$Plot.size_m.2,
		plant_density = r2$Harvest.Pop._plants.m.2 * 10000,
		yield = r2$Yield.at.14pct.hum_kg.ha
	)

	d3 <- data.frame(
		record_id = 49:72,
		trial_id = "Ayoquezco 2013",
		location = "Ayoquezco de Aldama",
		planting_date = "2013-06-25",
		irrigated = FALSE,
		variety = "local criollo",
		plot_id = paste(r3$Rep_, r3$Plot_, sep="-"),
		rep = r3$Rep_,
		treatment = paste0("N", r3$N.at.Planting_kg.ha, ifelse(r3$TRT_ == 8, "P0K0", "")),
		N_fertilizer = r3$N.at.Planting_kg.ha,
		P_fertilizer = ifelse(r3$TRT_ == 8, 0, 60 / 2.29),
		K_fertilizer = ifelse(r3$TRT_ == 8, 0, 60 / 1.2051),
		sampled_plot_area = r3$Plot.size_m.2,
		plant_density = r3$Harvest.Pop._plants.m.2,
		yield = r3$Yield.at.14pct.hum_kg.ha
	)

	d4 <- data.frame(
		record_id = 73:96,
		trial_id = "Chocani 2013",
		location = "Chocani",
		planting_date = "2013-07-16",
		irrigated = FALSE,
		variety = "local criollo",
		plot_id = paste(r4$Rep_, r4$Plot_, sep="-"),
		rep = r4$Rep_,
		treatment = paste0("N", r4$N.at.Planting_kg.ha, ifelse(r4$TRT_ == 8, "P0K0", "")),
		N_fertilizer = r4$N.at.Planting_kg.ha,
		P_fertilizer = ifelse(r4$TRT_ == 8, 0, 60 / 2.29),
		K_fertilizer = ifelse(r4$TRT_ == 8, 0, 60 / 1.2051),
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r4$Plot.size_m.2,
		yield = r4$Yield.at.14pct.hum_kg.ha
	)

	d5 <- data.frame(
		record_id = 97:120,
		trial_id = "Santa Catarina Quiané 2013",
		location = "Santa Catarina Quiané",
		planting_date = "2013-06-19",
		irrigated = FALSE,
		variety = "Ocelote",
		plot_id = paste(r5$Rep_, r5$Plot_, sep="-"),
		rep = r5$Rep_,
		treatment = paste0("N", r5$N.at.Planting_kg.ha, ifelse(r5$TRT_ == 8, "P0K0", "")),
		N_fertilizer = r5$N.at.Planting_kg.ha,
		P_fertilizer = ifelse(r5$TRT_ == 8, 0, 60 / 2.29),
		K_fertilizer = ifelse(r5$TRT_ == 8, 0, 60 / 1.2051),
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r5$Plot.size_m.2,
		yield = r5$Yield.at.14pct.hum_kg.ha
	)

	d6 <- data.frame(
		record_id = 121:144,
		trial_id = "San Andrés Sinaxtla 2013",
		location = "San Andrés Sinaxtla",
		planting_date = "2013-06-21",
		irrigated = TRUE,
		irrigation_number = 2,
		irrigation_dates = "2013-06-21;2013-08-03",
		variety = "Ocelote",
		plot_id = paste(r6$Rep_, r6$Plot_, sep="-"),
		rep = r6$Rep_,
		treatment = paste0("N", r6$N.at.Planting_kg.ha, ifelse(r6$TRT_ == 8, "P0K0", "")),
		N_fertilizer = r6$N.at.Planting_kg.ha,
		P_fertilizer = ifelse(r6$TRT_ == 8, 0, 60 / 2.29),
		K_fertilizer = ifelse(r6$TRT_ == 8, 0, 60 / 1.2051),
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r6$Plot.size_m.2,
		plant_density = r6$Harvest.Pop._plants.m.2 * 10000,
		yield = r6$Yield.at.14pct.hum_kg.ha
	)

	d7 <- data.frame(
		record_id = 145:168,
		trial_id = "Zaachila 2013",
		location = "Zaachila",
		planting_date = "2013-06-16",
		irrigated = TRUE,
		irrigation_number = 2,
		irrigation_dates = "2013-07-31;2013-08-17",
		variety = "Ocelote",
		plot_id = paste(r7$Rep_, r7$Plot_, sep="-"),
		rep = r7$Rep_,
		treatment = paste0("N", r7$N.at.Planting_kg.ha, ifelse(r7$TRT_ == 8, "P0K0", "")),
		N_fertilizer = r7$N.at.Planting_kg.ha,
		P_fertilizer = ifelse(r7$TRT_ == 8, 0, 60 / 2.29),
		K_fertilizer = ifelse(r7$TRT_ == 8, 0, 60 / 1.2051),
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r7$Plot.size_m.2,
		plant_density = r7$Harvest.Pop._plants.m.2 * 10000,
		yield = r7$Yield.at.14pct.hum_kg.ha
	)

	d <- carobiner::bindr(d1, d2, d3, d4, d5, d6, d7)

	loc <- data.frame(
		location = c("San Pablo Huixtepec", "San Andrés Sinaxtla", "Ayoquezco de Aldama", "Chocani", "Santa Catarina Quiané", "Zaachila"),
		adm2 = c("San Pablo Huixtepec", "San Andrés Sinaxtla", "Ayoquezco de Aldama", "Villa Tejúpam de la Unión", "Santa Catarina Quiané", "Villa de Zaachila"),
		longitude = c(-96.783, -97.284, -96.8431, -97.5024, -96.7412, -96.75),
		latitude = c(16.826, 17.468, 16.6842, 17.6658, 16.8817, 16.95),
		geo_uncertainty = c(8000, 7000, 12000, 5000, 5000, 12000),
		geo_from_source = FALSE,
		geo_source = c("LLM memory", "LLM memory", "GeoNames", "GeoNames", "GeoNames", "LLM memory")
	)
	stopifnot(d$location %in% loc$location)
	d <- merge(d, loc, by="location")
	d <- d[order(d$record_id), ]
	d$rep <- as.integer(d$rep)

	d$country <- "Mexico"
	d$adm1 <- "Oaxaca"
	d$crop <- "maize"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$land_prep_method <- "conventional"
	d$drought <- FALSE
	d$yield_part <- "grain"
	# "Yield at 14% hum"
	d$yield_moisture <- 14

	# the N product is not reported
	d$fertilizer_type <- ifelse(d$P_fertilizer > 0, "TSP;KCl", "none")
	d$fertilizer_type <- ifelse(d$N_fertilizer > 0, paste0("unknown;", d$fertilizer_type), d$fertilizer_type)
	d$fertilizer_type <- gsub(";none", "", d$fertilizer_type)

	# NDVI in long format, with the date and growth stage of each NDVI column
	to_long <- function(r, record_id, date, growth_stage) {
		x <- r[, grep("NDVI", names(r))]
		stopifnot(ncol(x) == length(date), length(date) == length(growth_stage))
		data.frame(
			record_id = rep(record_id, ncol(x)),
			date = rep(date, each=nrow(x)),
			growth_stage = rep(growth_stage, each=nrow(x)),
			NDVI = as.numeric(unlist(x, use.names=FALSE))
		)
	}

	dlong1 <- to_long(r1, d1$record_id,
		date = c("2012-08-28", "2012-09-04", "2012-09-14", "2012-09-20", "2012-09-29"),
		growth_stage = c("V4-V5", "V5-V6", "V6-V7", "V7-V8", "VT")
	)
	# one value has the letter O instead of a zero: "O.81030"
	dlong2 <- to_long(transform(r2, NDVI_41157 = gsub("O", "0", NDVI_41157)), d2$record_id,
		date = c("2012-08-13", "2012-08-28", "2012-09-05", "2012-09-22", "2012-09-30"),
		growth_stage = c("V4-V5", "V5-V6", "V6-V7", "V8-V9", "R1")
	)
	dlong3 <- to_long(r3, d3$record_id,
		date = c("2013-08-02", "2013-08-06", "2013-08-17", "2013-08-23"),
		growth_stage = c("V5", "V6", "V7", "V8")
	)
	dlong4 <- to_long(r4, d4$record_id,
		date = c("2013-08-24", "2013-09-08", "2013-09-16", "2013-09-24", "2013-10-05"),
		growth_stage = c("V4", "V6", "V7", "V8", "V9-V10")
	)
	dlong5 <- to_long(r5, d5$record_id,
		date = c("2013-07-22", "2013-07-30", "2013-08-06", "2013-08-23"),
		growth_stage = c("V4", "V5", "V6", "V8")
	)
	dlong6 <- to_long(r6, d6$record_id,
		date = c("2013-07-12", "2013-07-20", "2013-07-31", "2013-08-07", "2013-08-13"),
		growth_stage = c("V4", "V5", "V7", "V8", "V9")
	)
	dlong7 <- to_long(r7, d7$record_id,
		date = c("2013-07-24", "2013-07-29", "2013-08-06", "2013-08-15", "2013-08-23"),
		growth_stage = c("V4", "V4-V5", "V6", "V7", "V8")
	)

	dlong <- rbind(dlong1, dlong2, dlong3, dlong4, dlong5, dlong6, dlong7)
	dlong <- dlong[!is.na(dlong$NDVI), ]

	wth1 <- data.frame(
		location = "San Pablo Huixtepec",
		date = as.character(as.Date(r1w$Dia)),
		tmax = r1w$T.Max,
		tmin = r1w$T.Min,
		prec = r1w$Lluvia.mm
	)

	wth2 <- data.frame(
		location = "San Andrés Sinaxtla",
		date = as.character(as.Date(r2w$Day)),
		tmax = r2w$T.Max,
		tmin = r2w$T.Min,
		prec = r2w$Rain.mm
	)

	wth3 <- data.frame(
		location = "Ayoquezco de Aldama",
		station_name = "Ciénega de Zimatlán",
		date = as.character(as.Date(r3w$Date)),
		tmax = r3w$T.Max,
		tmin = r3w$T.Min
	)

	wth4 <- data.frame(
		location = "Santa Catarina Quiané",
		station_name = "Ciénega de Zimatlán",
		date = as.character(as.Date(r4w$Date)),
		tmax = r4w$T.Max,
		tmin = r4w$T.Min
	)

	wth5 <- data.frame(
		location = "Zaachila",
		station_name = "Ciénega de Zimatlán",
		date = as.character(as.Date(r5w$Date)),
		tmax = r5w$T.Max,
		tmin = r5w$T.Min
	)

	wth6 <- data.frame(
		location = "Chocani",
		station_name = "Tamazulapan del Progreso",
		date = as.character(as.Date(r6w$Date)),
		tmax = r6w$T.MAX,
		tmin = r6w$T.MIN
	)

	wth7 <- data.frame(
		location = "San Andrés Sinaxtla",
		date = as.character(as.Date(r7w$Date)),
		tmax = r7w$T.MAX,
		tmin = r7w$T.MIN
	)

	wth <- carobiner::bindr(wth1, wth2, wth3, wth4, wth5, wth6, wth7)
	wth <- wth[!(is.na(wth$tmax) & is.na(wth$tmin)), ]
	wth <- merge(wth, loc, by="location")
	wth$country <- "Mexico"
	wth$adm1 <- "Oaxaca"

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues=issues, notes=notes)
}
