# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# fertilizer_type: zinc nitrate

carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Zacatecas.

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Zacatecas.
"

issues <- "
	Villanueva 2013: the P and K rates are blank in the source; it is not known if P and K were applied.
	La Joya: 400 kg/ha 'Plantifor' was applied; its composition is not known, so N, P and K in it are missing.
	It is not reported if the N rates include the N in DAP or Plantifor. N_fertilizer is the rate as reported.
	DAP at Cieneguillas (100 kg/ha) is taken as an amount of product, as it is for zinc nitrate (2 l/ha).
	It is not reported if the trials were on farm or on a station.
"

notes <- "
	Phenology stages are in the long table, with the NDVI on the same date.
	sampled_plot_area is the harvested area ('Plot size' in the data sheets); plot_area is from the Map sheets.
	plant_density is the population at harvest.
	Coordinates are for the municipality; geo_uncertainty is the distance to its farthest border (GADM 4.1).
	The N product is not reported; it is 'unknown' in fertilizer_type.
	Irrigation at Cieneguillas and La Joya (2017) was by drip, for 3 to 24 hours each time.
	In 2017 plot size and plant population are given as '-'; in 2013 there are no such columns.
	'Conservation agriculture' is coded as minimum tillage.
	Zinc nitrate (2 l/ha) was used at Cieneguillas; its Zn content is not reported.
	Growth stage 'R0' is as in the source; it is not a regular maize stage.
	Two NDVI dates of 2018 are text ('15-Aug-18', '23-Aug-18').
	MISSING: harvest_date.
	NOT PROCESSED: the field maps.
"

	uri <- "hdl:11529/10548714"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "N_fertilizer",
		response_vars = "yield;NDVI",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 95
	)

	f2013 <- ff[basename(ff) == "GreenSeeker Zacatecas 2013.xlsx"]
	f2017 <- ff[basename(ff) == "GreenSeeker Zacatecas 2017.xlsx"]
	f2018 <- ff[basename(ff) == "GreenSeeker Zacatecas 2018.xlsx"]

	r1 <- carobiner::read.excel.hdr(f2013, sheet="Data-Villanueva", hdr=1, skip=3)
	r2 <- carobiner::read.excel.hdr(f2013, sheet="Data-Cieneguillas", hdr=1, skip=3)
	r3 <- carobiner::read.excel.hdr(f2017, sheet="Data- La Joya", hdr=1, skip=3, na=c("", "-", "."))
	r4 <- carobiner::read.excel.hdr(f2018, sheet="Data-Zacatecas (La Joya)", hdr=1, skip=3)

	# daily weather
	r1w <- carobiner::read.excel(f2013, sheet="Wheather", range="C5:E116", fix_names=TRUE)
	r2w <- carobiner::read.excel(f2013, sheet="Wheather", range="I5:K98", fix_names=TRUE)
	r3w <- carobiner::read.excel(f2017, sheet="Wheather", range="C5:E158", fix_names=TRUE)
	r4w <- carobiner::read.excel(f2018, sheet="Wheather", range="C5:E176", fix_names=TRUE, na="-")

	d1 <- data.frame(
		record_id = 1:18,
		trial_id = "Villanueva 2013",
		location = "Villanueva",
		planting_date = "2013-05-22",
		irrigated = TRUE,
		irrigation_number = 2L,
		irrigation_dates = "2013-06-16;2013-08-03",
		variety = "Caimán",
		land_prep_method = "conventional",
		plot_id = paste(r1$Rep_, r1$Plot_, sep="-"),
		rep = r1$Rep_,
		treatment = paste0("N", r1$N.at.Planting_kg.ha),
		N_fertilizer = r1$N.at.Planting_kg.ha,
		plot_area = 60.8,
		plot_width = 6.08,
		row_spacing = 76,
		yield = r1$Yield.at.14pct.hum_kg.ha
	)

	d2 <- data.frame(
		record_id = 19:36,
		trial_id = "Cieneguillas 2013",
		location = "Cieneguillas",
		planting_date = "2013-07-01",
		irrigated = TRUE,
		irrigation_number = 3L,
		irrigation_dates = "2013-07-03;2013-08-07;2013-08-30",
		irrigation_method = "drip",
		variety = "Amarillo Tigre",
		land_prep_method = "minimum tillage",
		plot_id = paste(r2$Rep_, r2$Plot_, sep="-"),
		rep = r2$Rep_,
		treatment = paste0("N", r2$N.at.Planting_kg.ha),
		N_fertilizer = r2$N.at.Planting_kg.ha,
		P_fertilizer = 100 * 0.46 / 2.29,
		fertilizer_type = "DAP;zinc nitrate",
		plot_area = 60.0,
		yield = r2$Yield.at.14pct.hum_kg.ha
	)

	d3 <- data.frame(
		record_id = 37:54,
		trial_id = "La Joya 2017",
		location = "La Joya",
		planting_date = "2017-05-20",
		irrigated = TRUE,
		irrigation_number = 4L,
		irrigation_dates = "2017-06-03;2017-06-17;2017-07-01;2017-07-15",
		irrigation_method = "drip",
		variety = "RX717",
		land_prep_method = "minimum tillage",
		plot_id = paste(r3$Rep_, r3$Plot_, sep="-"),
		rep = r3$Rep_,
		treatment = paste0("N", r3$N.at.Planting_kg.ha),
		N_fertilizer = r3$N.at.Planting_kg.ha,
		plot_area = 60,
		plot_width = 6,
		row_spacing = 75,
		yield = r3$Yield.at.14pct.hum_kg.ha
	)

	d4 <- data.frame(
		record_id = 55:72,
		trial_id = "La Joya 2018",
		location = "La Joya",
		planting_date = "2018-06-07",
		irrigated = FALSE,
		variety = "RX717",
		land_prep_method = "minimum tillage",
		plot_id = paste(r4$Rep_, r4$Plot_, sep="-"),
		rep = r4$Rep_,
		treatment = paste0("N", r4$N.at.Planting_kg.ha),
		N_fertilizer = r4$N.at.Planting_kg.ha,
		plot_area = 60,
		plot_width = 6,
		row_spacing = 150,
		sampled_plot_area = r4$Plot.size_m.2,
		plant_density = r4$Harvest.Pop._plants.m.2 * 10000,
		yield = r4$Yield.at.14pct.hum_kg.ha
	)

	d <- carobiner::bindr(d1, d2, d3, d4)

	loc <- data.frame(
		location = c("Villanueva", "Cieneguillas", "La Joya"),
		adm2 = c("Villanueva", "Zacatecas", "Zacatecas"),
		longitude = c(-102.884, -102.668, -102.583),
		latitude = c(22.356, 22.757, 22.771),
		geo_uncertainty = c(42000, 20000, 20000),
		geo_from_source = FALSE,
		geo_source = "LLM memory"
	)
	stopifnot(d$location %in% loc$location)
	d <- merge(d, loc, by="location")
	d <- d[order(d$record_id), ]
	d$rep <- as.integer(d$rep)

	d$country <- "Mexico"
	d$adm1 <- "Zacatecas"
	d$crop <- "maize"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$drought <- FALSE
	d$plot_length <- 10
	d$yield_part <- "grain"
	# "Yield at 14% hum"
	d$yield_moisture <- 14

	# "N at Planting"
	d$N_splits <- as.integer(d$N_fertilizer > 0)

	# the N product is not reported
	i <- d$N_fertilizer > 0
	d$fertilizer_type[i] <- ifelse(is.na(d$fertilizer_type[i]), "unknown", paste0("unknown;", d$fertilizer_type[i]))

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
		date = c("2013-06-14", "2013-06-28", "2013-07-05", "2013-07-13", "2013-07-18", "2013-07-30", "2013-08-12"),
		growth_stage = c("V5", "V7", "V8", "V8-V9", "V9-V10", "V10-V11", "V14-V15")
	)
	dlong2 <- to_long(r2, d2$record_id,
		date = c("2013-07-25", "2013-08-03", "2013-08-13", "2013-08-24", "2013-08-30", "2013-09-07", "2013-09-12", "2013-09-23"),
		growth_stage = c("V3-V4", "V3-V4", "V6-V7", "V7", "V7-V8", "V10-V11", "V11-V12", "R0")
	)
	dlong3 <- to_long(r3, d3$record_id,
		date = c("2017-07-03", "2017-07-05", "2017-07-14", "2017-07-21", "2017-07-27", "2017-08-04", "2017-08-11", "2017-08-18"),
		growth_stage = c("V2", "V2", "V3-V4", "V5-V6", "V6-V7", "V7-V8", "R0-R1", "R1")
	)
	dlong4 <- to_long(r4, d4$record_id,
		date = c("2018-07-09", "2018-07-17", "2018-07-24", "2018-08-02", "2018-08-08", "2018-08-15", "2018-08-23", "2018-09-06"),
		growth_stage = c("V3", "V3-V4", "V5", "V5", "V6-V7", "V8-V9", "R1-R2", "R3")
	)

	dlong <- rbind(dlong1, dlong2, dlong3, dlong4)
	dlong <- dlong[!is.na(dlong$NDVI), ]

	wth1 <- data.frame(
		location = "Villanueva",
		station_name = "Zacatecas",
		date = as.character(as.Date(r1w$Date)),
		tmax = r1w$Temp.Max,
		tmin = r1w$Temp.min
	)

	wth2 <- data.frame(
		location = "Cieneguillas",
		date = as.character(as.Date(r2w$Date)),
		tmax = r2w$Temp.Max,
		tmin = r2w$Temp.min
	)

	wth3 <- data.frame(
		location = "La Joya",
		station_name = "Cieneguillas",
		date = as.character(as.Date(r3w$Date)),
		tmax = r3w$Temp.Max,
		tmin = r3w$Temp.min
	)

	wth4 <- data.frame(
		location = "La Joya",
		station_name = "Zacatecas (UA Agronomía)",
		date = as.character(as.Date(r4w$Date)),
		tmax = r4w$Temp.Max,
		tmin = r4w$Temp.min
	)

	wth <- carobiner::bindr(wth1, wth2, wth3, wth4)
	wth <- wth[!(is.na(wth$tmax) & is.na(wth$tmin)), ]
	wth <- merge(wth, loc, by="location")
	wth$country <- "Mexico"
	wth$adm1 <- "Zacatecas"

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues=issues, notes=notes)
}
