# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Campeche.

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Campeche.
"

issues <- "
	The rates of TSP and DAP are taken as amounts of product: 27 kg N/ha is the N in 150 kg/ha DAP.
	The N rates are therefore assumed to include the N in DAP.
	For 2017 and 2019 the DAP is assumed: N rates are as in 2016 and TSP was only used in treatment 1.
	The P rate does not depend on this, because TSP and DAP have the same P content (46% P2O5).
	The amount of KCl (90 and 150 kg/ha in 2017) is also taken as product; K was not reported for the other trials.
	Pocyaxum 2017: the dates of NDVI readings 3 and 4 are repeated for 5 and 6; the last two were left out.
	It is not reported if the trials were on farm or on a station.
"

notes <- "
	Phenology stages are in the long table, with the NDVI on the same date.
	sampled_plot_area is the harvested area ('Plot size' in the data sheets); plot_area is from the Map sheets.
	plant_density is the population at harvest.
	Coordinates are for the municipality or village; geo_uncertainty is from the borders in GADM 4.1.
	The N product is not reported; it is 'unknown' in fertilizer_type. DAP and TSP are included.
	Dates '7/30/16' (Nuevo Progreso) and '18/102016' (Calkiní) are 2016-09-30 and 2016-10-18.
	NDVI date 2019-09-27 is 2019-08-27; it is between 2019-08-14 (V7) and 2019-09-05 (VT).
	Plant counts of Calkiní and Pocyaxum 2016 (20 to 27) were not used; the area they refer to is not clear.
	Harvested area of 60.8 m2 (Nuevo Progreso 2017) is the area of a full plot; it was not used, nor the plant count.
	Weather is from Hopelchén; the station is not named.
	MISSING: harvest_date.
	NOT PROCESSED: the field maps.
"

	uri <- "hdl:11529/10548684"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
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

	f2016 <- ff[basename(ff) == "GreenSeeker Campeche 2016.xlsx"]
	f2017 <- ff[basename(ff) == "GreenSeeker Campeche 2017.xlsx"]
	f2019 <- ff[basename(ff) == "GreenSeeker Campeche 2019.xlsx"]

	r1 <- carobiner::read.excel.hdr(f2016, sheet="Data-Hopelchén", hdr=1, skip=3)
	r2 <- carobiner::read.excel.hdr(f2016, sheet="Data-Calkiní ", hdr=1, skip=3)
	r3 <- carobiner::read.excel.hdr(f2016, sheet="Data-Hopelchén-Nuevo Progreso", hdr=1, skip=3)
	r4 <- carobiner::read.excel.hdr(f2016, sheet="Data-Pocyaxum", hdr=1, skip=3)
	r5 <- carobiner::read.excel.hdr(f2017, sheet="Data-Hopelchén", hdr=1, skip=3)
	r6 <- carobiner::read.excel.hdr(f2017, sheet="Data-Nuevo Progreso (Hopelchén)", hdr=1, skip=6)
	r7 <- carobiner::read.excel.hdr(f2017, sheet="Data-Nohacal ", hdr=1, skip=3)
	r8 <- carobiner::read.excel.hdr(f2017, sheet="Data-Pocyaxum", hdr=1, skip=2)
	r9 <- carobiner::read.excel.hdr(f2019, sheet="Data-Hopelchén", hdr=1, skip=6)

	# daily weather
	r1w <- carobiner::read.excel(f2016, sheet="Wheather", range="C4:E149", fix_names=TRUE)
	r2w <- carobiner::read.excel(f2017, sheet="Wheather", range="C4:E65", fix_names=TRUE)
	r3w <- carobiner::read.excel(f2019, sheet="Wheather", range="C4:E137", fix_names=TRUE)

	d1 <- data.frame(
		record_id = 1:21,
		trial_id = "Hopelchén 2016",
		location = "Hopelchén",
		planting_date = "2016-08-09",
		variety = "P4082W",
		drought = FALSE,
		plot_id = paste(r1$Rep_, r1$Plot_, sep="-"),
		rep = r1$Rep_,
		treatment = paste0("N", r1$N.at.Planting_kg.ha),
		N_fertilizer = r1$N.at.Planting_kg.ha,
		P_fertilizer = 150 * 0.46 / 2.29,
		plot_area = 68.8,
		plot_length = 10,
		plot_width = 6.88,
		row_spacing = 86,
		sampled_plot_area = r1$Plot.size_m.2,
		plant_density = r1$Harvest.Pop._plants.m.2 * 10000,
		yield = r1$Yield.at.14pct.hum_kg.ha
	)

	d2 <- data.frame(
		record_id = 22:42,
		trial_id = "Calkiní 2016",
		location = "Calkiní",
		planting_date = "2016-09-02",
		variety = "HS23",
		drought = FALSE,
		plot_id = paste(r2$Rep_, r2$Plot_, sep="-"),
		rep = r2$Rep_,
		treatment = paste0("N", r2$N.at.Planting_kg.ha),
		N_fertilizer = r2$N.at.Planting_kg.ha,
		P_fertilizer = 92 * 0.46 / 2.29,
		plot_area = 76.8,
		plot_length = 12,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r2$Plot.size_m.2,
		yield = r2$Yield.at.14pct.hum_kg.ha
	)

	d3 <- data.frame(
		record_id = 43:63,
		trial_id = "Nuevo Progreso 2016",
		location = "Hopelchén",
		site = "Nuevo Progreso",
		planting_date = "2016-08-27",
		variety = "P3966W",
		drought = FALSE,
		plot_id = paste(r3$Rep_, r3$Plot_, sep="-"),
		rep = r3$Rep_,
		treatment = paste0("N", r3$N.at.Planting_kg.ha),
		N_fertilizer = r3$N.at.Planting_kg.ha,
		P_fertilizer = 150 * 0.46 / 2.29,
		plot_area = 60.8,
		plot_length = 10,
		plot_width = 6.08,
		row_spacing = 76,
		sampled_plot_area = r3$Plot.size_m.2,
		plant_density = r3$Harvest.Pop._plants.m.2 * 10000,
		yield = r3$Yield.at.14pct.hum_kg.ha
	)

	d4 <- data.frame(
		record_id = 64:84,
		trial_id = "Pocyaxum 2016",
		location = "Pocyaxum",
		planting_date = "2016-08-19",
		variety = "30F32",
		drought = TRUE,
		plot_id = paste(r4$Rep_, r4$Plot_, sep="-"),
		rep = r4$Rep_,
		treatment = paste0("N", r4$N.at.Planting_kg.ha),
		N_fertilizer = r4$N.at.Planting_kg.ha,
		P_fertilizer = 92 * 0.46 / 2.29,
		plot_area = 76.8,
		plot_length = 12,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r4$Plot.size_m.2,
		yield = r4$Yield.at.14pct.hum_kg.ha
	)

	d5 <- data.frame(
		record_id = 85:105,
		trial_id = "Hopelchén 2017",
		location = "Hopelchén",
		planting_date = "2017-06-29",
		variety = "P4082W",
		drought = FALSE,
		plot_id = paste(r5$Rep_, r5$Plot_, sep="-"),
		rep = r5$Rep_,
		treatment = paste0("N", r5$N.at.Planting_kg.ha),
		N_fertilizer = r5$N.at.Planting_kg.ha,
		P_fertilizer = 150 * 0.46 / 2.29,
		K_fertilizer = 150 * 0.6 / 1.2051,
		plot_area = 60.8,
		plot_length = 10,
		plot_width = 6.08,
		row_spacing = 76,
		sampled_plot_area = r5$Plot.size_m.2,
		plant_density = 10000 * r5$Harvest.Pop._plants.m.2 / r5$Plot.size_m.2,
		yield = r5$Yield.at.14pct.hum_kg.ha
	)

	d6 <- data.frame(
		record_id = 106:126,
		trial_id = "Nuevo Progreso 2017",
		location = "Hopelchén",
		site = "Nuevo Progreso",
		planting_date = "2017-07-11",
		variety = "P4082W",
		drought = FALSE,
		plot_id = paste(r6$Rep_, r6$Plot_, sep="-"),
		rep = r6$Rep_,
		treatment = paste0("N", r6$N.at.Planting_kg.ha),
		N_fertilizer = r6$N.at.Planting_kg.ha,
		P_fertilizer = 150 * 0.46 / 2.29,
		K_fertilizer = 150 * 0.6 / 1.2051,
		plot_area = 68.8,
		plot_length = 10,
		plot_width = 6.88,
		row_spacing = 86,
		yield = r6$Yield.at.14pct.hum_kg.ha
	)

	d7 <- data.frame(
		record_id = 127:147,
		trial_id = "Nohacal 2017",
		location = "Nohacal",
		planting_date = "2017-07-13",
		variety = "Zarco Elotero",
		drought = FALSE,
		plot_id = paste(r7$Rep_, r7$Plot_, sep="-"),
		rep = r7$Rep_,
		treatment = paste0("N", r7$N.at.Planting_kg.ha),
		N_fertilizer = r7$N.at.Planting_kg.ha,
		P_fertilizer = 90 * 0.46 / 2.29,
		K_fertilizer = 90 * 0.6 / 1.2051,
		plot_area = 76.8,
		plot_length = 12,
		plot_width = 6.4,
		row_spacing = 80,
		yield = r7$Yield.at.14pct.hum_kg.ha
	)

	d8 <- data.frame(
		record_id = 148:168,
		trial_id = "Pocyaxum 2017",
		location = "Pocyaxum",
		planting_date = "2017-07-30",
		variety = "30F96",
		drought = FALSE,
		plot_id = paste(r8$Rep_, r8$Plot_, sep="-"),
		rep = r8$Rep_,
		treatment = paste0("N", r8$N.at.Planting_kg.ha),
		N_fertilizer = r8$N.at.Planting_kg.ha,
		P_fertilizer = 92 * 0.46 / 2.29,
		plot_area = 76.8,
		plot_length = 12,
		plot_width = 6.4,
		row_spacing = 80,
		yield = r8$Yield.at.14pct.hum_kg.ha
	)

	d9 <- data.frame(
		record_id = 169:189,
		trial_id = "Hopelchén 2019",
		location = "Hopelchén",
		planting_date = "2019-07-08",
		variety = "P4082W",
		drought = FALSE,
		plot_id = paste(r9$Rep_, r9$Plot_, sep="-"),
		rep = r9$Rep_,
		treatment = paste0("N", r9$N.at.Planting_kg.ha),
		N_fertilizer = r9$N.at.Planting_kg.ha,
		P_fertilizer = 150 * 0.46 / 2.29,
		plot_area = 68.8,
		plot_length = 10,
		plot_width = 6.88,
		row_spacing = 86,
		sampled_plot_area = r9$Plot.size_m.2,
		plant_density = r9$Harvest.Pop._plants.m.2,
		yield = r9$Yield.at.14pct.hum_kg.ha
	)

	d <- carobiner::bindr(d1, d2, d3, d4, d5, d6, d7, d8, d9)

	loc <- data.frame(
		location = c("Hopelchén", "Calkiní", "Pocyaxum", "Nohacal"),
		adm2 = c("Hopelchén", "Calkiní", "Campeche", "Campeche"),
		longitude = c(-89.845, -90.052, -90.354, -90.391),
		latitude = c(19.745, 20.371, 19.74, 19.776),
		geo_uncertainty = c(121000, 64000, 10000, 10000),
		geo_from_source = FALSE,
		geo_source = "LLM memory"
	)
	stopifnot(d$location %in% loc$location)
	d <- merge(d, loc, by="location")
	d <- d[order(d$record_id), ]
	d$rep <- as.integer(d$rep)

	d$country <- "Mexico"
	d$adm1 <- "Campeche"
	d$crop <- "maize"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	d$land_prep_method <- "conventional"
	d$yield_part <- "grain"
	# "Yield at 14% hum"
	d$yield_moisture <- 14

	# P from TSP in treatment 1 (without N) and from DAP in the other treatments; other N products are not reported
	d$fertilizer_type <- ifelse(d$N_fertilizer == 0, "TSP", ifelse(d$N_fertilizer == 27, "DAP", "DAP;unknown"))
	d$fertilizer_type <- ifelse(is.na(d$K_fertilizer), d$fertilizer_type, paste0(d$fertilizer_type, ";KCl"))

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
		date = c("2016-08-23", "2016-09-02", "2016-09-09", "2016-09-16", "2016-09-22", "2016-09-26", "2016-09-29"),
		growth_stage = c("V3", "V5", "V7", "V9", "V11", "V12", "V13")
	)
	dlong2 <- to_long(r2, d2$record_id,
		date = c("2016-09-22", "2016-09-29", "2016-10-04", "2016-10-11", "2016-10-18", "2016-10-25"),
		growth_stage = c("V3", "V3-V4", "V4-V5", "V5-V6", "V7-V8", "V8-V9")
	)
	dlong3 <- to_long(r3, d3$record_id,
		date = c("2016-09-15", "2016-09-20", "2016-09-27", "2016-09-30", "2016-10-04", "2016-10-10", "2016-10-13"),
		growth_stage = c("V3", "V5", "V7", "V8", "V9", "V11", "V13")
	)
	dlong4 <- to_long(r4, d4$record_id,
		date = c("2016-09-24", "2016-09-29", "2016-10-05", "2016-10-12", "2016-10-17"),
		growth_stage = c("V3-V4", "V4-V5", "V5-V7", "V7-V9", "V10-V11")
	)
	dlong5 <- to_long(r5, d5$record_id,
		date = c("2017-07-14", "2017-07-24", "2017-07-31", "2017-08-07", "2017-08-13"),
		growth_stage = c("V3", "V5", "V7", "V9", "V11")
	)
	dlong6 <- to_long(r6, d6$record_id,
		date = c("2017-07-25", "2017-08-04", "2017-08-11", "2017-08-18", "2017-08-24"),
		growth_stage = c("V3", "V5", "V7", "V9", "V11")
	)
	dlong7 <- to_long(r7, d7$record_id,
		date = c("2017-08-02", "2017-08-09", "2017-08-14", "2017-08-18", "2017-08-21", "2017-08-30"),
		growth_stage = c("V2-V3", "V3-V4", "V4", "V5", "V7-V8", "V11-V12")
	)
	# the last two columns have the same dates as the two before
	dlong8 <- to_long(r8, d8$record_id,
		date = c("2017-08-14", "2017-08-18", "2017-08-21", "2017-08-30", NA, NA),
		growth_stage = c("V3", "V3-V4", "V4", "V5", NA, NA)
	)
	dlong9 <- to_long(r9, d9$record_id,
		date = c("2019-07-16", "2019-07-29", "2019-08-14", "2019-08-27", "2019-09-05"),
		growth_stage = c("V3", "V5", "V7", "V9", "VT")
	)

	dlong <- rbind(dlong1, dlong2, dlong3, dlong4, dlong5, dlong6, dlong7, dlong8, dlong9)
	dlong <- dlong[!is.na(dlong$NDVI) & !is.na(dlong$date), ]

	wth1 <- data.frame(
		location = "Hopelchén",
		date = as.character(as.Date(r1w$Date)),
		tmax = r1w$Temp.Max,
		tmin = r1w$Temp.min
	)

	wth2 <- data.frame(
		location = "Hopelchén",
		date = as.character(as.Date(r2w$Date)),
		tmax = r2w$Temp.Max,
		tmin = r2w$Temp.min
	)

	wth3 <- data.frame(
		location = "Hopelchén",
		date = as.character(as.Date(r3w$Date)),
		tmax = r3w$Temp.Max,
		tmin = r3w$Temp.min
	)

	wth <- carobiner::bindr(wth1, wth2, wth3)
	wth <- wth[!(is.na(wth$tmax) & is.na(wth$tmin)), ]
	wth <- merge(wth, loc, by="location")
	wth$country <- "Mexico"
	wth$adm1 <- "Campeche"

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues=issues, notes=notes)
}
