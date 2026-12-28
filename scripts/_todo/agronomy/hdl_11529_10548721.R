# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Quintana Roo.

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Quintana Roo.
"

issues <- "
	All N was applied after planting; the dates and the number of doses are not reported (N_splits is missing).
	Treatment 8 (60 kg N/ha) could be the GreenSeeker plot; no second dose is reported.
	The plant population (5.5 per m2) is the same for all plots.
	It is not reported how the two trials (1 and 2) differ; they have the same dates and variety.
	It is not reported if the trials were on farm or on a station.
"

notes <- "
	Phenology stages are in the long table, with the NDVI on the same date.
	sampled_plot_area is the harvested area ('Plot size' in the data sheets); plot_area is from the Map sheet.
	The N product is not reported; it is 'unknown' in fertilizer_type.
	plant_density is the population at harvest.
	Coordinates are for the municipality; geo_uncertainty is the distance to its farthest border (GADM 4.1).
	The NDVI date '26/08/203' of trial 1 is 2013-08-26.
	MISSING: harvest_date.
	NOT PROCESSED: the field map.
"

	uri <- "hdl:11529/10548721"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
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

	f <- ff[basename(ff) == "GreenSeeker-Q.Roo 2013.xlsx"]

	r1 <- carobiner::read.excel.hdr(f, sheet="Data-Othón P. Blanco (1)", hdr=1, skip=3)
	r2 <- carobiner::read.excel.hdr(f, sheet="Data-Othón P. Blanco (2)", hdr=1, skip=3)

	# daily weather
	r1w <- carobiner::read.excel(f, sheet="Wheather", range="C5:E65", fix_names=TRUE)

	d1 <- data.frame(
		record_id = 1:24,
		trial_id = "Othón P. Blanco (1) 2013",
		location = "Othón P. Blanco",
		planting_date = "2013-06-20",
		irrigated = FALSE,
		variety = "VS-536",
		land_prep_method = "conventional",
		plot_id = paste(r1$Rep_, r1$Plot_, sep="-"),
		rep = match(r1$Rep_, c("I", "II", "III")),
		treatment = paste0("N", r1$Total.N_kg.ha),
		N_fertilizer = r1$Total.N_kg.ha,
		N_splits = ifelse(r1$Total.N_kg.ha == 0, 0, NA),
		fertilizer_type = NA,
		plot_area = 64,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r1$Plot.size_m.2,
		plant_density = r1$Harvest.Pop._plants.m.2 * 10000,
		yield = r1$Yield.at.14pct.hum_kg.ha
	)

	d2 <- data.frame(
		record_id = 25:48,
		trial_id = "Othón P. Blanco (2) 2013",
		location = "Othón P. Blanco",
		planting_date = "2013-06-20",
		irrigated = FALSE,
		variety = "VS-536",
		land_prep_method = "conventional",
		plot_id = paste(r2$Rep_, r2$Plot_, sep="-"),
		rep = match(r2$Rep_, c("I", "II", "III")),
		treatment = paste0("N", r2$Total.N_kg.ha),
		N_fertilizer = r2$Total.N_kg.ha,
		N_splits = ifelse(r2$Total.N_kg.ha == 0, 0, NA),
		fertilizer_type = NA,
		plot_area = 64,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r2$Plot.size_m.2,
		plant_density = r2$Harvest.Pop._plants.m.2 * 10000,
		yield = r2$Yield.at.14pct.hum_kg.ha
	)

	d <- carobiner::bindr(d1, d2)

	loc <- data.frame(
		location = "Othón P. Blanco",
		adm2 = "Othón P. Blanco",
		longitude = -88.296,
		latitude = 18.5,
		geo_uncertainty = 114000,
		geo_from_source = FALSE,
		geo_source = "LLM memory"
	)
	stopifnot(d$location %in% loc$location)
	d <- merge(d, loc, by="location")
	d <- d[order(d$record_id), ]
	d$rep <- as.integer(d$rep)

	d$country <- "Mexico"
	d$adm1 <- "Quintana Roo"
	d$crop <- "maize"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$drought <- FALSE
	d$yield_part <- "grain"
	# "Yield at 14% hum"
	d$yield_moisture <- 14

	d$N_splits <- as.integer(d$N_splits)

	# the N product is not reported
	d$fertilizer_type <- ifelse(d$treatment == "N0", NA, "unknown")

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
		date = c("2013-07-31", "2013-08-09", "2013-08-16", "2013-08-26"),
		growth_stage = c("V10", "V15", "VT", "R1")
	)
	dlong2 <- to_long(r2, d2$record_id,
		date = c("2013-07-31", "2013-08-09", "2013-08-16", "2013-08-26"),
		growth_stage = c("V10", "V15", "VT", "R1")
	)

	dlong <- rbind(dlong1, dlong2)

	wth1 <- data.frame(
		location = "Othón P. Blanco",
		date = as.character(as.Date(r1w$Date)),
		tmax = r1w$Temp.Max,
		tmin = r1w$Temp.min
	)

	wth <- wth1
	wth <- wth[!(is.na(wth$tmax) & is.na(wth$tmin)), ]
	wth <- merge(wth, loc, by="location")
	wth$country <- "Mexico"
	wth$adm1 <- "Quintana Roo"

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues=issues, notes=notes)
}
