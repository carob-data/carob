# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Yucatan.

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Yucatan.
"

issues <- "
	The yields are low (863 to 1564 kg/ha) for an irrigated hybrid, and do not respond to N.
	The harvest population is the same count (28 plants) for each plot, divided by the plot size.
	It is not reported if the trial was on farm or on a station.
"

notes <- "
	Phenology stages are in the long table, with the NDVI on the same date.
	sampled_plot_area is the harvested area ('Plot size' in the data sheets); plot_area is from the Map sheet.
	The N and P products are not reported; fertilizer_type is 'unknown'.
	plant_density is the population at harvest.
	Coordinates are for the municipality; geo_uncertainty is the distance to its farthest border (GADM 4.1).
	The NDVI date '2012-01-06' is 2013-01-06; its growth stage 'V19-V18' is V18-V19.
	The first irrigation (2012-10-26) was the day before planting.
	MISSING: harvest_date.
	NOT PROCESSED: the field map.
"

	uri <- "hdl:11529/10548720"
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

	f <- ff[basename(ff) == "GreenSeeker Yucatan 2012-2013.xlsx"]

	r1 <- carobiner::read.excel.hdr(f, sheet="Data-Muna", hdr=1, skip=3)

	d1 <- data.frame(
		record_id = 1:24,
		trial_id = "Muna 2012-2013",
		location = "Muna",
		planting_date = "2012-10-27",
		irrigated = TRUE,
		irrigation_number = 16L,
		irrigation_dates = "2012-10-26;2012-11-03;2012-11-10;2012-11-17;2012-11-23;2012-11-30;2012-12-07;2012-12-14;2012-12-28;2013-01-07;2013-01-11;2013-01-18;2013-01-21;2013-01-25;2013-02-01;2013-02-08",
		variety = "Dekalb 380",
		land_prep_method = "conventional",
		plot_id = paste(r1$Rep_, r1$Plot_, sep="-"),
		rep = r1$Rep_,
		treatment = paste0("N", r1$N.at.Planting_kg.ha),
		N_fertilizer = r1$N.at.Planting_kg.ha,
		P_fertilizer = 70 / 2.29,
		fertilizer_type = "unknown",
		plot_area = 20,
		plot_length = 4,
		plot_width = 5,
		row_spacing = 100,
		sampled_plot_area = r1$Plot.size_m.2,
		plant_density = r1$Harvest.Pop._plants.m.2 * 10000,
		yield = r1$Yield.at.14pct.hum_kg.ha
	)

	d <- d1

	loc <- data.frame(
		location = "Muna",
		adm2 = "Muna",
		longitude = -89.7131,
		latitude = 20.4849,
		geo_uncertainty = 23000,
		geo_from_source = FALSE,
		geo_source = "GeoNames"
	)
	stopifnot(d$location %in% loc$location)
	d <- merge(d, loc, by="location")
	d <- d[order(d$record_id), ]
	d$rep <- as.integer(d$rep)

	d$country <- "Mexico"
	d$adm1 <- "Yucatán"
	d$crop <- "maize"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$drought <- FALSE
	d$yield_part <- "grain"
	# "Yield at 14% hum"
	d$yield_moisture <- 14

	# "N at Planting"
	d$N_splits <- as.integer(d$N_fertilizer > 0)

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
		date = c("2012-11-08", "2012-11-11", "2012-11-17", "2012-11-29", "2012-12-15", "2012-12-23", "2013-01-06"),
		growth_stage = c("V1-V2", "V2-V3", "V4-V5", "V8-V9", "V10-V11", "V13-V14", "V18-V19")
	)

	dlong <- dlong1

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
