# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in San Luis Potosí.

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in San Luis Potosí.
"

issues <- "
	The P rate (60 kg/ha 'super fosfato triple') is assumed to be P2O5, not product.
	A trial in Ébano planted on the same day is in hdl_11529_10548723, with 120 kg P2O5/ha.
	K fertilizer is given as '-', so K_fertilizer is missing.
	It is not reported if the trial in Tamuín was on farm or on a station.
"

notes <- "
	Phenology stages are in the long table, with the NDVI on the same date.
	sampled_plot_area is the harvested area ('Plot size' in the data sheets); plot_area is from the Map sheets.
	plant_density is the population at harvest.
	Coordinates are for the municipality; geo_uncertainty is the distance to its farthest border (GADM 4.1).
	The N product is not reported; it is 'unknown' in fertilizer_type.
	Ébano: that it is a research station, and the coordinates, are from hdl_11529_10548723 (same planting date).
	There are no weather data.
	MISSING: harvest_date.
	NOT PROCESSED: the field maps.
"

	uri <- "hdl:11529/10548709"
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

	f <- ff[basename(ff) == "GreenSeeker SLP 2012-2013.xlsx"]

	r1 <- carobiner::read.excel.hdr(f, sheet="Data-Tamuín", hdr=1, skip=3)
	r2 <- carobiner::read.excel.hdr(f, sheet="Data-Ébano", hdr=1, skip=3)

	d1 <- data.frame(
		record_id = 1:32,
		trial_id = "Tamuín 2013",
		location = "Tamuín",
		planting_date = "2013-01-18",
		plot_id = paste(r1$Rep_, r1$Plot_, sep="-"),
		rep = r1$Rep_,
		treatment = paste0("N", r1$N.at.Planting_kg.ha),
		N_fertilizer = r1$N.at.Planting_kg.ha,
		sampled_plot_area = r1$Plot.size_m.2,
		plant_density = r1$Harvest.Pop._plants.m.2 * 10000,
		yield = r1$Yield.at.14pct.hum_kg.ha
	)

	d2 <- data.frame(
		record_id = 33:64,
		trial_id = "Ébano 2013",
		location = "Ébano",
		site = "Sitio Experimental Ébano",
		on_farm = FALSE,
		planting_date = "2013-01-03",
		plot_id = paste(r2$Rep_, r2$Plot_, sep="-"),
		rep = r2$Rep_,
		treatment = paste0("N", r2$N.at.Planting_kg.ha),
		N_fertilizer = r2$N.at.Planting_kg.ha,
		sampled_plot_area = r2$Plot.size_m.2,
		plant_density = r2$Harvest.Pop._plants.m.2 * 10000,
		yield = r2$Yield.at.14pct.hum_kg.ha
	)

	d <- carobiner::bindr(d1, d2)

	loc <- data.frame(
		location = c("Tamuín", "Ébano"),
		adm2 = c("Tamuín", "Ebano"),
		longitude = c(-98.781, -98.466),
		latitude = c(22.005, 22.1725),
		geo_uncertainty = c(46000, 5000),
		geo_from_source = FALSE,
		geo_source = c("LLM memory", "GeoNames")
	)
	stopifnot(d$location %in% loc$location)
	d <- merge(d, loc, by="location")
	d <- d[order(d$record_id), ]
	d$rep <- as.integer(d$rep)

	d$country <- "Mexico"
	d$adm1 <- "San Luis Potosí"
	d$crop <- "maize"
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	d$irrigation_method <- "drip"
	d$variety <- "9401"
	d$land_prep_method <- "conventional"
	d$drought <- FALSE
	d$P_fertilizer <- 60 / 2.29
	d$plot_area <- 76.8
	d$plot_length <- 12
	d$plot_width <- 6.4
	d$row_spacing <- 80
	d$yield_part <- "grain"
	# "Yield at 14% hum"
	d$yield_moisture <- 14

	# "N at Planting"
	d$N_splits <- as.integer(d$N_fertilizer > 0)

	# the N product is not reported
	d$fertilizer_type <- ifelse(d$N_fertilizer > 0, "unknown;TSP", "TSP")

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
		date = c("2013-02-11", "2013-02-17", "2013-02-23", "2013-03-04", "2013-03-08", "2013-03-24", "2013-03-30", "2013-04-08"),
		growth_stage = c("V5", "V6", "V8", "V9", "V10", "V13", "VT", "R1")
	)
	dlong2 <- to_long(r2, d2$record_id,
		date = c("2013-02-03", "2013-02-11", "2013-02-17", "2013-02-22", "2013-03-08", "2013-03-24", "2013-03-30"),
		growth_stage = c("V3", "V6", "V7", "V8", "V13", "VT", "R1")
	)

	dlong <- rbind(dlong1, dlong2)
	dlong <- dlong[!is.na(dlong$NDVI), ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
