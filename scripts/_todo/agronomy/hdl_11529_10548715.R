# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Tlaxacala.

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Tlaxcala.
"

issues <- "
	Francisco Villa: 'Rep' is taken as three NDVI readings per plot, and 'Plot' as the replicate.
	The map has 21 plots, and the yields in the 63 rows are the same for each 'Rep'.
	Francisco Villa: the yield of the second replicate (7 plots) is not reported.
	Francisco Villa: one NDVI value of 2013-06-30 (0.23) is much lower than the others (0.6 to 0.8).
	The rate of TSP (46 kg/ha) is assumed to be P2O5, not product.
	It is not reported if the trials were on farm or on a station.
"

notes <- "
	Phenology stages are in the long table, with the NDVI on the same date.
	sampled_plot_area is the harvested area ('Plot size' in the data sheets); plot_area is from the Map sheet.
	The N product is not reported; it is 'unknown' in fertilizer_type.
	plant_density is the population at harvest; it is the same (9 per m2) for all plots of Francisco Villa.
	Coordinates are for the municipality; geo_uncertainty is the distance to its farthest border (GADM 4.1).
	Francisco Villa: the municipality is not reported; geo_uncertainty is for the state.
	Francisco Villa: the NDVI date '2013-11-07' (V11) is 2013-07-11.
	Huamantla: the last NDVI reading has growth stage 'Rx', which is not explained; it was left out.
	Huamantla: there was a drought of 30 days.
	duplicate_in: the Huamantla trial (24 plots) is also in hdl:11529/10548710, with the same yields and NDVI.
	MISSING: harvest_date.
	NOT PROCESSED: the field map.
"

	uri <- "hdl:11529/10548715"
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
		related_to = "overlaps:hdl_11529_10548710",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "GreenSeeker Tlaxcala 2013.xlsx"]

	r1 <- carobiner::read.excel.hdr(f, sheet="Data-Francisco Villa", hdr=1, skip=3)
	r2 <- carobiner::read.excel.hdr(f, sheet="Data-Huamantla", hdr=1, skip=3)

	# 'Plot' (1 to 3) is the replicate, 'Rep' is the NDVI reading, and TRT (7 to 1) is in the order of the N rate
	r1$record_id <- as.integer((r1$Plot_ - 1) * 7 + 8 - r1$TRT_)
	r1a <- r1[r1$Rep_ == 1, ]
	d1 <- data.frame(
		record_id = r1a$record_id,
		trial_id = "Francisco Villa 2013",
		location = "Francisco Villa",
		planting_date = "2013-05-06",
		irrigated = FALSE,
		variety = "Raza Nativa",
		land_prep_method = "conventional",
		plot_id = paste(r1a$Plot_, r1a$TRT_, sep="-"),
		rep = r1a$Plot_,
		treatment = paste0("N", r1a$N.at.Planting_kg.ha),
		N_fertilizer = r1a$N.at.Planting_kg.ha,
		fertilizer_type = NA,
		plot_area = 64,
		plot_length = 8,
		plot_width = 8,
		row_spacing = 80,
		sampled_plot_area = r1a$Plot.size_m.2,
		plant_density = r1a$Harvest.Pop._plants.m.2 * 10000,
		yield = r1a$Yield.at.14pct.hum_kg.ha
	)

	d2 <- data.frame(
		record_id = 22:45,
		trial_id = "Huamantla 2013",
		location = "Huamantla",
		planting_date = "2013-05-19",
		irrigated = TRUE,
		irrigation_number = 1L,
		irrigation_dates = "2013-05-30",
		variety = "H-40",
		land_prep_method = "conventional",
		plot_id = paste(r2$Rep_, r2$Plot_, sep="-"),
		rep = r2$Rep_,
		treatment = paste0("N", r2$N.at.Planting_kg.ha),
		N_fertilizer = r2$N.at.Planting_kg.ha,
		P_fertilizer = 46 / 2.29,
		fertilizer_type = "TSP",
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
		location = c("Francisco Villa", "Huamantla"),
		adm2 = c(NA, "Huamantla"),
		longitude = c(-98.25, -97.9234),
		latitude = c(19.442, 19.3185),
		geo_uncertainty = c(70000, 16000),
		geo_from_source = FALSE,
		geo_source = c("LLM memory", "GeoNames")
	)
	stopifnot(d$location %in% loc$location)
	d <- merge(d, loc, by="location")
	d <- d[order(d$record_id), ]
	d$rep <- as.integer(d$rep)

	d$country <- "Mexico"
	d$adm1 <- "Tlaxcala"
	d$crop <- "maize"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$drought <- d$location == "Huamantla"
	d$yield_part <- "grain"
	# "Yield at 14% hum"
	d$yield_moisture <- 14

	# "N at Planting"
	d$N_splits <- as.integer(d$N_fertilizer > 0)

	# the N product is not reported
	i <- d$treatment != "N0"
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

	dlong1 <- to_long(r1, r1$record_id,
		date = c("2013-06-18", "2013-06-30", "2013-07-11", "2013-07-23"),
		growth_stage = c("V7", "V9", "V11", "VT")
	)
	dlong1$order <- as.integer(rep(r1$Rep_, 4))
	dlong2 <- to_long(r2, d2$record_id,
		date = c("2013-06-07", "2013-06-14", "2013-06-23", "2013-07-01", "2013-07-06", "2013-07-13", "2013-07-20", "2013-08-03", "2013-08-31"),
		growth_stage = c("V4", "V5", "V6", "V7", "V8", "V9", "V10", "V12", NA)
	)

	dlong <- carobiner::bindr(dlong1, dlong2)

	d$duplicate_in <- ifelse(d$location == "Huamantla", "hdl_11529_10548710", NA)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
