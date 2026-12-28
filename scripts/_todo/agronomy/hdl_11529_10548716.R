# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Guerrero.

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Guerrero.
"

issues <- "
	Treatment 8 has 60 kg N/ha at planting; it is assumed to be the GreenSeeker plot with a second dose.
	The total N of treatment 8 is not reported; N_fertilizer is missing for these 3 plots.
	The rate of TSP (60 kg/ha) is assumed to be P2O5, not product.
	The yields are variable; without N they are 2660, 12080 and 3130 kg/ha.
	It is not reported if the trial was on farm or on a station.
"

notes <- "
	Phenology stages are in the long table, with the NDVI on the same date.
	sampled_plot_area is the harvested area ('Plot size' in the data sheets); plot_area is from the Map sheet.
	The N product is not reported; it is 'unknown' in fertilizer_type.
	plant_density is the population at harvest.
	Coordinates are for the municipality; geo_uncertainty is the distance to its farthest border (GADM 4.1).
	MISSING: harvest_date.
	NOT PROCESSED: the field map.
"

	uri <- "hdl:11529/10548716"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "N_fertilizer;N_splits",
		response_vars = "yield;NDVI",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "GreenSeeker-Guerrero 2012.xlsx"]

	r1 <- carobiner::read.excel.hdr(f, sheet="Data-Iguala De La Independencia", hdr=1, skip=3)

	d1 <- data.frame(
		record_id = 1:24,
		trial_id = "Iguala 2012",
		location = "Iguala de la Independencia",
		planting_date = "2012-07-06",
		irrigated = FALSE,
		variety = "H-516",
		land_prep_method = "conventional",
		plot_id = paste(r1$Rep_, r1$Plot_, sep="-"),
		rep = r1$Rep_,
		treatment = ifelse(r1$TRT_ == 8, "GreenSeeker", paste0("N", r1$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r1$TRT_ == 8, NA, r1$N.at.Planting_kg.ha),
		N_splits = ifelse(r1$TRT_ == 8, 2, r1$N.at.Planting_kg.ha > 0),
		P_fertilizer = 60 / 2.29,
		fertilizer_type = "TSP",
		plot_area = 40,
		plot_length = 10,
		plot_width = 4,
		row_spacing = 80,
		sampled_plot_area = r1$Plot.size_m.2,
		plant_density = r1$Harvest.Pop._plants.m.2 * 10000,
		yield = r1$Yield.at.14pct.hum_kg.ha
	)

	d <- d1

	loc <- data.frame(
		location = "Iguala de la Independencia",
		adm2 = "Iguala de la Independencia",
		longitude = -99.5397,
		latitude = 18.3448,
		geo_uncertainty = 45000,
		geo_from_source = FALSE,
		geo_source = "GeoNames"
	)
	stopifnot(d$location %in% loc$location)
	d <- merge(d, loc, by="location")
	d <- d[order(d$record_id), ]
	d$rep <- as.integer(d$rep)

	d$country <- "Mexico"
	d$adm1 <- "Guerrero"
	d$crop <- "maize"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$drought <- FALSE
	d$yield_part <- "grain"
	# "Yield at 14% hum"
	d$yield_moisture <- 14

	d$N_splits <- as.integer(d$N_splits)

	# the N product is not reported
	i <- d$treatment != "N0"
	d$fertilizer_type[i] <- paste0("unknown;", d$fertilizer_type[i])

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
		date = c("2012-08-01", "2012-08-10", "2012-08-20", "2012-08-30", "2012-09-10", "2012-09-20", "2012-10-01", "2012-10-10", "2012-10-20", "2012-10-31"),
		growth_stage = c("V6-V7", "V9-V10", "V12-V13", "V14-V15", "R1-R2", "R2-R3", "R3-R4", "R5", "R5", "R6")
	)

	dlong <- dlong1

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
