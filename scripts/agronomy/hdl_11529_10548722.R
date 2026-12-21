# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Chihuahua. (2022-07-06)"

notes <- "
	Phenology from Variable Description sheet: V4-V5 2016-06-22, V7-V8 2016-06-28, V9-V10 2016-07-01, V11 2016-07-06, V12 2016-07-14.
	Basal 104 kg/ha MAP added to N_fertilizer and P_fertilizer; yield reported at 14% moisture (yield_moisture = 14).
	MISSING: harvest_date not reported.
"

	uri <- "hdl:11529/10548722"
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
		carob_contributor = "Shumirai Manzvera",
		carob_effort = NA,
		carob_date = "2024-09-03"
	)

	f <- ff[basename(ff) == "GreenSeeker Chihuahua 2016.xlsx"]
	r <- carobiner::read.excel.hdr(f, sheet = "Data-Buenaventura", hdr=1, skip=3)

	d <- data.frame(
		country = "Mexico",
		adm1 = "Chihuahua",
		crop = "maize",
		variety = "SZ6008",
		rep = as.integer(r$Rep_),
		treatment = as.character(r$TRT_),
		plot_area = r$Plot.size_m.2,
		yield = as.numeric(r$Yield.at.14pct.hum_kg.ha),
		N_fertilizer = as.numeric(gsub("KgN", "", r$N.at.Planting_kg.ha))
	)
	d$record_id <- 1:nrow(d)

	nv <- grep("NDVI", names(r), value=TRUE)
	ndvi <- r[, nv]
	ndvi$record_id <- 1:nrow(ndvi)
	dates <- as.numeric(gsub("NDVI_", "", nv)) + as.Date("1900-01-01") - 2
	ndvi <- reshape(ndvi, direction="long", varying=nv, v.names="NDVI", timevar="date", times=as.character(dates))
	ndvi$id <- NULL

	d$trial_id <- "1"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- TRUE

	d$longitude <- -106.069099
	d$latitude <- 28.632996
	d$geo_from_source <- FALSE

	d$planting_date <- "2016-05-12"
	d$irrigation_dates <- "2016-06-21"
	d$land_prep_method <- "conventional"
	d$yield_part <- "grain"

	# from metadata: 104 kg/ha MAP
	d$N_fertilizer <- (104 * 0.11) + d$N_fertilizer
	d$P_fertilizer <- (104 * 0.52) / 2.29
	d$K_fertilizer <- 0

	d$yield_moisture <- 14 # Yield.at.14pct.hum_kg.ha

	carobiner::write_files(path, meta, d, long=ndvi, notes=notes)
}
