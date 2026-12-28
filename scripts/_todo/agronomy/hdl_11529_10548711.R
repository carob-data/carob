# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Hidalgo.

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Hidalgo.
"

issues <- "
	Treatments are given as N-P2O5-K2O (e.g. 20-60-30); treatment 1 had no fertilizer.
	In 2013 P is from DAP, also in plots with 0 N; 60 kg P2O5/ha as DAP has 23.5 kg N/ha.
	It is not reported if the N rates include that N. N_fertilizer is the rate as reported.
	Atotonilco 2011: it is assumed that treatment 1 (0 N) had no P and K, as in the later years.
	Acaxochitlán 2013: the treatment codes have 30 kg K2O/ha, the description has 120 kg/ha KCl; the first was used.
	Metepec 2013: an irrigation date is given (two days after planting); at the other sites such a date goes with 'Rain fed'.
	It is not reported if the trials were on farm or on a station.
"

notes <- "
	Phenology stages are in the long table, with the NDVI on the same date.
	sampled_plot_area is the harvested area ('Plot size' in the data sheets); plot_area is from the Map sheets.
	plant_density is the population at harvest.
	Coordinates are for the municipality; geo_uncertainty is the distance to its farthest border (GADM 4.1).
	The N product is not reported; it is 'unknown' in fertilizer_type.
	For Atotonilco 2011 the plant population (e.g. 43.75) is in thousands per ha.
	The planting date of Metepec 2013 ('24/05/203') is 2013-05-24.
	Growth stage 'v10-v9' (Acaxochitlán 2013) is V9-V10.
	The dates after 'Rain fed' (e.g. 2/06/2013) were not used; their meaning is not given.
	MISSING: harvest_date.
	NOT PROCESSED: the field maps.
"

	uri <- "hdl:11529/10548711"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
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

	f2011 <- ff[basename(ff) == "GreenSeeker Hidalgo 2011.xlsx"]
	f2012 <- ff[basename(ff) == "GreenSeeker Hidalgo 2012.xlsx"]
	f2013 <- ff[basename(ff) == "GreenSeeker Hidalgo 2013.xlsx"]

	r1 <- carobiner::read.excel.hdr(f2011, sheet="Data-Atotonilco", hdr=1, skip=3)
	r2 <- carobiner::read.excel.hdr(f2012, sheet="Data-Tulancingo(Huajomulco)", hdr=1, skip=3)
	r3 <- carobiner::read.excel.hdr(f2012, sheet="Data-Atotonilco El Grande", hdr=1, skip=3)
	r4 <- carobiner::read.excel.hdr(f2012, sheet="Data-Acaxochitlán", hdr=1, skip=3)
	r5 <- carobiner::read.excel.hdr(f2013, sheet="Data-Acaxochitlán ", hdr=1, skip=3)
	r6 <- carobiner::read.excel.hdr(f2013, sheet="Data-Tulancingo(Huajomulco)", hdr=1, skip=3)
	r7 <- carobiner::read.excel.hdr(f2013, sheet="Data-Atotonilco (La Puebla)", hdr=1, skip=3)
	r8 <- carobiner::read.excel.hdr(f2013, sheet="Data-Metepec", hdr=1, skip=3)

	# daily weather
	r1w <- carobiner::read.excel(f2011, sheet="Wheather", range="C5:E104", fix_names=TRUE)
	r2w <- carobiner::read.excel(f2012, sheet="Wheather", range="C5:E124", fix_names=TRUE)
	r3w <- carobiner::read.excel(f2012, sheet="Wheather", range="H5:J142", fix_names=TRUE)
	r4w <- carobiner::read.excel(f2012, sheet="Wheather", range="N5:P123", fix_names=TRUE)
	r5w <- carobiner::read.excel(f2013, sheet="Wheather", range="C5:E122", fix_names=TRUE)
	r6w <- carobiner::read.excel(f2013, sheet="Wheather", range="H5:J122", fix_names=TRUE)
	r7w <- carobiner::read.excel(f2013, sheet="Wheather", range="M5:O123", fix_names=TRUE)
	r8w <- carobiner::read.excel(f2013, sheet="Wheather", range="R5:T128", fix_names=TRUE, na="ND")

	d1 <- data.frame(
		record_id = 1:24,
		trial_id = "Atotonilco 2011",
		location = "Atotonilco el Grande",
		planting_date = "2011-06-24",
		irrigated = FALSE,
		variety = "PREC-8",
		plot_id = paste(r1$Rep_, r1$Plot_, sep="-"),
		rep = r1$Rep_,
		treatment = paste0(r1$N.at.Planting_kg.ha, ifelse(r1$TRT_ == 1, "-0-0", "-60-30")),
		N_fertilizer = r1$N.at.Planting_kg.ha,
		P_fertilizer = ifelse(r1$TRT_ == 1, 0, 60 / 2.29),
		K_fertilizer = ifelse(r1$TRT_ == 1, 0, 30 / 1.2051),
		fertilizer_type = "SSP;KCl",
		sampled_plot_area = r1$Plot.size_m.2,
		plant_density = r1$Harvest.Pop._plants.m.2 * 1000,
		yield = r1$Yield.at.14pct.hum_kg.ha
	)

	d2 <- data.frame(
		record_id = 25:45,
		trial_id = "Tulancingo 2012",
		location = "Tulancingo",
		site = "Huajomulco",
		planting_date = "2012-06-22",
		irrigated = FALSE,
		variety = "white criollo",
		plot_id = paste(r2$Rep_, r2$Plot_, sep="-"),
		rep = match(r2$Rep_, c("I", "II", "III")),
		treatment = gsub(" ", "", r2$N.at.Planting_kg.ha),
		N_fertilizer = as.numeric(gsub("-.*", "", r2$N.at.Planting_kg.ha)),
		P_fertilizer = ifelse(grepl("^0+ ?- ?0+ ?- ?0+$", r2$N.at.Planting_kg.ha), 0, 60 / 2.29),
		K_fertilizer = ifelse(grepl("^0+ ?- ?0+ ?- ?0+$", r2$N.at.Planting_kg.ha), 0, 30 / 1.2051),
		fertilizer_type = "TSP;KCl",
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r2$Plot.size_m.2,
		plant_density = r2$Harvest.Pop._plants.m.2 * 10000,
		yield = r2$Yield.at.14pct.hum_kg.ha
	)

	d3 <- data.frame(
		record_id = 46:66,
		trial_id = "Atotonilco 2012",
		location = "Atotonilco el Grande",
		planting_date = "2012-06-08",
		irrigated = FALSE,
		variety = "215 W",
		plot_id = paste(r3$Rep_, r3$Plot_, sep="-"),
		rep = match(r3$Rep_, c("I", "II", "III")),
		treatment = gsub(" ", "", r3$N.at.Planting_kg.ha),
		N_fertilizer = as.numeric(gsub("-.*", "", r3$N.at.Planting_kg.ha)),
		P_fertilizer = ifelse(grepl("^0+ ?- ?0+ ?- ?0+$", r3$N.at.Planting_kg.ha), 0, 60 / 2.29),
		K_fertilizer = ifelse(grepl("^0+ ?- ?0+ ?- ?0+$", r3$N.at.Planting_kg.ha), 0, 30 / 1.2051),
		fertilizer_type = "TSP;KCl",
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r3$Plot.size_m.2,
		plant_density = r3$Harvest.Pop._plants.m.2 * 10000,
		yield = r3$Yield.at.14pct.hum_kg.ha
	)

	d4 <- data.frame(
		record_id = 67:87,
		trial_id = "Acaxochitlán 2012",
		location = "Acaxochitlán",
		planting_date = "2012-06-28",
		irrigated = FALSE,
		variety = "blue criollo",
		plot_id = paste(r4$Rep_, r4$Plot_, sep="-"),
		rep = r4$Rep_,
		treatment = gsub(" ", "", r4$N.at.Planting_kg.ha),
		N_fertilizer = as.numeric(gsub("-.*", "", r4$N.at.Planting_kg.ha)),
		P_fertilizer = ifelse(grepl("^0+ ?- ?0+ ?- ?0+$", r4$N.at.Planting_kg.ha), 0, 60 / 2.29),
		K_fertilizer = ifelse(grepl("^0+ ?- ?0+ ?- ?0+$", r4$N.at.Planting_kg.ha), 0, 30 / 1.2051),
		fertilizer_type = "TSP;KCl",
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r4$Plot.size_m.2,
		plant_density = r4$Harvest.Pop._plants.m.2 * 10000,
		yield = r4$Yield.at.14pct.hum_kg.ha
	)

	d5 <- data.frame(
		record_id = 88:108,
		trial_id = "Acaxochitlán 2013",
		location = "Acaxochitlán",
		planting_date = "2013-05-30",
		irrigated = FALSE,
		variety = "blue criollo",
		plot_id = paste(r5$Rep_, r5$Plot_, sep="-"),
		rep = r5$Rep_,
		treatment = gsub(" ", "", r5$N.at.Planting_kg.ha),
		N_fertilizer = as.numeric(gsub("-.*", "", r5$N.at.Planting_kg.ha)),
		P_fertilizer = ifelse(grepl("^0+ ?- ?0+ ?- ?0+$", r5$N.at.Planting_kg.ha), 0, 60 / 2.29),
		K_fertilizer = ifelse(grepl("^0+ ?- ?0+ ?- ?0+$", r5$N.at.Planting_kg.ha), 0, 30 / 1.2051),
		fertilizer_type = "DAP;KCl",
		plot_area = 56.0,
		plot_length = 10,
		plot_width = 5.6,
		row_spacing = 80,
		sampled_plot_area = r5$Plot.size_m.2,
		plant_density = r5$Harvest.Pop._plants.m.2 * 10000,
		yield = r5$Yield.at.14pct.hum_kg.ha
	)

	d6 <- data.frame(
		record_id = 109:129,
		trial_id = "Tulancingo 2013",
		location = "Tulancingo",
		site = "Huajomulco",
		planting_date = "2013-06-14",
		irrigated = FALSE,
		variety = "yellow criollo",
		plot_id = paste(r6$Rep_, r6$Plot_, sep="-"),
		rep = r6$Rep_,
		treatment = gsub(" ", "", r6$N.at.Planting_kg.ha),
		N_fertilizer = as.numeric(gsub("-.*", "", r6$N.at.Planting_kg.ha)),
		P_fertilizer = ifelse(grepl("^0+ ?- ?0+ ?- ?0+$", r6$N.at.Planting_kg.ha), 0, 60 / 2.29),
		K_fertilizer = ifelse(grepl("^0+ ?- ?0+ ?- ?0+$", r6$N.at.Planting_kg.ha), 0, 30 / 1.2051),
		fertilizer_type = "DAP;KCl",
		plot_area = 40.0,
		plot_length = 10,
		plot_width = 4.0,
		row_spacing = 80,
		sampled_plot_area = r6$Plot.size_m.2,
		plant_density = r6$Harvest.Pop._plants.m.2 * 10000,
		yield = r6$Yield.at.14pct.hum_kg.ha
	)

	d7 <- data.frame(
		record_id = 130:150,
		trial_id = "Atotonilco, La Puebla 2013",
		location = "Atotonilco el Grande",
		site = "La Puebla",
		planting_date = "2013-06-05",
		irrigated = FALSE,
		variety = "XR10",
		plot_id = paste(r7$Rep_, r7$Plot_, sep="-"),
		rep = r7$Rep_,
		treatment = gsub(" ", "", r7$N.at.Planting_kg.ha),
		N_fertilizer = as.numeric(gsub("-.*", "", r7$N.at.Planting_kg.ha)),
		P_fertilizer = ifelse(grepl("^0+ ?- ?0+ ?- ?0+$", r7$N.at.Planting_kg.ha), 0, 60 / 2.29),
		K_fertilizer = ifelse(grepl("^0+ ?- ?0+ ?- ?0+$", r7$N.at.Planting_kg.ha), 0, 30 / 1.2051),
		fertilizer_type = "DAP;KCl",
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r7$Plot.size_m.2,
		plant_density = r7$Harvest.Pop._plants.m.2 * 10000,
		yield = r7$Yield.at.14pct.hum_kg.ha
	)

	d8 <- data.frame(
		record_id = 151:171,
		trial_id = "Metepec 2013",
		location = "Metepec",
		planting_date = "2013-05-24",
		irrigated = TRUE,
		irrigation_number = 1L,
		irrigation_dates = "2013-05-26",
		variety = "blue criollo",
		plot_id = paste(r8$Rep_, r8$Plot_, sep="-"),
		rep = r8$Rep_,
		treatment = gsub(" ", "", r8$N.at.Planting_kg.ha),
		N_fertilizer = as.numeric(gsub("-.*", "", r8$N.at.Planting_kg.ha)),
		P_fertilizer = ifelse(grepl("^0+ ?- ?0+ ?- ?0+$", r8$N.at.Planting_kg.ha), 0, 60 / 2.29),
		K_fertilizer = ifelse(grepl("^0+ ?- ?0+ ?- ?0+$", r8$N.at.Planting_kg.ha), 0, 30 / 1.2051),
		fertilizer_type = "DAP;KCl",
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r8$Plot.size_m.2,
		plant_density = r8$Harvest.Pop._plants.m.2 * 10000,
		yield = r8$Yield.at.14pct.hum_kg.ha
	)

	d <- carobiner::bindr(d1, d2, d3, d4, d5, d6, d7, d8)

	loc <- data.frame(
		location = c("Atotonilco el Grande", "Tulancingo", "Acaxochitlán", "Metepec"),
		adm2 = c("Atotonilco el Grande", "Tulancingo de Bravo", "Acaxochitlán", "Metepec"),
		longitude = c(-98.669, -98.363, -98.203, -98.323),
		latitude = c(20.287, 20.083, 20.16, 20.238),
		geo_uncertainty = c(20000, 16000, 12000, 15000),
		geo_from_source = FALSE,
		geo_source = "LLM memory"
	)
	stopifnot(d$location %in% loc$location)
	d <- merge(d, loc, by="location")
	d <- d[order(d$record_id), ]
	d$rep <- as.integer(d$rep)

	d$country <- "Mexico"
	d$adm1 <- "Hidalgo"
	d$crop <- "maize"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$land_prep_method <- "conventional"
	d$drought <- FALSE
	d$yield_part <- "grain"
	# "Yield at 14% hum"
	d$yield_moisture <- 14

	# "N at Planting"
	d$N_splits <- as.integer(d$N_fertilizer > 0)

	# the N product is not reported
	d$fertilizer_type <- ifelse(d$P_fertilizer == 0, "none", d$fertilizer_type)
	i <- !grepl("^N0", d$treatment)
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
		date = c("2011-07-21", "2011-07-28", "2011-08-11", "2011-08-18", "2011-08-25", "2011-09-01", "2011-09-07", "2011-09-13"),
		growth_stage = c("V3", "V4", "V6", "V6", NA, "V7", "V8", "V9")
	)
	dlong2 <- to_long(r2, d2$record_id,
		date = c("2012-08-15", "2012-09-14", "2012-09-17", "2012-09-27", "2012-10-04"),
		growth_stage = c("V5-V6", "V8-V9", "V9", "V9-V10", "V10-V11")
	)
	dlong3 <- to_long(r3, d3$record_id,
		date = c("2012-08-21", "2012-08-31", "2012-09-03", "2012-09-14", "2012-09-18", "2012-09-28"),
		growth_stage = c("V7", "V8", "V8", "V9", "V10", "V12")
	)
	dlong4 <- to_long(r4, d4$record_id,
		date = c("2012-08-22", "2012-09-05", "2012-09-10", "2012-09-19", "2012-09-27"),
		growth_stage = c("V5", "V6-V7", "V7-V8", "V9-V10", "V10-V11")
	)
	dlong5 <- to_long(r5, d5$record_id,
		date = c("2013-07-17", "2013-08-02", "2013-08-07", "2013-08-15", "2013-08-20"),
		growth_stage = c("V4", "V6-V7", "V6-V7", "V8-V9", "V9-V10")
	)
	dlong6 <- to_long(r6, d6$record_id,
		date = c("2013-07-24", "2013-07-31", "2013-08-07", "2013-08-15", "2013-08-20", "2013-09-04"),
		growth_stage = c("V3-V4", "V4-V5", "V5-V6", "V7", "V7-V8", "V11-V12")
	)
	dlong7 <- to_long(r7, d7$record_id,
		date = c("2013-07-18", "2013-07-25", "2013-07-29", "2013-08-08", "2013-08-14", "2013-08-21", "2013-08-30", "2013-09-04"),
		growth_stage = c("V4-V5", "V4-V5", "V7-V8", "V7-V8", "V8-V9", "V9-V10", "V10-V11", "V12-V13")
	)
	dlong8 <- to_long(r8, d8$record_id,
		date = c("2013-07-19", "2013-07-31", "2013-08-07", "2013-08-15", "2013-08-20", "2013-08-27"),
		growth_stage = c("V4-V5", "V6-V7", "V7-V8", "V8", "V8-V9", "V10-V11")
	)

	dlong <- rbind(dlong1, dlong2, dlong3, dlong4, dlong5, dlong6, dlong7, dlong8)
	dlong <- dlong[!is.na(dlong$NDVI), ]

	wth1 <- data.frame(
		location = "Atotonilco el Grande",
		date = as.character(as.Date(r1w$Date)),
		tmax = r1w$Temp.Max,
		tmin = r1w$Temp.min
	)

	wth2 <- data.frame(
		location = "Tulancingo",
		station_name = "Tulancingo",
		date = as.character(as.Date(r2w$Date)),
		tmax = r2w$Temp.Max,
		tmin = r2w$Temp.min
	)

	wth3 <- data.frame(
		location = "Atotonilco el Grande",
		station_name = "Atotonilco el Grande",
		date = as.character(as.Date(r3w$Date)),
		tmax = r3w$Temp.Max,
		tmin = r3w$Temp.min
	)

	wth4 <- data.frame(
		location = "Acaxochitlán",
		station_name = "Acaxochitlán",
		date = as.character(as.Date(r4w$Date)),
		tmax = r4w$Temp.Max,
		tmin = r4w$Temp.min
	)

	wth5 <- data.frame(
		location = "Acaxochitlán",
		station_name = "Acaxochitlán",
		date = as.character(as.Date(r5w$Date)),
		tmax = r5w$Temp.Max,
		tmin = r5w$Temp.min
	)

	wth6 <- data.frame(
		location = "Tulancingo",
		station_name = "Acatlán",
		date = as.character(as.Date(r6w$Date)),
		tmax = r6w$Temp.Max,
		tmin = r6w$Temp.min
	)

	wth7 <- data.frame(
		location = "Atotonilco el Grande",
		station_name = "Atotonilco H. Vaquerías",
		date = as.character(as.Date(r7w$Date)),
		tmax = r7w$Temp.Max,
		tmin = r7w$Temp.min
	)

	wth8 <- data.frame(
		location = "Metepec",
		date = as.character(as.Date(r8w$Date)),
		tmax = r8w$Temp.Max,
		tmin = r8w$Temp.min
	)

	wth <- carobiner::bindr(wth1, wth2, wth3, wth4, wth5, wth6, wth7, wth8)
	wth <- wth[!(is.na(wth$tmax) & is.na(wth$tmin)), ]
	wth <- merge(wth, loc, by="location")
	wth$country <- "Mexico"
	wth$adm1 <- "Hidalgo"

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues=issues, notes=notes)
}
