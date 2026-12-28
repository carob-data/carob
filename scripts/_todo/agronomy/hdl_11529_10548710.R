# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Edo. México.

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Edo. México.
"

issues <- "
	Huamantla: the planting date in this dataset (2013-06-19) is after the first NDVI; the date in hdl:11529/10548715 (2013-05-19) is used.
	Rates of TSP and KCl are taken as amounts of product, except in El Batán.
	hdl_11529_10548723 has 80 kg P2O5 and 70 kg K2O for Juchitepec (174 kg TSP, 117 kg KCl), and it agrees for Temamatla.
	The P rate of El Batán is 40 kg P2O5/ha in 2014; '40 kg/ha TSP' in 2015 is assumed to be P2O5 as well.
	El Batán 2014 had its highest yields without N; there is no explanation in the data.
	P and K are not reported for Chapingo, and K not for El Batán.
	It is not reported if the trials were on farm or on a station, except for El Batán (CIMMYT).
"

notes <- "
	Phenology stages are in the long table, with the NDVI on the same date.
	sampled_plot_area is the harvested area ('Plot size' in the data sheets); plot_area is from the Map sheets.
	plant_density is the population at harvest.
	Coordinates are for the municipality; geo_uncertainty is the distance to its farthest border (GADM 4.1).
	The N product is not reported; it is 'unknown' in fertilizer_type.
	Chapingo: 4 N rates at planting (0 to 60) by 3 rates later on (0, 60, 120 kg/ha); N_fertilizer is the total.
	For Chapingo the plant population (e.g. 54.348) is in thousands per ha.
	Plant counts of Tejupilco, San Miguel and Metepec (27 to 48) were not used; the area they refer to is not clear.
	Coordinates of El Batán are from the source; the longitude is given without the minus sign.
	El Batán 2015 was planted on May 28 and 29.
	NDVI date 2013-03-15 (Tejupilco) is 2012-03-15; planting date '16/06/012' (San Miguel) is 2012-06-16.
	'INIFAP - CEVAMEX' is given as the hybrid in Chapingo; that is an organization, so variety is missing.
	'Conservation agriculture' (Chapingo) is coded as minimum tillage.
	MISSING: harvest_date.
	NOT PROCESSED: the field maps.
	duplicate_of: the 24 plots in Huamantla (Tlaxcala) are also in hdl:11529/10548715, with the same yields and NDVI.
"

	uri <- "hdl:11529/10548710"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = "RCBD; split plot in Chapingo",
		data_type = "experiment",
		treatment_vars = "N_fertilizer;N_splits",
		response_vars = "yield;NDVI",
		related_to = "overlaps:hdl_11529_10548715",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 95
	)

	f2011 <- ff[basename(ff) == "GreenSeeker Edo. México 2011-2012.xlsx"]
	f2012 <- ff[basename(ff) == "GreenSeeker Edo. México 2012.xlsx"]
	f2013 <- ff[basename(ff) == "GreenSeeker Edo. México 2013.xlsx"]
	f2014 <- ff[basename(ff) == "GreenSeeker Edo. México 2014.xlsx"]
	f2015 <- ff[basename(ff) == "GreenSeeker Edo. México 2015.xlsx"]

	r1 <- carobiner::read.excel.hdr(f2011, sheet="Data-Tejupilco ", hdr=1, skip=3)
	r2 <- carobiner::read.excel.hdr(f2012, sheet="Data-Texcoco (Chapingo)", hdr=1, skip=3, na=c("", "-", "."))
	r3 <- carobiner::read.excel.hdr(f2012, sheet="Data-San Miguel (Tejupilco)", hdr=1, skip=3)
	r4 <- carobiner::read.excel.hdr(f2012, sheet="Data-Metepec", hdr=1, skip=3)
	r5 <- carobiner::read.excel.hdr(f2012, sheet="Data-Cocotitlán (Las Cruces)", hdr=1, skip=3)
	r6 <- carobiner::read.excel.hdr(f2013, sheet="Data-Juchitepec (Los Cedros)", hdr=1, skip=3)
	r10 <- carobiner::read.excel.hdr(f2013, sheet="Data-Huamantla, Tlax", hdr=1, skip=3)
	r7 <- carobiner::read.excel.hdr(f2013, sheet="Data-Temantla (Los Reyes)", hdr=1, skip=3)
	r8 <- carobiner::read.excel.hdr(f2014, sheet="Data-El Batan (Texcoco)", hdr=1, skip=3)
	r9 <- carobiner::read.excel.hdr(f2015, sheet="Data-El Batan (Texcoco)", hdr=1, skip=3)

	# daily weather
	r1w <- carobiner::read.excel(f2011, sheet="Wheather", range="C5:E95", fix_names=TRUE)
	r2w <- carobiner::read.excel(f2012, sheet="Wheather", range="B5:D128", fix_names=TRUE)
	r3w <- carobiner::read.excel(f2012, sheet="Wheather", range="H5:J97", fix_names=TRUE)

	d1 <- data.frame(
		record_id = 1:21,
		trial_id = "Tejupilco 2012",
		location = "Tejupilco",
		planting_date = "2011-12-16",
		irrigated = TRUE,
		irrigation_number = 18L,
		irrigation_dates = "2011-12-18;2011-12-26;2012-01-03;2012-01-11;2012-01-19;2012-01-27;2012-02-04;2012-02-12;2012-02-20;2012-02-28;2012-03-09;2012-03-17;2012-03-25;2012-04-03;2012-04-11;2012-04-19;2012-04-27;2012-05-05",
		variety = "VT-401",
		land_prep_method = "conventional",
		plot_id = paste(r1$Rep_, r1$Plot_, sep="-"),
		rep = r1$Rep_,
		treatment = paste0("N", r1$N.at.Planting_kg.ha),
		N_fertilizer = r1$N.at.Planting_kg.ha,
		P_fertilizer = 200 * 0.46 / 2.29,
		K_fertilizer = 100 * 0.6 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 32.0,
		plot_length = 10,
		plot_width = 3.2,
		row_spacing = 80,
		sampled_plot_area = r1$Plot.size_m.2,
		yield = r1$Yield.at.14pct.hum_kg.ha
	)

	d2 <- data.frame(
		record_id = 22:57,
		trial_id = "Chapingo 2012",
		location = "Chapingo",
		planting_date = "2012-06-14",
		irrigated = FALSE,
		land_prep_method = "minimum tillage",
		plot_id = paste(r2$Rep_, r2$Plot_, sep="-"),
		rep = r2$Rep_,
		treatment = paste0("N", r2$N.at.Planting_kg.ha, "+", r2$Total.N_kg.ha - r2$N.at.Planting_kg.ha),
		N_fertilizer = r2$Total.N_kg.ha,
		N_splits = (r2$N.at.Planting_kg.ha > 0) + (r2$Total.N_kg.ha > r2$N.at.Planting_kg.ha),
		row_spacing = 80,
		sampled_plot_area = r2$Plot.size_m.2,
		plant_density = r2$Harvest.Pop._plants.m.2 * 1000,
		yield = r2$Yield.at.14pct.hum_kg.ha
	)

	d3 <- data.frame(
		record_id = 58:78,
		trial_id = "San Miguel 2012",
		location = "Tejupilco",
		site = "San Miguel",
		planting_date = "2012-06-16",
		irrigated = FALSE,
		variety = "VT-401",
		land_prep_method = "conventional",
		plot_id = paste(r3$Rep_, r3$Plot_, sep="-"),
		rep = r3$Rep_,
		treatment = paste0("N", r3$N.at.Planting_kg.ha),
		N_fertilizer = r3$N.at.Planting_kg.ha,
		P_fertilizer = 200 * 0.46 / 2.29,
		K_fertilizer = 153 * 0.6 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 32.0,
		plot_length = 10,
		plot_width = 3.2,
		row_spacing = 80,
		sampled_plot_area = r3$Plot.size_m.2,
		yield = r3$Yield.at.14pct.hum_kg.ha
	)

	d4 <- data.frame(
		record_id = 79:99,
		trial_id = "Metepec 2012",
		location = "Metepec",
		planting_date = "2012-05-28",
		irrigated = FALSE,
		variety = "HIT-9",
		land_prep_method = "conventional",
		plot_id = paste(r4$Rep_, r4$Plot_, sep="-"),
		rep = r4$Rep_,
		treatment = paste0("N", r4$N.at.Planting_kg.ha),
		N_fertilizer = r4$N.at.Planting_kg.ha,
		P_fertilizer = 200 * 0.46 / 2.29,
		K_fertilizer = 100 * 0.6 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 32.0,
		plot_length = 10,
		plot_width = 3.2,
		row_spacing = 80,
		sampled_plot_area = r4$Plot.size_m.2,
		yield = r4$Yield.at.14pct.hum_kg.ha
	)

	d5 <- data.frame(
		record_id = 100:120,
		trial_id = "Cocotitlán 2012",
		location = "Cocotitlán",
		site = "Las Cruces",
		planting_date = "2012-05-25",
		irrigated = FALSE,
		variety = "Niebla",
		land_prep_method = "conventional",
		plot_id = paste(r5$Rep_, r5$Plot_, sep="-"),
		rep = r5$Rep_,
		treatment = paste0("N", r5$N.at.Planting_kg.ha),
		N_fertilizer = r5$N.at.Planting_kg.ha,
		P_fertilizer = 163 * 0.46 / 2.29,
		K_fertilizer = 100 * 0.6 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 80,
		plot_length = 10,
		plot_width = 8,
		row_spacing = 80,
		sampled_plot_area = r5$Plot.size_m.2,
		plant_density = 10000 * r5$Harvest.Pop._plants.m.2 / r5$Plot.size_m.2,
		yield = r5$Yield.at.14pct.hum_kg.ha
	)

	d6 <- data.frame(
		record_id = 121:141,
		trial_id = "Juchitepec 2013",
		location = "Juchitepec",
		site = "Los Cedros",
		planting_date = "2013-05-08",
		irrigated = FALSE,
		variety = "H-58",
		land_prep_method = "conventional",
		plot_id = paste(r6$Rep_, r6$Plot_, sep="-"),
		rep = r6$Rep_,
		treatment = paste0("N", r6$N.at.Planting_kg.ha),
		N_fertilizer = r6$N.at.Planting_kg.ha,
		P_fertilizer = 174 * 0.46 / 2.29,
		K_fertilizer = 117 * 0.6 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 81.6,
		plot_length = 12,
		row_spacing = 85,
		sampled_plot_area = r6$Plot.size_m.2,
		plant_density = r6$Harvest.Pop._plants.m.2 * 10000,
		yield = r6$Yield.at.14pct.hum_kg.ha
	)

	d7 <- data.frame(
		record_id = 142:162,
		trial_id = "Temamatla 2013",
		location = "Temamatla",
		site = "Los Reyes",
		planting_date = "2013-05-11",
		irrigated = FALSE,
		variety = "Insurgente",
		land_prep_method = "conventional",
		plot_id = paste(r7$Rep_, r7$Plot_, sep="-"),
		rep = r7$Rep_,
		treatment = paste0("N", r7$N.at.Planting_kg.ha),
		N_fertilizer = r7$N.at.Planting_kg.ha,
		P_fertilizer = 183 * 0.46 / 2.29,
		K_fertilizer = 125 * 0.6 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 68.0,
		plot_length = 10,
		plot_width = 6.8,
		row_spacing = 85,
		sampled_plot_area = r7$Plot.size_m.2,
		plant_density = r7$Harvest.Pop._plants.m.2 * 10000,
		yield = r7$Yield.at.14pct.hum_kg.ha
	)

	d8 <- data.frame(
		record_id = 163:177,
		trial_id = "El Batán 2014",
		location = "El Batán",
		on_farm = FALSE,
		planting_date = "2014-05-20",
		irrigated = TRUE,
		irrigation_number = 1L,
		irrigation_dates = "2014-05-21",
		variety = "CML457/CML459//CHWE239",
		land_prep_method = "conventional",
		plot_id = paste(r8$Rep_, r8$Plot_, sep="-"),
		rep = r8$Rep_,
		treatment = paste0("N", r8$N.at.Planting_kg.ha),
		N_fertilizer = r8$N.at.Planting_kg.ha,
		P_fertilizer = 40 / 2.29,
		fertilizer_type = NA,
		plot_area = 48,
		plot_length = 8,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r8$Plot.size_m.2,
		plant_density = 10000 * r8$Harvest.Pop._plants.m.2 / r8$Plot.size_m.2,
		yield = r8$Yield.at.14pct.hum_kg.ha
	)

	d9 <- data.frame(
		record_id = 178:192,
		trial_id = "El Batán 2015",
		location = "El Batán",
		on_farm = FALSE,
		planting_date = "2015-05-28",
		irrigated = FALSE,
		variety = "HC8",
		land_prep_method = "conventional",
		plot_id = paste(r9$Rep_, r9$Plot_, sep="-"),
		rep = r9$Rep_,
		treatment = paste0("N", r9$N.at.Planting_kg.ha),
		N_fertilizer = r9$N.at.Planting_kg.ha,
		P_fertilizer = 40 / 2.29,
		fertilizer_type = "TSP",
		plot_area = 48,
		plot_length = 8,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r9$Plot.size_m.2,
		yield = r9$Yield.at.14pct.hum_kg.ha
	)

	# the same plots, with the same yields and NDVI, are in hdl_11529_10548715
	d10 <- data.frame(
		record_id = 193:216,
		trial_id = "Huamantla 2013",
		location = "Huamantla",
		planting_date = "2013-05-19",
		irrigated = TRUE,
		irrigation_number = 1L,
		irrigation_dates = "2013-05-30",
		variety = "H-40",
		land_prep_method = "conventional",
		plot_id = paste(r10$Rep_, r10$Plot_, sep="-"),
		rep = r10$Rep_,
		treatment = paste0("N", r10$Total.N_kg.ha),
		N_fertilizer = r10$Total.N_kg.ha,
		P_fertilizer = 46 / 2.29,
		fertilizer_type = "TSP",
		plot_area = 64,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r10$Plot.size_m.2,
		plant_density = r10$Harvest.Pop._plants.m.2 * 10000,
		yield = r10$Yield.at.14pct.hum_kg.ha,
		duplicate_of = "hdl_11529_10548715"
	)

	d <- carobiner::bindr(d1, d2, d3, d4, d5, d6, d7, d8, d9, d10)

	loc <- data.frame(
		location = c("Tejupilco", "Chapingo", "Metepec", "Cocotitlán", "Juchitepec", "Temamatla", "El Batán", "Huamantla"),
		adm2 = c("Tejupilco", "Texcoco", "Metepec", "Cocotitlán", "Juchitepec", "Temamatla", "Texcoco", "Huamantla"),
		longitude = c(-100.153, -98.884, -99.605, -98.864, -98.88, -98.868, -98.8478, -97.9234),
		latitude = c(18.906, 19.493, 19.251, 19.234, 19.094, 19.201, 19.53305, 19.3185),
		elevation = c(NA, NA, NA, NA, NA, NA, 2274, NA),
		geo_uncertainty = c(41000, 5000, 10000, 4000, 12000, 8000, NA, 16000),
		geo_from_source = c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE),
		geo_source = c("LLM memory", "LLM memory", "LLM memory", "LLM memory", "LLM memory", "LLM memory", NA, "GeoNames")
	)
	stopifnot(d$location %in% loc$location)
	d <- merge(d, loc, by="location")
	d <- d[order(d$record_id), ]
	d$rep <- as.integer(d$rep)

	d$country <- "Mexico"
	d$adm1 <- ifelse(d$location == "Huamantla", "Tlaxcala", "México")
	d$crop <- "maize"
	d$is_survey <- FALSE
	d$drought <- d$location == "Huamantla"
	d$yield_part <- "grain"
	# "Yield at 14% hum"
	d$yield_moisture <- 14

	# in the other trials all N was applied at planting
	d$N_splits <- ifelse(is.na(d$N_splits), d$N_fertilizer > 0, d$N_splits)
	d$N_splits <- as.integer(d$N_splits)

	# the N product is not reported
	d$fertilizer_type[d$N_fertilizer > 0] <- paste0("unknown;", d$fertilizer_type[d$N_fertilizer > 0])
	d$fertilizer_type <- gsub(";NA", "", d$fertilizer_type)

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
		date = c("2012-02-01", "2012-02-08", "2012-02-15", "2012-02-22", "2012-03-05", "2012-03-15", "2012-03-28"),
		growth_stage = c("V5-V6", "V6", "V6-V7", "V7", "V7-V8", "V8", "V8-V9")
	)
	dlong2 <- to_long(r2, d2$record_id,
		date = c("2012-07-20", "2012-07-27", "2012-08-03", "2012-08-10", "2012-08-17", "2012-08-23", "2012-08-30", "2012-09-06", "2012-10-19"),
		growth_stage = c("V4", "V5", "V6", "V7", "V8", "V10", "V13", "VT", NA)
	)
	dlong3 <- to_long(r3, d3$record_id,
		date = c("2012-07-23", "2012-08-01", "2012-08-08", "2012-08-15", "2012-08-24", "2012-09-05", "2012-09-20"),
		growth_stage = c("V4", "V5-V6", "V6", "V6-V7", "V7", "V7-V8", "V9-V10")
	)
	dlong4 <- to_long(r4, d4$record_id,
		date = c("2012-08-01", "2012-08-09", "2012-08-17", "2012-08-24", "2012-08-30", "2012-09-13", "2012-09-19"),
		growth_stage = c("V4", "V4", "V4-V5", "V5", "V5-V6", "V6", "V7")
	)
	dlong5 <- to_long(r5, d5$record_id,
		date = c("2012-07-10", "2012-07-18", "2012-07-27", "2012-08-03"),
		growth_stage = c("V6", "V7", "V8", "V9")
	)
	dlong6 <- to_long(r6, d6$record_id,
		date = c("2013-07-11", "2013-07-19", "2013-07-26", "2013-08-05", "2013-08-14"),
		growth_stage = c("V7", "V8", "V9", "V11", "VT")
	)
	dlong7 <- to_long(r7, d7$record_id,
		date = c("2013-07-11", "2013-07-20", "2013-07-27", "2013-08-06", "2013-08-15"),
		growth_stage = c("V7", "V8", "V9", "V11", "VT")
	)
	dlong8 <- to_long(r8, d8$record_id,
		date = c("2014-06-14", "2014-06-27", "2014-07-10", "2014-07-16", "2014-07-23"),
		growth_stage = c("V5", NA, NA, "V7", "V7")
	)
	dlong9 <- to_long(r9, d9$record_id,
		date = c("2015-07-03", "2015-07-10", "2015-08-14", "2015-08-24", "2015-09-04", "2015-09-14", "2015-09-21"),
		growth_stage = c("V4-V5", "V6-V7", "V7-V8", "V9", "V10", "V11-V12", "V13-V14")
	)

	dlong10 <- to_long(r10, d10$record_id,
		date = c("2013-06-07", "2013-06-14", "2013-06-23", "2013-07-01", "2013-07-06", "2013-07-13", "2013-07-20", "2013-08-03", "2013-08-31"),
		growth_stage = c("V4", "V5", "V6", "V7", "V8", "V9", "V10", "V12", NA)
	)

	dlong <- rbind(dlong1, dlong2, dlong3, dlong4, dlong5, dlong6, dlong7, dlong8, dlong9, dlong10)
	dlong <- dlong[!is.na(dlong$NDVI), ]

	wth1 <- data.frame(
		location = "Tejupilco",
		station_name = "Temascaltepec",
		date = as.character(as.Date(r1w$Date)),
		tmax = r1w$Temp.Max,
		tmin = r1w$Temp.min
	)

	wth2 <- data.frame(
		location = "Tejupilco",
		station_name = "Temascaltepec",
		date = as.character(as.Date(r2w$Date)),
		tmax = r2w$Temp.Max,
		tmin = r2w$Temp.min
	)

	wth3 <- data.frame(
		location = "Metepec",
		station_name = "Almoloya de Juárez",
		date = as.character(as.Date(r3w$Date)),
		tmax = r3w$Temp.Max,
		tmin = r3w$Temp.min
	)

	wth <- carobiner::bindr(wth1, wth2, wth3)
	wth <- wth[!(is.na(wth$tmax) & is.na(wth$tmin)), ]
	wth <- merge(wth, loc, by="location")
	wth$country <- "Mexico"
	wth$adm1 <- "México"

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues=issues, notes=notes)
}
