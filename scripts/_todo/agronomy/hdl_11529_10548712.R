# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Querétaro.

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Querétaro.
"

issues <- "
	Treatment 8 had 60 kg N/ha at planting and a second, variable dose based on the GreenSeeker.
	The total N of treatment 8 is not reported for 2012, Pedro Escobedo 2013, Guadalupe Septién 2014,
	Pedro Escobedo (1) 2016 and one plot of Pedro Escobedo 2015 (16 plots); N_fertilizer is missing there.
	P and K rates (e.g. 92 kg/ha TSP, 30 kg/ha KCl) are assumed to be P2O5 and K2O, not product.
	Zinc sulfate (5.5 kg/ha) and iron sulfate (3.5 kg/ha) are assumed to be amounts of Zn and Fe.
	Yields in Pedro Escobedo (1) 2016 are very high (up to 21.8 t/ha), with about 100000 plants/ha.
	Pedro Escobedo 2015: irrigation is given as '-', so it is not known if the crop was irrigated.
	It is not reported if the trials were on farm or on a station.
"

notes <- "
	Phenology stages are in the long table, with the NDVI on the same date.
	sampled_plot_area is the harvested area ('Plot size' in the data sheets); plot_area is from the Map sheets.
	plant_density is the population at harvest.
	The N product is not reported; it is 'unknown' in fertilizer_type.
	Coordinates are for the municipality or town; geo_uncertainty is from the borders in GADM 4.1.
	The planting date of Pedro Escobedo 2012 was typed as 2022-05-14; it is 2012-05-14.
	The NDVI date 2022-07-08 of Pedro Escobedo (2) 2016 is 2016-07-08.
	Two NDVI values of Guadalupe Septién 2012 were typed as '0,893' and 'O.825'.
	Pedro Escobedo (2) 2016: four plots were flooded; three of them have a yield of 0, as reported.
	Guadalupe Septién 2014: two plots were lost because of excess humidity; their yield is 0.
	In Pedro Escobedo 2015, one plot of treatment 2 (N60) has 'N total' 0; that was ignored.
	El Ahorcado 2015 had hail on 2015-07-24.
	row_spacing is missing where the row width in the Map sheet does not agree with the plot area.
	All plots have number 1 in the source, or no number; plot_id is therefore missing.
	'Conservation agriculture' is coded as minimum tillage.
	Weather data of San Juan del Río are for all sites in Pedro Escobedo.
	Minimum temperatures below zero in May and June 2013 (e.g. -39 C) were removed.
	The first day of the weather data of 2013 (planting) was left out; the date is a text.
	MISSING: harvest_date.
	NOT PROCESSED: the field maps.
"

	uri <- "hdl:11529/10548712"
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

	f2012 <- ff[basename(ff) == "GreenSeeker Queretaro 2012.xlsx"]
	f2013 <- ff[basename(ff) == "GreenSeeker Queretaro 2013.xlsx"]
	f2014 <- ff[basename(ff) == "GreenSeeker Queretaro 2014.xlsx"]
	f2015 <- ff[basename(ff) == "GreenSeeker Queretaro 2015.xlsx"]
	f2016 <- ff[basename(ff) == "GreenSeeker Queretaro 2016.xlsx"]

	r1 <- carobiner::read.excel.hdr(f2012, sheet="Data-Pedro Escobedo ", hdr=1, skip=3)
	r2 <- carobiner::read.excel.hdr(f2012, sheet="Data-Guadalupe Septién", hdr=1, skip=3)
	r3 <- carobiner::read.excel.hdr(f2013, sheet="Data-Pedro Escobedo ", hdr=1, skip=3)
	r4 <- carobiner::read.excel.hdr(f2013, sheet="Data-Pedro Escobedo-El Ahorcado", hdr=1, skip=3)
	r5 <- carobiner::read.excel.hdr(f2013, sheet="Data-Pedro Escobedo-Gpe Septien", hdr=1, skip=3)
	r6 <- carobiner::read.excel.hdr(f2014, sheet="Data-Pedro Escobedo-Gpe Septie ", hdr=1, skip=3, na=c("", "loss due to excess humidity"))
	r7 <- carobiner::read.excel.hdr(f2014, sheet="Data-Pedro Escobedo-El Ahorcado", hdr=1, skip=3)
	r8 <- carobiner::read.excel.hdr(f2015, sheet="Data-Pedro Escobedo", hdr=1, skip=3)
	r9 <- carobiner::read.excel.hdr(f2015, sheet="Data-Pedro Escobedo-El Ahorcado", hdr=1, skip=3)
	r10 <- carobiner::read.excel.hdr(f2016, sheet="Data-Pedro Escobedo (1)  ", hdr=1, skip=3)
	r11 <- carobiner::read.excel.hdr(f2016, sheet="Data-Pedro Escobedo (2)  ", hdr=1, skip=3, na=c("", "flood", "Inundacion"))

	# daily weather
	r1w <- carobiner::read.excel(f2012, sheet="Wheather", range="C5:E126", fix_names=TRUE)
	r2w <- carobiner::read.excel(f2013, sheet="Wheather", range="C7:E167", fix_names=TRUE, col_names=c("Date", "tmax", "tmin"), na="no registro datos")
	r3w <- carobiner::read.excel(f2014, sheet="Wheather", range="C6:E134", fix_names=TRUE, col_names=c("Date", "tmax", "tmin"), na="no registro datos")

	d1 <- data.frame(
		record_id = 1:24,
		trial_id = "Pedro Escobedo 2012",
		location = "Pedro Escobedo",
		planting_date = "2012-05-14",
		irrigated = TRUE,
		irrigation_number = 4L,
		irrigation_dates = "2012-05-01;2012-06-14;2012-07-20;2012-09-10",
		variety = "Puma",
		land_prep_method = "conventional",
		rep = r1$Rep_,
		treatment = ifelse(r1$TRT_ == 8, "GreenSeeker", paste0("N", r1$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r1$TRT_ == 8, NA, r1$N.at.Planting_kg.ha),
		N_splits = ifelse(r1$TRT_ == 8, 2, r1$N.at.Planting_kg.ha > 0),
		P_fertilizer = 92 / 2.29,
		K_fertilizer = 30 / 1.2051,
		Zn_fertilizer = 5.5,
		Fe_fertilizer = 3.5,
		fertilizer_type = "TSP;KCl;FeSO4;ZnSO4",
		plot_area = 90,
		plot_length = 15,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r1$Plot.size_m.2,
		plant_density = r1$Harvest.Pop._plants.m.2 * 10000,
		yield = r1$Yield.at.14pct.hum_kg.ha
	)

	d2 <- data.frame(
		record_id = 25:48,
		trial_id = "Guadalupe Septién 2012",
		location = "Guadalupe Septién",
		planting_date = "2012-05-30",
		irrigated = TRUE,
		irrigation_number = 3L,
		irrigation_dates = "2012-05-15;2012-07-03;2012-09-22",
		variety = "Jabalí",
		land_prep_method = "conventional",
		rep = r2$Rep_,
		treatment = ifelse(r2$TRT_ == 8, "GreenSeeker", paste0("N", r2$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r2$TRT_ == 8, NA, r2$N.at.Planting_kg.ha),
		N_splits = ifelse(r2$TRT_ == 8, 2, r2$N.at.Planting_kg.ha > 0),
		P_fertilizer = 92 / 2.29,
		K_fertilizer = 30 / 1.2051,
		Zn_fertilizer = 5.5,
		Fe_fertilizer = 3.5,
		fertilizer_type = "TSP;KCl;FeSO4;ZnSO4",
		plot_area = 90,
		plot_length = 15,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r2$Plot.size_m.2,
		plant_density = r2$Harvest.Pop._plants.m.2 * 10000,
		yield = r2$Yield.at.14pct.hum_kg.ha
	)

	d3 <- data.frame(
		record_id = 49:72,
		trial_id = "Pedro Escobedo 2013",
		location = "Pedro Escobedo",
		planting_date = "2013-04-24",
		irrigated = TRUE,
		irrigation_number = 4L,
		irrigation_dates = "2013-04-11;2013-06-04;2013-07-01;2013-08-02",
		variety = "Cimarrón",
		land_prep_method = "conventional",
		rep = r3$Rep_,
		treatment = ifelse(r3$TRT_ == 8, "GreenSeeker", paste0("N", r3$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r3$TRT_ == 8, NA, r3$N.at.Planting_kg.ha),
		N_splits = ifelse(r3$TRT_ == 8, 2, r3$N.at.Planting_kg.ha > 0),
		P_fertilizer = 92 / 2.29,
		K_fertilizer = 30 / 1.2051,
		Zn_fertilizer = 5.5,
		Fe_fertilizer = 3.5,
		fertilizer_type = "TSP;KCl;FeSO4;ZnSO4",
		plot_area = 90,
		plot_length = 15,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r3$Plot.size_m.2,
		plant_density = r3$Harvest.Pop._plants.m.2 * 10000,
		yield = r3$Yield.at.14pct.hum_kg.ha
	)

	d4 <- data.frame(
		record_id = 73:96,
		trial_id = "El Ahorcado 2013",
		location = "El Ahorcado",
		planting_date = "2013-05-20",
		irrigated = TRUE,
		irrigation_number = 4L,
		irrigation_dates = "2013-05-08;2013-07-04;2013-08-14;2013-09-10",
		variety = "Cimarrón",
		land_prep_method = "conventional",
		rep = r4$Rep_,
		treatment = ifelse(r4$TRT_ == 8, "GreenSeeker", paste0("N", r4$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r4$TRT_ == 8, r4$N.total_kg.ha, r4$N.at.Planting_kg.ha),
		N_splits = ifelse(r4$TRT_ == 8, 2, r4$N.at.Planting_kg.ha > 0),
		P_fertilizer = 115 / 2.29,
		K_fertilizer = 60 / 1.2051,
		Zn_fertilizer = 5.5,
		Fe_fertilizer = 3.5,
		fertilizer_type = "SSP;KCl;FeSO4;ZnSO4",
		plot_area = 90,
		plot_length = 15,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r4$Plot.size_m.2,
		yield = r4$Yield.at.14pct.hum_kg.ha
	)

	d5 <- data.frame(
		record_id = 97:120,
		trial_id = "Guadalupe Septién 2013",
		location = "Guadalupe Septién",
		planting_date = "2013-05-04",
		irrigated = TRUE,
		irrigation_number = 4L,
		irrigation_dates = "2013-05-05;2013-06-08;2013-08-03;2013-09-05",
		variety = "Puma",
		land_prep_method = "minimum tillage",
		rep = r5$Rep_,
		treatment = ifelse(r5$TRT_ == 8, "GreenSeeker", paste0("N", r5$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r5$TRT_ == 8, r5$N.total_kg.ha, r5$N.at.Planting_kg.ha),
		N_splits = ifelse(r5$TRT_ == 8, 2, r5$N.at.Planting_kg.ha > 0),
		P_fertilizer = 92 / 2.29,
		K_fertilizer = 30 / 1.2051,
		Zn_fertilizer = 5.5,
		Fe_fertilizer = 3.5,
		fertilizer_type = "SSP;KCl;FeSO4;ZnSO4",
		plot_area = 60,
		plot_length = 10,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r5$Plot.size_m.2,
		yield = r5$Yield.at.14pct.hum_kg.ha
	)

	# two plots have no data because of "loss due to excess humidity"
	d6 <- data.frame(
		record_id = 121:144,
		trial_id = "Guadalupe Septién 2014",
		location = "Guadalupe Septién",
		planting_date = "2014-05-30",
		irrigated = TRUE,
		irrigation_number = 4L,
		irrigation_dates = "2014-05-31;2014-06-28;2014-07-30;2014-09-04",
		variety = "Caimán",
		land_prep_method = "conventional",
		waterlogging = is.na(r6$Yield.at.14pct.hum_kg.ha),
		rep = r6$Rep_,
		treatment = ifelse(r6$TRT_ == 8, "GreenSeeker", paste0("N", r6$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r6$TRT_ == 8, NA, r6$N.at.Planting_kg.ha),
		N_splits = ifelse(r6$TRT_ == 8, 2, r6$N.at.Planting_kg.ha > 0),
		P_fertilizer = 60 / 2.29,
		K_fertilizer = 30 / 1.2051,
		fertilizer_type = "SSP;KCl",
		plot_area = 84.0,
		plot_length = 14,
		sampled_plot_area = r6$Plot.size_m.2,
		plant_density = r6$Harvest.Pop._plants.m.2 * 10000,
		yield = ifelse(is.na(r6$Yield.at.14pct.hum_kg.ha), 0, r6$Yield.at.14pct.hum_kg.ha)
	)

	d7 <- data.frame(
		record_id = 145:168,
		trial_id = "El Ahorcado 2014",
		location = "El Ahorcado",
		planting_date = "2014-06-03",
		irrigated = TRUE,
		irrigation_number = 2L,
		irrigation_dates = "2014-08-15;2014-09-18",
		variety = "NM-1078",
		land_prep_method = "conventional",
		rep = r7$Rep_,
		treatment = ifelse(r7$TRT_ == 8, "GreenSeeker", paste0("N", r7$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r7$TRT_ == 8, r7$N.total_kg.ha, r7$N.at.Planting_kg.ha),
		N_splits = ifelse(r7$TRT_ == 8, 2, r7$N.at.Planting_kg.ha > 0),
		P_fertilizer = 115 / 2.29,
		K_fertilizer = 90 / 1.2051,
		fertilizer_type = "SSP;KCl",
		plot_area = 90.0,
		plot_length = 15,
		sampled_plot_area = r7$Plot.size_m.2,
		plant_density = r7$Harvest.Pop._plants.m.2 * 10000,
		yield = r7$Yield.at.14pct.hum_kg.ha
	)

	d8 <- data.frame(
		record_id = 169:192,
		trial_id = "Pedro Escobedo 2015",
		location = "Pedro Escobedo",
		planting_date = "2015-05-21",
		variety = "Antílope",
		land_prep_method = "minimum tillage",
		rep = r8$Rep_,
		treatment = ifelse(r8$TRT_ == 8, "GreenSeeker", paste0("N", r8$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r8$TRT_ == 8, r8$N.total_kg.ha, r8$N.at.Planting_kg.ha),
		N_splits = ifelse(r8$TRT_ == 8, 2, r8$N.at.Planting_kg.ha > 0),
		P_fertilizer = 60 / 2.29,
		K_fertilizer = 60 / 1.2051,
		fertilizer_type = "SSP;KCl",
		plot_area = 96.0,
		plot_length = 15,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r8$Plot.size_m.2,
		plant_density = r8$Harvest.Pop._plants.m.2 * 10000,
		yield = r8$Yield.at.14pct.hum_kg.ha
	)

	d9 <- data.frame(
		record_id = 193:216,
		trial_id = "El Ahorcado 2015",
		location = "El Ahorcado",
		planting_date = "2015-05-24",
		irrigated = TRUE,
		irrigation_number = 1L,
		irrigation_dates = "2015-08-14",
		variety = "Caimán",
		land_prep_method = "minimum tillage",
		rep = r9$Rep_,
		treatment = ifelse(r9$TRT_ == 8, "GreenSeeker", paste0("N", r9$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r9$TRT_ == 8, r9$N.total_kg.ha, r9$N.at.Planting_kg.ha),
		N_splits = ifelse(r9$TRT_ == 8, 2, r9$N.at.Planting_kg.ha > 0),
		P_fertilizer = 115 / 2.29,
		K_fertilizer = 90 / 1.2051,
		fertilizer_type = "SSP;KCl",
		plot_area = 96.0,
		plot_length = 15,
		sampled_plot_area = r9$Plot.size_m.2,
		plant_density = r9$Harvest.Pop._plants.m.2 * 10000,
		yield = r9$Yield.at.14pct.hum_kg.ha,
		season_constraint = "hail"
	)

	d10 <- data.frame(
		record_id = 217:240,
		trial_id = "Pedro Escobedo (1) 2016",
		location = "Pedro Escobedo",
		planting_date = "2016-04-10",
		irrigated = TRUE,
		irrigation_number = 3L,
		irrigation_dates = "2016-03-23;2016-06-05;2016-07-15",
		variety = "Antílope",
		land_prep_method = "conventional",
		rep = as.integer(gsub("R", "", r10$Rep_)),
		treatment = ifelse(r10$TRT_ == 8, "GreenSeeker", paste0("N", r10$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r10$TRT_ == 8, NA, r10$N.at.Planting_kg.ha),
		N_splits = ifelse(r10$TRT_ == 8, 2, r10$N.at.Planting_kg.ha > 0),
		P_fertilizer = 92 / 2.29,
		K_fertilizer = 60 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 90,
		plot_length = 15,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r10$Plot.size_m.2,
		plant_density = r10$Harvest.Pop._plants.m.2,
		yield = r10$Yield.at.14pct.hum_kg.ha
	)

	# flooded plots have "flood" or "Inundacion" instead of NDVI from the third date
	d11 <- data.frame(
		record_id = 241:264,
		trial_id = "Pedro Escobedo (2) 2016",
		location = "Pedro Escobedo",
		planting_date = "2016-05-21",
		irrigated = TRUE,
		irrigation_number = 2L,
		irrigation_dates = "2016-05-29;2016-07-26",
		variety = "Berrendo",
		land_prep_method = "conventional",
		flood = is.na(r11$NDVI_42565),
		rep = as.integer(gsub("R", "", r11$Rep_)),
		treatment = ifelse(r11$TRT_ == 8, "GreenSeeker", paste0("N", r11$N.at.Planting_kg.ha)),
		N_fertilizer = r11$N.at.Planting_kg.ha,
		N_splits = ifelse(r11$TRT_ == 8, 2, r11$N.at.Planting_kg.ha > 0),
		P_fertilizer = 46 / 2.29,
		K_fertilizer = 30 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 72,
		plot_length = 12,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r11$Plot.size_m.2,
		plant_density = ifelse(r11$Harvest.Pop._plants.m.2 == 0, NA, r11$Harvest.Pop._plants.m.2 * 10000),
		yield = r11$Yield.at.14pct.hum_kg.ha
	)

	d <- carobiner::bindr(d1, d2, d3, d4, d5, d6, d7, d8, d9, d10, d11)

	loc <- data.frame(
		location = c("Pedro Escobedo", "Guadalupe Septién", "El Ahorcado"),
		adm2 = "Pedro Escobedo",
		longitude = c(-100.143, -100.1119, -100.143),
		latitude = c(20.499, 20.5284, 20.499),
		geo_uncertainty = c(19000, 5000, 19000),
		geo_from_source = FALSE,
		geo_source = c("LLM memory", "GeoNames", "LLM memory")
	)
	stopifnot(d$location %in% loc$location)
	d <- merge(d, loc, by="location")
	d <- d[order(d$record_id), ]
	d$rep <- as.integer(d$rep)

	d$country <- "Mexico"
	d$adm1 <- "Querétaro"
	d$crop <- "maize"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$drought <- FALSE
	d$yield_part <- "grain"
	# "Yield at 14% hum"
	d$yield_moisture <- 14

	# in the other trials all N was applied at planting
	d$N_splits <- ifelse(is.na(d$N_splits), d$N_fertilizer > 0, d$N_splits)
	d$N_splits <- as.integer(d$N_splits)

	# the N product is not reported
	d$fertilizer_type <- ifelse(d$treatment == "N0", d$fertilizer_type, paste0("unknown;", d$fertilizer_type))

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
		date = c("2012-06-12", "2012-06-19", "2012-06-26", "2012-07-03", "2012-07-10", "2012-07-17", "2012-07-23", "2012-07-31"),
		growth_stage = c("V3", "V3", "V4", "V5", "V6", "V7", "V8", "V9")
	)
	# two values are not numbers: "0,893" and "O.825"
	dlong2 <- to_long(transform(r2, NDVI_41107 = gsub(",", ".", NDVI_41107), NDVI_41135 = gsub("O", "0", NDVI_41135)), d2$record_id,
		date = c("2012-06-19", "2012-06-26", "2012-07-03", "2012-07-10", "2012-07-17", "2012-07-23", "2012-07-31", "2012-08-07", "2012-08-14"),
		growth_stage = c("V2", "V3", "V4", "V5", "V6", "V7", "V8", "V9", "V10")
	)
	dlong3 <- to_long(r3, d3$record_id,
		date = c("2013-05-30", "2013-06-06", "2013-06-14", "2013-06-22", "2013-06-29", "2013-07-08"),
		growth_stage = c("V3", "V4", "V5", "V6", "V7", "V8")
	)
	dlong4 <- to_long(r4, d4$record_id,
		date = c("2013-06-15", "2013-06-22", "2013-06-29", "2013-07-14", "2013-07-21", "2013-07-28"),
		growth_stage = c("V3", "V4", "V5", "V7", "V8", "V9")
	)
	dlong5 <- to_long(r5, d5$record_id,
		date = c("2013-06-07", "2013-06-14", "2013-06-22", "2013-06-29", "2013-07-08", "2013-07-14", "2013-07-21"),
		growth_stage = c("V3", "V4", "V5", "V6", "V7", "V8", "V9")
	)
	dlong6 <- to_long(r6, d6$record_id,
		date = c("2014-07-22", "2014-07-30", "2014-08-05", "2014-08-13", "2014-08-19", "2014-08-26", "2014-09-02"),
		growth_stage = c("V3", "V4", "V5", "V6", "V7", "V8", "V9")
	)
	dlong7 <- to_long(r7, d7$record_id,
		date = c("2014-07-08", "2014-07-15", "2014-07-22", "2014-07-29", "2014-08-05"),
		growth_stage = c("V4", "V5", "V6", "V7", "V8")
	)
	dlong8 <- to_long(r8, d8$record_id,
		date = c("2015-06-21", "2015-06-30", "2015-07-05", "2015-07-12", "2015-08-04"),
		growth_stage = c("V4", "V5", "V6", "V7", "V11")
	)
	dlong9 <- to_long(r9, d9$record_id,
		date = c("2015-06-21", "2015-06-29", "2015-07-05", "2015-07-12", "2015-07-28", "2015-08-04"),
		growth_stage = c("V4", "V5", "V6", "V7", "V10", "V11")
	)
	dlong10 <- to_long(r10, d10$record_id,
		date = c("2016-05-09", "2016-05-16", "2016-05-23", "2016-05-30", "2016-06-16", "2016-06-22", "2016-06-30"),
		growth_stage = c("V3-V4", "V4-V5", "V5-V6", "V6-V7", "V9-V10", "V10-V11", "V11-V12")
	)
	dlong11 <- to_long(r11, d11$record_id,
		date = c("2016-06-06", "2016-07-08", "2016-07-14", "2016-07-26", "2016-08-02", "2016-08-10"),
		growth_stage = c("V3", "V6", "V7", "V10", "V11", "V12")
	)

	dlong <- rbind(dlong1, dlong2, dlong3, dlong4, dlong5, dlong6, dlong7, dlong8, dlong9, dlong10, dlong11)
	dlong <- dlong[!is.na(dlong$NDVI), ]

	wth1 <- data.frame(
		location = "Pedro Escobedo",
		station_name = "San Juan del Río",
		date = as.character(as.Date(r1w$Date)),
		tmax = r1w$Temp.Max,
		tmin = r1w$Temp.min
	)

	# minimum temperatures below zero are not possible in May and June
	wth2 <- data.frame(
		location = "Pedro Escobedo",
		station_name = "San Juan del Río",
		date = as.character(as.Date(r2w$Date)),
		tmax = r2w$tmax,
		tmin = ifelse(r2w$tmin < 0, NA, r2w$tmin)
	)

	wth3 <- data.frame(
		location = "Pedro Escobedo",
		station_name = "San Juan del Río",
		date = as.character(as.Date(r3w$Date)),
		tmax = r3w$tmax,
		tmin = r3w$tmin
	)

	wth <- carobiner::bindr(wth1, wth2, wth3)
	wth <- wth[!(is.na(wth$tmax) & is.na(wth$tmin)), ]
	wth <- merge(wth, loc, by="location")
	wth$country <- "Mexico"
	wth$adm1 <- "Querétaro"

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues=issues, notes=notes)
}
