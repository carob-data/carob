# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Morelos

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Morelos.
"

issues <- "
	The yields and plant densities of Miacatlán 2016 and Amacuzac 2016 are the same (21 plots).
	They were kept for Amacuzac, where they agree with the N rates and NDVI, and are missing for Miacatlán.
	P and K rates (70 kg/ha 'super fosfato triple', 60 kg/ha KCl) are assumed to be P2O5 and K2O, not product.
	The place in Morelos of the trial of 2014 is not reported.
	Harvested areas in Amacuzac 2018 are very small (0.55 to 5.2 m2), so the yields are not precise.
	It is not reported if the trials were on farm or on a station.
"

notes <- "
	Phenology stages are in the long table, with the NDVI on the same date.
	sampled_plot_area is the harvested area ('Plot size' in the data sheets); plot_area is from the Map sheets.
	plant_density is the population at harvest.
	Site names of the 2015 trials are from the sheet 'Curated data' in 'algorithm maize-Morelos.xlsx'.
	Coordinates are for the municipality; geo_uncertainty is the distance to its farthest border (GADM 4.1).
	Stage 'V15-V6' (Amacuzac 2016-08-20) was read as V15-V16.
	The date 03/08/207 (Amacuzac 2017) is 2017-08-03, as in the data sheet.
	A maximum temperature of 59.1 C on three days (Miacatlán 2016) was removed.
	Trials with drought 'Yes' have drought=TRUE; for 2014 to 2017 it was not reported.
	The N product is not reported; it is 'unknown' in fertilizer_type.
	'Conservation agriculture' (2018) is coded as minimum tillage.
	The trials of Miacatlán 2017 and 2018 and of El Terrero 2019 to 2021 have the same layout.
	They may be on the same plots, so that yields can include effects of N applied in earlier years.
	MISSING: harvest_date.
	NOT PROCESSED: the field maps; the calibration in 'algorithm maize-Morelos.xlsx'.
	NOT PROCESSED: mean yields of a trial in Huazulco (2016) and a second one in Amacuzac (2015) in that file.
"

	uri <- "hdl:11529/10548668"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=4, minor=0,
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

	f2014 <- ff[basename(ff) == "GreenSeeker-Morelos2014.xlsx"]
	f2015 <- ff[basename(ff) == "GreenSeeker-Morelos2015.xlsx"]
	f2016 <- ff[basename(ff) == "GreenSeeker-Morelos2016.xlsx"]
	f2017 <- ff[basename(ff) == "GreenSeeker-Morelos2017.xlsx"]
	f2018 <- ff[basename(ff) == "GreenSeeker-Morelos2018.xlsx"]
	f2019 <- ff[basename(ff) == "GreenSeeker-Morelos2019.xlsx"]
	f2020 <- ff[basename(ff) == "GreenSeeker-Morelos2020.xlsx"]
	f2021 <- ff[basename(ff) == "GreenSeeker-Morelos2021.xlsx"]

	r1 <- carobiner::read.excel.hdr(f2014, sheet="Data", hdr=1, skip=1)
	r2 <- carobiner::read.excel.hdr(f2015, sheet="Data-Miacatlán 2015", hdr=1, skip=1)
	r3 <- carobiner::read.excel.hdr(f2015, sheet="Data-Amacuzac 2015", hdr=1, skip=2)
	r4 <- carobiner::read.excel.hdr(f2016, sheet="Data-Miacatlán 2016", hdr=1, skip=2)
	r5 <- carobiner::read.excel.hdr(f2016, sheet="Data-Amacuzac 2016", hdr=1, skip=2)
	r6 <- carobiner::read.excel.hdr(f2017, sheet="Data-Miacatlán 2017", hdr=1, skip=6)
	r7 <- carobiner::read.excel.hdr(f2017, sheet="Data-Amacuzac 2017", hdr=1, skip=3)
	r8 <- carobiner::read.excel.hdr(f2018, sheet="Data-Miacatlán 2018", hdr=1, skip=2)
	r9 <- carobiner::read.excel.hdr(f2018, sheet="Data-Amacuzac 2018", hdr=1, skip=3, na=c("", "-", "."))
	r10 <- carobiner::read.excel.hdr(f2019, sheet="Data-Miacatlán(Terrero) 2019", hdr=1, skip=6)
	# the first row is empty
	r11 <- carobiner::read.excel.hdr(f2019, sheet="Data-Miacatlán(Tizate) 2019 ", hdr=1, skip=3)[-1, ]
	# there are notes below the table
	r12 <- carobiner::read.excel.hdr(f2020, sheet="Data-Miacatlán El Terrero(2020)", hdr=1, skip=3, col_types="text")[1:21, ]
	r13 <- carobiner::read.excel.hdr(f2020, sheet="Data- El Tizate(2020) ", hdr=1, skip=3)
	r14 <- carobiner::read.excel.hdr(f2021, sheet="Data-Miacatlán,El Tizate (2021)", hdr=1, skip=6)
	r15 <- carobiner::read.excel.hdr(f2021, sheet="Data-Miacatlán,Terrero (2021) ", hdr=1, skip=3)

	# daily weather
	r1w <- carobiner::read.excel(f2014, sheet="Wheather", range="B1:D61", fix_names=TRUE)
	r2w <- carobiner::read.excel(f2015, sheet="Wheather", range="C5:E80", fix_names=TRUE)
	r3w <- carobiner::read.excel(f2015, sheet="Wheather", range="H5:J81", fix_names=TRUE)
	r4w <- carobiner::read.excel(f2016, sheet="Wheather", range="C4:E63", fix_names=TRUE)
	r5w <- carobiner::read.excel(f2016, sheet="Wheather", range="H4:J72", fix_names=TRUE)
	r6w <- carobiner::read.excel(f2017, sheet="Wheather", range="C4:E72", fix_names=TRUE)
	r7w <- carobiner::read.excel(f2017, sheet="Wheather", range="H4:J47", fix_names=TRUE, na="-")
	r8w <- carobiner::read.excel(f2018, sheet="Wheather", range="C5:E86", fix_names=TRUE)
	r9w <- carobiner::read.excel(f2019, sheet="Wheather", range="C4:E54", fix_names=TRUE)
	r10w <- carobiner::read.excel(f2020, sheet="Wheather", range="C4:E49", fix_names=TRUE)
	r11w <- carobiner::read.excel(f2021, sheet="Wheather", range="C4:E57", fix_names=TRUE)

	d1 <- data.frame(
		record_id = 1:24,
		trial_id = "Morelos 2014",
		location = "Morelos",
		planting_date = "2014-06-13",
		variety = "NA35",
		land_prep_method = "conventional",
		plot_id = paste(r1$Rep_, r1$Plot_, sep="-"),
		rep = r1$Rep_,
		treatment = paste0("N", r1$N.at.Planting_kg.ha),
		N_fertilizer = r1$N.at.Planting_kg.ha,
		P_fertilizer = 70 / 2.29,
		plot_area = 32.0,
		plot_length = 10,
		sampled_plot_area = r1$Plot.size_m.2,
		plant_density = r1$Harvest.Pop._plants.m.2 * 10000,
		yield = r1$Yield.at.14pct.hum_kg.ha
	)

	d2 <- data.frame(
		record_id = 25:45,
		trial_id = "Miacatlán 2015",
		location = "Miacatlán",
		site = "Ojo de Agua",
		planting_date = "2015-06-25",
		variety = "Impacto",
		land_prep_method = "conventional",
		plot_id = paste(r2$Rep_, r2$Plot_, sep="-"),
		rep = r2$Rep_,
		treatment = paste0("N", r2$N.at.Planting_kg.ha),
		N_fertilizer = r2$N.at.Planting_kg.ha,
		P_fertilizer = 70 / 2.29,
		plot_area = 35.2,
		plot_length = 11,
		sampled_plot_area = r2$Plot.size_m.2,
		plant_density = r2$Harvest.Pop._plants.m.2 * 10000,
		yield = r2$Yield.at.14pct.hum_kg.ha
	)

	d3 <- data.frame(
		record_id = 46:66,
		trial_id = "Amacuzac 2015",
		location = "Amacuzac",
		site = "San Gabriel las Palmas",
		planting_date = "2015-06-25",
		variety = "Impacto",
		land_prep_method = "conventional",
		plot_id = paste(r3$Rep_, r3$Plot_, sep="-"),
		rep = r3$Rep_,
		treatment = paste0("N", r3$N.at.Planting_kg.ha),
		N_fertilizer = r3$N.at.Planting_kg.ha,
		P_fertilizer = 70 / 2.29,
		plot_area = 35.2,
		plot_length = 11,
		sampled_plot_area = r3$Plot.size_m.2,
		plant_density = r3$Harvest.Pop._plants.m.2 * 10000,
		yield = r3$Yield.at.14pct.hum_kg.ha
	)

	# yield and plant density are copies of those of Amacuzac 2016 (r5), see issues
	d4 <- data.frame(
		record_id = 67:87,
		trial_id = "Miacatlán 2016",
		location = "Miacatlán",
		planting_date = "2016-07-13",
		variety = "Impacto",
		land_prep_method = "conventional",
		plot_id = paste(r4$Rep_, r4$Plot_, sep="-"),
		rep = r4$Rep_,
		treatment = paste0("N", r4$N.at.Planting_kg.ha),
		N_fertilizer = r4$N.at.Planting_kg.ha,
		P_fertilizer = 90 / 2.29,
		plot_area = 38.4,
		plot_length = 12
	)

	d5 <- data.frame(
		record_id = 88:108,
		trial_id = "Amacuzac 2016",
		location = "Amacuzac",
		planting_date = "2016-06-25",
		variety = "Impacto",
		land_prep_method = "conventional",
		plot_id = paste(r5$Rep_, r5$Plot_, sep="-"),
		rep = r5$Rep_,
		treatment = paste0("N", r5$N.at.Planting_kg.ha),
		N_fertilizer = r5$N.at.Planting_kg.ha,
		P_fertilizer = 90 / 2.29,
		plot_area = 38.4,
		plot_length = 12,
		sampled_plot_area = r5$Plot.size_m.2,
		plant_density = r5$Harvest.Pop._plants.m.2 * 10000,
		yield = r5$Yield.at.14pct.hum_kg.ha
	)

	d6 <- data.frame(
		record_id = 109:129,
		trial_id = "Miacatlán 2017",
		location = "Miacatlán",
		planting_date = "2017-06-26",
		variety = "Impacto",
		land_prep_method = "conventional",
		plot_id = paste(r6$Rep_, r6$Plot_, sep="-"),
		rep = r6$Rep_,
		treatment = paste0("N", r6$N.at.Planting_kg.ha),
		N_fertilizer = r6$N.at.Planting_kg.ha,
		P_fertilizer = 70 / 2.29,
		plot_area = 38.4,
		plot_length = 12,
		sampled_plot_area = r6$Plot.size_m.2,
		plant_density = r6$Harvest.Pop._plants.m.2 * 10000,
		yield = r6$Yield.at.14pct.hum_kg.ha
	)

	d7 <- data.frame(
		record_id = 130:153,
		trial_id = "Amacuzac 2017",
		location = "Amacuzac",
		planting_date = "2017-07-03",
		variety = "Impacto",
		land_prep_method = "conventional",
		plot_id = paste(r7$Rep_, r7$Plot_, sep="-"),
		rep = r7$Rep_,
		treatment = paste0("N", r7$N.at.Planting_kg.ha),
		N_fertilizer = r7$N.at.Planting_kg.ha,
		P_fertilizer = 70 / 2.29,
		plot_area = 38.4,
		plot_length = 12,
		sampled_plot_area = r7$Plot.size_m.2,
		plant_density = r7$Harvest.Pop._plants.m.2 * 10000,
		yield = r7$Yield.at.14pct.hum_kg.ha
	)

	d8 <- data.frame(
		record_id = 154:174,
		trial_id = "Miacatlán 2018",
		location = "Miacatlán",
		planting_date = "2018-06-20",
		variety = "Impacto",
		land_prep_method = "minimum tillage",
		drought = TRUE,
		plot_id = paste(r8$Rep_, r8$Plot_, sep="-"),
		rep = r8$Rep_,
		treatment = paste0("N", r8$N.at.Planting_kg.ha),
		N_fertilizer = r8$N.at.Planting_kg.ha,
		P_fertilizer = 70 / 2.29,
		plot_area = 38.4,
		plot_length = 12,
		sampled_plot_area = r8$Plot.size_m.2,
		plant_density = r8$Harvest.Pop._plants.m.2 * 10000,
		yield = r8$Yield.at.14pct.hum_kg.ha
	)

	d9 <- data.frame(
		record_id = 175:198,
		trial_id = "Amacuzac 2018",
		location = "Amacuzac",
		planting_date = "2018-07-02",
		variety = "IV706",
		land_prep_method = "minimum tillage",
		drought = TRUE,
		plot_id = paste(r9$Rep_, r9$Plot_, sep="-"),
		rep = r9$Rep_,
		treatment = paste0("N", r9$N.at.Planting_kg.ha),
		N_fertilizer = r9$N.at.Planting_kg.ha,
		P_fertilizer = 70 / 2.29,
		plot_area = 38.4,
		plot_length = 12,
		sampled_plot_area = r9$Plot.size_m.2,
		plant_density = r9$Harvest.Pop._plants.m.2 * 10000,
		yield = r9$Yield.at.14pct.hum_kg.ha
	)

	d10 <- data.frame(
		record_id = 199:219,
		trial_id = "Miacatlán, El Terrero 2019",
		location = "Miacatlán",
		site = "El Terrero",
		planting_date = "2019-06-22",
		variety = "P4039",
		land_prep_method = "conventional",
		drought = FALSE,
		plot_id = paste(r10$Rep_, r10$Plot_, sep="-"),
		rep = r10$Rep_,
		treatment = paste0("N", r10$N.at.Planting_kg.ha),
		N_fertilizer = r10$N.at.Planting_kg.ha,
		P_fertilizer = 70 / 2.29,
		plot_area = 38.4,
		plot_length = 12,
		sampled_plot_area = r10$Plot.size_m.2,
		plant_density = r10$Harvest.Pop._plants.m.2 * 10000,
		yield = r10$Yield.at.14pct.hum_kg.ha
	)

	d11 <- data.frame(
		record_id = 220:240,
		trial_id = "Miacatlán, El Tizate 2019",
		location = "Miacatlán",
		site = "El Tizate",
		planting_date = "2019-06-29",
		variety = "IV756",
		land_prep_method = "conventional",
		drought = FALSE,
		plot_id = paste(r11$Rep_, r11$Plot_, sep="-"),
		rep = r11$Rep_,
		treatment = paste0("N", r11$N.at.Planting_kg.ha),
		N_fertilizer = r11$N.at.Planting_kg.ha,
		P_fertilizer = 70 / 2.29,
		plot_area = 38.4,
		plot_length = 12,
		sampled_plot_area = r11$Plot.size_m.2,
		plant_density = r11$Harvest.Pop._plants.m.2 * 10000,
		yield = r11$Yield.at.14pct.hum_kg.ha
	)

	d12 <- data.frame(
		record_id = 241:261,
		trial_id = "Miacatlán, El Terrero 2020",
		location = "Miacatlán",
		site = "El Terrero",
		planting_date = "2020-06-27",
		variety = "DK2061Y",
		land_prep_method = "conventional",
		drought = FALSE,
		plot_id = paste(r12$Rep_, r12$Plot_, sep="-"),
		rep = as.numeric(r12$Rep_),
		treatment = paste0("N", r12$N.at.Planting_kg.ha),
		N_fertilizer = as.numeric(r12$N.at.Planting_kg.ha),
		P_fertilizer = 70 / 2.29,
		plot_area = 38.4,
		plot_length = 12,
		sampled_plot_area = as.numeric(r12$Plot.size_m.2),
		plant_density = as.numeric(r12$Harvest.Pop._plants.m.2) * 10000,
		yield = as.numeric(r12$Yield.at.14pct.hum_kg.ha)
	)

	d13 <- data.frame(
		record_id = 262:282,
		trial_id = "Miacatlán, El Tizate 2020",
		location = "Miacatlán",
		site = "El Tizate",
		planting_date = "2020-07-03",
		variety = "DK2061Y",
		land_prep_method = "conventional",
		drought = FALSE,
		plot_id = paste(r13$Rep_, r13$Plot_, sep="-"),
		rep = r13$Rep_,
		treatment = paste0("N", r13$N.at.Planting_kg.ha),
		N_fertilizer = r13$N.at.Planting_kg.ha,
		P_fertilizer = 70 / 2.29,
		plot_area = 38.4,
		plot_length = 12,
		sampled_plot_area = r13$Plot.size_m.2,
		plant_density = r13$Harvest.Pop._plants.m.2 * 10000,
		yield = r13$Yield.at.14pct.hum_kg.ha
	)

	d14 <- data.frame(
		record_id = 283:303,
		trial_id = "Miacatlán, El Tizate 2021",
		location = "Miacatlán",
		site = "El Tizate",
		planting_date = "2021-06-30",
		variety = "30F35",
		land_prep_method = "conventional",
		drought = FALSE,
		plot_id = paste(r14$Rep_, r14$Plot_, sep="-"),
		rep = r14$Rep_,
		treatment = paste0("N", r14$N.at.Planting_kg.ha),
		N_fertilizer = r14$N.at.Planting_kg.ha,
		P_fertilizer = 70 / 2.29,
		plot_area = 38.4,
		plot_length = 12,
		sampled_plot_area = r14$Plot.size_m.2,
		plant_density = r14$Harvest.Pop._plants.m.2 * 10000,
		yield = r14$Yield.at.14pct.hum_kg.ha
	)

	d15 <- data.frame(
		record_id = 304:324,
		trial_id = "Miacatlán, El Terrero 2021",
		location = "Miacatlán",
		site = "El Terrero",
		planting_date = "2021-06-26",
		variety = "30F35",
		land_prep_method = "conventional",
		drought = FALSE,
		plot_id = paste(r15$Rep_, r15$Plot_, sep="-"),
		rep = r15$Rep_,
		treatment = paste0("N", r15$N.at.Planting_kg.ha),
		N_fertilizer = r15$N.at.Planting_kg.ha,
		P_fertilizer = 70 / 2.29,
		plot_area = 38.4,
		plot_length = 12,
		sampled_plot_area = r15$Plot.size_m.2,
		plant_density = r15$Harvest.Pop._plants.m.2 * 10000,
		yield = r15$Yield.at.14pct.hum_kg.ha
	)

	d <- carobiner::bindr(d1, d2, d3, d4, d5, d6, d7, d8, d9, d10, d11, d12, d13, d14, d15)

	loc <- data.frame(
		location = c("Morelos", "Miacatlán", "Amacuzac"),
		adm2 = c(NA, "Miacatlán", "Amacuzac"),
		longitude = c(-99.25, -99.362, -99.37),
		latitude = c(18.75, 18.765, 18.599),
		geo_uncertainty = c(71000, 18000, 11000),
		geo_from_source = FALSE,
		geo_source = "LLM memory"
	)
	stopifnot(d$location %in% loc$location)
	d <- merge(d, loc, by="location")
	d <- d[order(d$record_id), ]
	d$rep <- as.integer(d$rep)

	d$country <- "Mexico"
	d$adm1 <- "Morelos"
	d$crop <- "maize"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	d$K_fertilizer <- 60 / 1.2051
	d$plot_width <- 3.2
	d$row_spacing <- 80
	d$yield_part <- "grain"
	# "Yield at 14% hum"
	d$yield_moisture <- 14

	# the N product is not reported
	d$fertilizer_type <- ifelse(d$N_fertilizer > 0, "unknown;TSP;KCl", "TSP;KCl")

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
		date = c("2014-07-15", "2014-07-22", "2014-07-29", "2014-08-05"),
		growth_stage = c("V2-V3", "V6", "V8-V9", "V12")
	)
	dlong2 <- to_long(r2, d2$record_id,
		date = c("2015-07-09", "2015-07-17", "2015-07-30", "2015-08-06", "2015-08-13", "2015-08-20", "2015-08-27", "2015-09-03"),
		growth_stage = c("V2", "V4", "V7", "V10", "V12", "V15", "V17", "V20")
	)
	dlong3 <- to_long(r3, d3$record_id,
		date = c("2015-07-17", "2015-07-23", "2015-07-30", "2015-08-06", "2015-08-13", "2015-08-20"),
		growth_stage = c("V5", "V7", "V8-V9", "V11-V12", "V14-V15", "V19")
	)
	dlong4 <- to_long(r4, d4$record_id,
		date = c("2016-08-05", "2016-08-12", "2016-08-20", "2016-08-26", "2016-09-02", "2016-09-09"),
		growth_stage = c("V5", "V7", "V9", "V10", "V12", "V15")
	)
	dlong5 <- to_long(r5, d5$record_id,
		date = c("2016-07-29", "2016-08-05", "2016-08-12", "2016-08-20", "2016-08-27"),
		growth_stage = c("V7-V8", "V10", "V12", "V15-V16", "V18-V19")
	)
	dlong6 <- to_long(r6, d6$record_id,
		date = c("2017-07-25", "2017-08-03", "2017-08-11", "2017-08-17"),
		growth_stage = c("V6", "V9", "V11-V13", "V15")
	)
	dlong7 <- to_long(r7, d7$record_id,
		date = c("2017-07-27", "2017-08-03", "2017-08-11", "2017-08-17", "2017-08-24"),
		growth_stage = c("V5", "V7", "V10", "V12", "V14-V15")
	)
	dlong8 <- to_long(r8, d8$record_id,
		date = c("2018-07-16", "2018-07-23", "2018-07-30", "2018-08-05", "2018-08-13", "2018-08-17"),
		growth_stage = c("V5", "V6-V7", "V8-V9", "V9-V10", "V12-V13", "V16")
	)
	dlong9 <- to_long(r9, d9$record_id,
		date = c("2018-07-24", "2018-07-31", "2018-08-07", "2018-08-15"),
		growth_stage = c("V5-V6", "V7-V8", "V9", "V11")
	)
	dlong10 <- to_long(r10, d10$record_id,
		date = c("2019-07-14", "2019-07-21", "2019-07-28", "2019-08-04", "2019-08-10"),
		growth_stage = c("V6", "V8", "V10", "V11-V12", "V13-V14")
	)
	dlong11 <- to_long(r11, d11$record_id,
		date = c("2019-07-25", "2019-08-01", "2019-08-08", "2019-08-15", "2019-08-23"),
		growth_stage = c("V6-V7", "V8-V9", "V10-V11", "V12", "V14")
	)
	dlong12 <- to_long(r12, d12$record_id,
		date = c("2020-07-22", "2020-07-29", "2020-08-06", "2020-08-12", "2020-08-19"),
		growth_stage = rep(NA, 5)
	)
	# in this trial the stage was recorded for each plot
	dlong12$growth_stage <- paste0("V", unlist(r12[, 14:18], use.names=FALSE))
	dlong13 <- to_long(r13, d13$record_id,
		date = c("2020-07-22", "2020-07-29", "2020-08-06", "2020-08-12", "2020-08-19", "2020-08-26"),
		growth_stage = c("V4", "V5-V6", "V6", "V7-V8", "V11", "V13-V14")
	)
	dlong14 <- to_long(r14, d14$record_id,
		date = c("2021-07-23", "2021-07-30", "2021-08-06", "2021-08-13", "2021-08-20", "2021-08-27"),
		growth_stage = c("V5-V6", "V7", "V8", "V10", "V12-V13", "V14")
	)
	dlong15 <- to_long(r15, d15$record_id,
		date = c("2021-07-20", "2021-07-27", "2021-08-03", "2021-08-10", "2021-08-17"),
		growth_stage = c("V5", "V7", "V8-V9", "V11-V12", "V13-V14")
	)

	dlong <- rbind(dlong1, dlong2, dlong3, dlong4, dlong5, dlong6, dlong7, dlong8, dlong9, dlong10, dlong11, dlong12, dlong13, dlong14, dlong15)
	dlong <- dlong[!is.na(dlong$NDVI), ]

	wth1 <- data.frame(
		location = "Morelos",
		date = as.character(as.Date(r1w[[1]])),
		tmax = r1w$Temp.Max,
		tmin = r1w$Temp.min
	)

	wth2 <- data.frame(
		location = "Miacatlán",
		date = as.character(as.Date(r2w$Fecha)),
		tmax = r2w$Temp.Max,
		tmin = r2w$Temp.min
	)

	wth3 <- data.frame(
		location = "Amacuzac",
		date = as.character(as.Date(r3w$Fecha)),
		tmax = r3w$Temp.Max,
		tmin = r3w$Temp.min
	)

	# 59.1 C occurs three times and is not possible
	wth4 <- data.frame(
		location = "Miacatlán",
		date = as.character(as.Date(r4w$Fecha)),
		tmax = ifelse(r4w$Temp.Max == 59.1, NA, r4w$Temp.Max),
		tmin = r4w$Temp.min
	)

	wth5 <- data.frame(
		location = "Amacuzac",
		date = as.character(as.Date(r5w$Fecha)),
		tmax = r5w$Temp.Max,
		tmin = r5w$Temp.min
	)

	wth6 <- data.frame(
		location = "Miacatlán",
		date = as.character(as.Date(r6w$Fecha)),
		tmax = r6w$Temp.Max,
		tmin = r6w$Temp.min
	)

	wth7 <- data.frame(
		location = "Amacuzac",
		date = as.character(as.Date(r7w$Fecha)),
		tmax = r7w$Temp.Max,
		tmin = r7w$Temp.min
	)

	wth8 <- data.frame(
		location = "Miacatlán",
		date = as.character(as.Date(r8w$Fecha)),
		tmax = r8w$Temp.Max,
		tmin = r8w$Temp.min
	)

	wth9 <- data.frame(
		location = "Miacatlán",
		date = as.character(as.Date(r9w$Fecha)),
		tmax = r9w$Temp.Max,
		tmin = r9w$Temp.min
	)

	wth10 <- data.frame(
		location = "Miacatlán",
		date = as.character(as.Date(r10w$Fecha)),
		tmax = r10w$Temp.Max,
		tmin = r10w$Temp.min
	)

	wth11 <- data.frame(
		location = "Miacatlán",
		date = as.character(as.Date(r11w$Fecha)),
		tmax = r11w$Temp.Max,
		tmin = r11w$Temp.min
	)

	wth <- carobiner::bindr(wth1, wth2, wth3, wth4, wth5, wth6, wth7, wth8, wth9, wth10, wth11)
	wth <- wth[!(is.na(wth$tmax) & is.na(wth$tmin)), ]
	wth <- merge(wth, loc, by="location")
	wth$country <- "Mexico"
	wth$adm1 <- "Morelos"

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues=issues, notes=notes)
}
