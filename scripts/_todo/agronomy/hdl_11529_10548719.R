# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Michoacan.

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Michoacán.
"

issues <- "
	Treatment 8 (2012 and 2013) has 60 kg N/ha at planting, as treatment 2; it is taken as the GreenSeeker plot.
	The total N of the GreenSeeker plots is not reported; N_fertilizer is missing for these 15 plots.
	The P and K rates (e.g. 100 kg/ha DAP) are assumed to be P2O5 and K2O, not product, except for 2016.
	The rates of 2016 (182.5 kg/ha SSP and KCl) are taken as product; SSP has 22% P2O5 (40 kg/ha, as in 2017).
	It is not reported if the N rates include the N in DAP. N_fertilizer is the rate as reported.
	The daily temperatures of the three sites in 2012 are one series, with the dates shifted by 20 to 45 days.
	It is not clear which of these dates are correct; the temperatures of 2012 were left out.
	Los Talayotes and El Rio 2012: the plant population is taken as a count per plot; the unit says plants per m2.
	El Alvareño 2016: a few plots with much N have low yields, e.g. 5012 kg/ha with 180 kg N/ha.
	It is not reported if the trials were on farm or on a station.
"

notes <- "
	Phenology stages are in the long table, with the NDVI on the same date.
	sampled_plot_area is the harvested area ('Plot size' in the data sheets); plot_area is from the Map sheets.
	plant_density is the population at harvest; it is not reported for Charo 2012.
	Charo 2012: the columns for plot size and plant population were switched.
	Charo 2012: treatment 8 was not measured (rainfed trial); these 3 plots were left out.
	Charo 2012: one NDVI value (1.0733) is impossible and was removed.
	The plots of 2012 and 2013 have no number; plot_id is the replicate and the treatment number.
	Indaparapeo 2018: NDVI of 2018-07-09 is a copy of that of 2017-07-21 and was left out.
	El Alvareño 2016: the planting date 2016-03-02 is 2016-06-02, the first day of the weather data (V3 on 2016-06-21).
	El Alvareño 2018: one yield was given in t/ha (9.7984).
	Álvaro Obregón 2013: the NDVI date 2012-08-13 is 2013-08-13.
	The N product is not reported; it is 'unknown' in fertilizer_type.
	Coordinates are for the municipality; geo_uncertainty is the distance to its farthest border (GADM 4.1).
	'Conservation agriculture' is coded as minimum tillage.
	The weather data are from the stations in Morelia (2013), Jacona and Ixtlán (2016), and Vista Hermosa.
	One minimum temperature (75.5 C, on 2018-07-11) was removed.
	MISSING: harvest_date.
	NOT PROCESSED: the field maps, and the temperatures of 2012.
"

	uri <- "hdl:11529/10548719"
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

	f2012 <- ff[basename(ff) == "GreenSeeker Michoacan 2012.xlsx"]
	f2013 <- ff[basename(ff) == "GreenSeeker Michoacan 2013.xlsx"]
	f2016 <- ff[basename(ff) == "GreenSeeker Michoacan 2016.xlsx"]
	f2017 <- ff[basename(ff) == "GreenSeeker Michoacan 2017.xlsx"]
	f2018 <- ff[basename(ff) == "GreenSeeker Michoacan 2018.xlsx"]
	f2019 <- ff[basename(ff) == "GreenSeeker Michoacan 2019.xlsx"]
	f2020 <- ff[basename(ff) == "GreenSeeker Michoacan 2020.xlsx"]
	f2021 <- ff[basename(ff) == "GreenSeeker Michoacan 2021.xlsx"]

	r1 <- carobiner::read.excel.hdr(f2012, sheet="Data-Indaparapeo(Los Talayotes)", hdr=1, skip=3)
	r2 <- carobiner::read.excel.hdr(f2012, sheet="Data-Indaparapeo (El Rio)", hdr=1, skip=3)
	r3 <- carobiner::read.excel.hdr(f2012, sheet="Data-Indaparapeo (Charo)", hdr=1, skip=3)
	r4 <- carobiner::read.excel.hdr(f2013, sheet="Data-A.Obregon (La Laguna)", hdr=1, skip=3)
	r5 <- carobiner::read.excel.hdr(f2013, sheet="Data Indaparapeo(El Rio)", hdr=1, skip=3)
	r6 <- carobiner::read.excel.hdr(f2013, sheet="Data-Indaparapeo(Los Talayotes)", hdr=1, skip=3)
	r7 <- carobiner::read.excel.hdr(f2016, sheet="Data-Chavinda", hdr=1, skip=3)
	r8 <- carobiner::read.excel.hdr(f2016, sheet="Data-El Alvareño(Vista Hermosa)", hdr=1, skip=3)
	r9 <- carobiner::read.excel.hdr(f2017, sheet="Data-Indaparapeo", hdr=1, skip=3)
	r10 <- carobiner::read.excel.hdr(f2017, sheet="Data-El Alvareño(Vista Hermosa)", hdr=1, skip=3)
	r11 <- carobiner::read.excel.hdr(f2018, sheet="Data-El Alvareño(VistaHermosa) ", hdr=1, skip=3)
	r12 <- carobiner::read.excel.hdr(f2018, sheet="Data-Indaparapeo", hdr=1, skip=3)
	r13 <- carobiner::read.excel.hdr(f2019, sheet="Data-Indaparapeo ", hdr=1, skip=3)
	r14 <- carobiner::read.excel.hdr(f2019, sheet="Data-El Alvareño(Vista Hermosa)", hdr=1, skip=3)
	r15 <- carobiner::read.excel.hdr(f2020, sheet="Data-Alvareño(Vista Hermosa) ", hdr=1, skip=3)
	r16 <- carobiner::read.excel.hdr(f2021, sheet="Data-Alvareño (Vista Hermosa) ", hdr=1, skip=3)

	# daily weather
	r1w <- carobiner::read.excel(f2013, sheet="Wheather", range="C5:E217", fix_names=TRUE)
	r2w <- carobiner::read.excel(f2016, sheet="Wheather", range="C5:E78", fix_names=TRUE)
	r3w <- carobiner::read.excel(f2016, sheet="Wheather", range="H5:J65", fix_names=TRUE)
	r4w <- carobiner::read.excel(f2017, sheet="Wheather", range="C5:E132", fix_names=TRUE, na=c("", "SIN DATO", "Sin dato"))
	r5w <- carobiner::read.excel(f2018, sheet="Wheather", range="C5:E39", fix_names=TRUE)
	r6w <- carobiner::read.excel(f2019, sheet="Wheather", range="C5:E83", fix_names=TRUE, na=c("", "SIN DATO", "Sin dato"))

	d1 <- data.frame(
		record_id = 1:24,
		trial_id = "Indaparapeo, Los Talayotes 2012",
		location = "Indaparapeo",
		site = "Los Talayotes",
		planting_date = "2012-05-21",
		irrigated = TRUE,
		irrigation_number = 1L,
		irrigation_dates = "2012-05-15",
		variety = "Puma",
		land_prep_method = "conventional",
		plot_id = paste(r1$Rep_, r1$TRT_, sep="-"),
		rep = r1$Rep_,
		treatment = ifelse(r1$TRT_ == 8, "GreenSeeker", paste0("N", r1$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r1$TRT_ == 8, NA, r1$N.at.Planting_kg.ha),
		N_splits = ifelse(r1$TRT_ == 8, 2, r1$N.at.Planting_kg.ha > 0),
		fertilizer_type = NA,
		plot_area = 76.8,
		plot_length = 12,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r1$Plot.size_m.2,
		plant_density = 10000 * r1$Harvest.Pop._plants.m.2 / r1$Plot.size_m.2,
		yield = r1$Yield.at.14pct.hum_kg.ha
	)

	d2 <- data.frame(
		record_id = 25:48,
		trial_id = "Indaparapeo, El Rio 2012",
		location = "Indaparapeo",
		site = "El Rio",
		planting_date = "2012-06-07",
		irrigated = FALSE,
		variety = "DAS 2358",
		land_prep_method = "minimum tillage",
		plot_id = paste(r2$Rep_, r2$TRT_, sep="-"),
		rep = r2$Rep_,
		treatment = ifelse(r2$TRT_ == 8, "GreenSeeker", paste0("N", r2$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r2$TRT_ == 8, NA, r2$N.at.Planting_kg.ha),
		N_splits = ifelse(r2$TRT_ == 8, 2, r2$N.at.Planting_kg.ha > 0),
		fertilizer_type = NA,
		plot_area = 76.8,
		plot_length = 12,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r2$Plot.size_m.2,
		plant_density = 10000 * r2$Harvest.Pop._plants.m.2 / r2$Plot.size_m.2,
		yield = r2$Yield.at.14pct.hum_kg.ha
	)

	# treatment 8 was not measured. The columns for plot size and population are switched
	r3 <- r3[which(r3$TRT_ != 8), ]
	d3 <- data.frame(
		record_id = 49:69,
		trial_id = "Charo 2012",
		location = "Charo",
		planting_date = "2012-05-30",
		irrigated = FALSE,
		variety = "CRM-30 CB",
		land_prep_method = "minimum tillage",
		plot_id = paste(r3$Rep_, r3$TRT_, sep="-"),
		rep = r3$Rep_,
		treatment = paste0("N", r3$N.at.Planting_kg.ha),
		N_fertilizer = r3$N.at.Planting_kg.ha,
		fertilizer_type = NA,
		plot_area = 76.8,
		plot_length = 12,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r3$Harvest.Pop._plants.m.2,
		yield = r3$Yield.at.14pct.hum_kg.ha
	)

	d4 <- data.frame(
		record_id = 70:93,
		trial_id = "Álvaro Obregón, La Laguna 2013",
		location = "Álvaro Obregón",
		site = "La Laguna",
		planting_date = "2013-06-14",
		irrigated = FALSE,
		variety = "2027 Dekalb",
		land_prep_method = "minimum tillage",
		plot_id = paste(r4$Rep_, r4$TRT_, sep="-"),
		rep = r4$Rep_,
		treatment = ifelse(r4$TRT_ == 8, "GreenSeeker", paste0("N", r4$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r4$TRT_ == 8, NA, r4$N.at.Planting_kg.ha),
		N_splits = ifelse(r4$TRT_ == 8, 2, r4$N.at.Planting_kg.ha > 0),
		fertilizer_type = NA,
		plot_area = 76.8,
		plot_length = 12,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r4$Plot.size_m.2,
		plant_density = r4$Harvest.Pop._plants.m.2 * 10000,
		yield = r4$Yield.at.14pct.hum_kg.ha
	)

	# merged cells; each treatment has three rows
	r5$TRT_ <- rep(r5$TRT_[!is.na(r5$TRT_)], each=3)
	d5 <- data.frame(
		record_id = 94:117,
		trial_id = "Indaparapeo, El Rio 2013",
		location = "Indaparapeo",
		site = "El Rio",
		planting_date = "2013-05-27",
		irrigated = FALSE,
		variety = "Ocelote",
		land_prep_method = "minimum tillage",
		plot_id = paste(r5$Rep_, r5$TRT_, sep="-"),
		rep = r5$Rep_,
		treatment = ifelse(r5$TRT_ == 8, "GreenSeeker", paste0("N", r5$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r5$TRT_ == 8, NA, r5$N.at.Planting_kg.ha),
		N_splits = ifelse(r5$TRT_ == 8, 2, r5$N.at.Planting_kg.ha > 0),
		P_fertilizer = 60 / 2.29,
		K_fertilizer = 120 / 1.2051,
		fertilizer_type = "DAP;KCl",
		plot_area = 76.8,
		plot_length = 12,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r5$Plot.size_m.2,
		plant_density = r5$Harvest.Pop._plants.m.2 * 10000,
		yield = r5$Yield.at.14pct.hum_kg.ha
	)

	d6 <- data.frame(
		record_id = 118:141,
		trial_id = "Indaparapeo, Los Talayotes 2013",
		location = "Indaparapeo",
		site = "Los Talayotes",
		planting_date = "2013-05-28",
		irrigated = TRUE,
		irrigation_number = 1L,
		irrigation_dates = "2013-05-21",
		variety = "2027 Dekalb",
		land_prep_method = "minimum tillage",
		plot_id = paste(r6$Rep_, r6$TRT_, sep="-"),
		rep = r6$Rep_,
		treatment = ifelse(r6$TRT_ == 8, "GreenSeeker", paste0("N", r6$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r6$TRT_ == 8, NA, r6$N.at.Planting_kg.ha),
		N_splits = ifelse(r6$TRT_ == 8, 2, r6$N.at.Planting_kg.ha > 0),
		fertilizer_type = NA,
		plot_area = 76.8,
		plot_length = 12,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r6$Plot.size_m.2,
		plant_density = r6$Harvest.Pop._plants.m.2 * 10000,
		yield = r6$Yield.at.14pct.hum_kg.ha
	)

	d7 <- data.frame(
		record_id = 142:162,
		trial_id = "Chavinda 2016",
		location = "Chavinda",
		planting_date = "2016-05-31",
		irrigated = TRUE,
		irrigation_number = 1L,
		irrigation_dates = "2016-06-04",
		variety = "P3055W",
		land_prep_method = "conventional",
		plot_id = paste(r7$Rep_, r7$Plot_, sep="-"),
		rep = r7$Rep_,
		treatment = paste0("N", r7$N.at.Planting_kg.ha),
		N_fertilizer = r7$N.at.Planting_kg.ha,
		P_fertilizer = 182.5 * 0.22 / 2.29,
		K_fertilizer = 182.5 * 0.6 / 1.2051,
		fertilizer_type = "SSP;KCl",
		plot_area = 60,
		plot_length = 10,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r7$Plot.size_m.2,
		plant_density = r7$Harvest.Pop._plants.m.2 * 10000,
		yield = r7$Yield.at.14pct.hum_kg.ha
	)

	d8 <- data.frame(
		record_id = 163:183,
		trial_id = "El Alvareño 2016",
		location = "El Alvareño",
		planting_date = "2016-06-02",
		irrigated = TRUE,
		irrigation_number = 1L,
		irrigation_dates = "2016-06-03",
		variety = "P3057W",
		land_prep_method = "conventional",
		plot_id = paste(r8$Rep_, r8$Plot_, sep="-"),
		rep = r8$Rep_,
		treatment = paste0("N", r8$N.at.Planting_kg.ha),
		N_fertilizer = r8$N.at.Planting_kg.ha,
		P_fertilizer = 182.5 * 0.22 / 2.29,
		K_fertilizer = 182.5 * 0.6 / 1.2051,
		fertilizer_type = "SSP;KCl",
		plot_area = 60,
		plot_length = 10,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r8$Plot.size_m.2,
		plant_density = r8$Harvest.Pop._plants.m.2 * 10000,
		yield = r8$Yield.at.14pct.hum_kg.ha
	)

	d9 <- data.frame(
		record_id = 184:204,
		trial_id = "Indaparapeo 2017",
		location = "Indaparapeo",
		planting_date = "2017-05-12",
		irrigated = TRUE,
		variety = "Antilope",
		land_prep_method = "minimum tillage",
		plot_id = paste(r9$Rep_, r9$Plot_, sep="-"),
		rep = r9$Rep_,
		treatment = paste0("N", r9$N.at.Planting_kg.ha),
		N_fertilizer = r9$N.at.Planting_kg.ha,
		P_fertilizer = 100 / 2.29,
		K_fertilizer = 50 / 1.2051,
		fertilizer_type = "DAP;KCl",
		plot_area = 60,
		plot_length = 10,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r9$Plot.size_m.2,
		plant_density = r9$Harvest.Pop._plants.m.2 * 10000,
		yield = r9$Yield.at.14pct.hum_kg.ha
	)

	d10 <- data.frame(
		record_id = 205:225,
		trial_id = "El Alvareño 2017",
		location = "El Alvareño",
		planting_date = "2017-05-27",
		irrigated = TRUE,
		variety = "P3164W",
		land_prep_method = "conventional",
		plot_id = paste(r10$Rep_, r10$Plot_, sep="-"),
		rep = r10$Rep_,
		treatment = paste0("N", r10$N.at.Planting_kg.ha),
		N_fertilizer = r10$N.at.Planting_kg.ha,
		P_fertilizer = 40 / 2.29,
		K_fertilizer = 40 / 1.2051,
		fertilizer_type = "SSP;KCl",
		plot_area = 60,
		plot_length = 10,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r10$Plot.size_m.2,
		plant_density = r10$Harvest.Pop._plants.m.2 * 10000,
		yield = r10$Yield.at.14pct.hum_kg.ha
	)

	# one yield is in t/ha
	d11 <- data.frame(
		record_id = 226:246,
		trial_id = "El Alvareño 2018",
		location = "El Alvareño",
		planting_date = "2018-07-02",
		irrigated = TRUE,
		variety = "P3057W",
		land_prep_method = "conventional",
		plot_id = paste(r11$Rep_, r11$Plot_, sep="-"),
		rep = r11$Rep_,
		treatment = paste0("N", r11$N.at.Planting_kg.ha),
		N_fertilizer = r11$N.at.Planting_kg.ha,
		P_fertilizer = 40 / 2.29,
		K_fertilizer = 40 / 1.2051,
		fertilizer_type = "SSP;KCl",
		plot_area = 56,
		plot_length = 10,
		plot_width = 5.6,
		row_spacing = 80,
		sampled_plot_area = r11$Plot.size_m.2,
		plant_density = r11$Harvest.Pop._plants.m.2 * 10000,
		yield = ifelse(r11$Yield.at.14pct.hum_kg.ha < 100, 1000, 1) * r11$Yield.at.14pct.hum_kg.ha
	)

	d12 <- data.frame(
		record_id = 247:267,
		trial_id = "Indaparapeo 2018",
		location = "Indaparapeo",
		planting_date = "2018-04-26",
		irrigated = TRUE,
		variety = "Berrendo",
		land_prep_method = "minimum tillage",
		plot_id = paste(r12$Rep_, r12$Plot_, sep="-"),
		rep = r12$Rep_,
		treatment = paste0("N", r12$N.at.Planting_kg.ha),
		N_fertilizer = r12$N.at.Planting_kg.ha,
		P_fertilizer = 50 / 2.29,
		K_fertilizer = 50 / 1.2051,
		fertilizer_type = "DAP;KCl",
		plot_area = 128,
		plot_length = 10,
		plot_width = 12.8,
		row_spacing = 160,
		sampled_plot_area = r12$Plot.size_m.2,
		plant_density = r12$Harvest.Pop._plants.m.2 * 10000,
		yield = r12$Yield.at.14pct.hum_kg.ha
	)

	d13 <- data.frame(
		record_id = 268:288,
		trial_id = "Indaparapeo 2019",
		location = "Indaparapeo",
		planting_date = "2019-05-20",
		irrigated = TRUE,
		variety = "P3015W",
		land_prep_method = "minimum tillage",
		plot_id = paste(r13$Rep_, r13$Plot_, sep="-"),
		rep = r13$Rep_,
		treatment = paste0("N", r13$N.at.Planting_kg.ha),
		N_fertilizer = r13$N.at.Planting_kg.ha,
		P_fertilizer = 150 / 2.29,
		K_fertilizer = 50 / 1.2051,
		fertilizer_type = "DAP;KCl",
		plot_area = 128,
		plot_length = 10,
		plot_width = 12.8,
		row_spacing = 160,
		sampled_plot_area = r13$Plot.size_m.2,
		plant_density = r13$Harvest.Pop._plants.m.2 * 10000,
		yield = r13$Yield.at.14pct.hum_kg.ha
	)

	d14 <- data.frame(
		record_id = 289:309,
		trial_id = "El Alvareño 2019",
		location = "El Alvareño",
		planting_date = "2019-06-15",
		irrigated = TRUE,
		variety = "DK4018",
		land_prep_method = "conventional",
		plot_id = paste(r14$Rep_, r14$Plot_, sep="-"),
		rep = r14$Rep_,
		treatment = paste0("N", r14$N.at.Planting_kg.ha),
		N_fertilizer = r14$N.at.Planting_kg.ha,
		P_fertilizer = 40 / 2.29,
		K_fertilizer = 40 / 1.2051,
		fertilizer_type = "SSP;KCl",
		plot_area = 60,
		plot_length = 10,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r14$Plot.size_m.2,
		plant_density = r14$Harvest.Pop._plants.m.2 * 10000,
		yield = r14$Yield.at.14pct.hum_kg.ha
	)

	d15 <- data.frame(
		record_id = 310:330,
		trial_id = "El Alvareño 2020",
		location = "El Alvareño",
		planting_date = "2020-05-19",
		irrigated = TRUE,
		variety = "P3011",
		land_prep_method = "minimum tillage",
		plot_id = paste(r15$Rep_, r15$Plot_, sep="-"),
		rep = r15$Rep_,
		treatment = paste0("N", r15$N.at.Planting_kg.ha),
		N_fertilizer = r15$N.at.Planting_kg.ha,
		fertilizer_type = NA,
		plot_area = 60,
		plot_length = 10,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r15$Plot.size_m.2,
		plant_density = r15$Harvest.Pop._plants.m.2 * 10000,
		yield = r15$Yield.at.14pct.hum_kg.ha
	)

	d16 <- data.frame(
		record_id = 331:351,
		trial_id = "El Alvareño 2021",
		location = "El Alvareño",
		planting_date = "2021-05-20",
		irrigated = TRUE,
		variety = "P3265",
		land_prep_method = "conventional",
		plot_id = paste(r16$Rep_, r16$Plot_, sep="-"),
		rep = r16$Rep_,
		treatment = paste0("N", r16$N.at.Planting_kg.ha),
		N_fertilizer = r16$N.at.Planting_kg.ha,
		fertilizer_type = NA,
		plot_area = 60,
		plot_length = 10,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r16$Plot.size_m.2,
		plant_density = r16$Harvest.Pop._plants.m.2 * 10000,
		yield = r16$Yield.at.14pct.hum_kg.ha
	)

	d <- carobiner::bindr(d1, d2, d3, d4, d5, d6, d7, d8, d9, d10, d11, d12, d13, d14, d15, d16)

	loc <- data.frame(
		location = c("Indaparapeo", "Charo", "Álvaro Obregón", "Chavinda", "El Alvareño"),
		adm2 = c("Indaparapeo", "Charo", "Álvaro Obregón", "Chavinda", "Vista Hermosa"),
		longitude = c(-100.9722, -101.0442, -101.0457, -102.456, -102.474),
		latitude = c(19.7921, 19.7467, 19.8169, 20.008, 20.273),
		geo_uncertainty = c(18000, 23000, 18000, 13000, 13000),
		geo_from_source = FALSE,
		geo_source = c("GeoNames", "GeoNames", "GeoNames", "LLM memory", "LLM memory")
	)
	stopifnot(d$location %in% loc$location)
	d <- merge(d, loc, by="location")
	d <- d[order(d$record_id), ]
	d$rep <- as.integer(d$rep)

	d$country <- "Mexico"
	d$adm1 <- "Michoacán"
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

	dlong1 <- to_long(r1, d1$record_id,
		date = c("2012-06-15", "2012-06-22", "2012-06-29", "2012-07-06", "2012-07-13", "2012-07-19", "2012-08-02"),
		growth_stage = c("V8-V10", "V12", "V14", "V14-V15", "V16", "V16-V18", "R0")
	)
	dlong2 <- to_long(r2, d2$record_id,
		date = c("2012-08-10", "2012-08-17", "2012-08-24", "2012-08-31", "2012-09-06", "2012-09-14", "2012-09-21"),
		growth_stage = c("V10-V12", "V12-V14", "V14-V15", "V16-V18", "R0", "R1", "R2")
	)
	dlong3 <- to_long(r3, d3$record_id,
		date = c("2012-07-19", "2012-08-02", "2012-08-10", "2012-08-17", "2012-08-24", "2012-08-31", "2012-09-14"),
		growth_stage = c("V7-V8", "V8-V9", "V10-V11", "V12-V14", "V14-V16", "V16-V18", "R0")
	)
	dlong3$NDVI[which(dlong3$NDVI > 1)] <- NA
	dlong4 <- to_long(r4, d4$record_id,
		date = c("2013-08-01", "2013-08-13", "2013-08-29", "2013-09-05", "2013-09-09", "2013-09-20", "2013-09-26"),
		growth_stage = c("V7", "V10", "V12", "V14", "V16", "VT", "R1")
	)
	dlong5 <- to_long(r5, d5$record_id,
		date = c("2013-07-04", "2013-07-11", "2013-07-18", "2013-07-25", "2013-08-01", "2013-08-13", "2013-08-23"),
		growth_stage = c("V7", "V10", "V12", "V14", "V16", "R1", "R2")
	)
	dlong6 <- to_long(r6, d6$record_id,
		date = c("2013-07-18", "2013-07-25", "2013-08-01", "2013-08-13", "2013-08-23", "2013-08-29", "2013-09-05", "2013-09-09", "2013-09-20", "2013-09-26"),
		growth_stage = c("V2", "V4", "V8", "V10", "V14", "V16", "VT", "R1", "R2", "R2")
	)
	dlong7 <- to_long(r7, d7$record_id,
		date = c("2016-06-22", "2016-06-28", "2016-07-05", "2016-07-12", "2016-07-19", "2016-07-26", "2016-08-02", "2016-08-09", "2016-08-16"),
		growth_stage = c("V2", "V4", "V5", "V6", "V7", "V8", "V10", "VT", "R0")
	)
	dlong8 <- to_long(r8, d8$record_id,
		date = c("2016-06-21", "2016-06-28", "2016-07-05", "2016-07-12", "2016-07-19", "2016-07-26", "2016-08-02", "2016-08-09", "2016-08-16"),
		growth_stage = c("V3", "V5", "V5", "V6", "V7", "V8", "V10", "VT", "R0")
	)
	dlong9 <- to_long(r9, d9$record_id,
		date = c("2017-06-03", "2017-06-09", "2017-06-16", "2017-06-23", "2017-06-30", "2017-07-07", "2017-07-14", "2017-07-21", "2017-07-28"),
		growth_stage = c("V2-V3", "V3-V4", "V4-V5", "V5-V6", "V6-V7", "V7-V8", "V8-V9", "VT", "R0")
	)
	dlong10 <- to_long(r10, d10$record_id,
		date = c("2017-06-13", "2017-06-20", "2017-06-27", "2017-07-03", "2017-07-11", "2017-07-17", "2017-07-25", "2017-08-01"),
		growth_stage = c("V3", "V5", "V7", "V8", "V10", "V12", "V15", "VT")
	)
	dlong11 <- to_long(r11, d11$record_id,
		date = c("2018-07-23", "2018-07-30", "2018-08-08", "2018-08-14", "2018-08-22"),
		growth_stage = c("V3-V4", "V4-V5", "V7", "V8-V9", "V11-V12")
	)
	dlong12 <- to_long(r12, d12$record_id,
		date = c("2018-05-21", "2018-05-28", "2018-06-04", "2018-06-11", "2018-06-18", "2018-06-25", "2018-07-02", "2018-07-09", "2018-07-16"),
		growth_stage = c("V2-V3", "V3-V4", "V4-V5", "V5-V6", "V6-V7", "V7-V8", "V8-V9", "VT", "R0")
	)
	# copy of the reading of 2017-07-21
	dlong12 <- dlong12[dlong12$date != "2018-07-09", ]
	dlong13 <- to_long(r13, d13$record_id,
		date = c("2019-06-19", "2019-06-26", "2019-07-03", "2019-07-10", "2019-07-17", "2019-07-24", "2019-07-31", "2019-08-07", "2019-08-14"),
		growth_stage = c("V1-V2", "V2-V3", "V3-V4", "V4-V5", "V5-V6", "V6-V7", "V7-V8", "V8-V9", "V10-VT")
	)
	dlong14 <- to_long(r14, d14$record_id,
		date = c("2019-07-09", "2019-07-16", "2019-07-22", "2019-07-30", "2019-08-06", "2019-08-13", "2019-08-20"),
		growth_stage = c("V3", "V4-V5", "V6-V7", "V8-V9", "V9-V10", "V11-V12", "V14")
	)
	dlong15 <- to_long(r15, d15$record_id,
		date = c("2020-06-20", "2020-06-27", "2020-07-04", "2020-07-11", "2020-07-20", "2020-07-28", "2020-08-04"),
		growth_stage = c("V3", "V5", "V7", "V9", "V12", "V14", "V15")
	)
	dlong16 <- to_long(r16, d16$record_id,
		date = c("2021-06-21", "2021-06-28", "2021-07-05", "2021-07-12", "2021-07-19", "2021-07-26", "2021-08-02"),
		growth_stage = c("V3", "V5", "V7", "V9", "V12", "V14", "V15")
	)

	dlong <- rbind(dlong1, dlong2, dlong3, dlong4, dlong5, dlong6, dlong7, dlong8, dlong9, dlong10, dlong11, dlong12, dlong13, dlong14, dlong15, dlong16)
	dlong <- dlong[!is.na(dlong$NDVI), ]

	wth1 <- data.frame(
		location = "Indaparapeo",
		station_name = "Morelia",
		date = as.character(as.Date(r1w$Date)),
		tmax = r1w$Temp.Max,
		tmin = r1w$Temp.min
	)
	wth2 <- data.frame(
		location = "Chavinda",
		station_name = "Jacona",
		date = as.character(as.Date(r2w$Date)),
		tmax = r2w$Temp.Max,
		tmin = r2w$Temp.min
	)
	wth3 <- data.frame(
		location = "El Alvareño",
		station_name = "Ixtlán",
		date = as.character(as.Date(r3w$Date)),
		tmax = r3w$Temp.Max,
		tmin = r3w$Temp.min
	)
	wth4 <- data.frame(
		location = "El Alvareño",
		station_name = "Vista Hermosa",
		date = as.character(as.Date(r4w$Date)),
		tmax = r4w$Temp.Max,
		tmin = r4w$Temp.min
	)
	wth5 <- data.frame(
		location = "El Alvareño",
		station_name = "Vista Hermosa",
		date = as.character(as.Date(r5w$Date)),
		tmax = r5w$Temp.Max,
		tmin = r5w$Temp.min
	)
	# 75.5 C
	wth5$tmin[which(wth5$tmin > 50)] <- NA
	wth6 <- data.frame(
		location = "El Alvareño",
		station_name = "Vista Hermosa",
		date = as.character(as.Date(r6w$Date)),
		tmax = r6w$Temp.Max,
		tmin = r6w$Temp.min
	)

	wth <- carobiner::bindr(wth1, wth2, wth3, wth4, wth5, wth6, transform(wth1, location="Álvaro Obregón"))
	wth <- wth[!(is.na(wth$tmax) & is.na(wth$tmin)), ]
	wth <- merge(wth, loc, by="location")
	wth$country <- "Mexico"
	wth$adm1 <- "Michoacán"

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues=issues, notes=notes)
}
