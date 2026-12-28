# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Chiapas.

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Chiapas.
"

issues <- "
	It is not reported if the N rates include the N in DAP. N_fertilizer is the rate as reported.
	P and K rates (e.g. 60 kg/ha DAP) are assumed to be P2O5 and K2O, not product, with two exceptions.
	DAP at Frontera Comalapa (240 kg/ha) and KCl at La Concordia 2012-2013 (391 kg/ha) are taken as product.
	P for Tehuacán 2016 is given as '60 kg/ha', without the product.
	La Concordia 2013: the NDVI dates are those of Rancho Kikapú 2012, a year before planting; date is missing.
	Villaflores, La Unión 2014: NDVI readings 2 and 3 are identical in all 24 plots.
	Villaflores, Francisco Villa 2015: NDVI readings 2 and 3 are identical in all 24 plots.
	The 2018 trial is 'Villa Corzo (Santa Inés)' in the data sheet and 'Villaflores (Tehuacán)' in the other sheets.
	Las Margaritas 2012: the irrigation dates continue for two months after the last NDVI reading (R4).
	It is not reported if the trials were on farm or on a station.
"

notes <- "
	Phenology stages are in the long table, with the NDVI on the same date.
	sampled_plot_area is the harvested area ('Plot size' in the data sheets); plot_area is from the Map sheets.
	plant_density is the population at harvest.
	Coordinates are for the municipality; geo_uncertainty is the distance to its farthest border (GADM 4.1).
	The N product is not reported; it is 'unknown' in fertilizer_type.
	Winter trials (cycle O-I 2012-2013) are in the last three data.frames.
	La Concordia 2012-2013: NDVI readings 4 to 9 are copies of Rancho Kikapú 2012 and were left out.
	Villaflores, La Unión 2013: NDVI of 2013-08-02 is a copy of La Esperanza 2013 and was left out.
	Frontera Comalapa: NDVI on 2013-02-10 and 2013-02-17 is impossibly low (below 0.1) and was left out.
	Las Margaritas: the NDVI date 2012-11-27 (V9) is 2012-10-27; the dates are a week apart.
	Frontera Comalapa: the first irrigation '2012-01-10' is 2013-01-10, the day after planting.
	Ocozocoautla 2013: treatment T3 has 50 kg N/ha in rep 2, but 100 in the other reps; 100 was used.
	The plant population is per ha (2015), in thousands per ha (2014) or a count per plot (2017, Frontera Comalapa).
	A plant population of 0 (three plots of Rancho Kikapú, with good yields) was removed.
	Treatment '160 Kg N (Prod)' is the farmer (productor) practice.
	Growth stage 'Flor masculina' is VT; 'Flor' is 'flowering'.
	Villaflores, Villa Hidalgo 2016 has no data for treatment 5 in rep 3 (23 plots).
	MISSING: harvest_date.
	NOT PROCESSED: the field maps.
"

	uri <- "hdl:11529/10548713"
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

	f2012 <- ff[basename(ff) == "GreenSeeker-Chiapas 2012.xlsx"]
	f2013 <- ff[basename(ff) == "GreenSeeker-Chiapas 2013.xlsx"]
	f2014 <- ff[basename(ff) == "GreenSeeker-Chiapas 2014.xlsx"]
	f2015 <- ff[basename(ff) == "GreenSeeker-Chiapas 2015.xlsx"]
	f2016 <- ff[basename(ff) == "GreenSeeker-Chiapas 2016.xlsx"]
	f2017 <- ff[basename(ff) == "GreenSeeker-Chiapas 2017.xlsx"]
	f2018 <- ff[basename(ff) == "GreenSeeker-Chiapas 2018.xlsx"]
	foi <- ff[basename(ff) == "GreenSeeker-Chiapas OI-2012-2013.xlsx"]

	r1 <- carobiner::read.excel.hdr(f2012, sheet="Data-Ocozocoautla-Rancho Kikapu", hdr=1, skip=3)
	r2 <- carobiner::read.excel.hdr(f2013, sheet="Data-Ocozocoautla ", hdr=1, skip=3)
	r3 <- carobiner::read.excel.hdr(f2013, sheet="Data-La Concordia ", hdr=1, skip=3)
	r4 <- carobiner::read.excel.hdr(f2013, sheet="Data-Chiapa de Corzo", hdr=1, skip=3)
	r5 <- carobiner::read.excel.hdr(f2013, sheet="Data-Villaflores (La Esperanza)", hdr=1, skip=2)
	r6 <- carobiner::read.excel.hdr(f2013, sheet="Data-Villaflores (La Unión)", hdr=1, skip=2)
	r7 <- carobiner::read.excel.hdr(f2014, sheet="Data-Villaflores (La Union) ", hdr=1, skip=6)
	r8 <- carobiner::read.excel.hdr(f2015, sheet="Data-Villaflores (FCO Villa)", hdr=1, skip=3)
	r9 <- carobiner::read.excel.hdr(f2015, sheet="Data-Villaflores(Villa Hidalgo ", hdr=1, skip=3)
	r10 <- carobiner::read.excel.hdr(f2016, sheet="Data-Villaflores (Tehuacán) ", hdr=1, skip=3)
	r11 <- carobiner::read.excel.hdr(f2016, sheet="Data-Villaflores(Villa Hidalgo)", hdr=1, skip=3)
	r12 <- carobiner::read.excel.hdr(f2017, sheet="Data-Villaflores(Villa Hidalgo)", hdr=1, skip=3)
	r13 <- carobiner::read.excel.hdr(f2018, sheet="Data-Villa Corzo(Santa Inés)", hdr=1, skip=3)
	r14 <- carobiner::read.excel.hdr(foi, sheet="Data-Frontera Comalapa(12-13)", hdr=1, skip=3)
	r15 <- carobiner::read.excel.hdr(foi, sheet="Data-Las Margaritas(12-13)", hdr=1, skip=3)
	r16 <- carobiner::read.excel.hdr(foi, sheet="Data- La Concordia (12-13)", hdr=1, skip=3)

	# daily weather
	r1w <- carobiner::read.excel(f2013, sheet="Wheather", range="C4:E168", fix_names=TRUE)
	r2w <- carobiner::read.excel(f2016, sheet="Wheather", range="C5:E66", fix_names=TRUE)

	d1 <- data.frame(
		record_id = 1:21,
		trial_id = "Rancho Kikapú 2012",
		location = "Rancho Kikapú",
		planting_date = "2012-07-13",
		irrigated = FALSE,
		variety = "P4063W",
		land_prep_method = "conventional",
		plot_id = paste(r1$Rep_, r1$Plot_, sep="-"),
		rep = r1$Rep_,
		treatment = paste0("N", r1$N.at.Planting_kg.ha),
		N_fertilizer = r1$N.at.Planting_kg.ha,
		P_fertilizer = 80 / 2.29,
		fertilizer_type = "DAP",
		plot_area = 76.8,
		plot_length = 12,
		plot_width = 6.4,
		sampled_plot_area = r1$Plot.size_m.2,
		plant_density = ifelse(r1$Harvest.Pop._plants.m.2 == 0, NA, r1$Harvest.Pop._plants.m.2 * 10000),
		yield = r1$Yield.at.14pct.hum_kg.ha
	)

	# one plot of T3 has 50 kg N/ha, the others 100
	d2 <- data.frame(
		record_id = 22:42,
		trial_id = "Ocozocoautla 2013",
		location = "Ocozocoautla",
		planting_date = "2013-07-24",
		irrigated = FALSE,
		variety = "P4082W",
		land_prep_method = "conventional",
		plot_id = paste(r2$Rep_, r2$Plot_, sep="-"),
		rep = r2$Rep_,
		treatment = paste0("N", ifelse(r2$TRT_ == "T3", 100, as.numeric(gsub(" .*", "", r2$N.at.Planting_kg.ha)))),
		N_fertilizer = ifelse(r2$TRT_ == "T3", 100, as.numeric(gsub(" .*", "", r2$N.at.Planting_kg.ha))),
		P_fertilizer = 100 / 2.29,
		K_fertilizer = 60 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 76.8,
		plot_length = 12,
		plot_width = 6.4,
		sampled_plot_area = r2$Plot.size_m.2,
		plant_density = r2$Harvest.Pop._plants.m.2 * 10000,
		yield = r2$Yield.at.14pct.hum_kg.ha
	)

	d3 <- data.frame(
		record_id = 43:66,
		trial_id = "La Concordia 2013",
		location = "La Concordia",
		planting_date = "2013-07-13",
		irrigated = FALSE,
		variety = "P4082W",
		land_prep_method = "conventional",
		plot_id = paste(r3$Rep_, r3$Plot_, sep="-"),
		rep = r3$Rep_,
		treatment = paste0("N", r3$N.at.Planting_kg.ha),
		N_fertilizer = r3$N.at.Planting_kg.ha,
		P_fertilizer = 100 / 2.29,
		K_fertilizer = 60 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 76.8,
		plot_length = 12,
		plot_width = 6.4,
		sampled_plot_area = r3$Plot.size_m.2,
		plant_density = r3$Harvest.Pop._plants.m.2 * 10000,
		yield = r3$Yield.at.14pct.hum_kg.ha
	)

	d4 <- data.frame(
		record_id = 67:87,
		trial_id = "Chiapa de Corzo 2013",
		location = "Chiapa de Corzo",
		planting_date = "2013-07-19",
		irrigated = FALSE,
		variety = "P4082W",
		land_prep_method = "conventional",
		plot_id = paste(r4$Rep_, r4$Plot_, sep="-"),
		rep = r4$Rep_,
		treatment = paste0("N", as.numeric(gsub(" .*", "", r4$N.at.Planting_kg.ha))),
		N_fertilizer = as.numeric(gsub(" .*", "", r4$N.at.Planting_kg.ha)),
		P_fertilizer = 100 / 2.29,
		K_fertilizer = 60 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 76.8,
		plot_length = 12,
		plot_width = 6.4,
		sampled_plot_area = r4$Plot.size_m.2,
		plant_density = r4$Harvest.Pop._plants.m.2 * 10000,
		yield = r4$Yield.at.14pct.hum_kg.ha
	)

	d5 <- data.frame(
		record_id = 88:111,
		trial_id = "Villaflores, La Esperanza 2013",
		location = "Villaflores",
		site = "La Esperanza",
		planting_date = "2013-06-19",
		irrigated = FALSE,
		variety = "P4082W",
		land_prep_method = "conventional",
		plot_id = paste(r5$Rep_, r5$Plot_, sep="-"),
		rep = r5$Rep_,
		treatment = paste0("N", r5$N.at.Planting_kg.ha),
		N_fertilizer = r5$N.at.Planting_kg.ha,
		P_fertilizer = 46 / 2.29,
		K_fertilizer = 30 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 96,
		plot_length = 12,
		plot_width = 8,
		sampled_plot_area = r5$Plot.size_m.2,
		plant_density = r5$Harvest.Pop._plants.m.2 * 10000,
		yield = r5$Yield.at.14pct.hum_kg.ha
	)

	d6 <- data.frame(
		record_id = 112:135,
		trial_id = "Villaflores, La Unión 2013",
		location = "Villaflores",
		site = "La Unión",
		planting_date = "2013-06-20",
		irrigated = FALSE,
		variety = "P4082W",
		land_prep_method = "conventional",
		plot_id = paste(r6$Rep_, r6$Plot_, sep="-"),
		rep = r6$Rep_,
		treatment = paste0("N", r6$N.at.Planting_kg.ha),
		N_fertilizer = r6$N.at.Planting_kg.ha,
		P_fertilizer = 46 / 2.29,
		K_fertilizer = 30 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 96,
		plot_length = 12,
		plot_width = 8,
		sampled_plot_area = r6$Plot.size_m.2,
		plant_density = r6$Harvest.Pop._plants.m.2 * 10000,
		yield = r6$Yield.at.14pct.hum_kg.ha
	)

	d7 <- data.frame(
		record_id = 136:159,
		trial_id = "Villaflores, La Unión 2014",
		location = "Villaflores",
		site = "La Unión",
		planting_date = "2014-07-10",
		irrigated = FALSE,
		variety = "P4082W",
		land_prep_method = "conventional",
		plot_id = paste(r7$Rep_, r7$Plot_, sep="-"),
		rep = match(r7$Rep_, c("I", "II", "III")),
		treatment = paste0("N", r7$N.at.Planting_kg.ha),
		N_fertilizer = r7$N.at.Planting_kg.ha,
		P_fertilizer = 46 / 2.29,
		K_fertilizer = 30 / 1.2051,
		fertilizer_type = "DAP;KCl",
		plot_area = 76.8,
		plot_length = 12,
		plot_width = 6.4,
		sampled_plot_area = r7$Plot.size_m.2,
		plant_density = r7$Harvest.Pop._plants.m.2 * 1000,
		yield = r7$Yield.at.14pct.hum_kg.ha
	)

	d8 <- data.frame(
		record_id = 160:183,
		trial_id = "Villaflores, Francisco Villa 2015",
		location = "Villaflores",
		site = "Francisco Villa",
		planting_date = "2015-07-11",
		irrigated = FALSE,
		variety = "V-560",
		land_prep_method = "conventional",
		plot_id = paste(r8$Rep_, r8$Plot_, sep="-"),
		rep = r8$Rep_,
		treatment = paste0("N", r8$N.at.Planting_kg.ha),
		N_fertilizer = r8$N.at.Planting_kg.ha,
		P_fertilizer = 60 / 2.29,
		fertilizer_type = "DAP",
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		sampled_plot_area = r8$Plot.size_m.2,
		plant_density = r8$Harvest.Pop._plants.ha,
		yield = r8$Yield.at.14pct.hum_kg.ha
	)

	d9 <- data.frame(
		record_id = 184:207,
		trial_id = "Villaflores, Villa Hidalgo 2015",
		location = "Villaflores",
		site = "Villa Hidalgo",
		planting_date = "2015-07-12",
		irrigated = FALSE,
		variety = "V-560",
		land_prep_method = "conventional",
		plot_id = paste(r9$Rep_, r9$Plot_, sep="-"),
		rep = r9$Rep_,
		treatment = paste0("N", r9$N.at.Planting_kg.ha),
		N_fertilizer = r9$N.at.Planting_kg.ha,
		P_fertilizer = 60 / 2.29,
		fertilizer_type = "DAP",
		plot_area = 56.0,
		plot_length = 10,
		plot_width = 5.6,
		sampled_plot_area = r9$Plot.size_m.2,
		plant_density = r9$Harvest.Pop._plants.ha,
		yield = r9$Yield.at.14pct.hum_kg.ha
	)

	d10 <- data.frame(
		record_id = 208:231,
		trial_id = "Villaflores, Tehuacán 2016",
		location = "Villaflores",
		site = "Tehuacán",
		planting_date = "2016-07-14",
		irrigated = FALSE,
		variety = "V-560",
		land_prep_method = "minimum tillage",
		plot_id = paste(r10$Rep_, r10$Plot_, sep="-"),
		rep = r10$Rep_,
		treatment = paste0("N", r10$N.at.Planting_kg.ha),
		N_fertilizer = r10$N.at.Planting_kg.ha,
		P_fertilizer = 60 / 2.29,
		K_fertilizer = 120 / 1.2051,
		fertilizer_type = "unknown;KCl",
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		sampled_plot_area = r10$Plot.size_m.2,
		plant_density = r10$Harvest.Pop._plants.m.2 * 10000,
		yield = r10$Yield.at.14pct.hum_kg.ha
	)

	d11 <- data.frame(
		record_id = 232:254,
		trial_id = "Villaflores, Villa Hidalgo 2016",
		location = "Villaflores",
		site = "Villa Hidalgo",
		planting_date = "2016-07-20",
		irrigated = FALSE,
		variety = "V-560",
		land_prep_method = "conventional",
		plot_id = paste(r11$Rep_, r11$Plot_, sep="-"),
		rep = r11$Rep_,
		treatment = paste0("N", r11$N.at.Planting_kg.ha),
		N_fertilizer = r11$N.at.Planting_kg.ha,
		P_fertilizer = 60 / 2.29,
		K_fertilizer = 120 / 1.2051,
		fertilizer_type = "DAP;KCl",
		plot_area = 56.0,
		plot_length = 10,
		plot_width = 5.6,
		sampled_plot_area = r11$Plot.size_m.2,
		plant_density = r11$Harvest.Pop._plants.m.2 * 10000,
		yield = r11$Yield.at.14pct.hum_kg.ha
	)

	d12 <- data.frame(
		record_id = 255:278,
		trial_id = "Villaflores, Villa Hidalgo 2017",
		location = "Villaflores",
		site = "Villa Hidalgo",
		planting_date = "2017-07-04",
		irrigated = FALSE,
		variety = "DK-390",
		land_prep_method = "conventional",
		plot_id = paste(r12$Rep_, r12$Plot_, sep="-"),
		rep = r12$Rep_,
		treatment = paste0("N", r12$N.at.Planting_kg.ha),
		N_fertilizer = r12$N.at.Planting_kg.ha,
		P_fertilizer = 60 / 2.29,
		K_fertilizer = 90 / 1.2051,
		fertilizer_type = "DAP;KCl",
		plot_area = 56.0,
		plot_length = 10,
		plot_width = 5.6,
		sampled_plot_area = r12$Plot.size_m.2,
		plant_density = 10000 * r12$Harvest.Pop._plants.m.2 / r12$Plot.size_m.2,
		yield = r12$Yield.at.14pct.hum_kg.ha
	)

	d13 <- data.frame(
		record_id = 279:302,
		trial_id = "Villa Corzo, Santa Inés 2018",
		location = "Villa Corzo",
		site = "Santa Inés",
		planting_date = "2018-06-30",
		irrigated = FALSE,
		variety = "SP 501",
		land_prep_method = "conventional",
		plot_id = paste(r13$Rep_, r13$Plot_, sep="-"),
		rep = r13$Rep_,
		treatment = paste0("N", r13$N.at.Planting_kg.ha),
		N_fertilizer = r13$N.at.Planting_kg.ha,
		P_fertilizer = 60 / 2.29,
		K_fertilizer = 90 / 1.2051,
		fertilizer_type = "DAP;KCl",
		plot_area = 56.0,
		plot_length = 10,
		plot_width = 5.6,
		sampled_plot_area = r13$Plot.size_m.2,
		plant_density = r13$Harvest.Pop._plants.m.2 * 10000,
		yield = r13$Yield.at.14pct.hum_kg.ha
	)

	d14 <- data.frame(
		record_id = 303:326,
		trial_id = "Frontera Comalapa 2013",
		location = "Frontera Comalapa",
		planting_date = "2013-01-09",
		irrigated = TRUE,
		irrigation_number = 7L,
		irrigation_dates = "2013-01-10;2013-02-02;2013-02-16;2013-03-09;2013-03-23;2013-04-13;2013-04-27",
		variety = "P4082W",
		land_prep_method = "conventional",
		plot_id = paste(r14$Rep_, r14$Plot_, sep="-"),
		rep = r14$Rep_,
		treatment = paste0("N", as.numeric(gsub(" .*", "", r14$N.at.Planting_kg.ha)), ifelse(grepl("Prod", r14$N.at.Planting_kg.ha), " (farmer practice)", "")),
		N_fertilizer = as.numeric(gsub(" .*", "", r14$N.at.Planting_kg.ha)),
		P_fertilizer = 240 * 0.46 / 2.29,
		K_fertilizer = 60 / 1.2051,
		fertilizer_type = "DAP;KCl",
		plot_area = 76.8,
		plot_length = 12,
		plot_width = 6.4,
		sampled_plot_area = r14$Plot.size_m.2,
		plant_density = 10000 * r14$Harvest.Pop._plants.m.2 / r14$Plot.size_m.2,
		yield = r14$Yield.at.14pct.hum_kg.ha
	)

	d15 <- data.frame(
		record_id = 327:347,
		trial_id = "Las Margaritas 2012",
		location = "Las Margaritas",
		planting_date = "2012-09-11",
		irrigated = TRUE,
		irrigation_number = 7L,
		irrigation_dates = "2012-11-09;2012-11-27;2012-12-13;2013-01-06;2013-01-28;2013-02-15;2013-03-10",
		variety = "yellow criollo",
		land_prep_method = "conventional",
		plot_id = paste(r15$Rep_, r15$Plot_, sep="-"),
		rep = r15$Rep_,
		treatment = paste0("N", r15$N.at.Planting_kg.ha),
		N_fertilizer = r15$N.at.Planting_kg.ha,
		P_fertilizer = 90 / 2.29,
		K_fertilizer = 60 / 1.2051,
		fertilizer_type = "DAP;KCl",
		plot_area = 76.8,
		plot_length = 12,
		plot_width = 6.4,
		sampled_plot_area = r15$Plot.size_m.2,
		plant_density = r15$Harvest.Pop._plants.m.2 * 10000,
		yield = r15$Yield.at.14pct.hum_kg.ha
	)

	d16 <- data.frame(
		record_id = 348:371,
		trial_id = "La Concordia 2012-2013",
		location = "La Concordia",
		planting_date = "2012-12-11",
		irrigated = TRUE,
		irrigation_number = 7L,
		irrigation_dates = "2012-12-11;2012-12-31;2013-01-17;2013-01-30;2013-02-16;2013-03-02;2013-03-16",
		variety = "VS-536",
		land_prep_method = "conventional",
		plot_id = paste(r16$Rep_, r16$Plot_, sep="-"),
		rep = r16$Rep_,
		treatment = paste0("N", as.numeric(gsub(" .*", "", r16$N.at.Planting_kg.ha)), ifelse(grepl("Prod", r16$N.at.Planting_kg.ha), " (farmer practice)", "")),
		N_fertilizer = as.numeric(gsub(" .*", "", r16$N.at.Planting_kg.ha)),
		P_fertilizer = 96 / 2.29,
		K_fertilizer = 391 * 0.6  / 1.2051,
		fertilizer_type = "DAP;KCl",
		plot_area = 76.8,
		plot_length = 12,
		plot_width = 6.4,
		sampled_plot_area = r16$Plot.size_m.2,
		plant_density = r16$Harvest.Pop._plants.m.2 * 10000,
		yield = r16$Yield.at.14pct.hum_kg.ha
	)

	d <- carobiner::bindr(d1, d2, d3, d4, d5, d6, d7, d8, d9, d10, d11, d12, d13, d14, d15, d16)

	loc <- data.frame(
		location = c("Rancho Kikapú", "Ocozocoautla", "La Concordia", "Chiapa de Corzo", "Villaflores", "Villa Corzo", "Frontera Comalapa", "Las Margaritas"),
		adm2 = c("Ocozocoautla de Espinosa", "Ocozocoautla de Espinosa", "La Concordia", "Chiapa de Corzo", "Villaflores", "Villa Corzo", "Frontera Comalapa", "Las Margaritas"),
		longitude = c(-93.4336, -93.374, -92.688, -93.016, -93.269, -93.268, -92.141, -91.981),
		latitude = c(16.8075, 16.762, 16.115, 16.707, 16.233, 16.185, 15.66, 16.316),
		elevation = c(795, NA, NA, NA, NA, NA, NA, NA),
		geo_uncertainty = c(NA, 65000, 60000, 49000, 54000, 47000, 31000, 78000),
		geo_from_source = c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE),
		geo_source = c(NA, "LLM memory", "LLM memory", "LLM memory", "LLM memory", "LLM memory", "LLM memory", "LLM memory")
	)
	stopifnot(d$location %in% loc$location)
	d <- merge(d, loc, by="location")
	d <- d[order(d$record_id), ]
	d$rep <- as.integer(d$rep)

	d$country <- "Mexico"
	d$adm1 <- "Chiapas"
	d$crop <- "maize"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$drought <- FALSE
	d$row_spacing <- 80
	d$yield_part <- "grain"
	# "Yield at 14% hum"
	d$yield_moisture <- 14

	# "N at Planting"
	d$N_splits <- as.integer(d$N_fertilizer > 0)

	# the N product is not reported
	i <- d$N_fertilizer > 0
	d$fertilizer_type[i] <- paste0("unknown;", d$fertilizer_type[i])

	# NDVI in long format, with the date and growth stage of each NDVI column
	to_long <- function(r, record_id, date, growth_stage) {
		x <- r[, grep("NDVI|^X2015.09.13", names(r))]
		stopifnot(ncol(x) == length(date), length(date) == length(growth_stage))
		data.frame(
			record_id = rep(record_id, ncol(x)),
			date = rep(date, each=nrow(x)),
			growth_stage = rep(growth_stage, each=nrow(x)),
			NDVI = as.numeric(unlist(x, use.names=FALSE))
		)
	}

	dlong1 <- to_long(r1, d1$record_id,
		date = c("2012-08-27", "2012-09-03", "2012-09-10", "2012-09-17", "2012-09-24", "2012-10-01", "2012-10-08", "2012-10-15", "2012-10-22", "2012-10-29"),
		growth_stage = c("V8", "V10", "V15", "V18", "VT", "R2", "R3", "R4", "R5", "R6")
	)
	dlong2 <- to_long(r2, d2$record_id,
		date = c("2013-08-08", "2013-08-15", "2013-08-22", "2013-08-29", "2013-09-05", "2013-09-12", "2013-09-19", "2013-09-26", "2013-10-03", "2013-10-10"),
		growth_stage = c("V3", "V6", "V9", "V12", "V15", "V18", "VT", "R2", "R3", "R4")
	)
	# the reported dates are those of Rancho Kikapú 2012
	dlong3 <- to_long(r3, d3$record_id,
		date = c(NA, NA, NA, NA, NA, NA, NA, NA, NA, NA),
		growth_stage = c("V4", "V6", "V9", "V12", "V15", "V18", "VT", "R2", "R3", "R4")
	)
	dlong4 <- to_long(r4, d4$record_id,
		date = c("2013-08-09", "2013-08-16", "2013-08-23", "2013-08-30", "2013-09-06", "2013-09-13", "2013-09-20", "2013-09-27", "2013-10-04", "2013-10-11"),
		growth_stage = c("V4", "V6", "V9", "V12", "V15", "V18", "VT", "R2", "R3", "R4")
	)
	dlong5 <- to_long(r5, d5$record_id,
		date = c("2013-07-02", "2013-07-12", "2013-07-22", "2013-08-02", "2013-08-12", "2013-08-22", "2013-09-01", "2013-09-11", "2013-09-21", "2013-10-02", "2013-10-12"),
		growth_stage = c("V4", "V8", "V11", "V15", "V18", "R1", "R2", "R3", "R4", "R5", "R6")
	)
	dlong6 <- to_long(r6, d6$record_id,
		date = c("2013-07-02", "2013-07-12", "2013-07-22", "2013-08-02", "2013-08-12", "2013-08-22", "2013-09-01", "2013-09-11", "2013-09-21", "2013-10-02", "2013-10-12"),
		growth_stage = c("V4", "V8", "V11", "V15", "V18", "R1", "R2", "R3", "R4", "R5", "R6")
	)
	# copy of La Esperanza
	dlong6 <- dlong6[dlong6$date != "2013-08-02", ]
	dlong7 <- to_long(r7, d7$record_id,
		date = c("2014-07-24", "2014-08-03", "2014-08-13", "2014-08-23", "2014-09-02", "2014-09-12", "2014-09-22", "2014-10-02", "2014-10-12"),
		growth_stage = c("V4", "V6", "V8", "V11", "V13", "R1", "R3", "R4", "R5")
	)
	dlong8 <- to_long(r8, d8$record_id,
		date = c("2015-08-06", "2015-08-13", "2015-08-24", "2015-08-30", "2015-09-06", "2015-09-13"),
		growth_stage = c("V4-V5", "V6-V7", "V7-V8", "V8-V9", "V12-V13", "VT")
	)
	dlong9 <- to_long(r9, d9$record_id,
		date = c("2015-08-03", "2015-08-10", "2015-08-20", "2015-08-27", "2015-09-03", "2015-09-10"),
		growth_stage = c("V5-V6", "V6-V7", "V7-V8", "V8-V9", "V11-V12", "VT")
	)
	dlong10 <- to_long(r10, d10$record_id,
		date = c("2016-08-01", "2016-08-06", "2016-08-10", "2016-08-16", "2016-08-22", "2016-08-26", "2016-09-01", "2016-09-06", "2016-09-12"),
		growth_stage = c("V4", "V5", "V6", "V7-V8", "V9-V10", "V11", "V12-V13", "V13-V14", "VT")
	)
	dlong11 <- to_long(r11, d11$record_id,
		date = c("2016-08-01", "2016-08-06", "2016-08-10", "2016-08-16", "2016-08-23", "2016-08-26", "2016-09-01", "2016-09-06", "2016-09-12"),
		growth_stage = c("V2", "V4", "V6", "V8", "V9-V10", "V10-V11", NA, NA, NA)
	)
	dlong12 <- to_long(r12, d12$record_id,
		date = c("2017-07-21", "2017-07-29", "2017-08-04", "2017-08-08", "2017-08-13", "2017-08-18", "2017-08-23", "2017-08-29"),
		growth_stage = c("V3-V4", "V6-V7", "V7-V8", "V8-V9", "V10-V11", "V12-V13", "V14-V15", "flowering")
	)
	dlong13 <- to_long(r13, d13$record_id,
		date = c("2018-07-23", "2018-07-29", "2018-08-05", "2018-08-12", "2018-08-19", "2018-08-27", "2018-09-03"),
		growth_stage = c("V3-V4", "V5-V6", "V7-V8", "V10-V11", "V12-V13", "V14", "V15-V16")
	)
	dlong14 <- to_long(r14, d14$record_id,
		date = c("2013-01-25", "2013-02-03", "2013-02-10", "2013-02-17", "2013-02-24", "2013-03-03", "2013-03-10", "2013-03-17", "2013-03-24", "2013-03-31", "2013-04-07", "2013-04-14", "2013-04-21", "2013-04-28"),
		growth_stage = c("V4", "V5", "V6", "V7", "V8", "V9", "V10", "V12", "V14", "V16", "V18", "R2", "R4", "R6")
	)
	# impossibly low values (0.02 to 0.1)
	dlong14 <- dlong14[!(dlong14$date %in% c("2013-02-10", "2013-02-17")), ]
	dlong15 <- to_long(r15, d15$record_id,
		date = c("2012-10-06", "2012-10-13", "2012-10-20", "2012-10-27", "2012-11-03", "2012-11-10", "2012-11-17", "2012-11-24", "2012-12-01", "2012-12-08", "2012-12-15", "2012-12-22", "2012-12-29", "2013-01-05"),
		growth_stage = c("V4", "V6", "V8", "V9", "V10", "V11", "V12", "V14", "V16", "V18", "VT", "R2", "R3", "R4")
	)
	dlong16 <- to_long(r16, d16$record_id,
		date = c("2013-01-11", "2013-01-18", "2013-01-25", "2013-02-01", "2013-02-08", "2013-02-15", "2013-02-22", "2013-03-01", "2013-03-08"),
		growth_stage = c("V5", "V6", "V7", "V8", "V10", "V15", "VT", "R2", "R3")
	)
	# the readings from February on are copies of Rancho Kikapú 2012
	dlong16 <- dlong16[dlong16$date < "2013-02-01", ]

	dlong <- rbind(dlong1, dlong2, dlong3, dlong4, dlong5, dlong6, dlong7, dlong8, dlong9, dlong10, dlong11, dlong12, dlong13, dlong14, dlong15, dlong16)
	dlong <- dlong[!is.na(dlong$NDVI), ]

	wth1 <- data.frame(
		location = "Villaflores",
		date = as.character(as.Date(r1w$Date)),
		tmax = r1w$Temp.Max,
		tmin = r1w$Temp.min
	)

	wth2 <- data.frame(
		location = "Villaflores",
		station_name = "Villa Corzo",
		date = as.character(as.Date(r2w$Date)),
		tmax = r2w$Temp.Max,
		tmin = r2w$Temp.min
	)

	wth <- carobiner::bindr(wth1, wth2)
	wth <- wth[!(is.na(wth$tmax) & is.na(wth$tmin)), ]
	wth <- merge(wth, loc, by="location")
	wth$country <- "Mexico"
	wth$adm1 <- "Chiapas"

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues=issues, notes=notes)
}
