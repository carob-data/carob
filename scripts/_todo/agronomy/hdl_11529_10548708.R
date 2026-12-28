# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Guanajuato

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Guanajuato.
"

issues <- "
	DR 011 (Irapuato) and Celaya (2) of 2012 share yields: plots 1 to 11 are identical, the others nearly so.
	Yield follows NDVI in Celaya (2) but not in DR 011. Yield and density of DR 011 were therefore left out.
	In Celaya (2) 2012, NDVI readings 4 and 5 are identical in 20 of 21 plots; one may be a copy of the other.
	In Penjamillo 2012, NDVI readings 2 and 3 are identical in all plots.
	It is not clear if Penjamillo is Pénjamo (Guanajuato) or Penjamillo (Michoacán); geo_uncertainty includes both.
	P, K, S and Mg are not reported for 2010, 2011 and 2014, and K not for 2015.
	TSP (130 and 87 kg/ha) and K-Mag (227 kg/ha) are taken as amounts of product: 60 and 40 kg P2O5, 50 kg K2O.
	It is not reported if the trials were on farm or on a station.
"

notes <- "
	Phenology stages are in the long table, with the NDVI on the same date.
	sampled_plot_area is the harvested area ('Plot size' in the data sheets); plot_area is from the Map sheets.
	plant_density is the population at harvest.
	Coordinates are for the municipality; geo_uncertainty is the distance to its farthest border (GADM 4.1).
	The N product is not reported; it is 'unknown' in fertilizer_type.
	K-Mag is potassium magnesium sulfate with 22% K2O, 11% Mg and 22% S.
	N_fertilizer is the total; in Penjamillo and Celaya (1) one third was applied at planting.
	Penjamillo 2012: the dates of planting, irrigation and growth stages have 2011, but the cycle and NDVI are of 2012.
	The dates of growth stages of Celaya (1) have 2011 instead of 2012 as well.
	The irrigation of '9/05/201' in Celaya 2010 is 2010-05-09.
	In the weather sheet for Irapuato 2013 the headers for maximum and minimum temperature were switched.
	Dates in the weather sheet for Celaya (2) are a mix of formats; they are consecutive from 2012-05-18.
	A minimum temperature of -6.8 C (Penjamillo, 2012-07-11) was removed.
	'Conservation agriculture' (Penjamillo and Salvatierra) is coded as minimum tillage.
	Growth stages R13 and R16 (2012) do not exist, but are as in the source.
	plot_id is missing for Celaya 2010; plots were not numbered.
	MISSING: harvest_date.
	NOT PROCESSED: the field maps.
"

	uri <- "hdl:11529/10548708"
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

	f2010 <- ff[basename(ff) == "GreenSeeker Guanajuato 2010.xlsx"]
	f2011 <- ff[basename(ff) == "GreenSeeker Guanajuato 2011.xlsx"]
	f2012 <- ff[basename(ff) == "GreenSeeker Guanajuato 2012.xlsx"]
	f2013 <- ff[basename(ff) == "GreenSeeker Guanajuato 2013.xlsx"]
	f2014 <- ff[basename(ff) == "GreenSeeker Guanajuato 2014.xlsx"]
	f2015 <- ff[basename(ff) == "GreenSeeker Guanajuato 2015.xlsx"]

	r1 <- carobiner::read.excel.hdr(f2010, sheet="Data-Celaya ", hdr=1, skip=3)
	r2 <- carobiner::read.excel.hdr(f2011, sheet="Data-Irapuato ", hdr=1, skip=3)
	# the first row is empty
	r3 <- carobiner::read.excel.hdr(f2011, sheet="Data-Pueblo Nuevo", hdr=1, skip=3)[-1, ]
	r4 <- carobiner::read.excel.hdr(f2011, sheet="Data-Salamanca", hdr=1, skip=3)
	r5 <- carobiner::read.excel.hdr(f2012, sheet="Data-DR 011 (Irapuato)", hdr=1, skip=3)
	r6 <- carobiner::read.excel.hdr(f2012, sheet="Data-Penjamillo ", hdr=1, skip=3)
	r7 <- carobiner::read.excel.hdr(f2012, sheet="Data-Celaya (1)", hdr=1, skip=3)
	r8 <- carobiner::read.excel.hdr(f2012, sheet="Data Celaya (2)", hdr=1, skip=3)
	r9 <- carobiner::read.excel.hdr(f2012, sheet="Data-Salvatierra", hdr=1, skip=3)
	r10 <- carobiner::read.excel.hdr(f2013, sheet="Data-Celaya ", hdr=1, skip=3)
	r11 <- carobiner::read.excel.hdr(f2013, sheet="Data-Irapuato", hdr=1, skip=3)
	r12 <- carobiner::read.excel.hdr(f2014, sheet="Data-Juventino Rosas-La Galera ", hdr=1, skip=3)
	r13 <- carobiner::read.excel.hdr(f2014, sheet="Data-Comonfort (La Laguna)", hdr=1, skip=3)
	r14 <- carobiner::read.excel.hdr(f2014, sheet="Data-Juventino Rosas", hdr=1, skip=3)
	r15 <- carobiner::read.excel.hdr(f2015, sheet="Data-Apaseo el Grande ", hdr=1, skip=3)

	# daily weather
	r1w <- carobiner::read.excel(f2010, sheet="Wheather", range="C5:E97", fix_names=TRUE)
	r2w <- carobiner::read.excel(f2011, sheet="Wheather", range="C5:E128", fix_names=TRUE)
	r3w <- carobiner::read.excel(f2011, sheet="Wheather", range="H5:J97", fix_names=TRUE)
	r4w <- carobiner::read.excel(f2011, sheet="Wheather", range="M5:O128", fix_names=TRUE)
	r5w <- carobiner::read.excel(f2012, sheet="Wheather", range="C5:E77", fix_names=TRUE)
	r6w <- carobiner::read.excel(f2012, sheet="Wheather", range="G5:I67", fix_names=TRUE)
	r7w <- carobiner::read.excel(f2012, sheet="Wheather", range="K5:M103", fix_names=TRUE)
	r8w <- carobiner::read.excel(f2012, sheet="Wheather", range="O5:Q79", fix_names=TRUE)
	r9w <- carobiner::read.excel(f2013, sheet="Wheather", range="C5:E175", fix_names=TRUE)
	r10w <- carobiner::read.excel(f2013, sheet="Wheather", range="H5:J64", fix_names=TRUE)
	r11w <- carobiner::read.excel(f2015, sheet="Wheather", range="C5:E180", fix_names=TRUE)

	d1 <- data.frame(
		record_id = 1:28,
		trial_id = "Celaya 2010",
		location = "Celaya",
		planting_date = "2010-05-07",
		irrigated = TRUE,
		irrigation_number = 1L,
		irrigation_dates = "2010-05-09",
		variety = "Jabalí",
		rep = r1$Rep_,
		treatment = paste0("N", gsub("N", "", r1$N.at.Planting_kg.ha)),
		N_fertilizer = as.numeric(gsub("N", "", r1$N.at.Planting_kg.ha)),
		yield = r1$Yield.at.14pct.hum_kg.ha
	)

	d2 <- data.frame(
		record_id = 29:49,
		trial_id = "Irapuato 2011",
		location = "Irapuato",
		planting_date = "2011-05-26",
		irrigated = TRUE,
		plot_id = paste(r2$Rep_, r2$Plot_, sep="-"),
		rep = r2$Rep_,
		treatment = paste0("N", r2$N.at.Planting_kg.ha),
		N_fertilizer = r2$N.at.Planting_kg.ha,
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r2$Plot.size_m.2,
		plant_density = r2$Harvest.Pop._plants.m.2 * 10000,
		yield = r2$Yield.at.14pct.hum_kg.ha
	)

	d3 <- data.frame(
		record_id = 50:70,
		trial_id = "Pueblo Nuevo 2011",
		location = "Pueblo Nuevo",
		planting_date = "2011-06-06",
		irrigated = TRUE,
		variety = "DK-2027",
		land_prep_method = "conventional",
		drought = FALSE,
		plot_id = paste(r3$Rep_, r3$Plot_, sep="-"),
		rep = r3$Rep_,
		treatment = paste0("N", r3$N.at.Planting_kg.ha),
		N_fertilizer = r3$N.at.Planting_kg.ha,
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r3$Plot.size_m.2,
		yield = r3$Yield.at.14pct.hum_kg.ha
	)

	d4 <- data.frame(
		record_id = 71:91,
		trial_id = "Salamanca 2011",
		location = "Salamanca",
		planting_date = "2011-05-30",
		irrigated = TRUE,
		variety = "DK-2027",
		land_prep_method = "conventional",
		drought = FALSE,
		plot_id = paste(r4$Rep_, r4$Plot_, sep="-"),
		rep = r4$Rep_,
		treatment = paste0("N", r4$N.at.Planting_kg.ha),
		N_fertilizer = r4$N.at.Planting_kg.ha,
		plot_area = 48.0,
		plot_length = 10,
		plot_width = 4.8,
		row_spacing = 80,
		sampled_plot_area = r4$Plot.size_m.2,
		plant_density = r4$Harvest.Pop._plants.m.2 * 10000,
		yield = r4$Yield.at.14pct.hum_kg.ha
	)

	# yield and plant density are mostly copies of those of Celaya (2) (r8), see issues
	d5 <- data.frame(
		record_id = 92:112,
		trial_id = "Irapuato, DR 011 2012",
		location = "Irapuato",
		site = "DR 011",
		planting_date = "2012-05-24",
		irrigated = TRUE,
		irrigation_number = 2L,
		irrigation_dates = "2012-05-24;2012-08-15",
		variety = "DK-2027",
		land_prep_method = "conventional",
		drought = FALSE,
		plot_id = paste(r5$Rep_, r5$Plot_, sep="-"),
		rep = r5$Rep_,
		treatment = paste0("N", r5$N.at.Planting_kg.ha),
		N_fertilizer = r5$N.at.Planting_kg.ha,
		P_fertilizer = 130 * 0.46 / 2.29,
		K_fertilizer = 227 * 0.22 / 1.2051,
		S_fertilizer = 227 * 0.22,
		Mg_fertilizer = 227 * 0.11,
		fertilizer_type = "TSP;Potassium magnesium sulfate",
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80
	)

	d6 <- data.frame(
		record_id = 113:133,
		trial_id = "Penjamillo 2012",
		location = "Penjamillo",
		planting_date = "2012-05-24",
		irrigated = TRUE,
		irrigation_number = 2L,
		irrigation_dates = "2012-05-24;2012-08-01",
		variety = "Jabalí",
		land_prep_method = "minimum tillage",
		drought = FALSE,
		plot_id = paste(r6$Rep_, r6$Plot_, sep="-"),
		rep = r6$Rep_,
		treatment = paste0("N", r6$Total.N_kg.ha),
		N_fertilizer = r6$Total.N_kg.ha,
		N_splits = ifelse(r6$Total.N_kg.ha > 0, 2, 0),
		P_fertilizer = 130 * 0.46 / 2.29,
		K_fertilizer = 227 * 0.22 / 1.2051,
		S_fertilizer = 227 * 0.22,
		Mg_fertilizer = 227 * 0.11,
		fertilizer_type = "TSP;Potassium magnesium sulfate",
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r6$Plot.size_m.2,
		plant_density = r6$Harvest.Pop._plants.m.2 * 10000,
		yield = r6$Yield.at.14pct.hum_kg.ha
	)

	d7 <- data.frame(
		record_id = 134:161,
		trial_id = "Celaya (1) 2012",
		location = "Celaya",
		planting_date = "2012-05-15",
		irrigated = TRUE,
		irrigation_number = 2L,
		irrigation_dates = "2012-05-18;2012-07-05",
		variety = "Jabalí",
		land_prep_method = "minimum tillage",
		drought = FALSE,
		plot_id = paste(r7$Rep_, r7$Plot_, sep="-"),
		rep = r7$Rep_,
		treatment = paste0("N", r7$Total.N_kg.ha),
		N_fertilizer = r7$Total.N_kg.ha,
		N_splits = ifelse(r7$Total.N_kg.ha > 0, 2, 0),
		P_fertilizer = 130 * 0.46 / 2.29,
		K_fertilizer = 227 * 0.22 / 1.2051,
		S_fertilizer = 227 * 0.22,
		Mg_fertilizer = 227 * 0.11,
		fertilizer_type = "TSP;Potassium magnesium sulfate",
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r7$Plot.size_m.2,
		plant_density = r7$Harvest.Pop._plants.m.2 * 10000,
		yield = r7$Yield.at.14pct.hum_kg.ha
	)

	d8 <- data.frame(
		record_id = 162:182,
		trial_id = "Celaya (2) 2012",
		location = "Celaya",
		planting_date = "2012-05-14",
		irrigated = TRUE,
		irrigation_number = 3L,
		irrigation_dates = "2012-05-18;2012-05-23;2012-06-15",
		variety = "DK-2027",
		land_prep_method = "conventional",
		drought = FALSE,
		plot_id = paste(r8$Rep_, r8$Plot_, sep="-"),
		rep = r8$Rep_,
		treatment = paste0("N", r8$N.at.Planting_kg.ha),
		N_fertilizer = r8$N.at.Planting_kg.ha,
		P_fertilizer = 130 * 0.46 / 2.29,
		K_fertilizer = 227 * 0.22 / 1.2051,
		S_fertilizer = 227 * 0.22,
		Mg_fertilizer = 227 * 0.11,
		fertilizer_type = "TSP;Potassium magnesium sulfate",
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r8$Plot.size_m.2,
		plant_density = r8$Harvest.Pop._plants.m.2 * 10000,
		yield = r8$Yield.at.14pct.hum_kg.ha
	)

	d9 <- data.frame(
		record_id = 183:203,
		trial_id = "Salvatierra 2012",
		location = "Salvatierra",
		planting_date = "2012-05-26",
		irrigated = TRUE,
		irrigation_number = 2L,
		irrigation_dates = "2012-05-26;2012-08-06",
		land_prep_method = "minimum tillage",
		drought = FALSE,
		plot_id = paste(r9$Rep_, r9$Plot_, sep="-"),
		rep = r9$Rep_,
		treatment = paste0("N", r9$N.at.Planting_kg.ha),
		N_fertilizer = r9$N.at.Planting_kg.ha,
		P_fertilizer = 130 * 0.46 / 2.29,
		K_fertilizer = 227 * 0.22 / 1.2051,
		S_fertilizer = 227 * 0.22,
		Mg_fertilizer = 227 * 0.11,
		fertilizer_type = "TSP;Potassium magnesium sulfate",
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r9$Plot.size_m.2,
		plant_density = r9$Harvest.Pop._plants.m.2 * 10000,
		yield = r9$Yield.at.14pct.hum_kg.ha
	)

	d10 <- data.frame(
		record_id = 204:224,
		trial_id = "Celaya 2013",
		location = "Celaya",
		planting_date = "2013-05-06",
		irrigated = TRUE,
		irrigation_number = 3L,
		irrigation_dates = "2013-05-09;2013-05-23;2013-08-02",
		variety = "Caimán",
		land_prep_method = "conventional",
		drought = FALSE,
		plot_id = paste(r10$Rep_, r10$Plot_, sep="-"),
		rep = r10$Rep_,
		treatment = paste0("N", r10$N.at.Planting_kg.ha),
		N_fertilizer = r10$N.at.Planting_kg.ha,
		P_fertilizer = 130 * 0.46 / 2.29,
		K_fertilizer = 227 * 0.22 / 1.2051,
		S_fertilizer = 227 * 0.22,
		Mg_fertilizer = 227 * 0.11,
		fertilizer_type = "TSP;Potassium magnesium sulfate",
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r10$Plot.size_m.2,
		plant_density = r10$Harvest.Pop._plants.m.2 * 10000,
		yield = r10$Yield.at.14pct.hum_kg.ha
	)

	d11 <- data.frame(
		record_id = 225:245,
		trial_id = "Irapuato 2013",
		location = "Irapuato",
		planting_date = "2013-06-11",
		irrigated = FALSE,
		variety = "Unisem",
		land_prep_method = "conventional",
		drought = FALSE,
		plot_id = paste(r11$Rep_, r11$Plot_, sep="-"),
		rep = r11$Rep_,
		treatment = paste0("N", r11$N.at.Planting_kg.ha),
		N_fertilizer = r11$N.at.Planting_kg.ha,
		P_fertilizer = 130 * 0.46 / 2.29,
		K_fertilizer = 227 * 0.22 / 1.2051,
		S_fertilizer = 227 * 0.22,
		Mg_fertilizer = 227 * 0.11,
		fertilizer_type = "TSP;Potassium magnesium sulfate",
		plot_area = 60.0,
		plot_length = 10,
		plot_width = 6.0,
		row_spacing = 75,
		sampled_plot_area = r11$Plot.size_m.2,
		plant_density = r11$Harvest.Pop._plants.m.2 * 10000,
		yield = r11$Yield.at.14pct.hum_kg.ha
	)

	d12 <- data.frame(
		record_id = 246:266,
		trial_id = "Juventino Rosas, La Galera 2014",
		location = "Juventino Rosas",
		site = "La Galera",
		planting_date = "2014-06-25",
		irrigated = TRUE,
		irrigation_number = 3L,
		irrigation_dates = "2014-06-26;2014-08-17;2014-09-05",
		variety = "P3055W",
		land_prep_method = "conventional",
		plot_id = paste(r12$Rep_, r12$Plot_, sep="-"),
		rep = r12$Rep_,
		treatment = paste0("N", r12$N.at.Planting_kg.ha),
		N_fertilizer = r12$N.at.Planting_kg.ha,
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r12$Plot.size_m.2,
		plant_density = r12$Harvest.Pop._plants.m.2 * 10000,
		yield = r12$Yield.at.14pct.hum_kg.ha
	)

	d13 <- data.frame(
		record_id = 267:287,
		trial_id = "Comonfort 2014",
		location = "Comonfort",
		site = "La Laguna",
		planting_date = "2014-07-07",
		irrigated = TRUE,
		irrigation_number = 3L,
		irrigation_dates = "2014-07-08;2014-08-08;2014-09-30",
		variety = "P3055W",
		land_prep_method = "conventional",
		drought = FALSE,
		plot_id = paste(r13$Rep_, r13$Plot_, sep="-"),
		rep = r13$Rep_,
		treatment = paste0("N", r13$N.at.Planting_kg.ha),
		N_fertilizer = r13$N.at.Planting_kg.ha,
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r13$Plot.size_m.2,
		plant_density = r13$Harvest.Pop._plants.m.2 * 10000,
		yield = r13$Yield.at.14pct.hum_kg.ha
	)

	d14 <- data.frame(
		record_id = 288:308,
		trial_id = "Juventino Rosas 2014",
		location = "Juventino Rosas",
		planting_date = "2014-07-07",
		irrigated = TRUE,
		irrigation_number = 2L,
		irrigation_dates = "2014-07-08;2014-08-17",
		variety = "Águila 215",
		land_prep_method = "conventional",
		drought = FALSE,
		plot_id = paste(r14$Rep_, r14$Plot_, sep="-"),
		rep = r14$Rep_,
		treatment = paste0("N", r14$N.at.Planting_kg.ha),
		N_fertilizer = r14$N.at.Planting_kg.ha,
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r14$Plot.size_m.2,
		plant_density = r14$Harvest.Pop._plants.m.2 * 10000,
		yield = r14$Yield.at.14pct.hum_kg.ha
	)

	d15 <- data.frame(
		record_id = 309:329,
		trial_id = "Apaseo el Grande 2015",
		location = "Apaseo el Grande",
		planting_date = "2015-07-18",
		irrigated = TRUE,
		irrigation_number = 2L,
		irrigation_dates = "2015-07-19;2015-10-23",
		variety = "Águila 215W",
		land_prep_method = "conventional",
		plot_id = paste(r15$Rep_, r15$Plot_, sep="-"),
		rep = r15$Rep_,
		treatment = paste0("N", r15$N.at.Planting_kg.ha),
		N_fertilizer = r15$N.at.Planting_kg.ha,
		P_fertilizer = 87 * 0.46 / 2.29,
		fertilizer_type = "TSP",
		plot_area = 64.0,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r15$Plot.size_m.2,
		plant_density = r15$Harvest.Pop._plants.m.2 * 10000,
		yield = r15$Yield.at.14pct.hum_kg.ha
	)

	d <- carobiner::bindr(d1, d2, d3, d4, d5, d6, d7, d8, d9, d10, d11, d12, d13, d14, d15)

	loc <- data.frame(
		location = c("Celaya", "Irapuato", "Pueblo Nuevo", "Salamanca", "Penjamillo", "Salvatierra", "Juventino Rosas", "Comonfort", "Apaseo el Grande"),
		adm2 = c("Celaya", "Irapuato", "Pueblo Nuevo", "Salamanca", NA, "Salvatierra", "Santa Cruz de Juventino Rosas", "Comonfort", "Apaseo el Grande"),
		longitude = c(-100.816, -101.356, -101.369, -101.196, -101.722, -100.88, -100.992, -100.764, -100.686),
		latitude = c(20.523, 20.677, 20.526, 20.574, 20.431, 20.214, 20.643, 20.72, 20.545),
		geo_uncertainty = c(25000, 29000, 9000, 34000, 45000, 25000, 20000, 26000, 22000),
		geo_from_source = FALSE,
		geo_source = "LLM memory"
	)
	stopifnot(d$location %in% loc$location)
	d <- merge(d, loc, by="location")
	d <- d[order(d$record_id), ]
	d$rep <- as.integer(d$rep)

	d$country <- "Mexico"
	d$adm1 <- "Guanajuato"
	d$crop <- "maize"
	d$on_farm <- NA
	d$is_survey <- FALSE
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
		date = c("2010-06-02", "2010-06-17", "2010-07-21"),
		growth_stage = c("V6", "V8", "V15")
	)
	dlong2 <- to_long(r2, d2$record_id,
		date = c("2011-06-30", "2011-07-09", "2011-07-25", "2011-08-04", "2011-08-19"),
		growth_stage = c("V5-V6", "V7", "V10", "V13", "VT")
	)
	dlong3 <- to_long(r3, d3$record_id,
		date = c("2011-07-02", "2011-07-12", "2011-07-25", "2011-08-19", "2011-08-25"),
		growth_stage = c("V3-V4", "V5-V6", "V7-V8", NA, NA)
	)
	dlong4 <- to_long(r4, d4$record_id,
		date = c("2011-06-30", "2011-07-09", "2011-08-04", "2011-08-15"),
		growth_stage = c("V5-V6", "V7", "V12-V13", NA)
	)
	dlong5 <- to_long(r5, d5$record_id,
		date = c("2012-06-20", "2012-07-04", "2012-07-13", "2012-08-02", "2012-08-22"),
		growth_stage = c("V5-V6", "V6-V7", "V7-V8", "V12", "R16")
	)
	dlong6 <- to_long(r6, d6$record_id,
		date = c("2012-06-28", "2012-07-05", "2012-07-14", "2012-07-24", "2012-08-03"),
		growth_stage = c("V5-V6", "V7", "V9", "V12", "VT")
	)
	dlong7 <- to_long(r7, d7$record_id,
		date = c("2012-06-15", "2012-07-03", "2012-07-16", "2012-07-26"),
		growth_stage = c("V4-V5", "V7", "V10", "V13")
	)
	dlong8 <- to_long(r8, d8$record_id,
		date = c("2012-06-11", "2012-06-25", "2012-07-09", "2012-07-24", "2012-07-31"),
		growth_stage = c("V3-V4", "V5-V6", "V7-V8", "R13", "V12")
	)
	dlong9 <- to_long(r9, d9$record_id,
		date = c("2012-06-29", "2012-07-04", "2012-07-12", "2012-08-15"),
		growth_stage = c("V3-V4", "V5-V6", "V7", "R13")
	)
	dlong10 <- to_long(r10, d10$record_id,
		date = c("2013-06-07", "2013-06-24", "2013-07-11", "2013-07-22"),
		growth_stage = c("V4-V5", "V6-V7", "V9-V10", "V14-V15")
	)
	dlong11 <- to_long(r11, d11$record_id,
		date = c("2013-07-08", "2013-07-12", "2013-07-25", "2013-07-31", "2013-08-03", "2013-08-08"),
		growth_stage = c("V4", "V4-V5", "V5-V6", "V6-V8", "V8", "V10")
	)
	dlong12 <- to_long(r12, d12$record_id,
		date = c("2014-07-08", "2014-07-15", "2014-07-22", "2014-07-29"),
		growth_stage = c("V4", "V7", "V8", "V10")
	)
	dlong13 <- to_long(r13, d13$record_id,
		date = c("2014-08-07", "2014-08-18", "2014-08-22"),
		growth_stage = c("V4", "V6", "V8")
	)
	dlong14 <- to_long(r14, d14$record_id,
		date = c("2014-08-07", "2014-08-15", "2014-08-22"),
		growth_stage = c("V4", "V6", "V7")
	)
	dlong15 <- to_long(r15, d15$record_id,
		date = c("2015-08-11", "2015-08-18", "2015-08-25", "2015-09-01", "2015-09-08", "2015-09-15", "2015-09-22", "2015-09-29", "2015-10-06"),
		growth_stage = c("V2", "V3", "V4", "V6", "V8", "V11", "V12", "V13", "V14")
	)

	dlong <- rbind(dlong1, dlong2, dlong3, dlong4, dlong5, dlong6, dlong7, dlong8, dlong9, dlong10, dlong11, dlong12, dlong13, dlong14, dlong15)
	dlong <- dlong[!is.na(dlong$NDVI), ]

	wth1 <- data.frame(
		location = "Celaya",
		date = as.character(as.Date(r1w$Date)),
		tmax = r1w$Temp.Max,
		tmin = r1w$Temp.min
	)

	wth2 <- data.frame(
		location = "Irapuato",
		station_name = "Irapuato",
		date = as.character(as.Date(r2w$Date)),
		tmax = r2w$Temp.Max,
		tmin = r2w$Temp.min
	)

	wth3 <- data.frame(
		location = "Pueblo Nuevo",
		station_name = "Pueblo Nuevo",
		date = as.character(as.Date(r3w$Date)),
		tmax = r3w$Temp.Max,
		tmin = r3w$Temp.min
	)

	wth4 <- data.frame(
		location = "Salamanca",
		station_name = "Salamanca",
		date = as.character(as.Date(r4w$Date)),
		tmax = r4w$Temp.Max,
		tmin = r4w$Temp.min
	)

	wth5 <- data.frame(
		location = "Irapuato",
		station_name = "Salamanca",
		date = as.character(as.Date(r5w$Date)),
		tmax = r5w$Temp.Max,
		tmin = r5w$Temp.min
	)

	# -6.8 C is not possible in July
	wth6 <- data.frame(
		location = "Penjamillo",
		date = as.character(as.Date(r6w$Date)),
		tmax = r6w$Temp.Max,
		tmin = ifelse(r6w$Temp.min == -6.8, NA, r6w$Temp.min)
	)

	wth7 <- data.frame(
		location = "Salvatierra",
		date = as.character(as.Date(r7w$Date)),
		tmax = r7w$Temp.Max,
		tmin = r7w$Temp.min
	)

	wth8 <- data.frame(
		location = "Celaya",
		date = as.character(as.Date(r8w$Date)),
		tmax = r8w$Temp.Max,
		tmin = r8w$Temp.min
	)

	wth9 <- data.frame(
		location = "Celaya",
		date = as.character(as.Date(r9w$Date)),
		tmax = r9w$Temp.Max,
		tmin = r9w$Temp.min
	)

	# the headers of maximum and minimum temperature are switched
	wth10 <- data.frame(
		location = "Irapuato",
		date = as.character(as.Date(r10w$Date)),
		tmax = as.numeric(r10w$Temp.min),
		tmin = r10w$Temp.Max
	)

	wth11 <- data.frame(
		location = "Apaseo el Grande",
		station_name = "Apaseo el Grande (El Vicario)",
		date = as.character(as.Date(r11w$Date)),
		tmax = r11w$Temp.Max,
		tmin = r11w$Temp.min
	)

	wth <- carobiner::bindr(wth1, wth2, wth3, wth4, wth5, wth6, wth7, wth8, wth9, wth10, wth11)
	wth <- wth[!(is.na(wth$tmax) & is.na(wth$tmin)), ]
	wth <- merge(wth, loc, by="location")
	wth$country <- "Mexico"
	wth$adm1 <- "Guanajuato"

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues=issues, notes=notes)
}
