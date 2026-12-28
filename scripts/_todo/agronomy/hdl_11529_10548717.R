# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Maize experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Jalisco.

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Jalisco.
"

issues <- "
	The P and K rates of 2012 to 2015 (e.g. 40 kg/ha TSP) are assumed to be P2O5 and K2O, not product.
	The TSP and KCl rates of 2016 to 2019 (150 to 206 kg/ha) are assumed to be product.
	The rates of borax and zinc sulfate (1 kg/ha) are assumed to be B and Zn.
	It is not reported if the N rates include the N in DAP (2015). N_fertilizer is the rate as reported.
	Tepatitlán 2012: the second N dose of the GreenSeeker plots is not reported; N_fertilizer is missing.
	Atotonilco 2012: the total N of the GreenSeeker plots is very high (314 to 509 kg/ha).
	San Martín Hidalgo 2017: the first NDVI (V3) is 74 days after the planting date; one of these is wrong.
	Mascota 2015: the yields and plant populations are the same in the three replicates of a treatment.
	One of these 24 yields differs: 5951 instead of 6633 kg/ha for 213 kg N/ha in rep 2.
	Talpa de Allende 2015: the treatment numbers differ between replicates; the N rates were used.
	Zapopan 2016: the yield is the plant population times a round number (e.g. 120 or 130 g per plant).
	Tlajomulco 2018: the yield is (almost) proportional to the plant population.
	Tlajomulco 2019: two yields (11355.13 and 11642.52) are the same as in 2018, for the same treatment and rep.
	Tlajomulco 2015: two yields (1211 and 1265 kg/ha) are much lower than the others.
	San Martín Hidalgo 2018: yields are very high (13.7 to 19.2 t/ha) and do not respond to N.
	La Barca (Zalamea) 2013: one NDVI value of 2013-08-22 (0.974) is much higher than the others.
	Zapotlán del Rey 2021: plots with 285 and 335 kg N/ha were damaged and established again next to the trial.
	The temperatures of Zapotlán del Rey and Ocotlán (2021) are the same on 70 of 84 days.
	It is not reported if the trials were on farm or on a station.
"

notes <- "
	Phenology stages are in the long table, with the NDVI on the same date.
	Growth stages are not reported for the last six readings of Los Salates 2012 and the last of Tepatitlán 2012.
	sampled_plot_area is the harvested area ('Plot size' in the data sheets); plot_area is from the Map sheets.
	plant_density is the population at harvest.
	The plant population is in thousands per ha for Zapopan 2016, and a count per 10 m2 for Talpa and Mascota.
	Tlajomulco 2015: the plant population and harvested area are left out; the count area is not clear.
	The N product is not reported; it is 'unknown' in fertilizer_type.
	The B product of 2013 (boron oxide) is not in fertilizer_type.
	SSP and KCl of 2020 and 2021 are product; the 2021 workbook has 163.64 kg SSP for 36 kg P2O5 (22%).
	GreenSeeker plots had 60 kg N/ha at planting and a second dose; N_fertilizer is the total.
	Atotonilco 2013: two plots without a number and without data (yield 0) were left out.
	Coordinates are for the municipality; geo_uncertainty is the distance to its farthest border (GADM 4.1).
	'Conservation agriculture' is coded as minimum tillage.
	Zapotlán del Rey 2020: one NDVI value was typed as 80 (0.80); the date of R2 (2020-06-14) is 2020-08-14.
	Ocotlán 2020: one NDVI value was typed as 'o.81'.
	MISSING: harvest_date.
	NOT PROCESSED: the field maps, and the weather of Atotonilco 2012 that has day numbers instead of dates.
"

	uri <- "hdl:11529/10548717"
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

	f2012 <- ff[basename(ff) == "GreenSeeker Jalisco 2012.xlsx"]
	f2013 <- ff[basename(ff) == "GreenSeeker Jalisco 2013.xlsx"]
	f2015 <- ff[basename(ff) == "GreenSeeker Jalisco 2015.xlsx"]
	f2016 <- ff[basename(ff) == "GreenSeeker Jalisco 2016.xlsx"]
	f2017 <- ff[basename(ff) == "GreenSeeker Jalisco 2017.xlsx"]
	f2018 <- ff[basename(ff) == "GreenSeeker Jalisco 2018.xlsx"]
	f2019 <- ff[basename(ff) == "GreenSeeker Jalisco 2019.xlsx"]
	f2020 <- ff[basename(ff) == "GreenSeeker Jalisco 2020.xlsx"]
	f2021 <- ff[basename(ff) == "GreenSeeker Jalisco 2021.xlsx"]

	r1 <- carobiner::read.excel.hdr(f2012, sheet="Data-Atotonilco (Los Salates)", hdr=1, skip=3)
	r2 <- carobiner::read.excel.hdr(f2012, sheet="Data-Atotonilco(Santa Elena)", hdr=1, skip=3)
	r3 <- carobiner::read.excel.hdr(f2012, sheet="Data-Tepatitlan de Morelos", hdr=1, skip=3)
	r4 <- carobiner::read.excel.hdr(f2013, sheet="Data-Tepatitlan(Las cruces) ", hdr=1, skip=3)
	r5 <- carobiner::read.excel.hdr(f2013, sheet="Data-Atotonilco(Los Salates)", hdr=1, skip=3)
	r6 <- carobiner::read.excel.hdr(f2013, sheet="Data La Barca(Zalamea)", hdr=1, skip=3)
	r7 <- carobiner::read.excel.hdr(f2013, sheet="Data La Barca(Ejido Pedro Ruiz)", hdr=1, skip=3)
	r8 <- carobiner::read.excel.hdr(f2015, sheet="Data Zapopan (Nextipac) ", hdr=1, skip=3)
	r9 <- carobiner::read.excel.hdr(f2015, sheet="Data-San Martín Hidalgo", hdr=1, skip=3)
	r10 <- carobiner::read.excel.hdr(f2015, sheet="Data-Tlajomulco de Zuñiga", hdr=1, skip=3)
	r11 <- carobiner::read.excel.hdr(f2015, sheet="Data-Talpa de Allende ", hdr=1, skip=3)
	r12 <- carobiner::read.excel.hdr(f2015, sheet="Data-Mascota(Escuadra)", hdr=1, skip=3)
	r13 <- carobiner::read.excel.hdr(f2016, sheet="Data Zapopan(Nextipac) ", hdr=1, skip=3)
	r14 <- carobiner::read.excel.hdr(f2016, sheet="Data-San Martín Hidalgo", hdr=1, skip=3)
	r15 <- carobiner::read.excel.hdr(f2016, sheet="Data-Tlajomulco de Zúñiga", hdr=1, skip=3)
	r16 <- carobiner::read.excel.hdr(f2017, sheet="Data-San Martín Hidalgo ", hdr=1, skip=3)
	r17 <- carobiner::read.excel.hdr(f2017, sheet="Data-Tlajomulco de Zúñiga", hdr=1, skip=3)
	r18 <- carobiner::read.excel.hdr(f2018, sheet="Data Zapopan(Nextipac) ", hdr=1, skip=3)
	r19 <- carobiner::read.excel.hdr(f2018, sheet="Data San Martín Hidalgo", hdr=1, skip=3)
	r20 <- carobiner::read.excel.hdr(f2018, sheet="Data-Tlajomulco de Zúñiga", hdr=1, skip=3)
	r21 <- carobiner::read.excel.hdr(f2019, sheet="Data Zapopan(Nextipac) ", hdr=1, skip=3)
	r22 <- carobiner::read.excel.hdr(f2019, sheet="Data San Martín Hidalgo (A)", hdr=1, skip=3)
	r23 <- carobiner::read.excel.hdr(f2019, sheet="Data-San Martín Hidalgo (B)", hdr=1, skip=3)
	r24 <- carobiner::read.excel.hdr(f2019, sheet="Data-Tlajomulco de Zúñiga", hdr=1, skip=3)
	r25 <- carobiner::read.excel.hdr(f2020, sheet="Data-Zapotlán del Rey ", hdr=1, skip=3, na=c("", "."))
	r26 <- carobiner::read.excel.hdr(f2020, sheet="Data-Ocotlán-San Martín de Zula", hdr=1, skip=3)
	r27 <- carobiner::read.excel.hdr(f2021, sheet="Data-Zapotlán del Rey ", hdr=1, skip=3)
	r28 <- carobiner::read.excel.hdr(f2021, sheet="Data-Ocotlán-Santa clara de zul", hdr=1, skip=3)

	# daily weather
	r1w <- carobiner::read.excel(f2012, sheet="Wheather", range="C5:E174", fix_names=TRUE)
	r2w <- carobiner::read.excel(f2012, sheet="Wheather", range="N5:P178", fix_names=TRUE)
	r3w <- carobiner::read.excel(f2013, sheet="Wheather", range="C5:E216", fix_names=TRUE)
	r4w <- carobiner::read.excel(f2013, sheet="Wheather", range="H5:J171", fix_names=TRUE)
	r5w <- carobiner::read.excel(f2013, sheet="Wheather", range="M5:O180", fix_names=TRUE)
	r6w <- carobiner::read.excel(f2021, sheet="Wheather", range="C5:E89", fix_names=TRUE)
	r7w <- carobiner::read.excel(f2021, sheet="Wheather", range="I5:K101", fix_names=TRUE)

	d1 <- data.frame(
		record_id = 1:24,
		trial_id = "Atotonilco, Los Salates 2012",
		location = "Atotonilco el Alto",
		site = "Los Salates",
		planting_date = "2012-06-11",
		irrigated = FALSE,
		variety = "DEKALB 2042",
		land_prep_method = "conventional",
		plot_id = paste(r1$Rep_, r1$Plot_, sep="-"),
		rep = r1$Rep_,
		treatment = ifelse(r1$TRT_ == 8, "GreenSeeker", paste0("N", r1$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r1$TRT_ == 8, r1$Total.N_kg.ha, r1$N.at.Planting_kg.ha),
		N_splits = ifelse(r1$TRT_ == 8, 2, r1$N.at.Planting_kg.ha > 0),
		P_fertilizer = 69 / 2.29,
		K_fertilizer = 36 / 1.2051,
		B_fertilizer = 1,
		Zn_fertilizer = 1,
		fertilizer_type = "TSP;KCl;Borax;ZnSO4",
		plot_area = 60,
		plot_length = 10,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r1$Plot.size_m.2,
		plant_density = r1$Harvest.Pop._plants.m.2 * 10000,
		yield = r1$Yield.at.14pct.hum_kg.ha
	)

	d2 <- data.frame(
		record_id = 25:48,
		trial_id = "Atotonilco, Santa Elena 2012",
		location = "Atotonilco el Alto",
		site = "Santa Elena",
		planting_date = "2012-07-20",
		irrigated = FALSE,
		variety = "Ocelote",
		land_prep_method = "conventional",
		plot_id = paste(r2$Rep_, r2$Plot_, sep="-"),
		rep = r2$Rep_,
		treatment = ifelse(r2$TRT_ == 8, "GreenSeeker", paste0("N", r2$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r2$TRT_ == 8, r2$Total.N_kg.ha, r2$N.at.Planting_kg.ha),
		N_splits = ifelse(r2$TRT_ == 8, 2, r2$N.at.Planting_kg.ha > 0),
		P_fertilizer = 20 / 2.29,
		K_fertilizer = 60 / 1.2051,
		B_fertilizer = 1,
		Zn_fertilizer = 1,
		fertilizer_type = "TSP;KCl;Borax;ZnSO4",
		plot_area = 64,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r2$Plot.size_m.2,
		plant_density = r2$Harvest.Pop._plants.m.2 * 10000,
		yield = r2$Yield.at.14pct.hum_kg.ha
	)

	d3 <- data.frame(
		record_id = 49:72,
		trial_id = "Tepatitlán 2012",
		location = "Tepatitlán de Morelos",
		planting_date = "2012-06-08",
		irrigated = FALSE,
		variety = "Tigre blanco",
		land_prep_method = "conventional",
		plot_id = paste(r3$Rep_, r3$Plot_, sep="-"),
		rep = r3$Rep_,
		treatment = ifelse(r3$TRT_ == 8, "GreenSeeker", paste0("N", r3$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r3$TRT_ == 8, NA, r3$N.at.Planting_kg.ha),
		N_splits = ifelse(r3$TRT_ == 8, 2, r3$N.at.Planting_kg.ha > 0),
		P_fertilizer = 62 / 2.29,
		K_fertilizer = 60 / 1.2051,
		B_fertilizer = 1,
		Zn_fertilizer = 1,
		fertilizer_type = "TSP;KCl;Borax;ZnSO4",
		plot_area = 60,
		plot_length = 10,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r3$Plot.size_m.2,
		plant_density = r3$Harvest.Pop._plants.m.2 * 10000,
		yield = r3$Yield.at.14pct.hum_kg.ha
	)

	d4 <- data.frame(
		record_id = 73:96,
		trial_id = "Tepatitlán, Las Cruces 2013",
		location = "Tepatitlán de Morelos",
		site = "Las Cruces",
		planting_date = "2013-06-11",
		irrigated = FALSE,
		variety = "Caiman",
		land_prep_method = "conventional",
		plot_id = paste(r4$Rep_, r4$Plot_, sep="-"),
		rep = r4$Rep_,
		treatment = ifelse(r4$TRT_ == 8, "GreenSeeker", paste0("N", r4$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r4$TRT_ == 8, r4$Total.N_kg.ha, r4$N.at.Planting_kg.ha),
		N_splits = ifelse(r4$TRT_ == 8, 2, r4$N.at.Planting_kg.ha > 0),
		P_fertilizer = 40 / 2.29,
		K_fertilizer = 50 / 1.2051,
		B_fertilizer = 1,
		Zn_fertilizer = 1,
		fertilizer_type = "TSP;KCl;ZnSO4",
		plot_area = 60.8,
		plot_length = 10,
		plot_width = 6.08,
		row_spacing = 76,
		sampled_plot_area = r4$Plot.size_m.2,
		plant_density = r4$Harvest.Pop._plants.m.2 * 10000,
		yield = r4$Yield.at.14pct.hum_kg.ha
	)

	# two plots without a plot number and without data
	r5 <- r5[!is.na(r5$Plot_), ]
	d5 <- data.frame(
		record_id = 97:118,
		trial_id = "Atotonilco, Los Salates 2013",
		location = "Atotonilco el Alto",
		site = "Los Salates",
		planting_date = "2013-06-20",
		irrigated = FALSE,
		variety = "30F53",
		land_prep_method = "conventional",
		plot_id = paste(r5$Rep_, r5$Plot_, sep="-"),
		rep = r5$Rep_,
		treatment = ifelse(r5$TRT_ == 8, "GreenSeeker", paste0("N", r5$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r5$TRT_ == 8, r5$Total.N_kg.ha, r5$N.at.Planting_kg.ha),
		N_splits = ifelse(r5$TRT_ == 8, 2, r5$N.at.Planting_kg.ha > 0),
		P_fertilizer = 35 / 2.29,
		K_fertilizer = 15 / 1.2051,
		B_fertilizer = 1,
		Zn_fertilizer = 1,
		fertilizer_type = "TSP;KCl;ZnSO4",
		plot_area = 60.8,
		plot_length = 10,
		plot_width = 6.08,
		row_spacing = 76,
		sampled_plot_area = r5$Plot.size_m.2,
		plant_density = r5$Harvest.Pop._plants.m.2 * 10000,
		yield = r5$Yield.at.14pct.hum_kg.ha
	)

	d6 <- data.frame(
		record_id = 119:142,
		trial_id = "La Barca, Zalamea 2013",
		location = "La Barca",
		site = "Zalamea",
		planting_date = "2013-06-05",
		irrigated = FALSE,
		variety = "6018W",
		land_prep_method = "conventional",
		plot_id = paste(r6$Rep_, r6$Plot_, sep="-"),
		rep = r6$Rep_,
		treatment = ifelse(r6$TRT_ == 8, "GreenSeeker", paste0("N", r6$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r6$TRT_ == 8, r6$Total.N_kg.ha, r6$N.at.Planting_kg.ha),
		N_splits = ifelse(r6$TRT_ == 8, 2, r6$N.at.Planting_kg.ha > 0),
		P_fertilizer = 40 / 2.29,
		K_fertilizer = 25 / 1.2051,
		B_fertilizer = 1,
		Zn_fertilizer = 1,
		fertilizer_type = "TSP;KCl;ZnSO4",
		plot_area = 60.8,
		plot_length = 10,
		plot_width = 6.08,
		row_spacing = 76,
		sampled_plot_area = r6$Plot.size_m.2,
		plant_density = r6$Harvest.Pop._plants.m.2 * 10000,
		yield = r6$Yield.at.14pct.hum_kg.ha
	)

	d7 <- data.frame(
		record_id = 143:166,
		trial_id = "La Barca, Ejido Pedro Ruiz 2013",
		location = "La Barca",
		site = "Ejido Pedro Ruiz",
		planting_date = "2013-06-08",
		irrigated = FALSE,
		variety = "P2844",
		land_prep_method = "conventional",
		plot_id = paste(r7$Rep_, r7$Plot_, sep="-"),
		rep = r7$Rep_,
		treatment = ifelse(r7$TRT_ == 8, "GreenSeeker", paste0("N", r7$N.at.Planting_kg.ha)),
		N_fertilizer = ifelse(r7$TRT_ == 8, r7$Total.N_kg.ha, r7$N.at.Planting_kg.ha),
		N_splits = ifelse(r7$TRT_ == 8, 2, r7$N.at.Planting_kg.ha > 0),
		P_fertilizer = 70 / 2.29,
		K_fertilizer = 50 / 1.2051,
		B_fertilizer = 1,
		Zn_fertilizer = 1,
		fertilizer_type = "TSP;KCl;ZnSO4",
		plot_area = 60.8,
		plot_length = 10,
		plot_width = 6.08,
		row_spacing = 76,
		sampled_plot_area = r7$Plot.size_m.2,
		plant_density = r7$Harvest.Pop._plants.m.2 * 10000,
		yield = r7$Yield.at.14pct.hum_kg.ha
	)

	d8 <- data.frame(
		record_id = 167:187,
		trial_id = "Zapopan, Nextipac 2015",
		location = "Zapopan",
		site = "Nextipac",
		planting_date = "2015-06-17",
		irrigated = FALSE,
		variety = "DAS 2A120",
		land_prep_method = "minimum tillage",
		plot_id = paste(r8$Rep_, r8$Plot_, sep="-"),
		rep = r8$Rep_,
		treatment = paste0("N", r8$N.at.Planting_kg.ha),
		N_fertilizer = r8$N.at.Planting_kg.ha,
		fertilizer_type = NA,
		plot_area = 60,
		plot_length = 10,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r8$Plot.size_m.2,
		plant_density = r8$Harvest.Pop._plants.m.2 * 10000,
		yield = r8$Yield.at.14pct.hum_kg.ha
	)

	d9 <- data.frame(
		record_id = 188:208,
		trial_id = "San Martín Hidalgo 2015",
		location = "San Martín Hidalgo",
		planting_date = "2015-06-09",
		irrigated = FALSE,
		variety = "NA35",
		land_prep_method = "conventional",
		plot_id = paste(r9$Rep_, r9$Plot_, sep="-"),
		rep = r9$Rep_,
		treatment = paste0("N", r9$N.at.Planting_kg.ha),
		N_fertilizer = r9$N.at.Planting_kg.ha,
		fertilizer_type = NA,
		plot_area = 60,
		plot_length = 10,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r9$Plot.size_m.2,
		plant_density = r9$Harvest.Pop._plants.m.2 * 10000,
		yield = r9$Yield.at.14pct.hum_kg.ha
	)

	d10 <- data.frame(
		record_id = 209:232,
		trial_id = "Tlajomulco de Zúñiga 2015",
		location = "Tlajomulco de Zúñiga",
		planting_date = "2015-06-11",
		irrigated = FALSE,
		variety = "3055W",
		land_prep_method = "conventional",
		plot_id = paste(r10$Rep_, r10$Plot_, sep="-"),
		rep = r10$Rep_,
		treatment = paste0("N", r10$N.at.Planting_kg.ha),
		N_fertilizer = r10$N.at.Planting_kg.ha,
		fertilizer_type = NA,
		plot_area = 62.4,
		plot_length = 10,
		plot_width = 6.24,
		row_spacing = 78,
		yield = r10$Yield.at.14pct.hum_kg.ha
	)

	d11 <- data.frame(
		record_id = 233:256,
		trial_id = "Talpa de Allende 2015",
		location = "Talpa de Allende",
		planting_date = "2015-07-21",
		irrigated = FALSE,
		variety = "Criollo Amarillo Local",
		land_prep_method = "conventional",
		plot_id = paste(r11$Rep_, r11$Plot_, sep="-"),
		rep = r11$Rep_,
		treatment = paste0("N", r11$N.at.Planting_kg.ha),
		N_fertilizer = r11$N.at.Planting_kg.ha,
		P_fertilizer = 100 / 2.29,
		K_fertilizer = 50 / 1.2051,
		fertilizer_type = "DAP;KCl",
		plot_area = 60,
		plot_length = 10,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r11$Plot.size_m.2,
		plant_density = 10000 * r11$Harvest.Pop._plants.m.2 / r11$Plot.size_m.2,
		yield = r11$Yield.at.14pct.hum_kg.ha
	)

	d12 <- data.frame(
		record_id = 257:280,
		trial_id = "Mascota, Escuadra 2015",
		location = "Mascota",
		site = "Escuadra",
		planting_date = "2015-06-27",
		irrigated = FALSE,
		variety = "H 377",
		land_prep_method = "conventional",
		plot_id = paste(r12$Rep_, r12$Plot_, sep="-"),
		rep = r12$Rep_,
		treatment = paste0("N", r12$N.at.Planting_kg.ha),
		N_fertilizer = r12$N.at.Planting_kg.ha,
		P_fertilizer = 100 / 2.29,
		K_fertilizer = 50 / 1.2051,
		fertilizer_type = "DAP;KCl",
		plot_area = 64,
		plot_length = 10,
		plot_width = 6.4,
		row_spacing = 80,
		sampled_plot_area = r12$Plot.size_m.2,
		plant_density = 10000 * r12$Harvest.Pop._plants.m.2 / r12$Plot.size_m.2,
		yield = r12$Yield.at.14pct.hum_kg.ha
	)

	d13 <- data.frame(
		record_id = 281:301,
		trial_id = "Zapopan, Nextipac 2016",
		location = "Zapopan",
		site = "Nextipac",
		planting_date = "2016-06-15",
		irrigated = FALSE,
		variety = "DAS 2A120",
		land_prep_method = "minimum tillage",
		plot_id = paste(r13$Rep_, r13$Plot_, sep="-"),
		rep = r13$Rep_,
		treatment = paste0("N", r13$N.at.Planting_kg.ha),
		N_fertilizer = r13$N.at.Planting_kg.ha,
		P_fertilizer = 195 * 0.46 / 2.29,
		K_fertilizer = 150 * 0.6 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 60,
		plot_length = 10,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r13$Plot.size_m.2,
		plant_density = r13$Harvest.Pop._plants.m.2 * 1000,
		yield = r13$Yield.at.14pct.hum_kg.ha
	)

	d14 <- data.frame(
		record_id = 302:322,
		trial_id = "San Martín Hidalgo 2016",
		location = "San Martín Hidalgo",
		planting_date = "2016-06-14",
		irrigated = FALSE,
		variety = "NA35",
		land_prep_method = "conventional",
		plot_id = paste(r14$Rep_, r14$Plot_, sep="-"),
		rep = r14$Rep_,
		treatment = paste0("N", r14$N.at.Planting_kg.ha),
		N_fertilizer = r14$N.at.Planting_kg.ha,
		fertilizer_type = NA,
		plot_area = 60.8,
		plot_length = 10,
		plot_width = 6.08,
		row_spacing = 76,
		sampled_plot_area = r14$Plot.size_m.2,
		plant_density = r14$Harvest.Pop._plants.m.2 * 10000,
		yield = r14$Yield.at.14pct.hum_kg.ha
	)

	d15 <- data.frame(
		record_id = 323:343,
		trial_id = "Tlajomulco de Zúñiga 2016",
		location = "Tlajomulco de Zúñiga",
		planting_date = "2016-06-23",
		irrigated = FALSE,
		variety = "3055W",
		land_prep_method = "conventional",
		plot_id = paste(r15$Rep_, r15$Plot_, sep="-"),
		rep = r15$Rep_,
		treatment = paste0("N", r15$N.at.Planting_kg.ha),
		N_fertilizer = r15$N.at.Planting_kg.ha,
		fertilizer_type = NA,
		plot_area = 62.4,
		plot_length = 10,
		plot_width = 6.24,
		row_spacing = 78,
		sampled_plot_area = r15$Plot.size_m.2,
		yield = r15$Yield.at.14pct.hum_kg.ha
	)

	d16 <- data.frame(
		record_id = 344:364,
		trial_id = "San Martín Hidalgo 2017",
		location = "San Martín Hidalgo",
		planting_date = "2017-06-11",
		irrigated = FALSE,
		variety = "N1R07",
		land_prep_method = "minimum tillage",
		plot_id = paste(r16$Rep_, r16$Plot_, sep="-"),
		rep = r16$Rep_,
		treatment = paste0("N", r16$N.at.Planting_kg.ha),
		N_fertilizer = r16$N.at.Planting_kg.ha,
		P_fertilizer = 206 * 0.46 / 2.29,
		K_fertilizer = 195 * 0.6 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 60.8,
		plot_length = 10,
		plot_width = 6.08,
		row_spacing = 76,
		sampled_plot_area = r16$Plot.size_m.2,
		plant_density = r16$Harvest.Pop._plants.m.2 * 10000,
		yield = r16$Yield.at.14pct.hum_kg.ha
	)

	d17 <- data.frame(
		record_id = 365:385,
		trial_id = "Tlajomulco de Zúñiga 2017",
		location = "Tlajomulco de Zúñiga",
		planting_date = "2017-06-17",
		irrigated = FALSE,
		variety = "3055W",
		land_prep_method = "conventional",
		plot_id = paste(r17$Rep_, r17$Plot_, sep="-"),
		rep = r17$Rep_,
		treatment = paste0("N", r17$N.at.Planting_kg.ha),
		N_fertilizer = r17$N.at.Planting_kg.ha,
		P_fertilizer = 200 * 0.46 / 2.29,
		K_fertilizer = 200 * 0.6 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 62.4,
		plot_length = 10,
		plot_width = 6.24,
		row_spacing = 78,
		sampled_plot_area = r17$Plot.size_m.2,
		plant_density = r17$Harvest.Pop._plants.m.2 * 10000,
		yield = r17$Yield.at.14pct.hum_kg.ha
	)

	# the fifth NDVI column only has the text 'V4'
	r18$NDVI <- NULL
	d18 <- data.frame(
		record_id = 386:406,
		trial_id = "Zapopan, Nextipac 2018",
		location = "Zapopan",
		site = "Nextipac",
		planting_date = "2018-06-20",
		irrigated = FALSE,
		variety = "NA35",
		land_prep_method = "minimum tillage",
		plot_id = paste(r18$Rep_, r18$Plot_, sep="-"),
		rep = r18$Rep_,
		treatment = paste0("N", r18$N.at.Planting_kg.ha),
		N_fertilizer = r18$N.at.Planting_kg.ha,
		P_fertilizer = 200 * 0.46 / 2.29,
		K_fertilizer = 200 * 0.6 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 60.8,
		plot_length = 10,
		plot_width = 6.08,
		row_spacing = 76,
		sampled_plot_area = r18$Plot.size_m.2,
		plant_density = r18$Harvest.Pop._plants.m.2 * 10000,
		yield = r18$Yield.at.14pct.hum_kg.ha
	)

	d19 <- data.frame(
		record_id = 407:427,
		trial_id = "San Martín Hidalgo 2018",
		location = "San Martín Hidalgo",
		planting_date = "2018-06-12",
		irrigated = FALSE,
		variety = "N1R07",
		land_prep_method = "minimum tillage",
		plot_id = paste(r19$Rep_, r19$Plot_, sep="-"),
		rep = r19$Rep_,
		treatment = paste0("N", r19$N.at.Planting_kg.ha),
		N_fertilizer = r19$N.at.Planting_kg.ha,
		P_fertilizer = 200 * 0.46 / 2.29,
		K_fertilizer = 200 * 0.6 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 60.8,
		plot_length = 10,
		plot_width = 6.08,
		row_spacing = 76,
		sampled_plot_area = r19$Plot.size_m.2,
		plant_density = r19$Harvest.Pop._plants.m.2 * 10000,
		yield = r19$Yield.at.14pct.hum_kg.ha
	)

	d20 <- data.frame(
		record_id = 428:448,
		trial_id = "Tlajomulco de Zúñiga 2018",
		location = "Tlajomulco de Zúñiga",
		planting_date = "2018-07-01",
		irrigated = FALSE,
		variety = "P3055W",
		land_prep_method = "conventional",
		plot_id = paste(r20$Rep_, r20$Plot_, sep="-"),
		rep = r20$Rep_,
		treatment = paste0("N", r20$N.at.Planting_kg.ha),
		N_fertilizer = r20$N.at.Planting_kg.ha,
		P_fertilizer = 200 * 0.46 / 2.29,
		K_fertilizer = 200 * 0.6 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 60.8,
		plot_length = 10,
		plot_width = 6.08,
		row_spacing = 76,
		sampled_plot_area = r20$Plot.size_m.2,
		plant_density = r20$Harvest.Pop._plants.m.2 * 10000,
		yield = r20$Yield.at.14pct.hum_kg.ha
	)

	d21 <- data.frame(
		record_id = 449:469,
		trial_id = "Zapopan, Nextipac 2019",
		location = "Zapopan",
		site = "Nextipac",
		planting_date = "2019-06-20",
		irrigated = FALSE,
		variety = "NA35",
		land_prep_method = "minimum tillage",
		plot_id = paste(r21$Rep_, r21$Plot_, sep="-"),
		rep = r21$Rep_,
		treatment = paste0("N", r21$N.at.Planting_kg.ha),
		N_fertilizer = r21$N.at.Planting_kg.ha,
		P_fertilizer = 200 * 0.46 / 2.29,
		K_fertilizer = 200 * 0.6 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 60.8,
		plot_length = 10,
		plot_width = 6.08,
		row_spacing = 76,
		sampled_plot_area = r21$Plot.size_m.2,
		plant_density = r21$Harvest.Pop._plants.m.2 * 10000,
		yield = r21$Yield.at.14pct.hum_kg.ha
	)

	d22 <- data.frame(
		record_id = 470:490,
		trial_id = "San Martín Hidalgo (A) 2019",
		location = "San Martín Hidalgo",
		planting_date = "2019-06-12",
		irrigated = FALSE,
		variety = "NB722",
		land_prep_method = "conventional",
		plot_id = paste(r22$Rep_, r22$Plot_, sep="-"),
		rep = r22$Rep_,
		treatment = paste0("N", r22$N.at.Planting_kg.ha),
		N_fertilizer = r22$N.at.Planting_kg.ha,
		P_fertilizer = 200 * 0.46 / 2.29,
		K_fertilizer = 200 * 0.6 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 60.8,
		plot_length = 10,
		plot_width = 6.08,
		row_spacing = 76,
		sampled_plot_area = r22$Plot.size_m.2,
		plant_density = r22$Harvest.Pop._plants.m.2 * 10000,
		yield = r22$Yield.at.14pct.hum_kg.ha
	)

	d23 <- data.frame(
		record_id = 491:504,
		trial_id = "San Martín Hidalgo (B) 2019",
		location = "San Martín Hidalgo",
		planting_date = "2019-06-12",
		irrigated = FALSE,
		variety = "NB722",
		land_prep_method = "conventional",
		plot_id = paste(r23$Rep_, r23$Plot_, sep="-"),
		rep = r23$Rep_,
		treatment = paste0("N", r23$N.at.Planting_kg.ha),
		N_fertilizer = r23$N.at.Planting_kg.ha,
		P_fertilizer = 200 * 0.46 / 2.29,
		K_fertilizer = 200 * 0.6 / 1.2051,
		fertilizer_type = "TSP;KCl",
		plot_area = 30.4,
		plot_length = 5,
		plot_width = 6.08,
		row_spacing = 76,
		sampled_plot_area = r23$Plot.size_m.2,
		plant_density = r23$Harvest.Pop._plants.m.2 * 10000,
		yield = r23$Yield.at.14pct.hum_kg.ha
	)

	d24 <- data.frame(
		record_id = 505:525,
		trial_id = "Tlajomulco de Zúñiga 2019",
		location = "Tlajomulco de Zúñiga",
		planting_date = "2019-06-22",
		irrigated = FALSE,
		variety = "P3057W",
		land_prep_method = "conventional",
		plot_id = paste(r24$Rep_, r24$Plot_, sep="-"),
		rep = r24$Rep_,
		treatment = paste0("N", r24$N.at.Planting_kg.ha),
		N_fertilizer = r24$N.at.Planting_kg.ha,
		P_fertilizer = 200 * 0.46 / 2.29,
		fertilizer_type = "TSP",
		plot_area = 60.8,
		plot_length = 10,
		plot_width = 6.08,
		row_spacing = 76,
		sampled_plot_area = r24$Plot.size_m.2,
		plant_density = r24$Harvest.Pop._plants.m.2 * 10000,
		yield = r24$Yield.at.14pct.hum_kg.ha
	)

	d25 <- data.frame(
		record_id = 526:546,
		trial_id = "Zapotlán del Rey 2020",
		location = "Zapotlán del Rey",
		planting_date = "2020-06-05",
		irrigated = FALSE,
		variety = "P3026W",
		land_prep_method = "conventional",
		plot_id = paste(r25$Rep_, r25$Plot_, sep="-"),
		rep = as.integer(gsub("r", "", r25$Rep_)),
		treatment = paste0("N", r25$N.at.Planting_kg.ha),
		N_fertilizer = r25$N.at.Planting_kg.ha,
		P_fertilizer = 191 * 0.22 / 2.29,
		K_fertilizer = 70 * 0.6 / 1.2051,
		fertilizer_type = "SSP;KCl",
		plot_area = 60,
		plot_length = 10,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r25$Plot.size_m.2,
		yield = r25$Yield.at.14pct.hum_kg.ha
	)

	r26$NDVI_44043 <- gsub("o", "0", r26$NDVI_44043)
	d26 <- data.frame(
		record_id = 547:567,
		trial_id = "Ocotlán, San Martín de Zula 2020",
		location = "Ocotlán",
		site = "San Martín de Zula",
		planting_date = "2020-05-28",
		irrigated = FALSE,
		variety = "Pioneer 3057",
		land_prep_method = "conventional",
		plot_id = paste(r26$Rep_, r26$Plot_, sep="-"),
		rep = as.integer(gsub("r", "", r26$Rep_)),
		treatment = paste0("N", r26$N.at.Planting_kg.ha),
		N_fertilizer = r26$N.at.Planting_kg.ha,
		P_fertilizer = 191 * 0.22 / 2.29,
		K_fertilizer = 70 * 0.6 / 1.2051,
		fertilizer_type = "SSP;KCl",
		plot_area = 60,
		plot_length = 10,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r26$Plot.size_m.2,
		yield = r26$Yield.at.14pct.hum_kg.ha
	)

	d27 <- data.frame(
		record_id = 568:588,
		trial_id = "Zapotlán del Rey 2021",
		location = "Zapotlán del Rey",
		site = "Cerritos",
		planting_date = "2021-06-09",
		irrigated = FALSE,
		variety = "P3011W",
		land_prep_method = "minimum tillage",
		plot_id = paste(r27$Rep_, r27$Plot_, sep="-"),
		rep = as.integer(gsub("r", "", r27$Rep_)),
		treatment = paste0("N", r27$N.at.Planting_kg.ha),
		N_fertilizer = r27$N.at.Planting_kg.ha,
		P_fertilizer = 191 * 0.22 / 2.29,
		K_fertilizer = 70 * 0.6 / 1.2051,
		fertilizer_type = "SSP;KCl",
		plot_area = 60,
		plot_length = 10,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r27$Plot.size_m.2,
		plant_density = r27$Harvest.Pop._plants.m.2 * 10000,
		yield = r27$Yield.at.14pct.hum_kg.ha
	)

	d28 <- data.frame(
		record_id = 589:609,
		trial_id = "Ocotlán, Santa Clara de Zula 2021",
		location = "Ocotlán",
		site = "Santa Clara de Zula",
		planting_date = "2021-05-28",
		irrigated = FALSE,
		variety = "3057",
		land_prep_method = "conventional",
		plot_id = paste(r28$Rep_, r28$Plot_, sep="-"),
		rep = as.integer(gsub("r", "", r28$Rep_)),
		treatment = paste0("N", r28$N.at.Planting_kg.ha),
		N_fertilizer = r28$N.at.Planting_kg.ha,
		P_fertilizer = 164 * 0.22 / 2.29,
		K_fertilizer = 70 * 0.6 / 1.2051,
		fertilizer_type = "SSP;KCl",
		plot_area = 60,
		plot_length = 10,
		plot_width = 6,
		row_spacing = 75,
		sampled_plot_area = r28$Plot.size_m.2,
		plant_density = r28$Harvest.Pop._plants.m.2 * 10000,
		yield = r28$Yield.at.14pct.hum_kg.ha
	)

	d <- carobiner::bindr(d1, d2, d3, d4, d5, d6, d7, d8, d9, d10, d11, d12, d13, d14, d15, d16, d17, d18, d19, d20, d21, d22, d23, d24, d25, d26, d27, d28)

	loc <- data.frame(
		location = c("Atotonilco el Alto", "Tepatitlán de Morelos", "La Barca", "Zapopan", "San Martín Hidalgo", "Tlajomulco de Zúñiga", "Talpa de Allende", "Mascota", "Zapotlán del Rey", "Ocotlán"),
		adm2 = c("Atotonilco el Alto", "Tepatitlán de Morelos", "La Barca", "Zapopan", "San Martín Hidalgo", "Tlajomulco de Zúñiga", "Talpa de Allende", "Mascota", "Zapotlán del Rey", "Ocotlán"),
		longitude = c(-102.509, -102.7624, -102.5458, -103.389, -103.929, -103.443, -104.821, -104.789, -102.926, -102.775),
		latitude = c(20.551, 20.8167, 20.2907, 20.721, 20.435, 20.474, 20.382, 20.525, 20.466, 20.354),
		geo_uncertainty = c(20000, 30000, 23000, 36000, 25000, 26000, 45000, 44000, 19000, 22000),
		geo_from_source = FALSE,
		geo_source = c("LLM memory", "GeoNames", "GeoNames", "LLM memory", "LLM memory", "LLM memory", "LLM memory", "LLM memory", "LLM memory", "LLM memory")
	)
	stopifnot(d$location %in% loc$location)
	d <- merge(d, loc, by="location")
	d <- d[order(d$record_id), ]
	d$rep <- as.integer(d$rep)

	d$country <- "Mexico"
	d$adm1 <- "Jalisco"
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
		date = c("2012-07-18", "2012-07-25", "2012-08-01", "2012-08-08", "2012-08-15", "2012-08-22", "2012-08-29", "2012-09-05", "2012-09-12", "2012-09-19", "2012-09-26", "2012-10-03", "2012-10-10", "2012-10-17", "2012-10-24", "2012-10-31", "2012-11-07"),
		growth_stage = c("V3", "V5", "V7", "V9", "V11", "VT", "R1", "R2", "R3", "R4", "R5", NA, NA, NA, NA, NA, NA)
	)
	dlong2 <- to_long(r2, d2$record_id,
		date = c("2012-08-15", "2012-08-22", "2012-08-29", "2012-09-05", "2012-09-12", "2012-09-19", "2012-09-26", "2012-10-03", "2012-10-10", "2012-10-17", "2012-10-24", "2012-10-31", "2012-11-07"),
		growth_stage = c("V3", "V5", "V7", "V9", "V11", "VT", "R1", "R2", "R3", "R4", "R5", "R6", "R7")
	)
	dlong3 <- to_long(r3, d3$record_id,
		date = c("2012-07-20", "2012-07-27", "2012-08-06", "2012-08-10", "2012-08-20", "2012-08-27", "2012-09-03", "2012-09-10", "2012-10-01", "2012-10-08", "2012-10-15", "2012-10-29", "2012-11-05"),
		growth_stage = c("V3", "V5", "V7", "V9", "V11", "VT", "R1", "R2", "R3", "R4", "R5", "R6", NA)
	)
	dlong4 <- to_long(r4, d4$record_id,
		date = c("2013-07-10", "2013-07-16", "2013-07-23", "2013-08-01", "2013-08-06", "2013-08-13", "2013-08-23", "2013-08-27", "2013-09-03", "2013-09-10", "2013-09-17", "2013-09-24", "2013-10-01", "2013-10-08", "2013-10-15", "2013-10-22", "2013-10-29", "2013-11-05", "2013-11-12"),
		growth_stage = c("V4", "V5", "V6", "V7", "V8", "V9", "VT", "R1", "R2", "R2", "R3", "R3", "R4", "R4", "R5", "R5", "R6", "R6", "R7")
	)
	dlong5 <- to_long(r5, d5$record_id,
		date = c("2013-07-17", "2013-07-24", "2013-07-31", "2013-08-07", "2013-08-22", "2013-08-28", "2013-09-04", "2013-09-11", "2013-09-18", "2013-09-26", "2013-10-03", "2013-10-09", "2013-10-16", "2013-10-23", "2013-10-30"),
		growth_stage = c("V3", "V4", "V5", "V7", "VT", "R1", "R2", "R2", "R3", "R4", "R5", "R5", "R6", "R6", "R7")
	)
	dlong6 <- to_long(r6, d6$record_id,
		date = c("2013-07-09", "2013-07-17", "2013-07-24", "2013-07-31", "2013-08-07", "2013-08-22", "2013-08-28", "2013-09-04", "2013-09-11", "2013-09-18", "2013-09-26", "2013-10-03", "2013-10-09", "2013-10-16"),
		growth_stage = c("V4", "V5", "V7", "V8", "V10", "R1", "R2", "R4", "R5", "R5", "R6", "R7", NA, NA)
	)
	dlong7 <- to_long(r7, d7$record_id,
		date = c("2013-07-09", "2013-07-17", "2013-07-24", "2013-07-31", "2013-08-07", "2013-08-22", "2013-08-28", "2013-09-04", "2013-09-11", "2013-09-18", "2013-09-26", "2013-10-03", "2013-10-09", "2013-10-16"),
		growth_stage = c("V5", "V6", "V7", "V9", "V10", "R1", "R2", "R3", "R4", "R5", "R5", "R6", "R6", "R7")
	)
	dlong8 <- to_long(r8, d8$record_id,
		date = c("2015-07-14", "2015-07-21", "2015-07-28", "2015-08-05", "2015-08-13"),
		growth_stage = c("V3", "V4", "V5", "V6", "V8")
	)
	dlong9 <- to_long(r9, d9$record_id,
		date = c("2015-07-09", "2015-07-16", "2015-07-23", "2015-08-03"),
		growth_stage = c("V4", "V6", "V7", "V9")
	)
	dlong10 <- to_long(r10, d10$record_id,
		date = c("2015-07-13", "2015-07-22", "2015-08-01"),
		growth_stage = c("V4", "V5", "V7")
	)
	dlong11 <- to_long(r11, d11$record_id,
		date = c("2015-08-31", "2015-09-10", "2015-09-17", "2015-09-24"),
		growth_stage = c("V4", "V6", "V7", "V8")
	)
	dlong12 <- to_long(r12, d12$record_id,
		date = c("2015-07-20", "2015-07-27", "2015-08-07", "2015-08-15", "2015-08-23"),
		growth_stage = c("V4", "V6", "V8", "V10", "V12")
	)
	dlong13 <- to_long(r13, d13$record_id,
		date = c("2016-07-11", "2016-07-20", "2016-07-27", "2016-08-04", "2016-08-11"),
		growth_stage = c("V3", "V4-V5", "V5", "V6", "V7-V8")
	)
	dlong14 <- to_long(r14, d14$record_id,
		date = c("2016-07-07", "2016-07-14", "2016-07-25", "2016-08-03", "2016-08-11"),
		growth_stage = c("V3-V4", "V5", "V6", "V7-V8", "VT")
	)
	dlong15 <- to_long(r15, d15$record_id,
		date = c("2016-07-12", "2016-07-22", "2016-07-30", "2016-08-12"),
		growth_stage = c("V3", "V4-V5", "V6", "V8")
	)
	dlong16 <- to_long(r16, d16$record_id,
		date = c("2017-08-24", "2017-08-30", "2017-09-09", "2017-09-22"),
		growth_stage = c("V3", "V4", "V5", "V7-V8")
	)
	dlong17 <- to_long(r17, d17$record_id,
		date = c("2017-07-20", "2017-07-26", "2017-08-03", "2017-08-14"),
		growth_stage = c("V3", "V4", "V6", "V8")
	)
	dlong18 <- to_long(r18, d18$record_id,
		date = c("2018-07-31", "2018-08-08", "2018-08-17", "2018-08-21"),
		growth_stage = c("V4", "V5", "V7", "V8")
	)
	dlong19 <- to_long(r19, d19$record_id,
		date = c("2018-07-23", "2018-08-01", "2018-08-07", "2018-08-21"),
		growth_stage = c("V4", "V5", "V7", "V10")
	)
	dlong20 <- to_long(r20, d20$record_id,
		date = c("2018-07-31", "2018-08-08", "2018-08-17", "2018-08-24"),
		growth_stage = c("V4", "V7", "V8", "V10")
	)
	dlong21 <- to_long(r21, d21$record_id,
		date = c("2019-07-27", "2019-08-03", "2019-08-13", "2019-08-21", "2019-08-27"),
		growth_stage = c("V3", "V5", "V7", "V9", "V10")
	)
	dlong22 <- to_long(r22, d22$record_id,
		date = c("2019-07-17", "2019-07-24", "2019-07-30", "2019-08-07", "2019-08-14", "2019-08-21"),
		growth_stage = c("V4", "V6", "V7", "V8", "V10", "V11")
	)
	dlong23 <- to_long(r23, d23$record_id,
		date = c("2019-07-24", "2019-08-07", "2019-08-14", "2019-08-21"),
		growth_stage = c(NA, "V8", "V10", "V11")
	)
	dlong24 <- to_long(r24, d24$record_id,
		date = c("2019-07-15", "2019-07-23", "2019-08-01", "2019-08-06", "2019-08-13", "2019-08-21"),
		growth_stage = c("V3", "V5", "V7", "V8", "V10", "V11")
	)
	dlong25 <- to_long(r25, d25$record_id,
		date = c("2020-07-16", "2020-07-24", "2020-07-31", "2020-08-07", "2020-08-14"),
		growth_stage = c("V4", "V6", "V8-V9", "R1", "R2")
	)
	dlong25$NDVI[which(dlong25$NDVI == 80)] <- 0.8
	dlong26 <- to_long(r26, d26$record_id,
		date = c("2020-07-16", "2020-07-24", "2020-07-31", "2020-08-07", "2020-08-14", "2020-08-20"),
		growth_stage = c("V3", "V4-V5", "V6-V7", "V9-V10", "VT-R1", "R1-R2")
	)
	dlong27 <- to_long(r27, d27$record_id,
		date = c("2021-07-14", "2021-07-21", "2021-07-24", "2021-07-31", "2021-08-07", "2021-08-14"),
		growth_stage = c("V3-V4", "V5-V6", "V7-V8", "V9-V10", "VT-R1", "R1-R2")
	)
	dlong28 <- to_long(r28, d28$record_id,
		date = c("2021-07-21", "2021-07-28", "2021-08-04", "2021-08-11", "2021-08-18", "2021-08-25"),
		growth_stage = c("V3-V4", "V5-V6", "V7-V8", "V9-V10", "VT", "R1-R2")
	)

	dlong <- rbind(dlong1, dlong2, dlong3, dlong4, dlong5, dlong6, dlong7, dlong8, dlong9, dlong10, dlong11, dlong12, dlong13, dlong14, dlong15, dlong16, dlong17, dlong18, dlong19, dlong20, dlong21, dlong22, dlong23, dlong24, dlong25, dlong26, dlong27, dlong28)
	dlong <- dlong[!is.na(dlong$NDVI), ]

	wth1 <- data.frame(
		location = "Atotonilco el Alto",
		date = as.character(as.Date(r1w$Date)),
		tmax = r1w$Temp.Max,
		tmin = r1w$Temp.min
	)
	wth2 <- data.frame(
		location = "Tepatitlán de Morelos",
		station_name = "Las Cruces de Abajo",
		date = as.character(as.Date(r2w$Date)),
		tmax = r2w$Temp.Max,
		tmin = r2w$Temp.min
	)
	wth3 <- data.frame(
		location = "Tepatitlán de Morelos",
		date = as.character(as.Date(r3w$Date)),
		tmax = r3w$Temp.Max,
		tmin = r3w$Temp.min
	)
	wth4 <- data.frame(
		location = "Atotonilco el Alto",
		date = as.character(as.Date(r4w$Date)),
		tmax = r4w$Temp.Max,
		tmin = r4w$Temp.min
	)
	wth5 <- data.frame(
		location = "La Barca",
		date = as.character(as.Date(r5w$Date)),
		tmax = r5w$Temp.Max,
		tmin = r5w$Temp.min
	)
	wth6 <- data.frame(
		location = "Zapotlán del Rey",
		date = as.character(as.Date(r6w$Date)),
		tmax = r6w$Temp.Max,
		tmin = r6w$Temp.min
	)
	wth7 <- data.frame(
		location = "Ocotlán",
		date = as.character(as.Date(r7w$Date)),
		tmax = r7w$Temp.Max,
		tmin = r7w$Temp.min
	)

	wth <- carobiner::bindr(wth1, wth2, wth3, wth4, wth5, wth6, wth7)
	wth <- wth[!(is.na(wth$tmax) & is.na(wth$tmin)), ]
	wth <- merge(wth, loc, by="location")
	wth$country <- "Mexico"
	wth$adm1 <- "Jalisco"

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues=issues, notes=notes)
}
