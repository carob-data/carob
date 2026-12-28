# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# compaction_depth: depth of the topsoil that was loosened or compacted, as in the treatment names (cm)
# soil_porosity: total soil porosity (%)
# soil_macroporosity: soil macroporosity (%)


carob_script <- function(path) {

"Long-term field experiments carried out in savannas and hillsides agroecosystems by Soil Physics (PE-2: Soils project of CIAT)

The soil physics (PE-2: Soils project of CIAT) had several field experiments in both tropical savannas and hillsides agroecosystems.
To organize the data, three big blocks were established: one block for hillsides agroecosystem and two blocks (Culticore and Plains (Altillanura)) for savannas agroecosystem. For hillsides agroecosystem, data from 1995 to 2000 were organized systematically. For savannas, data from 1993 to 1999 were completed."

issues <- "
	Fertilizer rates are not reported for any trial.
	Moisture content of grain is not reported, except for the harrowing trial.
	It is not reported if crop residue and weeds were dry; that was assumed.
	Culticore rice yields in 1997 are up to 11 t/ha in a single sample of 25 m2.
	Soil S was not used because its unit is not clear (meq or ppm).
	Soil B of 23 to 25 ppm and soil K of 2 meq in some samples seem too high.
"

notes <- "
	Three trials in the savannas of Meta: compaction and harrowing (Matazul, 1995), and Culticore crop rotations (Carimagua, 1993-1997).
	Culticore yields are the mean of the samples of 25 m2 in a plot.
	Some Culticore dates had the month and day switched, such as sowing on 5 February in place of 2 May 1996; these were corrected.
	Culticore maize yields of September 1997 are all zero while other samples have 2 to 3 t/ha; they were removed.
	Dry matter of the pasture (Brachiaria dictyoneura cv. Llanero) is the same as in 34.FIS_PROD_MS.csv.
	Rice yields of the harrowing trial were corrected to 14% moisture by the authors.
	There are two samples per plot in the harrowing trial.
	Soil data are linked to the plots with plot_id.
	NOT PROCESSED: trials with residual P and cations (42.FIS_PBIO_OTROS.csv) because their treatments are only numbers, without doses.
	NOT PROCESSED: growth analysis and second crops of Culticore (37-39, 41), and trials without yield data.
	NOT PROCESSED: soil strength, infiltration, aggregates, water retention, nitrate, and organic matter fractions (09-21, 23-28, 30-31, 43-44).
"

	uri <- "doi:10.7910/DVN/WR18SC"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIAT",
		publication = "doi:10.1007/978-1-4020-5760-1_7;hdl:10568/71571",
		project = "CIAT PE-2 Soils",
		design = "replicated plots",
		data_type = "experiment",
		treatment_vars = "land_prep_times;compaction_depth;crop_rotation",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 70
	)

	f1 <- ff[basename(ff) == "36.FIS_RENDIMIE.csv"]
	f2 <- ff[basename(ff) == "04.FIS_SITIOS.csv"]
	f3 <- ff[basename(ff) == "40.FIS_PBIO_5X5.csv"]
	f4 <- ff[basename(ff) == "07.FIS_FECHAS.csv"]
	f5 <- ff[basename(ff) == "29.FIS_ANAL_SUE.csv"]
	f6 <- ff[basename(ff) == "22.FIS_DENS_APA.csv"]
	f7 <- ff[basename(ff) == "08.FIS_TEXTURA.csv"]
	f8 <- ff[basename(ff) == "05.FIS_CLIMA.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	r3 <- read.csv(f3)
	r4 <- read.csv(f4)
	r5 <- read.csv(f5)
	r6 <- read.csv(f6)
	r7 <- read.csv(f7)
	r8 <- read.csv(f8)

	# dates such as 06-OCT-95; month.abb is used so that it works in all languages
	getdate <- function(x) {
		m <- match(substr(x, 4, 6), toupper(month.abb))
		ifelse(is.na(m), NA, sprintf("19%s-%02d-%s", substr(x, 8, 9), m, substr(x, 1, 2)))
	}
	getplot <- function(r) paste(r$SITIO, r$ENSAYO, r$TRAT, r$REPI, sep="_")

	# compaction and harrowing
	rice <- r1$CULT == "Arroz"
	harrow <- r1$ENSAYO == "Intensidades de rastra"
	d1 <- data.frame(
		site = r1$SITIO,
		trial = r1$ENSAYO,
		plot_id = getplot(r1),
		rep = r1$REPI,
		treatment = gsub("pases de rastra", "harrow passes", gsub("de compactacion", "compaction", r1$TRAT)),
		crop = ifelse(rice, "rice", "brachiaria"),
		variety = ifelse(rice, NA, "Llanero"),
		harvest_date = getdate(r1$FECH_EVA),
		yield = ifelse(rice, r1$REND_TOT, r1$GRAMINEA),
		yield_part = ifelse(rice, "grain", "aboveground biomass"),
		yield_moisture = ifelse(harrow, 14, ifelse(rice, NA, 0)),
		dmy_weeds = r1$MALEZA
	)
	n <- as.numeric(gsub(" .*", "", r1$TRAT))
	d1$land_prep_method <- ifelse(harrow, "harrowing", NA)
	d1$land_prep_times <- as.integer(ifelse(harrow, n, NA))
	d1$compaction_depth <- ifelse(harrow, NA, n)

	# Culticore
	r3 <- r3[r3$FECH_MUE != "20-SEP-97", ]
	x <- aggregate(r3[, c("GRAN_HUM", "SOCA", "MALE")], r3[, c("SITIO", "ENSAYO", "TRAT", "REPI", "FECH_MUE")], mean, na.rm=TRUE)
	x$year <- substr(x$FECH_MUE, 8, 9)
	rotation <- c("1"="rice monoculture", "2"="rice-cowpea", "3"="rice-green manure", "5"="rice-pasture", "6"="maize monoculture",
		"7"="maize-soybean", "8"="maize-green manure", "9"="maize with cover crop, minimum tillage", "10"="maize-pasture")
	d2 <- data.frame(
		site = x$SITIO,
		trial = x$ENSAYO,
		plot_id = getplot(x),
		rep = x$REPI,
		treatment = rotation[as.character(x$TRAT)],
		crop = ifelse(x$TRAT %in% 1:5, "rice", "maize"),
		harvest_date = getdate(x$FECH_MUE),
		yield = x$GRAN_HUM,
		yield_part = "grain",
		dmy_residue = x$SOCA,
		dmy_weeds = x$MALE
	)
	d2$dmy_residue[is.nan(d2$dmy_residue)] <- NA
	d2$dmy_weeds[is.nan(d2$dmy_weeds)] <- NA
	d2$crop_rotation <- c("1"="rice", "2"="rice;cowpea", "3"="rice", "5"="rice;pasture", "6"="maize", "7"="maize;soybean",
		"8"="maize", "9"="maize", "10"="maize;pasture")[as.character(x$TRAT)]

	# dates of the first season; month and day are switched in some
	r4[r4 == "05-FEB-96"] <- "02-MAY-96"
	r4[r4 == "05-OCT-95"] <- "10-MAY-95"
	r4[r4 == "05-DEC-95"] <- "12-MAY-95"
	r4 <- r4[substr(r4$FECH_SIE, 4, 6) %in% c("APR", "MAY"), ]
	i <- match(paste(x$TRAT, x$year), paste(r4$TRAT, substr(r4$FECH_SIE, 8, 9)))
	d2$land_prep_date <- getdate(r4$FECH_PRE[i])
	d2$planting_date <- getdate(r4$FECH_SIE[i])
	N1 <- getdate(r4$FECH_AP1_N[i])
	N2 <- getdate(r4$FECH_AP2_N[i])
	N3 <- getdate(r4$FECH_AP3_N[i])
	d2$fertilizer_date <- gsub(";NA", "", paste(N1, N2, N3, sep=";"))
	d2$fertilizer_date[is.na(N1)] <- NA
	d2$N_splits <- (!is.na(N1)) + (!is.na(N2)) + (!is.na(N3))
	d2$N_splits[is.na(N1)] <- NA
	d2$N_splits <- as.integer(d2$N_splits)

	d <- carobiner::bindr(d1, d2)
	d$record_id <- 1:nrow(d)
	d$trial_id <- paste(d$site, d$trial, substr(d$harvest_date, 1, 4), sep="_")
	d$trial <- NULL

	i <- match(d$site, r2$SITIO)
	d$country <- "Colombia"
	d$adm1 <- "Meta"
	d$adm2 <- c("Puerto Gaitan"="Puerto Gaitán", "Puerto Lopez"="Puerto López")[r2$CIUDAD[i]]
	d$location <- ifelse(d$site == "Matazul", "Matazul", "Carimagua")
	d$longitude <- ifelse(d$site == "Matazul", -72.65, -71.33)
	d$latitude <- ifelse(d$site == "Matazul", 4.15, 4.57)
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"
	d$geo_uncertainty <- 5000
	d$on_farm <- d$site == "Matazul"
	d$is_survey <- FALSE

	# soil of the plots
	r5 <- data.frame(plot_id = getplot(r5), r5)
	r6 <- data.frame(plot_id = getplot(r6), r6)
	r7 <- data.frame(plot_id = getplot(r7), r7)

	soil1 <- data.frame(
		plot_id = r5$plot_id,
		date = getdate(r5$FECH_MUE),
		depth = r5$PROF,
		soil_P = r5$PBRAY,
		soil_pH = r5$PH,
		soil_Al_exch = r5$AL,
		soil_Ca_exch = r5$CA,
		soil_Mg_exch = r5$MG,
		soil_K_exch = r5$K,
		soil_B = r5$B,
		soil_Zn = r5$ZN,
		soil_Mn = r5$MN,
		soil_Cu = r5$CU,
		soil_Fe = r5$FE,
		soil_SOM = r5$MO,
		soil_SOC = r5$C,
		# from %
		soil_N_total = r5$N * 10000
	)
	# 15 meq is not possible; other values are below 1
	soil1$soil_K_exch[which(soil1$soil_K_exch > 5)] <- NA
	# below the detection limit
	soil1$soil_P[which(soil1$soil_P == 0)] <- NA
	soil1$soil_SOC[which(soil1$soil_SOC == 0)] <- NA

	soil2 <- data.frame(
		plot_id = r6$plot_id,
		date = getdate(r6$FECH_MUE),
		depth = r6$PROF,
		soil_bd = r6$DENS_APA,
		# from %
		soil_GWC = r6$HUME_G / 100,
		soil_VWC = r6$HUME_V / 100,
		soil_porosity = r6$PORO_TOT,
		soil_macroporosity = r6$MACRO
	)
	soil3 <- data.frame(
		plot_id = r7$plot_id,
		date = getdate(r7$FECH_MUE),
		depth = r7$PROF,
		soil_sand = r7$ARENA,
		soil_silt = r7$LIMO,
		soil_clay = r7$ARCILLA
	)
	long <- carobiner::bindr(soil1, soil2, soil3)
	long <- long[long$plot_id %in% d$plot_id & !is.na(long$depth), ]
	long$depth_top <- as.numeric(gsub("-.*", "", long$depth))
	long$depth_bottom <- as.numeric(gsub(".*-", "", long$depth))
	long$depth <- NULL
	long <- long[rowSums(!is.na(long[, grep("^soil_", names(long))])) > 0, ]

	# Daily weather at Carimagua
	wth <- data.frame(
		country = "Colombia",
		adm1 = "Meta",
		adm2 = "Puerto Gaitán",
		location = "Carimagua",
		site = r8$SITIO,
		longitude = -71.33,
		latitude = 4.57,
		geo_from_source = FALSE,
		geo_source = "LLM memory",
		geo_uncertainty = 5000,
		date = getdate(r8$FECH_MUE),
		# from MJ/m2/day
		srad = r8$RADI_SOL * 1000,
		tmax = r8$TEMP_MAX,
		tmin = r8$TEMP_MIN,
		prec = r8$PRECIPITACION
	)

	var_meta <- data.frame(variable = "soil_P", method = "Bray")

	carobiner::write_files(path, meta, d, long=long, wth=wth, var_meta=var_meta, issues=issues, notes=notes)
}
