# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# N_split_rates: N applied (kg/ha) at each application, in order, separated by ";"


carob_script <- function(path) {

"
Impact of nitrogen split application on wheat grain yield and protein content in Conservation Agriculture

Research on the effect of split nitrogen application on wheat grain yield and quality under conservation agriculture. The study was conducted during the 2016-2017 and 2017-2018 fall-winter cycles in the Bajío region of Guanajuato. The effects of study locations, wheat varieties, nitrogen fractionation, and their interactions were evaluated.
"

issues <- "
	The planting and harvest dates are not reported, only the season (fall-winter 2016-2017 and 2017-2018).
	Both SPAD readings are described as 65 days after sowing; that must be a typing error for one of them.
	The moisture content of the grain is not reported.
	Biomass is taken to be dry matter; that is not stated.
"

notes <- "
	The N rates of the sensor treatment differ by location, year and variety (sheet 'Datos sensor').
	N was applied at sowing, Zadoks 3.1, and Zadoks 3.9.
	Coordinates are for the towns; geo_uncertainty is from the borders of the municipalities in GADM 4.1.
	The number of grains per m2 and the N use efficiency (EAUN) are computed from other variables and were left out.
	MISSING: planting_date (day), harvest_date (day), yield_moisture, P_fertilizer, K_fertilizer, irrigation.
	NOT PROCESSED: sheets 'Matriz CP' and 'Matriz IGA' (the same data arranged for other analyses).
"

	uri <- "doi:10.71682/10549337"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT; INIFAP",
		publication = NA,
		project = NA,
		design = "split-plot in randomized complete blocks, with N split as main plot and variety as subplot",
		data_type = "experiment",
		treatment_vars = "N_fertilizer;N_splits;N_split_rates;variety",
		response_vars = "yield;grain_protein",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "BD-TrigoFuerte-Baj-2024 b.xlsx"]
	r <- carobiner::read.excel(f, sheet="Matriz ANOVA", fix_names=TRUE)

	# codes are from sheet "Introducción"
	d <- data.frame(
		record_id = 1:nrow(r),
		planting_date = c("2016", "2017")[r$Ciclo],
		harvest_date = c("2017", "2018")[r$Ciclo],
		location = c("Irapuato", "Pénjamo")[r$Localidad],
		longitude = c(-101.356, -101.722)[r$Localidad],
		latitude = c(20.677, 20.431)[r$Localidad],
		geo_uncertainty = c(30000, 40000)[r$Localidad],
		variety = c("Cisne F2016", "Alondra F2014", "Luminaria F2012")[r$Genotipo],
		treatment = c("50-50-0 (210 N)", "33-33-33 (210 N)", "30-70-0 (210 N)", "33-33-33 (300 N)", "sensor", "control")[r$Tratamiento],
		N_split_rates = c("105;105", "70;70;70", "63;147", "100;100;100", NA, "0")[r$Tratamiento],
		N_fertilizer = c(210, 210, 210, 300, NA, 0)[r$Tratamiento],
		N_splits = c(2L, 3L, 2L, 3L, NA, 0L)[r$Tratamiento],
		rep = as.integer(r$Repetición),
		yield = r$RA,
		# t/ha to kg/ha
		dmy_total = r$Bio * 1000,
		# per m2 to per ha
		head_density = r$epmc * 10000,
		grains_per_spike = r$gpe,
		seed_weight = r$mil,
		grain_protein = r$prot,
		plant_height = r$alt
	)

	# optical sensor; from sheet "Datos sensor"
	sensor <- data.frame(
		treatment = "sensor",
		location = rep(c("Irapuato", "Pénjamo"), each=6),
		harvest_date = rep(rep(c("2017", "2018"), each=3), 2),
		variety = rep(c("Cisne F2016", "Alondra F2014", "Luminaria F2012"), 4),
		N1 = 105,
		N2 = c(80, 80, 80, 86, 93, 39, 80, 80, 80, 80, 80, 80),
		N3 = c(0, 30, 18, 50, 68, 59, 90, 31, 33, 41, 28, 44)
	)
	d <- merge(d, sensor, by=c("treatment", "location", "harvest_date", "variety"), all.x=TRUE)
	i <- d$treatment == "sensor"
	d$N_fertilizer[i] <- (d$N1 + d$N2 + d$N3)[i]
	d$N_splits[i] <- ifelse(d$N3[i] > 0, 3L, 2L)
	d$N_split_rates[i] <- gsub(";0$", "", paste(d$N1, d$N2, d$N3, sep=";")[i])
	d$N1 <- d$N2 <- d$N3 <- NULL
	d <- d[order(d$record_id), ]

	d$trial_id <- paste0(d$location, " ", d$planting_date, "-", d$harvest_date)
	d$plot_id <- paste(d$rep, d$treatment, gsub(" F.*", "", d$variety), sep="-")
	d$fertilizer_type <- ifelse(d$N_fertilizer > 0, "unknown", "none")

	d$country <- "Mexico"
	d$adm1 <- "Guanajuato"
	d$adm2 <- d$location
	d$geo_from_source <- FALSE
	d$geo_source <- "LLM memory"
	d$crop <- "wheat"
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$on_farm <- NA
	d$is_survey <- FALSE

	# two raised beds of 1.5 m wide and 5 m long
	d$plot_length <- 5
	d$plot_width <- 3
	d$plot_area <- 15
	d$land_prep_method <- "raised beds"

	dlong <- data.frame(
		record_id = rep(1:nrow(r), 2),
		order = rep(1:2, each=nrow(r)),
		DAP = 65L,
		SPAD = c(r$spad.1, r$spad.2)
	)
	dlong <- dlong[!is.na(dlong$SPAD), ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
