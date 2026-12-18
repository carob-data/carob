# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# cwsi_rule: irrigation threshold rule (full, 0.4, or 0.7 CWSI)
# harvest: sequential harvest number (1 to 18)
# tubers_per_plant: number of tubers per plant
# irrigation_event: sequential irrigation event number per plot
# irrigation_volume: irrigation volume applied per plot (m3)
# cwsi: crop water stress index from thermography (dimensionless)
# foliage_air_dt: foliage minus air temperature difference (degrees C)


carob_script <- function(path) {

"
Dataset for: Analyze the use of thresholds based on crop water stress index calculus in potato  'Unica' under drip irrigation

The objective of this study was to evaluate the UNICA potato crop variety's yield relate with the threshold of Crop Water Stress Index subjected to different water stress levels and under drip of irrigation. The trial was carried out in the experimental field of National Agrarian University La Molina during the months of June-2018 to September-2018. Three treatments of irrigation moments based on the Crop Water Stress Index (CWSI) were applied for this trial: Full irrigated (T1), CWSI less than 0.4 (T2), CWSI less than 0.7 (T3).
"

	notes <- "
	UNICA potato drip-irrigation CWSI trial (5 blocks; T1 full, T2 CWSI < 0.4, T3 CWSI < 0.7) at UNALM La Molina, Lima, Peru (Jun-Sep 2018).
	Assigned UNALM gazetteer coordinates (-12.082, -76.943; geo_from_source = FALSE, geo_uncertainty = 2000 m).
	Sequential per-plant biomass (g/plant), canopy cover (%), soil humidity (Hv % / 100 -> g/g), per-plot irrigation (m3), and CWSI thermography stored in long.
	MISSING
	plot_area, plant_density (preventing conversion to kg/ha yield and mm irrigation), fertilizer rates, exact planting/harvest day.
	NOT PROCESSED
	CWSI sheet hourly meteorological columns (repeated per plot without calendar dates); Irrigation daTI (DAP used); Dictionary.xls.
"

	uri <- "doi:10.21223/P3_2VCYRQ"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "cwsi_rule",
		response_vars = "fw_tubers;dw_tubers;ground_cover;soil_GWC;canopy_temperature",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Data.xls"]
	nas <- c("", "NA", "NULL")
	r1 <- carobiner::read.excel(f, sheet="Biomass", na=nas)
	r2 <- carobiner::read.excel(f, sheet="Canopy cover", na=nas)
	r3 <- carobiner::read.excel(f, sheet="Soil humidity", na=nas)
	r4 <- carobiner::read.excel(f, sheet="Irrigation", na=nas)
	r5 <- carobiner::read.excel(f, sheet="CWSI", na=nas)

	lab <- c(T1="T1 full irrigation", T2="T2 CWSI < 0.4", T3="T3 CWSI < 0.7")
	rule <- c(T1="full", T2="0.4", T3="0.7")

	plots <- unique(data.frame(
		plot = as.integer(r1$plot),
		block = as.integer(r1$block),
		code = trimws(as.character(r1$treatment))
	))
	plots <- plots[order(plots$plot), ]

	irr_n <- tapply(as.numeric(r4$V), as.integer(r4$plot), function(z) sum(!is.na(z) & z > 0))

	d <- data.frame(
		record_id = seq_len(nrow(plots)),
		trial_id = "LaMolina_2018",
		plot_id = as.character(plots$plot),
		block_id = as.character(plots$block),
		rep = plots$block,
		treatment = unname(lab[plots$code]),
		cwsi_rule = unname(rule[plots$code]),
		crop = "potato",
		variety = "Unica",
		yield_part = "tubers",
		country = "Peru",
		adm1 = "Lima",
		location = "La Molina",
		# UNALM La Molina station gazetteer coordinates
		latitude = -12.082,
		longitude = -76.943,
		geo_from_source = FALSE,
		geo_uncertainty = 2000,
		geo_source = "gazetteer",
		planting_date = "2018-06",
		harvest_date = "2018-09",
		irrigated = TRUE,
		irrigation_method = "drip",
		irrigation_number = as.integer(unname(irr_n[as.character(plots$plot)])),
		on_farm = FALSE,
		is_survey = FALSE
	)

	rid <- function(p) d$record_id[match(as.character(p), d$plot_id)]

	hh <- r5$hour
	if (inherits(hh, "POSIXt")) {
		hh <- format(hh, "%H:%M:%S", tz="UTC")
	} else {
		hh <- trimws(as.character(hh))
	}

	b <- data.frame(
		record_id = rid(r1$plot),
		DAP = as.integer(r1$dap),
		harvest = as.integer(r1$harvest),
		fw_leaves = as.numeric(r1$FL),
		fw_stems = as.numeric(r1$FS),
		fw_roots = as.numeric(r1$FR),
		fw_tubers = as.numeric(r1$FT),
		tubers_per_plant = as.numeric(r1$nT),
		dw_leaves = as.numeric(r1$DL),
		dw_stems = as.numeric(r1$DS),
		dw_roots = as.numeric(r1$DR),
		dw_tubers = as.numeric(r1$DT)
	)
	cc <- data.frame(
		record_id = rid(r2$plot),
		DAP = as.integer(r2$dap),
		ground_cover = as.numeric(r2$CC)
	)
	sh <- data.frame(
		record_id = rid(r3$plot),
		DAP = as.integer(r3$dap),
		# Hv is gravimetric moisture in %; terminag soil_GWC is g/g
		soil_GWC = as.numeric(r3$Hv) / 100
	)
	ir <- data.frame(
		record_id = rid(r4$plot),
		DAP = as.integer(r4$dap),
		irrigation_event = as.integer(r4$nIrri),
		irrigation_volume = as.numeric(r4$V)
	)
	cw <- data.frame(
		record_id = rid(r5$plot),
		DAP = as.integer(r5$dap),
		time = hh,
		cwsi = as.numeric(r5$CWSI),
		canopy_temperature = as.numeric(r5$Tf),
		foliage_air_dt = as.numeric(r5$dT)
	)
	dlong <- carobiner::bindr(b, cc, sh, ir, cw)

	carobiner::write_files(path, meta, d, long=dlong, notes=notes)
}
