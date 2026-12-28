# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# irrigation_regime: threshold at which the crop was irrigated ("full irrigation", "gs_max 0.15" or "gs_max 0.05")
# irrigation_depth: water applied in one irrigation (mm)
# stomatal_conductance: light-saturated stomatal conductance of a leaflet (mol H2O m-2 s-1)
# leaf_water_potential: water potential of the leaf (MPa)
# cwsi: crop water stress index, from thermal images (0 to 1)
# canopy_air_temperature_diff: canopy temperature minus air temperature (C)
# leaf_D13C: discrimination against 13C in leaves (per mil)
# tuber_D13C: discrimination against 13C in tubers (per mil)

carob_script <- function(path) {

"
Replication Data for: Analyze Crop Water Stress Index (CWSI) values for an optimum tuber yield in potatoes under humid conditions.

It developed a field experiment, with the aim to analyze Crop Water Stress Index (CWSI) under humid conditions with testing two irrigation timing treatments with pre-established gs_max threshold (0.15 [T1] and 0.050 [T2] mol H2O m−2 s−1) against a control (frequently irrigated). The experiment was conducted in a 416 m2 total area, divided in 12 plots (3.6×5 m2 each) and sixty plants per plot were sown in five rows with a plant and furrow distance of 0.3 and 1 m, respectively. Seven furrow irrigations were provided at 0, 4, 7, 11, 17, 22 and 30 days after planting watering every plot with approximately 67 mm per irrigation; after that, a drip irrigation system was set up independently for each plot.
"

issues <- "
	The abstract of the paper has 0.50 as the lower stomatal conductance threshold; the methods and the dataset have 0.05 (used).
	The paper reports 8% soil organic matter, against 1.4% for the later trials on this station; it is not used.
"

notes <- "
	Potato, drip irrigated at three stomatal conductance thresholds; CIP, La Molina, October 2016 to January 2017.
	Yield is the mean of 30 plants per plot, converted with 3.33 plants/m2 (1 x 0.3 m).
	The dry matter content is from a sample of the tubers of the same 30 plants, dried at 60 C.
	The abstract numbers the two thresholds T1 and T2; the data have T1 (full), T2 (0.15) and T3 (0.05).
	The irrigation amount has 7 furrow irrigations of about 67 mm (0 to 30 days) and the measured drip irrigation (from 39 days).
	Dates, variety, design, fertilizer and soil are from the paper.
	Leaf and canopy measurements, soil moisture (30 cm) and drip irrigation are in the long table.
	The coordinates are those of the CIP station in the other trials of this series.
	NOT PROCESSED: 13C composition (the discrimination is used); weight of the isotope samples; wet reference temperature.
"

	uri <- "doi:10.21223/P3_PNJBH6"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = "doi:10.1007/s11540-018-9400-5",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "irrigation_regime",
		response_vars = "yield;yield_dry;tuber_density;canopy_temperature;stomatal_conductance",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "Harvest.xlsx"]
	f2 <- ff[basename(ff) == "Dry_biomass.xlsx"]
	f3 <- ff[basename(ff) == "Irrigation.xlsx"]
	f4 <- ff[basename(ff) == "Eco-physiological.xlsx"]
	f5 <- ff[basename(ff) == "CWSI.xlsx"]
	f6 <- ff[basename(ff) == "Tuber_isotopes.xlsx"]

	r1 <- carobiner::read.excel(f1, fix_names=TRUE, na="NA")
	r2 <- carobiner::read.excel(f2, fix_names=TRUE, na="NA")
	r3 <- carobiner::read.excel(f3, fix_names=TRUE, na="NA")
	r4 <- carobiner::read.excel(f4, fix_names=TRUE, na="NA")
	r5 <- carobiner::read.excel(f5, fix_names=TRUE, na="NA")
	r6 <- carobiner::read.excel(f6, fix_names=TRUE, na="NA")

	# 1 x 0.3 m
	density <- 10000 / (1 * 0.3)

	tubers <- aggregate(cbind(PF, nT) ~ plot + trat, data=r1, mean)
	drymatter <- aggregate(cbind(FW, DW) ~ plot, data=r2, sum)
	r3 <- r3[!is.na(r3$Lr), ]
	drip <- aggregate(cbind(mm=Lr, n=Lr > 0) ~ plot, data=r3, sum)

	x <- merge(tubers, drymatter, by="plot")
	x <- merge(x, drip, by="plot")

	d <- data.frame(
		record_id = as.integer(x$plot),
		plot_id = as.character(x$plot),
		irrigation_regime = c(T1="full irrigation", T2="gs_max 0.15", T3="gs_max 0.05")[x$trat],
		# g/plant to kg/ha
		yield = x$PF * density / 1000,
		yield_dry = x$PF * density / 1000 * x$DW / x$FW,
		yield_moisture = 100 * (1 - x$DW / x$FW),
		tuber_density = x$nT * density,
		irrigation_amount = 7 * 67 + x$mm,
		irrigation_number = as.integer(7 + x$n),
		trial_id = "CIP_2016",
		country = "Peru",
		adm1 = "Lima",
		location = "La Molina",
		site = "CIP experimental station",
		latitude = -12.076289,
		longitude = -76.948417,
		elevation = 244,
		geo_from_source = FALSE,
		geo_uncertainty = 2000,
		geo_source = "LLM memory",
		crop = "potato",
		variety = "UNICA",
		yield_part = "tubers",
		planting_date = "2016-10-03",
		harvest_date = "2017-01-16",
		plot_area = 18,
		row_spacing = 100,
		plant_spacing = 30,
		plant_density = density,
		irrigated = TRUE,
		irrigation_method = "furrow;drip",
		# 180:120:160 kg/ha of N, P2O5 and K2O
		fertilizer_used = TRUE,
		N_fertilizer = 180,
		P_fertilizer = 120 * 0.4364,
		K_fertilizer = 160 * 0.8301,
		N_splits = 2L,
		soil_sand = 54,
		soil_silt = 29,
		soil_clay = 17,
		soil_pH = 7.5,
		soil_EC = 2.8,
		on_farm = FALSE,
		is_survey = FALSE
	)
	d$treatment <- d$irrigation_regime
	# order of the plots; each block of 3 plots has the 3 treatments
	d$rep <- as.integer(ceiling(d$record_id / 3))

	leaf <- data.frame(
		record_id = as.integer(r4$plot),
		DAP = as.integer(r4$dap),
		stomatal_conductance = r4$gs_max,
		leaf_water_potential = r4$LWP,
		leaf_D13C = r4$Dleaf
	)
	leaf <- leaf[rowSums(!is.na(leaf)) > 2, ]

	water <- data.frame(
		record_id = as.integer(r3$plot),
		DAP = as.integer(r3$dds),
		depth = 30,
		soil_GWC = r3$Hg / 100,
		soil_VWC = r3$Hv / 100,
		irrigation_depth = r3$Lr
	)

	thermal <- data.frame(
		record_id = as.integer(r5$pot),
		DAP = as.integer(r5$dap),
		time = format(r5$hour, "%H:%M"),
		canopy_temperature = r5$Tf,
		canopy_air_temperature_diff = r5$dT,
		cwsi = r5$CWSI
	)

	# at harvest, 105 days after planting
	iso <- aggregate(list(tuber_D13C=r6$Dtuber), list(record_id=as.integer(r6$plot)), mean)
	iso$DAP <- 105L

	long <- carobiner::bindr(leaf, water, thermal, iso)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
