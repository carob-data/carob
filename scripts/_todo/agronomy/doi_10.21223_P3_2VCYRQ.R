# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# irrigation_regime: threshold at which the crop was irrigated ("full irrigation", "CWSI 0.4" or "CWSI 0.7")
# irrigation_depth: water applied in one irrigation (mm)
# cwsi: crop water stress index, from thermal images (0 to 1)
# canopy_air_temperature_diff: canopy temperature minus air temperature (C)

## NEW VALUES
# insecticide_product: "cadusafos" (Rugby 10G; also a nematicide)
# OM_type: "sheep digestate"

carob_script <- function(path) {

"
Dataset for: Analyze the use of thresholds based on crop water stress index calculus in potato  'Unica' under drip irrigation

The objective of this study was to evaluate the UNICA potato crop variety's yield relate with the threshold of Crop Water Stress Index subjected to different water stress levels and under drip of irrigation. The trial was carried out in the experimental field of National Agrarian University La Molina during the months of June-2018 to September-2018. Three treatments of irrigation moments based on the Crop Water Stress Index (CWSI) were applied for this trial: Full irrigated (T1), CWSI less than 0.4 (T2), CWSI less than 0.7 (T3).
"

issues <- "
	The threshold of treatment T3 is 0.7 in the dataset (used), and 0.6 in the methods of Rinza et al. (2022).
	LNLR9B gives most fertilizer rates as kg of product; Rinza et al. (2022) gives the same numbers as nutrient rates, which are used.
	The weekly irrigation differs somewhat from that in LNLR9B for the same plots.
"

notes <- "
	Potato with drip irrigation at three levels of the crop water stress index; UNALM, La Molina, June to September 2018.
	This is trial C of Rinza et al. (2022), and trial E3 of doi:10.21223/LNLR9B, which only has the treatment means.
	Yield is the last harvest (92 days, 4 plants per plot), converted with 3.7 plants/m2 (0.9 x 0.3 m; paper).
	The other 17 harvests, canopy cover, irrigation, soil moisture and canopy temperature are in the long table.
	Dates, spacing, design, fertilizer and soil are from the paper; manure, pesticides and soil pH are from LNLR9B.
	The paper also reports 60 kg CaO/ha and 30 kg MgO/ha, applied with the irrigation water like the N, P and K.
	Soil moisture is gravimetric, measured at 26 cm.
	NOT PROCESSED: weather at the time of the thermal images (sheet CWSI).
"

	uri <- "doi:10.21223/P3_2VCYRQ"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP",
		publication = "doi:10.3390/agronomy12122921",
		related_to = "overlaps:doi_10.21223_LNLR9B",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "irrigation_regime",
		response_vars = "yield;yield_dry;ground_cover;soil_GWC;canopy_temperature",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "Data.xls"]

	r1 <- carobiner::read.excel(f, sheet="Biomass", na=c("NA", "NULL"))
	r2 <- carobiner::read.excel(f, sheet="Canopy cover", na=c("NA", "NULL"))
	r3 <- carobiner::read.excel(f, sheet="Irrigation", na=c("NA", "NULL"))
	r4 <- carobiner::read.excel(f, sheet="Soil humidity", na=c("NA", "NULL"))
	r5 <- carobiner::read.excel(f, sheet="CWSI", na=c("NA", "NULL"))

	# 0.9 x 0.3 m
	density <- 10000 / (0.9 * 0.3)

	# g/plant to kg/ha
	biomass <- data.frame(
		record_id = as.integer(r1$plot),
		DAP = as.integer(r1$dap),
		fwy_leaves = r1$FL * density / 1000,
		fwy_stems = r1$FS * density / 1000,
		fwy_roots = r1$FR * density / 1000,
		fwy_storage = r1$FT * density / 1000,
		dmy_leaves = r1$DL * density / 1000,
		dmy_stems = r1$DS * density / 1000,
		dmy_roots = r1$DR * density / 1000,
		dmy_storage = r1$DT * density / 1000,
		tuber_density = r1$nT * density
	)

	# m3 per plot of 71.1 m2 to mm
	irrigation <- data.frame(
		record_id = as.integer(r3$plot),
		DAP = as.integer(r3$dap),
		irrigation_depth = r3$V / 71.1 * 1000
	)
	water <- aggregate(cbind(irrigation_amount=irrigation_depth, irrigation_number=1) ~ record_id, data=irrigation, sum)
	water$irrigation_number <- as.integer(water$irrigation_number)

	last <- biomass[biomass$DAP == 92, ]
	final <- data.frame(
		record_id = last$record_id,
		yield = last$fwy_storage,
		yield_dry = last$dmy_storage,
		yield_moisture = 100 * (1 - last$dmy_storage / last$fwy_storage)
	)

	d <- unique(data.frame(
		record_id = as.integer(r2$plot),
		plot_id = as.character(r2$plot),
		rep = as.integer(r2$block),
		irrigation_regime = c(T1="full irrigation", T2="CWSI 0.4", T3="CWSI 0.7")[r2$treatment]
	))
	d <- merge(d, water, by="record_id")
	d <- merge(d, final, by="record_id")
	d$treatment <- d$irrigation_regime

	d$trial_id <- "UNALM_2018_C"
	d$country <- "Peru"
	d$adm1 <- "Lima"
	d$location <- "La Molina"
	d$site <- "UNALM"
	d$latitude <- -12.082
	d$longitude <- -76.943
	d$elevation <- 244
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000
	d$geo_source <- "LLM memory"

	d$crop <- "potato"
	d$variety <- "UNICA"
	d$yield_part <- "tubers"
	d$planting_date <- "2018-06-13"
	d$harvest_date <- "2018-09-13"
	d$plot_area <- 71.1
	d$row_spacing <- 90
	d$plant_spacing <- 30
	d$plant_density <- density

	d$irrigated <- TRUE
	d$irrigation_method <- "subsurface drip"
	d$irrigation_source <- "groundwater"

	# 160:80:180 kg/ha of N, P2O5 and K2O (Rinza et al. 2022)
	d$fertilizer_used <- TRUE
	d$fertilizer_type <- "AN;PA;KNO;CN"
	d$N_fertilizer <- 160
	d$P_fertilizer <- 80 * 0.4364
	d$K_fertilizer <- 180 * 0.8301
	d$fertilization_method <- "fertigation"
	d$OM_used <- TRUE
	d$OM_type <- "sheep digestate"
	d$OM_amount <- 2109.7
	d$N_organic <- 2109.7 * 0.007

	d$seed_treatment <- "Vitavax 300"
	d$fungicide_used <- TRUE
	d$fungicide_product <- "benomyl;tebuconazole"
	d$insecticide_used <- TRUE
	d$insecticide_product <- "cadusafos;imidacloprid"

	d$soil_texture <- "sandy loam"
	d$soil_SOM <- 1.5
	d$soil_pH <- 7.6

	d$on_farm <- FALSE
	d$is_survey <- FALSE

	cover <- data.frame(
		record_id = as.integer(r2$plot),
		DAP = as.integer(r2$dap),
		ground_cover = r2$CC
	)
	soil <- data.frame(
		record_id = as.integer(r4$plot),
		DAP = as.integer(r4$dap),
		depth = 26,
		soil_GWC = r4$Hv / 100
	)
	thermal <- data.frame(
		record_id = as.integer(r5$plot),
		DAP = as.integer(r5$dap),
		time = format(r5$hour, "%H:%M"),
		canopy_temperature = r5$Tf,
		canopy_air_temperature_diff = r5$dT,
		cwsi = r5$CWSI
	)

	long <- merge(biomass, irrigation, by=c("record_id", "DAP"), all=TRUE)
	long <- merge(long, cover, by=c("record_id", "DAP"), all=TRUE)
	soil <- soil[!is.na(soil$soil_GWC), ]
	thermal <- thermal[!is.na(thermal$canopy_temperature), ]
	long <- carobiner::bindr(long, soil, thermal)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
