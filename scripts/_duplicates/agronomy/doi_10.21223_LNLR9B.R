# R script for "carob"
# license: GPL (>=3)

## REJECTED
# The 15 records are the treatment means of doi:10.21223/P3/Q4KNAN, doi:10.21223/P3/VLLFPK and doi:10.21223/P3/2VCYRQ.

## NEW VARIABLES
# irrigation_regime: threshold at which the crop was irrigated ("full irrigation", "gs_max 0.15", "gs_max 0.05", "CWSI 0.4", "CWSI 0.6" or "CWSI 0.7")

## NEW VALUES
# insecticide_product: "cadusafos" (Rugby 10G; also a nematicide)
# OM_type: "sheep digestate"

carob_script <- function(path) {

"
Replication Data for: Estimating carbon footprint in potato trials under drip and furrow irrigation

This dataset has been specially created to estimate carbon footprint in potato field trials using Cool Farm Tool (CFT) Online. Includes three field trials were performed at CIP and National Agrarian University La Molina (UNALM) experimental stations in Lima during July 5th to October 10th, 2017 (E1-CIP), October 5th, 2017 to January 15th, 2018 (E2-CIP), and June 13th to September 13th, 2018 (E3-UNALM).
"

issues <- "
	Duplicate: the 15 records are the treatment means of Q4KNAN (E1), VLLFPK (E2, without T4) and 2VCYRQ (E3).
	Fertilizer rates are given as kg of product; Rinza et al. (2022) gives the same numbers as nutrient rates, which are used.
	The irrigation of E1 and E3 differs from that in Q4KNAN and 2VCYRQ.
"

notes <- "
	Input for the Cool Farm Tool, for three potato irrigation trials in La Molina (CIP and UNALM), 2017 and 2018.
	The amount harvested is the mean tuber weight per plant of the last harvest x 3.7 plants/m2 x plot area.
	The thresholds of the irrigation treatments T1 to T3 are from the datasets of the three trials.
	Irrigation is the sum of the weekly amounts (liters per plot).
	The coordinates are those used for the three trials.
	NOT PROCESSED: seed (57.6 and 108 kg, for all replicate plots of a treatment together); weekly irrigation; energy; transport.
	NOT PROCESSED: crop residue, because 2.09 t/ha for all treatments is not a measurement.
"

	uri <- "doi:10.21223/LNLR9B"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = "doi:10.3390/agronomy12122921",
		related_to = "overlaps:doi_10.21223_P3_Q4KNAN;overlaps:doi_10.21223_P3_VLLFPK;overlaps:doi_10.21223_P3_2VCYRQ",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "irrigation_method;irrigation_regime",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "CFT_PNIA 2017-2018.xlsx"]

	r1 <- carobiner::read.excel(f, sheet="Crop-details")
	r2 <- carobiner::read.excel(f, sheet="Soil-characteristics")
	r3 <- carobiner::read.excel(f, sheet="Water")

	d1 <- data.frame(
		plot_id = r1[["Assessment name"]],
		variety = r1$Variety,
		plot_area = r1[["Crop area"]],
		planting_date = as.character(as.Date(r1[["Planting / sowing date"]])),
		harvest_date = as.character(as.Date(r1[["Harvest date"]])),
		yield = r1[["Harvested amount"]] / r1[["Crop area"]] * 10000
	)
	d2 <- data.frame(
		plot_id = r2[["Assessment name"]],
		soil_texture = tolower(r2[["Soil type"]]),
		soil_SOM = r2[["Soil organic matter"]],
		soil_pH = r2[["Soil pH"]]
	)
	d3 <- data.frame(
		plot_id = r3[["Assessment name"]],
		liters = rowSums(r3[, grepl("^TW_Week", names(r3))], na.rm=TRUE),
		irrigation_source_distance = r3[["Horizontal distance"]]
	)
	d <- merge(d1, d2, by="plot_id")
	d <- merge(d, d3, by="plot_id")
	d$irrigation_amount <- d$liters / d$plot_area
	d$liters <- NULL

	# plot_id is trial (E1, E2, E3), irrigation method (DI, FI) and treatment (T1, T2, T3)
	d$trial_id <- substr(d$plot_id, 1, 2)
	regime <- c(
		E1_T1="full irrigation", E1_T2="gs_max 0.15", E1_T3="gs_max 0.05",
		E2_T1="full irrigation", E2_T2="CWSI 0.4", E2_T3="CWSI 0.6",
		E3_T1="full irrigation", E3_T2="CWSI 0.4", E3_T3="CWSI 0.7"
	)
	d$irrigation_regime <- regime[gsub("_DI|_FI", "", d$plot_id)]
	e3 <- d$trial_id == "E3"
	d$irrigation_method <- ifelse(grepl("_FI_", d$plot_id), "furrow", ifelse(e3, "subsurface drip", "drip"))
	d$treatment <- paste(d$irrigation_method, d$irrigation_regime, sep="; ")
	d$record_id <- 1:nrow(d)

	d$country <- "Peru"
	d$adm1 <- "Lima"
	d$location <- "La Molina"
	d$site <- ifelse(e3, "UNALM", "CIP experimental station")
	d$latitude <- ifelse(e3, -12.082, -12.076289)
	d$longitude <- ifelse(e3, -76.943, -76.948417)
	d$elevation <- 244
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000
	d$geo_source <- "LLM memory"

	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$row_spacing <- 90
	d$plant_spacing <- 30
	d$plant_density <- 10000 / (0.9 * 0.3)

	d$irrigated <- TRUE
	d$irrigation_source <- "groundwater"

	# N, P2O5 and K2O: 180:100:160 kg/ha (E1 and E2) and 160:80:180 kg/ha (E3) (Rinza et al. 2022)
	d$fertilizer_used <- TRUE
	d$fertilizer_type <- ifelse(e3, "AN;PA;KNO;CN", "AN;DAP;SOP")
	d$N_fertilizer <- ifelse(e3, 160, 180)
	d$P_fertilizer <- ifelse(e3, 80, 100) * 0.4364
	d$K_fertilizer <- ifelse(e3, 180, 160) * 0.8301
	d$OM_used <- TRUE
	d$OM_type <- "sheep digestate"
	d$OM_amount <- 2109.7
	d$N_organic <- 2109.7 * 0.007

	d$seed_treatment <- "Vitavax 300"
	d$fungicide_used <- TRUE
	d$fungicide_product <- "benomyl;tebuconazole"
	d$insecticide_used <- TRUE
	d$insecticide_product <- ifelse(e3, "cadusafos;imidacloprid", "cadusafos;abamectin;imidacloprid;cyromazine")

	d$on_farm <- FALSE
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
