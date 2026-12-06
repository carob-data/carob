# R script for "carob"
# license: GPL (>=3)

## NOTES
# FTW and DTW are per-plant tuber weights (g) mapped to fw_tubers and dw_tubers; no spacing/plot area is given to convert to kg/ha.
# DM is recorded as a proportion (0.16-0.294, matching DTW/FTW) and converted to yield_moisture (%).
# Dataverse metadata lists La Molina coordinates (-12.076289, -76.948417); not used directly.

## ISSUES
# No area-basis yield (kg/ha), coordinates, fertilizer, irrigation, or exact calendar planting/harvest dates.
# get_data warns that Images_v2.rar fails extraction (archive entry marked as directory).

## NOT PROCESSED
# Minicore_2017_v2.xlsx sheets A & gs_max, PRI, D13, CC, and NDVI: repeated physiology/remote sensing, not joined here.
# Image_description_v2.xlsx: drone flight/image metadata.
# MINICORE 2017 DATA SET.xls (v1), MINICORE 2017 NOTES.pdf, Data_dictionary.xls, Data_dictionary_v2.xlsx.
# Images/Minicore_NIRRG_*.tif (14 multispectral drone images) and Images_v2.rar.

## NEW VARIABLES
# plant_id_: individual plant identifier within block (1-10).

carob_script <- function(path) {

"
Dataset for: Ecophysiological and remotely sensed measurements taken in a trial testing potential growth of the potato minicore (2017)

Field experiment to assess physiological performance of 24 different genotypes, using ecophysiologial traits (net photosynthesis, stomatal conductance, carbon isotope discrimination, fluorescence), yield and remotely sensed variables (leaf area, canopy cover, NDVI) taken by octocopter (drone - 14 multiespectral aerial images were adquired) along the growing season of the first trial of potato minicore carried out under an Augmented design during July-November 2017 at La Molina CIP experimental station (Lima-Peru)
"

	uri <- "doi:10.21223/P3/DCCPQH"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "augmented",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "fw_tubers;dw_tubers;yield_moisture",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 45,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Minicore_2017_v2.xlsx"]
	r <- carobiner::read.excel(f, sheet="YIELD")
	num <- function(x) {
		y <- trimws(as.character(x))
		y[y %in% c("", "NA", ".")] <- NA_character_
		as.numeric(y)
	}
	d <- data.frame(
		crop = "potato",
		variety_code = trimws(as.character(r$INSTN)),
		variety = trimws(as.character(r$CODE)),
		block_id = trimws(as.character(r$BLOCK)),
		plant_id_ = trimws(as.character(r$PLANT)),
		DAP = as.integer(round(num(r$DAP))),
		fw_tubers = num(r$FTW),
		dw_tubers = num(r$DTW),
		yield_moisture = 100 - num(r$DM) * 100,
		planting_date = "2017-07",
		harvest_date = "2017-11",
		country = "Peru",
		adm1 = "Lima",
		location = "La Molina",
		trial_id = "Minicore_2017",
		on_farm = FALSE,
		is_survey = FALSE
	)
	d$variety[is.na(d$variety) | !nzchar(d$variety)] <- d$variety_code[is.na(d$variety) | !nzchar(d$variety)]
	d$treatment <- d$variety
	d$plot_id <- paste(d$block_id, d$variety_code, d$plant_id_, sep="_")
	carobiner::write_files(path, meta, d)
}
