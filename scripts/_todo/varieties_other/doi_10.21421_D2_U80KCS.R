# R script for "carob"
# license: GPL (>=3)

## ISSUES
# Title mentions foliar diseases but workbook has only pod yield (no disease scores); moved from pest_disease.
# Dataverse coords (7.362 N, 3.850 E) fall at IAR&T Ibadan, not IAR Samaru/Zaria (northern partner).
# Fertilizer, moisture, plot size, and exact planting/harvest dates unreported.

## MISSING
# yield_moisture, N_fertilizer, P_fertilizer, K_fertilizer, harvest_date, longitude, latitude

## NOTES
# Rainfed medium-duration groundnut trial labeled IAR, Nigeria (2015): 15 breeding lines + SAMNUT22/24/25.
# Pykg_h is pod yield kg/ha (description). Site/adm1 left without coords pending confirmation of IAR campus.

## NOT PROCESSED
# S.no and Entry number: row/entry indexes only.

carob_script <- function(path) {

"
Evaluation of medium duration lines for agronomic traits and Foliar diseases under rainfed condition in IAR

Medium-Duration Groundnut for Multi-location evaluation comprises 15 breeding lines of groundnut and 3 released Varieties. The trial was conducted under rainfed condition and it was aimed to test their adaptability, yield superiority, resistance and tolerance to biotic and abiotic stresses location which includes.        Experimental location on Google Maps
"

	uri <- "doi:10.21421/D2/U80KCS"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "2026-12-13",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 70,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Data file of Medium duration lines for agronomic traits in the location IAR.xlsx"]
	r <- carobiner::read.excel(f)

	variety <- trimws(r$Variety)

	d <- data.frame(
		country = "Nigeria",
		location = "IAR",
		crop = "groundnut",
		variety = variety,
		variety_type = ifelse(grepl("^SAMNUT", variety), "improved", NA_character_),
		treatment = variety,
		rep = as.integer(r[["Replication number"]]),
		block_id = as.character(r$Block),
		plot_id = as.character(r[["Plot no"]]),
		yield = as.numeric(r$Pykg_h),
		yield_part = "pod",
		# Dataverse timePeriodCovered year only (day-of-month is template across deposits)
		planting_date = "2015",
		trial_id = "IAR_2015",
		on_farm = FALSE,
		is_survey = FALSE,
		irrigated = FALSE,
		# Coords omitted: Dataverse point is Ibadan; IAR Samaru not confirmed (see ISSUES)
		geo_from_source = FALSE
	)

	carobiner::write_files(path, meta, d)
}
