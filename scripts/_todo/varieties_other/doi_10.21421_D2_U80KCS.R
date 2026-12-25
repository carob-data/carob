# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Evaluation of medium duration lines for agronomic traits and Foliar diseases under rainfed condition in IAR

Medium-Duration Groundnut for Multi-location evaluation comprises 15 breeding lines of groundnut and 3 released Varieties. The trial was conducted under rainfed condition and it was aimed to test their adaptability, yield superiority, resistance and tolerance to biotic and abiotic stresses location which includes.        Experimental location on Google Maps
"

issues <- "
	The map linked in the description points to Ibadan (7.36, 3.85), the text to IAR (Samaru, Zaria); Samaru was used.
	Not clear how dry the pods were; assumed to be air-dried.
"

notes <- "
	Rainfed medium-duration groundnut trial (15 breeding lines, 3 released varieties, 3 reps) at IAR, Nigeria, 2015.
	Pykg_h is pod yield; considered air-dried, therefore yield_isfresh = TRUE.
	The title mentions foliar diseases, but the file only has pod yield.
	Coordinates are for the IAR station at Samaru, as in doi:10.21421/D2/EUDKST; adm2 is from GADM 4.1.
	Same entries and field layout as the trial at Gumel (doi:10.21421/D2/H2GX2F), with different yields.
	MISSING: planting_date (year only), harvest_date, N_fertilizer, P_fertilizer, K_fertilizer.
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
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	f <- ff[basename(ff) == "Data file of Medium duration lines for agronomic traits in the location IAR.xlsx"]
	r <- carobiner::read.excel(f)

	variety <- sub("^SAMNUT", "SAMNUT ", trimws(r$Variety))

	d <- data.frame(
		country = "Nigeria",
		adm1 = "Kaduna",
		adm2 = "Sabon Gari",
		location = "Samaru",
		site = "IAR",
		crop = "groundnut",
		variety = variety,
		variety_type = ifelse(grepl("^SAMNUT", variety), "released variety", "breeding line"),
		variety_traits = "medium duration",
		treatment = variety,
		rep = as.integer(r[["Replication number"]]),
		block_id = as.character(r$Block),
		plot_id = as.character(r[["Plot no"]]),
		yield = as.numeric(r$Pykg_h),
		yield_part = "pod",
		yield_isfresh = TRUE,
		season = "wet",
		irrigated = FALSE,
		planting_date = "2015",
		trial_id = "IAR_2015",
		on_farm = FALSE,
		is_survey = FALSE,
		# IAR Samaru, Zaria
		longitude = 7.633,
		latitude = 11.183,
		geo_from_source = FALSE,
		geo_uncertainty = 5000
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
