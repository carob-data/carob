# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# sound_mature_kernel: sound mature kernels (%)

carob_script <- function(path) {

"
Evaluation of medium duration lines for agronomic traits and Foliar diseases under rainfed condition in Gumel

Medium-Duration Groundnut for Multi-location evaluation comprises 15 breeding lines of groundnut and 3 released Varieties. The trial was conducted under rainfed condition and it was aimed to test their adaptability, yield superiority, resistance and tolerance to biotic and abiotic stresses location which includes; Gumel
"

issues <- "
	Not clear how dry the pods and fodder were; assumed to be air-dried.
	The file has a second set of counts and weights that disagrees with the first (pod yield 27-1212 versus 788-2603 kg/ha).
"

notes <- "
	Rainfed medium-duration groundnut trial (15 breeding lines, 3 released varieties, 3 reps) at Gumel, Nigeria, 2015.
	DPWkgha is pod yield and DFWkgha is fodder; considered air-dried, therefore yield_isfresh = TRUE and fwy_residue.
	Fodder of plot 102 is 19982.2 kg/ha (others 1280-2564); set to NA.
	Plot 312 (FDRF7-57) has no measurements.
	The title mentions foliar diseases, but the file has no disease scores.
	Coordinates are the center of the Google map linked in the dataset description.
	Same entries and field layout as the trial at IAR (doi:10.21421/D2/U80KCS), with different yields.
	MISSING: planting_date (year only), harvest_date, N_fertilizer, P_fertilizer, K_fertilizer.
	NOT PROCESSED: NPLE and NPH (number of plants), because plot size is not reported; NPLE - NPH is 25 in all plots.
	NOT PROCESSED: second set of plant counts and weights (last six columns), see issues.
"

	uri <- "doi:10.21421/D2/H2GX2F"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;fwy_residue;seed_weight;shelling_percentage;emergence_days;flowering_days;maturity_days;sound_mature_kernel",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 80
	)

	f <- ff[basename(ff) == "Data file of Medium duration lines for agronomic traits in the location Gumel..xlsx"]
	r <- carobiner::read.excel(f, na = "NA")

	variety <- sub("^SAMNUT", "SAMNUT ", trimws(r$Variety))
	fodder <- as.numeric(r$DFWkgha)
	# impossible value (19982.2); the other plots have 1280 to 2564
	fodder[fodder > 10000] <- NA

	d <- data.frame(
		country = "Nigeria",
		adm1 = "Jigawa",
		adm2 = "Gumel",
		location = "Gumel",
		crop = "groundnut",
		variety = variety,
		variety_type = ifelse(grepl("^SAMNUT", variety), "released variety", "breeding line"),
		variety_traits = "medium duration",
		treatment = variety,
		rep = as.integer(r[["Replication number"]]),
		block_id = as.character(r$Block),
		plot_id = as.character(r[["Plot no"]]),
		emergence_days = as.numeric(r$DEM),
		flowering_days = as.numeric(r$DFF),
		maturity_days = as.numeric(r$DM),
		yield = as.numeric(r$DPWkgha),
		fwy_residue = fodder,
		seed_weight = as.numeric(r$HSW) * 10,
		shelling_percentage = as.numeric(r[["Shelling ratio"]]),
		sound_mature_kernel = as.numeric(r$SMK),
		yield_part = "pod",
		yield_isfresh = TRUE,
		season = "wet",
		irrigated = FALSE,
		planting_date = "2015",
		trial_id = "Gumel_2015",
		on_farm = FALSE,
		is_survey = FALSE,
		# center of the Google map linked in the dataset description
		longitude = 9.3834,
		latitude = 12.6223,
		geo_from_source = TRUE,
		geo_uncertainty = 500
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
