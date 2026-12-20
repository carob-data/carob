# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# sound_mature_kernel: SMK, sound mature kernels, %

carob_script <- function(path) {

"
Evaluation of medium duration lines for agronomic traits and Foliar diseases under rainfed condition in Gumel

Medium-Duration Groundnut for Multi-location evaluation comprises 15 breeding lines of groundnut and 3 released Varieties. The trial was conducted under rainfed condition and it was aimed to test their adaptability, yield superiority, resistance and tolerance to biotic and abiotic stresses location which includes; Gumel
"

	issues <- "
	Title mentions foliar diseases but file has no disease scores; moved from pest_disease.
	Plot 102 DFWkgha = 19982.2 kg/ha (others 1280-2564); likely 10x typo; left as recorded.
	First plant-count pair: NPLE - NPH = 25 on all non-missing plots; second count/weight block incompatible.
	Plot 312 (FDRF7-57) has NA for all measured traits; kept as recorded.
	Plot area unreported; NPLE/NPH cannot be converted to plant_density.
	"

	notes <- "
	Missing: harvest_date, N_fertilizer, P_fertilizer, K_fertilizer
	Rainfed medium-duration groundnut trial (15 breeding lines + 3 SAMNUT) at Gumel, Nigeria, 2015.
	Dataverse timePeriodCovered repeats across 2015 deposits; planting year \"2015\" only.
	DPWkgha dry pod (yield_moisture = 0); DFWkgha dry fodder; HSW * 10 = seed_weight; DEM/DFF/DM phenology.
	Coordinates from sister Gumel trial doi:10.21421/D2/26DKAT; Dataverse bbox not used.
	Not processed: NPLE...9, NPH...10: plants emerged/harvested per plot; plot area unknown.
	Not processed: NPLE...17, NPH...18, DFW, DPWg, DPWKg, DPWKg_h: second incompatible count/weight block.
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
		response_vars = "yield;dmy_residue;seed_weight;shelling_percentage;emergence_days;flowering_days;maturity_days;sound_mature_kernel",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 80,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Data file of Medium duration lines for agronomic traits in the location Gumel..xlsx"]
	r <- carobiner::read.excel(f, na = "NA")

	variety <- trimws(r$Variety)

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
		dmy_residue = as.numeric(r$DFWkgha),
		seed_weight = as.numeric(r$HSW) * 10,
		shelling_percentage = as.numeric(r[["Shelling ratio"]]),
		sound_mature_kernel = as.numeric(r$SMK),
		yield_part = "pod",
		yield_moisture = 0,
		irrigated = FALSE,
		planting_date = "2015",
		trial_id = "Gumel_2015",
		on_farm = FALSE,
		is_survey = FALSE,
		# sister Gumel trial doi:10.21421/D2/26DKAT
		longitude = 9.4044169,
		latitude = 12.6232524,
		geo_from_source = FALSE,
		geo_uncertainty = 2000,
		geo_source = "Gumel town (doi:10.21421/D2/26DKAT)"
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
