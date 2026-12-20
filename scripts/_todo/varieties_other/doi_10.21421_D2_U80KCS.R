# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Evaluation of medium duration lines for agronomic traits and Foliar diseases under rainfed condition in IAR

Medium-Duration Groundnut for Multi-location evaluation comprises 15 breeding lines of groundnut and 3 released Varieties. The trial was conducted under rainfed condition and it was aimed to test their adaptability, yield superiority, resistance and tolerance to biotic and abiotic stresses location which includes.        Experimental location on Google Maps
"

	issues <- "
	Title mentions foliar diseases but workbook has only pod yield; moved from pest_disease.
	Dataverse point is IAR&T Ibadan; description names IAR — Samaru coords used pending confirmation.
	"

	notes <- "
	Missing: yield_moisture, N_fertilizer, P_fertilizer, K_fertilizer, harvest_date
	Rainfed medium-duration groundnut trial at IAR Nigeria (2015): 15 breeding lines + SAMNUT22/24/25.
	Same entry set as Gumel sister trial doi:10.21421/D2/H2GX2F. Pykg_h is pod yield kg/ha.
	Dataverse timePeriodCovered year only; planting year \"2015\". Dataverse bbox not used.
	Not processed: S.no and Entry number: row/entry indexes only.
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
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Data file of Medium duration lines for agronomic traits in the location IAR.xlsx"]
	r <- carobiner::read.excel(f)

	variety <- trimws(r$Variety)

	d <- data.frame(
		country = "Nigeria",
		adm1 = "Kaduna",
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
		irrigated = FALSE,
		planting_date = "2015",
		trial_id = "IAR_2015",
		on_farm = FALSE,
		is_survey = FALSE,
		# IAR Samaru (Zaria); Dataverse bbox conflicts (Ibadan) — same as doi:10.21421/D2/EUDKST
		longitude = 7.633,
		latitude = 11.183,
		geo_from_source = FALSE,
		geo_uncertainty = 5000,
		geo_source = "IAR Samaru gazetteer"
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
