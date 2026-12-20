# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# season: post-rainy (Nigeria post-rainy / dry-season planting)

carob_script <- function(path) {

"
Evaluation of medium duration lines for agronomic traits and Foliar diseases under post rainy season in IAR

Medium-Duration Multi-location trial conducted under Post-season .The trial was aimed to test their adaptability, yield superiority, resistance and tolerance to biotic and abiotic stresses across the location which includes, IAR(Institute for Agriculture Research),Nigeria
"

	issues <- "
	Title mentions foliar diseases but file has only dry pod yield; moved from pest_disease.
	Dataverse bbox is IAR&T Ibadan; description names IAR — Samaru coords used pending confirmation.
	irrigated not stated; left NA.
	"

	notes <- "
	Missing: harvest_date, irrigated, N_fertilizer, P_fertilizer, K_fertilizer
	Medium-duration groundnut trial (15 varieties x 3 reps, 5 blocks/rep) at IAR Nigeria, post-rainy 2015.
	Dataverse timePeriodCovered repeats across 2015 deposits; planting year \"2015\" only.
	DPWkgha is dry pod weight (yield_part = \"pod\", yield_moisture = 0).
	Dataverse bounding-box coordinates were not used as point coordinates.
	"

	uri <- "doi:10.21421/D2/EUDKST"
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

	f <- ff[basename(ff) == "Data file of medium duration multi-location trial post rainy in IAR.xlsx"]
	r <- carobiner::read.excel(f, na = "NA")

	variety <- trimws(r$Variety)
	vtype <- rep("breeding line", length(variety))
	vtype[grepl("^SAMNUT", variety)] <- "released variety"
	vtype[variety %in% c("KAMPALA", "KWANKWASO")] <- "landrace"

	d <- data.frame(
		country = "Nigeria",
		adm1 = "Kaduna",
		location = "Samaru",
		site = "IAR",
		crop = "groundnut",
		variety = variety,
		variety_type = vtype,
		variety_traits = "medium duration",
		treatment = variety,
		rep = as.integer(r[["Replication number"]]),
		block_id = as.character(r$Block),
		plot_id = as.character(r[["Plot no"]]),
		yield = as.numeric(r$DPWkgha),
		yield_part = "pod",
		yield_moisture = 0,
		season = "post-rainy",
		planting_date = "2015",
		trial_id = "IAR_2015",
		on_farm = FALSE,
		is_survey = FALSE,
		# IAR Samaru (Zaria); Dataverse bbox conflicts (Ibadan)
		longitude = 7.633,
		latitude = 11.183,
		geo_from_source = FALSE,
		geo_uncertainty = 5000,
		geo_source = "IAR Samaru gazetteer"
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
