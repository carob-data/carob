# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Evaluation of medium duration lines for agronomic traits and Foliar diseases under post rainy season in IAR

Medium-Duration Multi-location trial conducted under Post-season .The trial was aimed to test their adaptability, yield superiority, resistance and tolerance to biotic and abiotic stresses across the location which includes, IAR(Institute for Agriculture Research),Nigeria
"

issues <- "
	The map linked in the description points to Ibadan (7.36, 3.85), the text to IAR (Samaru, Zaria); Samaru was used.
	Not clear how dry the pods were; assumed to be air-dried.
"

notes <- "
	Medium-duration groundnut trial (15 varieties, 3 reps with 5 blocks each) at IAR, Nigeria, post-rainy season 2015 (season = dry).
	DPWkgha is the dry pod weight; considered air-dried, therefore yield_isfresh = TRUE.
	The title mentions foliar diseases, but the file only has pod yield.
	Coordinates are for the IAR station at Samaru; adm2 is from GADM 4.1.
	KAMPALA and KWANKWASO were considered local varieties because of their names.
	Same trial series as doi:10.21421/D2/LIY0MP (BUK), P9GELX, and THR8L8 at other sites; no shared records.
	MISSING: irrigated, planting_date (year only), harvest_date, N_fertilizer, P_fertilizer, K_fertilizer.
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
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	f <- ff[basename(ff) == "Data file of medium duration multi-location trial post rainy in IAR.xlsx"]
	r <- carobiner::read.excel(f, na = "NA")

	variety <- sub("^SAMNUT-", "SAMNUT ", trimws(r$Variety))
	vtype <- rep("breeding line", length(variety))
	vtype[grepl("^SAMNUT", variety)] <- "released variety"
	vtype[variety %in% c("KAMPALA", "KWANKWASO")] <- "local variety"

	d <- data.frame(
		country = "Nigeria",
		adm1 = "Kaduna",
		adm2 = "Sabon Gari",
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
		yield_isfresh = TRUE,
		season = "dry",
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
