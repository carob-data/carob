# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# sound_mature_kernel: sound mature kernels, %

carob_script <- function(path) {

"
Evaluation of medium duration lines for agronomic traits and Foliar diseases under post rainy season in Minjibir

Medium-Duration Multi-location trial conducted under Post-season .The trial was aimed to test their adaptability, yield superiority, resistance and tolerance to biotic and abiotic stresses across the location which includes, Minjibir
"

issues <- "
	Yield was computed by the authors per harvested plant (DPWg / (NPH * 0.05 m2)), not per plot area.
	The title says post rainy season, but sowing was in June (metadata); season is taken as wet.
	Plot area, fertilizer, irrigation and the harvest date are not reported.
"

notes <- "
	Medium duration groundnut trial at ICRISAT Minjibir (Kano, Nigeria), 2015; 15 entries in 3 replications of 5 blocks.
	DPWkgha (pod) and DFWkgha (fodder) are described as dry weights, but drying was by air; treated as fresh weight.
	Early leaf spot (80 days after planting), late leaf spot (90 days) and rust severity (1-9) are in the long table.
	Coordinates are the center of the Google map linked in the dataset description.
	Variety names of the SAMNUT varieties are written as in the other trials of this series.
	MISSING: yield_moisture, harvest_date, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, plot_area.
	NOT PROCESSED: DPWg (pod weight per plot in g; DPWkgha is computed from it).
	NOT PROCESSED: NPLE and NPH (plants emerged and harvested per plot), because the plot area is not reported.
"

	uri <- "doi:10.21421/D2/FLVTLT"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = "3 replications in blocks",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;fwy_residue;disease_severity;seed_weight;shelling_percentage;sound_mature_kernel;emergence_days;flowering_days;maturity_days",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "Data file of medium duration multi-location trial post rainy in Minjibir.xlsx"]
	r <- carobiner::read.excel(f, na = "NA")

	# written as "SAMNUT 21" in the other trials of this series
	variety <- sub("^SAMNUT[- ]?", "SAMNUT ", trimws(r$Variety))
	# ICG 4729 is a germplasm accession, the ICGV lines are ICRISAT breeding lines
	# KAMPALA and KWANKWASO are local variety names that could not be classified
	vtype <- rep(NA_character_, length(variety))
	vtype[grepl("^SAMNUT", variety)] <- "released variety"
	vtype[grepl("^ICGV", variety)] <- "breeding line"
	vtype[grepl("^ICG [0-9]", variety)] <- "germplasm accession"

	d <- data.frame(
		country = "Nigeria",
		adm1 = "Kano",
		adm2 = "Minjibir",
		location = "Minjibir",
		crop = "groundnut",
		variety = variety,
		variety_type = vtype,
		variety_traits = "medium duration",
		treatment = variety,
		rep = as.integer(r[["Replication number"]]),
		block_id = as.character(r$Block),
		plot_id = as.character(r[["Plot no"]]),
		emergence_days = as.numeric(r$DEM),
		flowering_days = as.numeric(r$DFF),
		maturity_days = as.numeric(r$DM),
		# pod yield per harvested plant area, as computed by the authors
		yield = as.numeric(r$DPWkgha),
		fwy_residue = as.numeric(r$DFWkgha),
		# 100-seed weight in g
		seed_weight = as.numeric(r$HSW) * 10,
		shelling_percentage = as.numeric(r[["Shelling ratio"]]),
		sound_mature_kernel = as.numeric(r$SMK),
		yield_part = "pod",
		yield_isfresh = TRUE,
		stress = "disease",
		season = "wet",
		planting_date = "2015",
		trial_id = "Minjibir_2015",
		record_id = as.integer(seq_len(nrow(r))),
		on_farm = FALSE,
		is_survey = FALSE,
		# center of the Google map linked in the dataset description
		longitude = 8.6264,
		latitude = 12.1898,
		geo_from_source = TRUE,
		geo_uncertainty = 500
	)

	n <- nrow(d)
	long <- data.frame(
		record_id = rep(d$record_id, 3),
		order = rep(1:3, each = n),
		# days after planting from the description file (ELS80, LLS90)
		DAP = rep(c(80L, 90L, NA_integer_), each = n),
		disease = rep(c("early leaf spot", "late leaf spot", "rust"), each = n),
		disease_severity = as.character(c(r$ELS, r[["LLS"]], r$RUST)),
		severity_scale = "1-9"
	)

	carobiner::write_files(path, meta, d, long = long, issues = issues, notes = notes)
}
