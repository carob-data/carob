# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# sound_mature_kernel: sound mature kernels, %

carob_script <- function(path) {

"
Evaluation of medium duration lines for agronomic traits and Foliar diseases under rainfed condition in Buk

Medium-Duration Groundnut for Multi-location evaluation comprises 15 breeding lines of groundnut and 3 released Varieties. The trial was conducted under rainfed condition and it was aimed to test their adaptability, yield superiority, resistance and tolerance to biotic and abiotic stresses location which includes; Buk to confirm their        Experimental location on Google Maps
"

issues <- "
	Plot area, fertilizer and the harvest date are not reported.
"

notes <- "
	Medium duration groundnut trial at Bayero University Kano (Nigeria), 2015, rainfed; 18 entries in 3 replications.
	Season is wet because sowing was in June (metadata).
	Pykg_ha (pod) and DFWkgha (fodder) are described as dry weights, but drying was by air; treated as fresh weight.
	Fodder of plot 312 is 188.6 kg/ha (the other plots have 1250 to 3551); set to NA.
	Early leaf spot, late leaf spot and rust severity (1-9) are in the long table.
	Coordinates are the center of the Google map linked in the dataset description; other ICRISAT scripts for this station use a point about 4 km to the south.
	Variety names of the SAMNUT varieties are written as in the other trials of this series.
	MISSING: yield_moisture, harvest_date, N_fertilizer, P_fertilizer, K_fertilizer, plot_area.
	NOT PROCESSED: DPWkgha, a pod yield adjusted for the number of plants harvested (Pykg_ha * 128 / NPH on 35 of 54 plots, a higher factor on the others); Pykg_ha is used as the yield.
	NOT PROCESSED: NPLE and NPH (plants emerged and harvested per plot), because the plot area is not reported.
"

	uri <- "doi:10.21421/D2/R2DZ6K"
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

	f <- ff[basename(ff) == "Data file of Medium duration lines for agronomic traits in the location Buk.xlsx"]
	r <- carobiner::read.excel(f, na = "NA")

	# written as "SAMNUT 22" in the other trials of this series
	variety <- sub("^SAMNUT[- ]?", "SAMNUT ", trimws(r$Variety))
	# the ICG accessions are germplasm, the ICGV and FDRF7 lines are breeding lines
	vtype <- rep(NA_character_, length(variety))
	vtype[grepl("^SAMNUT", variety)] <- "released variety"
	vtype[grepl("^ICGV|^FDRF", variety)] <- "breeding line"
	vtype[grepl("^ICG [0-9]", variety)] <- "germplasm accession"
	fodder <- as.numeric(r$DFWkgha)
	# far too low (the other plots have 1250 to 3551 kg/ha)
	fodder[fodder < 500] <- NA

	d <- data.frame(
		country = "Nigeria",
		adm1 = "Kano",
		location = "Bayero University Kano",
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
		yield = as.numeric(r$Pykg_ha),
		fwy_residue = fodder,
		# 100-seed weight in g
		seed_weight = as.numeric(r$HSW) * 10,
		shelling_percentage = as.numeric(r[["Shelling ratio"]]),
		sound_mature_kernel = as.numeric(r$SMK),
		yield_part = "pod",
		yield_isfresh = TRUE,
		stress = "disease",
		season = "wet",
		irrigated = FALSE,
		planting_date = "2015",
		trial_id = "Buk_2015",
		record_id = as.integer(seq_len(nrow(r))),
		on_farm = FALSE,
		is_survey = FALSE,
		# center of the Google map linked in the dataset description
		longitude = 8.4995,
		latitude = 12.0133,
		geo_from_source = TRUE,
		geo_uncertainty = 1000
	)

	n <- nrow(d)
	long <- data.frame(
		record_id = rep(d$record_id, 3),
		order = rep(1:3, each = n),
		disease = rep(c("early leaf spot", "late leaf spot", "rust"), each = n),
		disease_severity = as.character(c(r[["Early Leaf Severity"]], r[["Late Leaf Severity"]], r[["Rust severity"]])),
		severity_scale = "1-9"
	)

	carobiner::write_files(path, meta, d, long = long, issues = issues, notes = notes)
}
