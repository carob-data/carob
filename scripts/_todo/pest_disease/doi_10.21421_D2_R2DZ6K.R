# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plant_population: emerged plants per plot (NPLE; count/plot, plot area unknown)
# plants_harvested: harvested plants per plot (NPH; count/plot, plot area unknown)
# pod_yield_adjusted: stand-adjusted dry pod yield (DPWkgha; kg/ha)
# sound_mature_kernel: sound mature kernel score/count (SMK; values 75-98, unit unstated)

carob_script <- function(path) {

"
Evaluation of medium duration lines for agronomic traits and Foliar diseases under rainfed condition in Buk

Medium-Duration Groundnut for Multi-location evaluation comprises 15 breeding lines of groundnut and 3 released Varieties. The trial was conducted under rainfed condition and it was aimed to test their adaptability, yield superiority, resistance and tolerance to biotic and abiotic stresses location which includes; Buk to confirm their        Experimental location on Google Maps
"

	issues <- "
	Plot area unreported; NPLE/NPH kept as per-plot counts (cannot convert to plants/ha).
	Pykg_ha used as yield; DPWkgha = Pykg_ha×128/NPH on 39/54 rows (stand-adjusted); kept as pod_yield_adjusted.
	"

	notes <- "
	Missing: N_fertilizer, P_fertilizer, K_fertilizer, harvest_date
	Medium-duration groundnut trial at Bayero University Kano (BUK), Nigeria, 2015, rainfed.
	18 entries (15 breeding lines + SAMNUT22/24/25) × 3 reps. Pykg_ha = dry pod; DFWkgha = dry fodder.
	Early/late leaf spot and rust (1-9) in long. Coords: gazetteer (not Dataverse bbox).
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
		response_vars = "yield;dmy_residue;emergence_days;flowering_days;maturity_days;seed_weight;shelling_percentage;disease_severity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Data file of Medium duration lines for agronomic traits in the location Buk.xlsx"]
	r <- carobiner::read.excel(f, na = "NA")

	variety <- trimws(r$Variety)

	d <- data.frame(
		variety = variety,
		variety_type = ifelse(variety %in% c("SAMNUT22", "SAMNUT24", "SAMNUT25"), "released variety", "breeding line"),
		treatment = variety,
		rep = as.integer(r[["Replication number"]]),
		block_id = as.character(r$Block),
		plot_id = as.character(r[["Plot no"]]),
		emergence_days = as.numeric(r$DEM),
		flowering_days = as.numeric(r$DFF),
		maturity_days = as.numeric(r$DM),
		plant_population = as.numeric(r$NPLE),
		plants_harvested = as.numeric(r$NPH),
		# Pykg_ha unadjusted pod yield; DPWkgha stand-adjusted (Pykg_ha * 128 / NPH on 39/54 rows)
		yield = as.numeric(r$Pykg_ha),
		pod_yield_adjusted = as.numeric(r$DPWkgha),
		dmy_residue = as.numeric(r$DFWkgha),
		seed_weight = as.numeric(r$HSW) * 10,
		shelling_percentage = as.numeric(r[["Shelling ratio"]]),
		sound_mature_kernel = as.numeric(r$SMK)
	)

	d$crop <- "groundnut"
	d$yield_part <- "pod"
	d$yield_moisture <- 0
	d$yield_isfresh <- FALSE
	d$stress <- "disease"
	d$irrigated <- FALSE
	d$country <- "Nigeria"
	d$adm1 <- "Kano"
	d$location <- "Bayero University Kano"
	d$planting_date <- "2015"
	d$trial_id <- "Buk_2015"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	# Gazetteer estimate for BUK campus (Dataverse bbox not used in d)
	d$longitude <- 8.427
	d$latitude <- 11.9703
	d$geo_uncertainty <- 2000
	d$geo_source <- "gazetteer"
	d$geo_from_source <- FALSE
	d$record_id <- as.integer(seq_len(nrow(d)))

	n <- nrow(d)
	long <- data.frame(
		record_id = rep(d$record_id, 3),
		disease = rep(c("early leaf spot", "late leaf spot", "rust"), each = n),
		disease_severity = as.character(c(r[["Early Leaf Severity"]], r[["Late Leaf Severity"]], r[["Rust severity"]])),
		severity_scale = "1-9"
	)
	long$order <- as.integer(ave(seq_len(nrow(long)), long$record_id, FUN = seq_along))

	carobiner::write_files(path, meta, d, long = long, issues = issues, notes = notes)
}
