# R script for "carob"
# license: GPL (>=3)

## ISSUES
# Pod clearance unit not stated (values 5-20); treated as cm.
# Codebook says RCBD, but each rep is split into blocks of 5 plots (BLOCK_NO), as in a lattice design; design kept as RCBD.

## NOTES
# Advanced soybean variety trials at SEEDCO, Arcturus, Zimbabwe, 2018 (AVT1-3).
# YIELD is dried grain (codebook: "drying and weighing") in kg/ha; SWT100 g/100 seeds -> seed_weight g/1000; PLHT cm.
# Yield moisture not reported (MC empty); dried seed is not 0% moisture, so yield_isfresh = TRUE.
# EXPT_DESIGN in the dictionary is RCBD with 3 replications.
# Non-TGx entries (released varieties, last entry numbers in each trial) marked as checks in variety_traits.

## NOT PROCESSED
# GID, PL_VIGOR, FLW_COLOR, DF_P, RUST_R3, RUST_R6, BROWN_SPOT, CERPOSPORA _LS, RED_LB, BP_R3, BB, FROGEYE, SMV, HARVEST, POD_3PLANTS, PODS_PLT, PLOT_YLD, SHATTERING, MC, BIOM, Num_s_pod: all missing.
# CROSS, SOURCE: identical to DESIGNATION.
# ENTRY_NO, ENTRY_CODE: within-trial entry numbers, not stable variety ids.

## NEW VARIABLES
# pod_clearance: height of the lowest pod above the ground, cm (assumed).

## MISSING
# harvest_date, N_fertilizer, P_fertilizer, K_fertilizer, irrigated, yield_moisture


carob_script <- function(path) {

"
Advanced Variety Trials (AVT), Zimbabwe - 2018

Soybean (Glycine max (L.) Merrill.) is one of the most important oil crops of the world which also has tremendous importance as a food legume. The work on soybean aims at providing farmers, both commercial and subsistence, varieties with their preferred attributes to increase yield and income. These include high yield, resistance to deadly diseases, such as soybean rust, and insect pests, early maturity, good seed quality, and resistance to other stresses such as drought and soil acidity.The International Institute of Tropical Agriculture (IITA) is a key player in tropical soybean research and a partner of the Soybean Innovation Lab.
"

	uri <- "doi:10.25502/gk1f-hs37/d"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "Soybean Innovation Lab",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;plant_height;flowering_days;maturity_days;seed_weight;stalk_lodging;pod_clearance",
		carob_contributor = "Stella Muthoni",
		carob_LLM = "Gemini 4 Neon",
		carob_date = "2026-12-17",
		carob_completion = 90,
		carob_effort = 1
	)

	f <- ff[basename(ff) == "data.csv"]
	r <- read.csv(f, na.strings=c("", "NA"))

	d <- data.frame(
		trial_id = r$FILE_NAME,
		# LOC is SEEDCO; City is Arcturus
		location = "Arcturus",
		country = "Zimbabwe",
		# Seed Co Rattray Arnold Research Station (LOC SEEDCO, Arcturus); https://www.cgiar.org/locations/zimbabwe-cimmyt-rars
		latitude = -17.6787,
		longitude = 31.2188,
		geo_uncertainty = 1000,
		geo_source = "CGIAR locations list",
		planting_date = "2018",
		rep = as.integer(r$REP_NO),
		block_id = as.character(r$BLOCK_NO),
		# PLOT_NO restarts in each trial
		plot_id = paste(r$FILE_NAME, r$PLOT_NO, sep="_"),
		variety = r$DESIGNATION,
		treatment = r$DESIGNATION,
		# non-TGx entries are released varieties listed last in every trial: checks
		variety_traits = ifelse(grepl("^TGx", r$DESIGNATION), NA, "check"),
		flowering_days = as.numeric(r$DFFL),
		maturity_days = as.numeric(r$DM),
		plant_height = as.numeric(r$PLHT),
		# dictionary: 100-seed weight in grams
		seed_weight = as.numeric(r$SWT100) * 10,
		# dictionary: dry grain yield, kg/ha
		yield = as.numeric(r$YIELD),
		stalk_lodging = as.character(r$LODGING),
		# pod clearance; cm assumed from values 5, 10, 15, 20
		pod_clearance = as.numeric(r$POD_CL),
		crop = "soybean",
		yield_part = "seed",
		yield_isfresh = TRUE,
		on_farm = FALSE,
		is_survey = FALSE,
		geo_from_source = FALSE
	)

	carobiner::write_files(path, meta, d)
}
