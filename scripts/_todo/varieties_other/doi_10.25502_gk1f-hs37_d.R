# R script for "carob"
# license: GPL (>=3)

## ISSUES
# Confirm whether non-TGx entries (DINA, SC SAFARI, KAFUE, LUKANGA, SC SQUIRE) are checks.
# Pod clearance unit not stated (values 5-20); treated as cm.
# Fertilizer rates, irrigation and harvest_date are not reported.

## NOTES
# Advanced soybean variety trials at SEEDCO, Arcturus, Zimbabwe, 2018 (AVT1-3).
# YIELD is dry grain kg/ha; SWT100 g/100 seeds -> seed_weight g/1000; PLHT cm.
# yield_moisture = 0 from dictionary method "Dry and weigh"; MC column is empty.
# EXPT_DESIGN in the dictionary is RCBD with 3 replications.
# CROSS and SOURCE equal DESIGNATION on every row, so not used as pedigree/source.

## NOT PROCESSED
# GID, PL_VIGOR, FLW_COLOR, DF_P, RUST_R3, RUST_R6, BROWN_SPOT, CERPOSPORA _LS, RED_LB, BP_R3, BB, FROGEYE, SMV, HARVEST, POD_3PLANTS, PODS_PLT, PLOT_YLD, SHATTERING, MC, BIOM, Num_s_pod: all missing.
# CROSS, SOURCE: identical to DESIGNATION.
# ENTRY_NO, ENTRY_CODE: within-trial entry numbers, not stable variety ids.
# abbr.csv: unit abbreviations. data_dictionary.csv: codebook only.

## NEW VARIABLES
# pod_clearance: height to lowest pods (cm assumed; dictionary scale "Number").

## MISSING
# harvest_date, N_fertilizer, P_fertilizer, K_fertilizer, irrigated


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
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 80,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "data.csv"]
	r <- read.csv(f, na.strings=c("", "NA"))

	d <- data.frame(
		trial_id = r$FILE_NAME,
		# LOC is SEEDCO; City is Arcturus
		location = "Arcturus",
		country = "Zimbabwe",
		latitude = -17.783,
		longitude = 31.317,
		geo_uncertainty = 5000,
		geo_source = "Google Maps",
		planting_date = "2018",
		rep = as.integer(r$REP_NO),
		block_id = as.character(r$BLOCK_NO),
		plot_id = as.character(r$PLOT_NO),
		variety = r$DESIGNATION,
		treatment = r$DESIGNATION,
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
		yield_moisture = 0,
		on_farm = FALSE,
		is_survey = FALSE,
		geo_from_source = FALSE
	)

	carobiner::write_files(path, meta, d)
}
