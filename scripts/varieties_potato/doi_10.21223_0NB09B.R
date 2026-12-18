# R script for "carob"
# license: GPL (>=3)

## NOTES
# Original-VitaminC confirms mg/100g FW for ASC_FW (vitamin_C); ASC_DW is omitted because it equals ASC_FW * 100 / DM identically across all rows.

## ISSUES
# No yield, fertilizer, or irrigation reported.
# Huancayo (named in abstract) is absent from raw files; Soil_analysis and Weather_data are empty.
# Only the vitamin C file is public; the other fieldbooks (yield PTYL, minerals TMIN, carotenoids TCAR, morphology MORP) are restricted.
# The data have 192 accessions; the description says 340 (two locations).
# Harvest date: Crop_management gives 2008-06-15, the Minimal sheet End date is 2008-05-26; the first is used.

## NOT PROCESSED
# Summary by clone, Original-VitaminC, Tabla Ayacucho, and Var List: summaries or source tables already represented by the fieldbook.
# Code Laboratory, empty Soil_analysis and Weather_data, Crop_management rows without products.


carob_script <- function(path) {

"
Dataset for: Field Evaluation and Nutritional Analysis of Stenotomum and Goniocalyx Potatoes in Ayacucho - 2007

340 accessions of Solanum stenotomum and Goniocalyx were harvested at two locations in Peru: Huancayo and Ayacucho. Sample preparation is currently underway for the determination of mineral content, as well as the quantification of total and individual carotenoid, phenolic, and vitamin C concentrations. Iron, zinc, phenolic, vitamin C, and carotenoid characterizations will be carried out for the Stenotomum and Goniocalyx potato germplasm.'
"

	uri <- "doi:10.21223/0NB09B"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "vitamin_C;yield_moisture",
		notes = NA,
		carob_contributor = "Maryam Yahya",
		carob_date = "2026-12-18",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 100,
		carob_effort = 1
	)

	proc <- carobiner::get_function("process_cip_lbvars", path, group)
	f <- ff[basename(ff) == "TVIT200711_QUISCH_Ayacucho_Gon_Stn_Field.xls"]
	d <- proc(f, addvars="ASC_FW")
	r3 <- carobiner::read.excel(f, sheet="Material List")
	r5 <- carobiner::read.excel(f, sheet="Crop_management")

	sp_map <- setNames(trimws(as.character(r3[["Species acronym"]])), trimws(as.character(r3[["Institutional number"]])))
	# Species acronyms: SOLSTN = Solanum stenotomum, SOLGON = Solanum goniocalyx; SOL (species not given) left NA
	d$variety_type <- unname(c(SOLSTN="stenotomum", SOLGON="goniocalyx")[sp_map[d$variety_code]])
	d$treatment <- d$variety
	d$vitamin_C <- d$ASC_FW
	d$ASC_FW <- NULL
	# Harvest date from the Crop_management sheet (the Minimal sheet End date is 2008-05-26)
	d$harvest_date <- r5$Date[r5[["Intervention type"]] == "Harvest"]
	d$trial_id <- "Quishuarcancha_2007"
	d$on_farm <- FALSE
	d$irrigated <- d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- NULL
	
	carobiner::write_files(path, meta, d)
}
