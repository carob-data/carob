# R script for "carob"
# license: GPL (>=3)

## ISSUES
# No yield, fertilizer or irrigation information.
# Soil P in Aco (299 mg/kg) is above the normal range; kept as recorded.

## NEW VARIABLES
# selection_cycle_: recurrent-selection cycle of each clone (Cycle_0, Cycle_I, Cycle_2, Cycle_3).
# tuber_Fe_fw_: tuber iron content (mg/100g fresh weight).
# tuber_Zn_fw_: tuber zinc content (mg/100g fresh weight).

carob_script <- function(path) {

"
Dataset for: Genetic gains in the content of \"Fe\" and \"Zn” in diploid potato for three cycles recurrent selection (Minerals)

The purpose of this study was to estimate the genetic gains of three cycles of recurrent selection for the Zn and Fe content in diploid potatoes, and to determine the heritability and relationships with variables of agronomical importance (minerals). The field evaluation was conducted in La Victoria, Huancayo, Junin, Peru in a Randomized Complete Block Design, with four repetitions, evaluating 61 genotypes (16=cycle0, 2=cycle1, 21=cycle2, 22=cycle3). And in Acco, Paucartambo, Pasco, Peru in a Randomized Complete Block Design, with four repetitions, evaluating 55 genotypes (15=cycle0, 0=cycle1, 20=cycle2, 20=cycle3).
"

	uri <- "doi:10.21223/P3/BJBYNJ"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP",
		publication = NA,
		project = "Advancing Achievements in Breeding for Early, Resilient and Nutritious Potato and Sweetpotato; Bio-fortified potato varieties to help overcome micronutrient malnutrition in East Africa",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield_moisture;tuber_Fe;tuber_Zn",
		notes = NA,
		carob_contributor = "Maryam Yahya",
		carob_date = "2026-12-02",
		carob_LLM = "Claude Opus 5.5",
		carob_completion = 90,
		carob_effort = 1.5
	)

	proc <- carobiner::get_function("process_cip_lbvars", path, group)

	one <- function(f) {
		d <- proc(f, addvars=c("FeFW", "ZnFW"))
		r1 <- carobiner::read.excel(f, sheet="Material_List")
		r3 <- carobiner::read.excel(f, sheet="Soil_analysis")
		r4 <- carobiner::read.excel(f, sheet="Crop_management")

		cyc <- setNames(trimws(as.character(r1$Cycle)), trimws(as.character(r1$Accession_Number)))
		cyc[!nzchar(cyc)] <- NA_character_
		tex <- trimws(gsub("[[:space:]]+", " ", gsub("\u00a0", " ", as.character(r3$Data1[r3$Abbreviature == "Soil texture"][1]))))
		tex <- unname(c("CLAY-SILT" = "silty clay", "Loamy sand soil" = "loamy sand")[tex])

		d$treatment <- d$variety
		d$selection_cycle_ <- unname(cyc[d$variety_code])
		d$tuber_Fe_fw_ <- d$FeFW
		d$tuber_Zn_fw_ <- d$ZnFW
		d$FeFW <- d$ZnFW <- NULL
		d$adm1 <- carobiner::fix_name(d$adm1, "title")
		d$adm2 <- carobiner::fix_name(d$adm2, "title")
		d$adm3 <- carobiner::fix_name(d$adm3, "title")
		d$location <- carobiner::fix_name(d$location, "title")
		d$planting_date <- as.character(as.Date(r4$Date[r4$Intervention_type == "Planting"][1]))
		d$harvest_date <- as.character(as.Date(r4$Date[r4$Intervention_type == "Harvest"][1]))
		d$soil_texture <- tex
		d$on_farm <- FALSE
		d$irrigated <- NA
		d
	}

	f1 <- ff[basename(ff) == "PTMinerals012016_LAVICT.xls"]
	f2 <- ff[basename(ff) == "PTMinerals052015_ACO.xls"]
	d <- carobiner::bindr(one(f1), one(f2))
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d)
}
