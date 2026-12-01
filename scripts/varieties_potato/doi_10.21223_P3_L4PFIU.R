# R script for "carob"
# license: GPL (>=3)

## ISSUES
# No fertilizer, irrigation or dry matter information.
# Soil P in Aco (299 mg/kg) is above the normal range; kept as recorded.

## NEW VARIABLES
# selection_cycle_: recurrent-selection cycle of each clone (Cycle_0, Cycle_I, Cycle_2, Cycle_3).


carob_script <- function(path) {

"
Dataset for: Genetic gains in the content of \"Fe\" and \"Zn” in diploid potato for three cycles recurrent selection (Yield)

The purpose of this study was to estimate the genetic gains of three cycles of recurrent selection for the Zn and Fe content in potato diploids, and to determine the heritability and relationships with variables of agronomical importance. One trial was in La Victoria, Huancayo, Junin (61 genotypes: 16 cycle 0, 2 cycle 1, 21 cycle 2, 22 cycle 3). The other was in Aco, Paucartambo, Pasco (64 genotypes: 17 cycle 0, 4 cycle 1, 21 cycle 2, 22 cycle 3). Both were randomized complete block designs with four repetitions.
"

	uri <- "doi:10.21223/P3/L4PFIU"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIP",
		publication = NA,
		project = "Advancing Achievements in Breeding for Early, Resilient and Nutritious Potato and Sweetpotato",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield",
		notes = NA,
		carob_contributor = "Maryam Yahya",
		carob_date = "2026-12-01",
		carob_LLM = "Claude Opus 5.5",
		carob_completion = 90,
		carob_effort = 1.0
	)

	proc <- carobiner::get_function("process_cip_lbvars", path, group)

	one <- function(f) {
		d <- proc(f)
		r1 <- carobiner::read.excel(f, sheet="Material_List")
		r3 <- carobiner::read.excel(f, sheet="Soil_analysis")
		r4 <- carobiner::read.excel(f, sheet="Crop_management")

		cyc <- setNames(trimws(as.character(r1$Cycle)), trimws(as.character(r1$Accession_Number)))
		cyc[!nzchar(cyc)] <- NA_character_
		tex <- trimws(as.character(r3$Data1[r3$Abbreviature == "Soil texture"][1]))
		tex <- unname(c("CLAY-SILT" = "silty clay", "Loamy sand soil" = "loamy sand")[tex])

		d$treatment <- d$variety
		d$selection_cycle_ <- unname(cyc[d$variety_code])
		d$adm1 <- carobiner::fix_name(d$adm1, "title")
		d$adm2 <- carobiner::fix_name(d$adm2, "title")
		d$adm3 <- carobiner::fix_name(d$adm3, "title")
		d$location <- carobiner::fix_name(d$location, "title")
		d$planting_date <- as.character(as.Date(r4$Date[r4$Intervention_type == "Planting"][1]))
		d$harvest_date <- as.character(as.Date(r4$Date[r4$Intervention_type == "Harvest"][1]))
		d$soil_texture <- tex
		d$yield_moisture <- as.numeric(NA)
		d$on_farm <- FALSE
		d$irrigated <- NA
		d
	}

	f1 <- ff[basename(ff) == "PTYield012016_LAVICT.xls"]
	f2 <- ff[basename(ff) == "PTYield052015_ACO.xls"]
	d <- carobiner::bindr(one(f1), one(f2))
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d)
}
