# R script for "carob"
# license: GPL (>=3)

## ISSUES
# No yield, fertilizer or irrigation information.
# La Victoria planting/harvest dates are not in Crop_management; begin/end dates from the Minimal sheet are used.
# Soil P in Aco (299 mg/kg) is above the normal range; kept as recorded.

## NEW VARIABLES
# selection_cycle_: recurrent-selection cycle of each clone (Cycle_0, Cycle_I, Cycle_2, Cycle_3).
# tuber_ascorbate_dw_: tuber ascorbic acid (vitamin C) content (mg/100g dry weight).


carob_script <- function(path) {

"
Dataset for: Genetic gains in the content of \"Vitamin C” in diploid potato for three cycles recurrent selection

The purpose of this study was to estimate the genetic gains of three cycles of recurrent selection for the Vitamin C content in diploid potatoes, and to determine the heritability and relationships with variables of agronomical importance. The field evaluation was conducted in La Victoria, Huancayo, Junin, Peru in a Randomized Complete Block Design, with four repetitions, evaluating 61 genotypes (16=cycle0, 2=cycle1, 21=cycle2, 22=cycle3) and in Acco, Paucartambo, Pasco, Peru in a Randomized Complete Block Design, with three repetitions, evaluating 55 genotypes (15=cycle0, 0=cycle1, 20=cycle2, 20=cycle3).
"

	uri <- "doi:10.21223/P3/G4MWZN"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP",
		publication = NA,
		project = "Advancing Achievements in Breeding for Early, Resilient and Nutritious Potato and Sweetpotato; Bio-fortified potato varieties to help overcome micronutrient malnutrition in East Africa",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield_moisture;vitamin_C;tuber_ascorbate_dw_",
		notes = NA,
		carob_contributor =  "Maryam Yahya",
		carob_date = "2026-12-01",
		carob_LLM = "Claude Opus 5.5",
		carob_completion = 90,
		carob_effort = 1.0
	)

	proc <- carobiner::get_function("process_cip_lbvars", path, group)

	one <- function(f) {
		d <- proc(f, addvars=c("ASC_DW", "ASC_FW", "OBS"))
		r1 <- carobiner::read.excel(f, sheet="Material_List")
		r3 <- carobiner::read.excel(f, sheet="Soil_analysis")
		r4 <- carobiner::read.excel(f, sheet="Crop_management")

		blank <- function(x) {
			x <- trimws(as.character(x))
			x[!nzchar(x)] <- NA_character_
			x
		}
		as_date <- function(x) {
			if (length(x) == 0 || is.na(x[1])) return(NA_character_)
			x <- x[1]
			if (inherits(x, "POSIXt") || inherits(x, "Date")) return(as.character(as.Date(x)))
			x <- trimws(as.character(x))
			if (!nzchar(x)) return(NA_character_)
			if (grepl("^[0-9]+$", x)) return(as.character(as.Date(as.numeric(x), origin="1899-12-30")))
			as.character(as.Date(x))
		}
		clean_tex <- function(x) {
			x <- trimws(gsub("[[:space:]]+", " ", gsub("\u00a0", " ", as.character(x))))
			known <- c("CLAY SLIT" = "silty clay", "FRANK CLAY SLIT" = "silty clay loam", "Loamy sand soil" = "loamy sand")
			unname(known[x])
		}
		grab <- function(col, name) as.numeric(r3[[col]][r3$Abbreviature == name][1])
		grab_tex <- function(col) r3[[col]][r3$Abbreviature == "Soil texture"][1]

		cyc <- setNames(blank(r1$Cycle), trimws(as.character(r1$Accession_Number)))
		cycle <- unname(cyc[d$variety_code])
		cycle[is.na(cycle)] <- d$OBS[is.na(cycle)]

		d$treatment <- d$variety
		d$selection_cycle_ <- cycle
		d$tuber_ascorbate_dw_ <- d$ASC_DW
		d$vitamin_C <- d$ASC_FW
		d$ASC_DW <- d$ASC_FW <- d$OBS <- NULL
		d$adm1 <- carobiner::fix_name(d$adm1, "title")
		d$adm2 <- carobiner::fix_name(d$adm2, "title")
		d$adm3 <- carobiner::fix_name(d$adm3, "title")
		d$location <- carobiner::fix_name(d$location, "title")

		pdt <- as_date(r4$Date[r4$Intervention_type == "Planting"][1])
		hdt <- as_date(r4$Date[r4$Intervention_type == "Harvest"][1])
		if (!is.na(pdt)) d$planting_date <- pdt
		if (!is.na(hdt)) d$harvest_date <- hdt

		if (grepl("LAVICT", basename(f))) {
			cols <- paste0("Data", 1:4)
			j <- match(d$rep, 1:4)
			d$soil_pH <- vapply(cols, function(col) grab(col, "Soil PH"), numeric(1))[j]
			d$soil_SOM <- vapply(cols, function(col) grab(col, "Organic matter"), numeric(1))[j]
			d$soil_P <- vapply(cols, function(col) grab(col, "Phosphorus"), numeric(1))[j]
			d$soil_K <- vapply(cols, function(col) grab(col, "Potassium"), numeric(1))[j]
			d$soil_sand <- vapply(cols, function(col) grab(col, "Sand"), numeric(1))[j]
			d$soil_silt <- vapply(cols, function(col) grab(col, "Silt"), numeric(1))[j]
			d$soil_clay <- vapply(cols, function(col) grab(col, "Clay"), numeric(1))[j]
			d$soil_texture <- clean_tex(vapply(cols, grab_tex, character(1)))[j]
		} else {
			d$soil_texture <- clean_tex(grab_tex("Data1"))
		}
		d$on_farm <- FALSE
		d$irrigated <- NA
		d
	}

	f1 <- ff[basename(ff) == "PTVitaminC012016_LAVICT.xls"]
	f2 <- ff[basename(ff) == "PTVitaminC052015_ACO.xls"]
	d <- carobiner::bindr(one(f1), one(f2))
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d)
}
