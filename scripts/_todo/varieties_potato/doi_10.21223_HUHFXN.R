# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Rapid appraisal of potato production practices in Rwanda

Assessment of the current status of agronomy practices in potato cultivation in Rwanda through a farm survey with 288 households. Five districts in Rwanda were selected for the study based on the total area under potato cultivation: Nyabihu, Rubavu, Musanze, Burera and Gicumbi. Most of the sectors in those districts are located in two major agroecological zones: the Cone and High Volcanic Plains and the Buberuka Highlands.
"

	issues <- "
	No yield in kg/ha, fertilizer nutrient rates, or planting/harvest dates.
	"

	notes <- "
	Household survey file has 289 records (abstract states 288); date is the interview date (part_1/q003).
	Field area (part_3/q060) is in m2 (median 832 m2) and converted to ha in field_size; hh_size is the sum of male adults, female adults, and children (<16).
	Fertilizer types (part_3/q101) map NPK 17:17:17 / NPK (unknown composition) -> NPK, DAP -> DAP, Urea -> urea.
	Not processed: 001_Rwanda_Potato_Production_Rapid.xlsx: remaining questionnaire modules (assets, crops grown, pest/disease perceptions, seed selection, marketing).
	Not processed: 003..006_fertilizer(s)_of_Rwanda_*.xlsx: fertilizer and pesticide product repeat tables (no kg/ha nutrient rates).
	Not processed: 007_Data_dictionary_of_Rwanda.xlsx and Rwanda_Potato_Production_Rapid_Appraisal_V7.xlsx: codebook and XLSForm.
	"

	uri <- "doi:10.21223/HUHFXN"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 60,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "001_Rwanda_Potato_Production_Rapid.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA"))
	fecha <- r[["part_1/q003"]]
	if (inherits(fecha, "Date") || inherits(fecha, "POSIXt")) {
		fecha <- format(fecha, "%Y-%m-%d")
	} else {
		fecha <- trimws(as.character(fecha))
	}

	yn <- function(x) {
		z <- tolower(trimws(as.character(x)))
		ifelse(z == "yes", TRUE, ifelse(z == "no", FALSE, NA))
	}
	map_fert <- function(x) {
		vapply(as.character(x), function(s) {
			if (is.na(s) || !nzchar(trimws(s))) return(NA_character_)
			out <- character(0)
			if (grepl("NPK", s, ignore.case=TRUE)) out <- c(out, "NPK")
			if (grepl("DAP", s, ignore.case=TRUE)) out <- c(out, "DAP")
			if (grepl("Urea", s, ignore.case=TRUE)) out <- c(out, "urea")
			if (grepl("CAN", s, ignore.case=TRUE)) out <- c(out, "CAN")
			if (grepl("TSP", s, ignore.case=TRUE)) out <- c(out, "TSP")
			if (grepl("MOP|KCl", s, ignore.case=TRUE)) out <- c(out, "KCl")
			if (!length(out)) NA_character_ else paste(out, collapse="; ")
		}, character(1), USE.NAMES=FALSE)
	}
	hh_m <- as.numeric(r[["q010_group/q011_group/q023"]])
	hh_f <- as.numeric(r[["q010_group/q011_group/q024"]])
	hh_c <- as.numeric(r[["q010_group/q011_group/q025"]])
	hh_size <- hh_m + hh_f + hh_c
	v_raw <- trimws(as.character(r[["q010_group/q011_group/part_3/q071"]]))
	v_raw[!nzchar(v_raw)] <- NA_character_

	d <- data.frame(
		trial_id = "Rwanda_potato_appraisal",
		hhid = trimws(as.character(r[["_uuid"]])),
		country = "Rwanda",
		adm2 = trimws(as.character(r[["part_1/q004"]])),
		adm3 = trimws(as.character(r[["part_1/q005"]])),
		adm4 = trimws(as.character(r[["part_1/q007"]])),
		location = trimws(as.character(r[["part_1/q008"]])),
		date = fecha,
		latitude = as.numeric(r[["q010_group/q011_group/part_3/_gps_points_latitude"]]),
		longitude = as.numeric(r[["q010_group/q011_group/part_3/_gps_points_longitude"]]),
		elevation = as.numeric(r[["q010_group/q011_group/part_3/_gps_points_altitude"]]),
		geo_from_source = TRUE,
		sex = tolower(trimws(as.character(r[["q010_group/q011_group/q016"]]))),
		hh_size = hh_size,
		field_size = as.numeric(r[["q010_group/q011_group/part_3/q060"]]) / 10000,
		crop = "potato",
		variety = v_raw,
		# q092 ("Have you used any materials to mulch your potato crop?") is "No" for all 289 households -> mulch = 0
		mulch = ifelse(yn(r[["q010_group/q011_group/part_3/q092"]]), NA_real_, 0),
		OM_used = yn(r[["q010_group/q011_group/part_3/q094"]]),
		fertilizer_used = yn(r[["q010_group/q011_group/part_3/q100"]]),
		fertilizer_type = map_fert(r[["q010_group/q011_group/part_3/q101"]]),
		on_farm = TRUE,
		is_survey = TRUE
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
