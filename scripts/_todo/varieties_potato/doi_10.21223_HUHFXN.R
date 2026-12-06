# R script for "carob"
# license: GPL (>=3)

## NOTES
# Household survey file has 289 records (abstract states 288); date is the interview date (part_1/q003).

## ISSUES
# No yield in kg/ha, fertilizer nutrient rates, or planting/harvest dates.

## NOT PROCESSED
# 001_Rwanda_Potato_Production_Rapid.xlsx: variety presence columns and remaining survey modules.
# 003..006_fertilizer(s)_of_Rwanda_*.xlsx: fertilizer and pesticide product repeat tables (no kg/ha nutrient rates).
# 007_Data_dictionary_of_Rwanda.xlsx and Rwanda_Potato_Production_Rapid_Appraisal_V7.xlsx: codebook and XLSForm.


carob_script <- function(path) {

"
Dataset for: Rapid appraisal of potato production practices in Rwanda

Assessment of the current status of agronomy practices in potato cultivation in Rwanda through a farm survey with 288 households. Five districts in Rwanda were selected for the study based on the total area under potato cultivation: Nyabihu, Rubavu, Musanze, Burera and Gicumbi. Most of the sectors in those districts are located in two major agroecological zones: the Cone and High Volcanic Plains and the Buberuka Highlands.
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
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 40,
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
		crop = "potato",
		on_farm = TRUE,
		is_survey = TRUE
	)

	carobiner::write_files(path, meta, d)
}
