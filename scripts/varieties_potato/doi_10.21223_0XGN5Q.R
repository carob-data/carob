# R script for "carob"
# license: GPL (>=3)

## NOTES
# Fieldbook sheet "2008_Sets 5_Hyo" confirms mg/100g FW for ASC_FW (vitamin_C); ASC_DW is omitted as ASC_FW * 100 / PDM.
# Site metadata, dates, and plot layout are taken from TVIT200712_LAVICT_Set_5.xls (Identification and Installation sheets).

## ISSUES
# Abstract says CRD (2 reps) and Installation says RCBD (3 blocks), while data has 2 reps; RCBD kept per Installation.
# No yield, fertilizer rates, or irrigation rates reported (Crop_management lists interventions without products/rates).
# Laboratory year in data file is 2008 for the 2007-planted trial.

## NOT PROCESSED
# 02_Material_list and fieldbook Material List: accession crosswalk only (no extra observations).
# 03_Data_dictionary.xlsx, Lists, Notes, Summary by clone, VitaminC (non-tidy duplicate), Breeder Code, Code laboratory, Numeration.


carob_script <- function(path) {

"
Dataset for: Vitamin C Analysis in Promising Potato Clones from Junin, Peru (2007)

An analysis of vitamin C concentration was performed on 29 promising potato clones in the Victoria region of Junin in 2007. The study employed a completely randomized design (CRD) with two replications. These clones were part of Set 5, identified as promising clones for further agricultural development.
"

	uri <- "doi:10.21223/0XGN5Q"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "Randomized Complete Block Design (RCBD)",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "vitamin_C;yield_moisture",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 70,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "01_Data_VitaminC_Huancayo_Set5_2007.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA", "-"))
	names(r) <- trimws(names(r))
	acc <- trimws(as.character(r[["Accession name"]]))
	acc[!nzchar(acc)] <- NA_character_
	instn <- trimws(as.character(r$INSTN))
	variety <- ifelse(is.na(acc), instn, acc)

	d <- data.frame(
		trial_id = "LaVictoria_2007",
		crop = "potato",
		variety = variety,
		variety_code = instn,
		treatment = variety,
		rep = as.integer(r$REP),
		country = "Peru",
		adm1 = "Junín",
		adm2 = "Huancayo",
		adm3 = "San Agustin",
		location = "La Victoria",
		elevation = 3216,
		# Identification sheet of TVIT200712_LAVICT_Set_5.xls
		latitude = -12.0264,
		longitude = -75.2449,
		geo_from_source = TRUE,
		planting_date = "2007-12-12",
		harvest_date = "2008-04-23",
		plot_area = 2.7,
		plant_spacing = 0.30 * 100,
		row_spacing = 0.90 * 100,
		seed_density = 37037,
		# unit from the fieldbook sheet 2008_Sets 5_Hyo: mg/100g FW (ASC_DW is computed from ASC_FW and PDM)
		vitamin_C = as.numeric(r$ASC_FW),
		yield_moisture = 100 - as.numeric(r$PDM),
		on_farm = FALSE,
		is_survey = FALSE
	)

	carobiner::write_files(path, meta, d)
}
