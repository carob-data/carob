# R script for "carob"
# license: GPL (>=3)

## NOTES
# Fresh-weight mineral columns (mg/100g FW) are omitted because they equal DW * PDM / 1000; dry-weight minerals (mg/kg DW) are converted to mg/g DW.
# All rows are from Puno; "Huancavelica" treatment labels denote the chuño processing method, not a second trial site. Site/layout metadata is from TMIN200712_PUNO_Fresh_Bitter_Potatoes.xls.

## ISSUES
# White chuño treatments have very low tuber_K (0.046-0.54 mg/g DW vs 12.4-17.3 fresh) due to K leaching during chuño washing; genuine in raw data.
# Abstract says CRD; Installation says two-way factorial (kept).
# No planting/harvest dates, yield, fertilizer, or irrigation reported.
# Material list (12 accession names) does not match the 4 variety names in the data file and was not joined.

## NEW VARIABLES
# processing_: fresh tubers vs chuño processing treatment.

## NOT PROCESSED
# 02_Material_list and fieldbook Material List: names do not match the 4 varieties in the data file.
# 03_Data_dictionary.xlsx, Lists, Notes, Summary by clone, Minerals, data ok, Numeration, Code laboratory.


carob_script <- function(path) {

"
Dataset for: Micronutrient Concentration in Bitter Potatoes from Puno - 2007

Four native varieties of bitter potatoes were used to analyze mineral concentration in fresh and cooked tubers. Mineral concentrations in these tubers were determined using the spectrophotometry method. Treatments included white and black chuño from Huancavelica, as well as tubers from Puno. The experiment was conducted under a completely randomized design.
"

	uri <- "doi:10.21223/3UT8HI"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "Two-way Factorial Design",
		data_type = "experiment",
		treatment_vars = "variety;processing_",
		response_vars = "yield_moisture;tuber_Fe;tuber_Zn",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 80,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "01_Data_minerals_Puno_Fresh_Bitter_2007.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA", "-"))
	names(r) <- trimws(names(r))
	variety <- trimws(as.character(r$INSTN))
	processing <- trimws(as.character(r$Treatment))

	d <- data.frame(
		trial_id = "Puno_bitter_2007",
		crop = "potato",
		variety = variety,
		treatment = paste(variety, processing),
		processing_ = processing,
		rep = as.integer(r$REP),
		country = "Peru",
		adm1 = "Puno",
		adm2 = "Puno",
		adm3 = "Puno",
		location = "Puno",
		elevation = 3856,
		# Identification sheet of TMIN200712_PUNO_Fresh_Bitter_Potatoes.xls
		latitude = -15.8392,
		longitude = -70.0292,
		geo_from_source = TRUE,
		plot_area = 3,
		plant_spacing = 0.30 * 100,
		row_spacing = 1 * 100,
		seed_density = 33333,
		yield_moisture = 100 - as.numeric(r$PDM),
		# Dry-weight minerals converted from mg/kg to mg/g (terminag standard); FW columns are DW * PDM / 1000
		tuber_Fe = as.numeric(r$FeDW) / 1000,
		tuber_Mn = as.numeric(r$MnDW) / 1000,
		tuber_B = as.numeric(r$BDW) / 1000,
		tuber_Cu = as.numeric(r$CUDW) / 1000,
		tuber_Zn = as.numeric(r$ZNDW) / 1000,
		tuber_Ca = as.numeric(r$CADW) / 1000,
		tuber_Mg = as.numeric(r$MgDW) / 1000,
		tuber_K = as.numeric(r$KDW) / 1000,
		tuber_P = as.numeric(r$PDW) / 1000,
		tuber_S = as.numeric(r$SDW) / 1000,
		tuber_Na = as.numeric(r$NADW) / 1000,
		tuber_Al = as.numeric(r$AlDW) / 1000,
		tuber_Ti = as.numeric(r$TIDW) / 1000,
		tuber_Cr = as.numeric(r$CRDW) / 1000,
		tuber_Se = as.numeric(r$SEDW) / 1000,
		tuber_Pb = as.numeric(r$PBDW) / 1000,
		tuber_Cd = as.numeric(r$CDDW) / 1000,
		tuber_Mo = as.numeric(r$MODW) / 1000,
		tuber_Co = as.numeric(r$CODW) / 1000,
		tuber_Ni = as.numeric(r$NIDW) / 1000,
		on_farm = FALSE,
		is_survey = FALSE
	)

	carobiner::write_files(path, meta, d)
}
