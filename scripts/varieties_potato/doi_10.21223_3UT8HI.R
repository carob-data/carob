# R script for "carob"
# license: GPL (>=3)

## ISSUES
# White chuño has very low tuber K (0.05-0.3 mg/g), below the normal range, because washing removes K. Kept as recorded.
# Planting and harvest dates are the begin and end dates of the Minimal sheet.

## NEW VARIABLES
# processing: fresh tubers, or black or white chuño (freeze-dried) made in Puno or Huancavelica.

## NOT PROCESSED
# 02_Material_list: no accession names or breeder codes ("-") for the four varieties.
# 03_Data_dictionary.xlsx and the Excel sheets Lists, Notes, Summary by clone, Minerals, data ok.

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
		design = "factorial CRD",
		data_type = "experiment",
		treatment_vars = "variety;processing",
		response_vars = "yield_moisture;tuber_Fe;tuber_Zn",
		notes = NA,
		carob_contributor = "Maryam Yahya",
		carob_date = "2026-12-07",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 1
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
		processing = processing,
		rep = as.integer(r$REP),
		country = r$Country,
		adm1 = r$Province,
		adm2 = r$Departament,
		adm3 = r$District,
		location = r$Locality,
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
		# Dry-weight minerals converted from mg/kg to mg/g (terminag standard)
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
		planting_date = "2007-12-11",
		harvest_date = "2008-06-15",
		irrigated = NA,
		N_fertilizer = as.numeric(NA),
		P_fertilizer = as.numeric(NA),
		K_fertilizer = as.numeric(NA),
		is_survey = FALSE
	)

	carobiner::write_files(path, meta, d)
}
