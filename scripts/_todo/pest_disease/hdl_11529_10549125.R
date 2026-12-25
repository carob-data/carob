# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# deoxynivalenol: deoxynivalenol (DON) content of the grain, ppm
# growing_environment: where the trial was grown ("field" or "greenhouse")

carob_script <- function(path) {

"
Fusarium head blight data for a panel of African wheat varieties

Field and greenhouse FHB resistance evaluation for a panel of African wheat varieties, with deoxynivalenol (DON) toxin data provided.
"

issues <- "
	Two of the four trials are greenhouse screens; kept as a variety-trait experiment.
	The title says African varieties, but the file only has CIMMYT crosses and selection histories.
	planting_date is the cycle year; the sowing and scoring dates are not given.
	No coordinates in the data; El Batan is from the memory of an AI model.
"

notes <- "
	Missing: yield, yield_part, yield_moisture, harvest_date, irrigated, N_fertilizer, P_fertilizer, K_fertilizer.
	47 wheat entries screened for fusarium head blight at CIMMYT El Batan, Mexico, in 2023 and 2024.
	Per the data dictionary: FHB23 and FHB24 are the field FHB index (%), GH_FHB23 and GH_FHB24 the greenhouse severity (%).
	Both are stored in disease_severity, with the difference recorded in severity_scale.
	DON23 is from the 2023 field trial and GH_DON24 from the 2024 greenhouse trial; there is no DON for the other two.
	Sel_Hist (selection history) is variety, Cross is variety_pedigree, GID is variety_code.
	Entry 41 (SUMAI #3) has no selection history; its name is taken from Cross and it has no pedigree.
	Records without a score and without DON are dropped.
	El Batan is georeferenced from the memory of an AI model.
	NOT PROCESSED
	Ent, CID, SID in African_panel.csv: internal CIMMYT entry, cross and source identifiers (GID is kept in variety_code).
	Data Dictionary_Template_XHe.xlsx: describes the columns; it has no additional measurements.
"

	uri <- "hdl:11529/10549125"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety_code",
		response_vars = "disease_severity;deoxynivalenol",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5",
		carob_date = "202?-??-??",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "African_panel.csv"]
	# the file starts with a UTF-8 byte order mark, so the first column name needs fileEncoding
	r1 <- utils::read.csv(f1, fileEncoding="UTF-8-BOM", na.strings=c("", "NA", "."))

	# entry 41 (SUMAI #3) has no selection history; Cross holds its name rather than a pedigree
	nohist <- is.na(r1$Sel_Hist)

	# one trial per column pair; the scores of the four trials are in four columns
	one <- function(sev, don, env, year, scale) {
		data.frame(
			country = "Mexico",
			adm1 = "México",
			adm2 = "Texcoco",
			location = "El Batán",
			site = "CIMMYT",
			latitude = 19.533,
			longitude = -98.848,
			geo_uncertainty = 1000,
			geo_source = "LLM memory",
			trial_id = paste(env, year, sep="_"),
			growing_environment = env,
			planting_date = year,
			plot_id = as.character(r1$Ent),
			variety = ifelse(nohist, trimws(r1$Cross), trimws(r1$Sel_Hist)),
			variety_code = as.character(r1$GID),
			variety_pedigree = ifelse(nohist, NA_character_, trimws(r1$Cross)),
			disease_severity = as.character(round(sev, 2)),
			severity_scale = scale,
			deoxynivalenol = don
		)
	}

	d <- rbind(
		one(r1$FHB23, r1$DON23, "field", "2023", "0-100% FHB index"),
		one(r1$FHB24, NA_real_, "field", "2024", "0-100% FHB index"),
		one(r1$GH_FHB23, NA_real_, "greenhouse", "2023", "0-100% FHB severity"),
		one(r1$GH_FHB24, r1$GH_DON24, "greenhouse", "2024", "0-100% FHB severity")
	)
	d <- d[!is.na(d$disease_severity) | !is.na(d$deoxynivalenol), ]

	d$treatment <- d$variety_code
	d$crop <- "wheat"
	d$disease <- "fusarium scab spike"
	d$stress <- "disease"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE
	d$record_id <- seq_len(nrow(d))

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
