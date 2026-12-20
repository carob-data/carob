# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Dataset for potato yields and SPAD values recorded on two potato fields in the Chugay district – La Libertad on the frame of Excellence in Agronomy project (LAC Use Cases in Peru).

The aim of this dataset is to generate a database for estimating potato yield using remote sensing data and machine learning algorithms. The dataset includes potato yields per plot and SPAD measurements.
"

	issues <- "
	Chugay district centroid used for both fields (La Soledad and San Salvador lack GPS coordinates); no kg/ha yield (raw yield is kg/row without row length), variety, fertilizer, irrigation, or calendar dates (DAP only).
	"

	notes <- "
	SPAD value \"50 .6\" is fixed to 50.6; \"NR\" is treated as missing.
	Chugay district centroid (-7.791, -77.893, Sánchez Carrión, La Libertad) from gazetteer (geo_from_source = FALSE).
	Not processed: 01_yield.xlsx: Yield (Kg/Row) and Number plants (cannot normalize per-row weight to kg/ha without row length).
	Not processed: Plano_La Soledad.png and Plano_San Salvador.png: field sketches.
	Not processed: 03_Data_dictionary.xlsx: codebook.
	"

	uri <- "doi:10.21223/MMKKZ4"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = "Excellence in Agronomy",
		design = NA,
		data_type = "compilation",
		treatment_vars = "none",
		response_vars = "SPAD",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 55,
		carob_effort = 0
	)

	f2 <- ff[basename(ff) == "02_spad.xlsx"]
	r2 <- carobiner::read.excel(f2, na=c("", "NA", "NR"))

	id2 <- as.integer(r2$ID_QGIS)
	loc <- data.frame(record_id = id2, location = trimws(as.character(r2$Trial)))
	loc <- loc[!is.na(loc$record_id) & !duplicated(loc$record_id), ]
	loc <- loc[order(loc$record_id), ]

	d <- data.frame(
		record_id = loc$record_id,
		plot_id = as.character(loc$record_id),
		crop = "potato",
		country = "Peru",
		adm1 = "La Libertad",
		adm2 = "Sánchez Carrión",
		adm3 = "Chugay",
		trial_id = loc$location,
		location = loc$location,
		# Chugay district centroid from gazetteer
		latitude = -7.791,
		longitude = -77.893,
		geo_uncertainty = 10000,
		geo_source = "gazetteer",
		geo_from_source = FALSE,
		on_farm = NA,
		is_survey = FALSE
	)

	spad <- gsub(" ", "", trimws(as.character(r2$SPAD)), fixed=TRUE)
	dlong <- data.frame(
		record_id = id2,
		DAP = as.integer(r2$DAP),
		SPAD = as.numeric(spad)
	)
	dlong <- dlong[!is.na(dlong$SPAD), ]
	rownames(d) <- NULL
	rownames(dlong) <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
