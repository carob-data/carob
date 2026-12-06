# R script for "carob"
# license: GPL (>=3)

## NOTES
# Yield is recorded in kg/row without row length, so it cannot be converted to kg/ha (stored in row_yield_).
# SPAD value "50 .6" is fixed to 50.6; "NR" is treated as missing.

## ISSUES
# Missing coordinates (La Soledad and San Salvador need georeferencing).
# No kg/ha yield, variety, fertilizer, irrigation, or calendar dates (DAP only).

## NEW
# row_yield_: harvested tuber weight per row (kg/row).
# plants_per_row_: number of plants in the row.

## NOT PROCESSED
# Plano_La Soledad.png and Plano_San Salvador.png: field sketches.
# 03_Data_dictionary.xlsx: codebook.


carob_script <- function(path) {

"
Dataset for: Dataset for potato yields and SPAD values recorded on two potato fields in the Chugay district – La Libertad on the frame of Excellence in Agronomy project (LAC Use Cases in Peru).

The aim of this dataset is to generate a database for estimating potato yield using remote sensing data and machine learning algorithms. The dataset includes potato yields per plot and SPAD measurements.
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
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 60,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "01_yield.xlsx"]
	r1 <- carobiner::read.excel(f1)
	f2 <- ff[basename(ff) == "02_spad.xlsx"]
	r2 <- carobiner::read.excel(f2, na=c("", "NA", "NR"))

	id1 <- as.integer(r1$ID_QGIS)
	id2 <- as.integer(r2$ID_QGIS)
	ids <- sort(unique(c(id1, id2)))
	loc <- rbind(
		data.frame(id = id1, location = trimws(as.character(r1$Trial))),
		data.frame(id = id2, location = trimws(as.character(r2$Trial)))
	)
	loc <- loc[!duplicated(loc$id), ]

	d <- data.frame(
		record_id = ids,
		plot_id = as.character(ids),
		crop = "potato",
		country = "Peru",
		adm1 = "La Libertad",
		adm3 = "Chugay",
		trial_id = loc$location[match(ids, loc$id)],
		location = loc$location[match(ids, loc$id)],
		on_farm = NA,
		is_survey = FALSE
	)

	spad <- gsub(" ", "", trimws(as.character(r2$SPAD)), fixed=TRUE)
	long_s <- data.frame(
		record_id = id2,
		DAP = as.integer(r2$DAP),
		SPAD = as.numeric(spad),
		row_yield_ = NA_real_,
		plants_per_row_ = NA_real_
	)
	long_y <- data.frame(
		record_id = id1,
		DAP = as.integer(r1$DAP),
		SPAD = NA_real_,
		row_yield_ = as.numeric(r1[["Yield (Kg/Row)"]]),
		plants_per_row_ = as.numeric(r1[["Number plants"]])
	)
	dlong <- rbind(long_s, long_y)
	dlong <- dlong[!(is.na(dlong$SPAD) & is.na(dlong$row_yield_) & is.na(dlong$plants_per_row_)), ]
	rownames(dlong) <- NULL

	carobiner::write_files(path, meta, d, long=dlong)
}
