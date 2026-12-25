# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Dataset for potato yields and SPAD values recorded on two potato fields in the Chugay district – La Libertad on the frame of Excellence in Agronomy project (LAC Use Cases in Peru).

The aim of this dataset is to generate a database for estimating potato yield using remote sensing data and machine learning algorithms. The dataset includes potato yields per plot and SPAD measurements.
"

issues <- "
	The harvested weight is per row, and the length and the spacing of the rows are not given,
	so it cannot be expressed per ha. The area of the two fields can only be measured on the maps.
	No variety, planting date, fertilizer or irrigation is reported; only days after planting.
	The first 12 rows of La Soledad and the first 7 rows of San Salvador were not harvested.
"

notes <- "
	The two fields are in one file; their row numbers both start at 1, so the record_id combines the
	number of the field and the row (the SPAD records cannot be matched on the row number alone).
	The coordinates and the elevation of each field are from the maps (png) of the dataset.
	SPAD was measured twice (159 and 187 days after planting); \"50 .6\" is read as 50.6 and \"NR\" as missing.
	MISSING: yield, variety, planting and harvest date, fertilizer, irrigation.
	NOT PROCESSED: harvested weight per row and plants per row (no row length or plot area).
"

	uri <- "doi:10.21223/MMKKZ4"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = "Excellence in Agronomy",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "SPAD",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 80
	)

	f1 <- ff[basename(ff) == "01_yield.xlsx"]
	f2 <- ff[basename(ff) == "02_spad.xlsx"]
	r1 <- carobiner::read.excel(f1)
	r2 <- carobiner::read.excel(f2, na=c("", "NA", "NR"))

	# both fields number their rows from 1; record_id combines the field and the row number
	# the maps (Plano_*.png) of the two fields
	site <- data.frame(
		Trial = c("La Soledad", "San Salvador"),
		latitude = c(-7.770693, -7.785575),
		longitude = c(-77.831000, -77.854397),
		elevation = c(3725, 3420),
		geo_uncertainty = 100
	)

	d <- unique(r1[, c("Trial", "Row", "DAP")])
	names(d)[3] <- "harvest_days"
	d <- merge(d, site, by="Trial")
	d <- data.frame(
		record_id = as.integer(1000 * match(d$Trial, site$Trial) + d$Row),
		hhid = d$Trial,
		trial_id = d$Trial,
		location = d$Trial,
		plot_id = as.character(d$Row),
		harvest_days = d$harvest_days,
		latitude = d$latitude,
		longitude = d$longitude,
		elevation = d$elevation,
		geo_uncertainty = d$geo_uncertainty,
		geo_from_source = TRUE,
		country = "Peru",
		adm1 = "La Libertad",
		adm2 = "Sánchez Carrión",
		adm3 = "Chugay",
		crop = "potato",
		is_survey = TRUE,
		on_farm = TRUE,
		treatment = "none"
	)

	dlong <- data.frame(
		record_id = as.integer(1000 * match(r2$Trial, site$Trial) + r2$Row),
		DAP = as.integer(r2$DAP),
		SPAD = as.numeric(gsub(" ", "", r2$SPAD))
	)
	dlong <- dlong[!is.na(dlong$SPAD), ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
