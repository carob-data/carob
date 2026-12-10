# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Missing both location/country (no coordinates or site names) and planting/harvest dates.

## NOTES
# AUDPC in percent-days (0-3680) is divided by 100 to match terminag fraction-days (0-150).
# Check variety names are joined from 03_Check-data and parents from 02_Pedigree on CIP accession number.

## ISSUES
# Missing both location/country and planting/harvest dates; also no fertilizer, irrigation, or yield reported.

## NOT PROCESSED
# rowgroup, colgroup, row, and col are field-layout positions. plot_id is built from them. They are not a stated replicate factor.
# Pedigree species abbreviations (mcd, phu, chc, and others).

carob_script <- function(path) {

"
Dataset for: New CWR LB- resistant sources

New CWR LB- resistant sources
"

	uri <- "doi:10.21223/CDSVCN"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "AUDPC",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 70,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "01_Field_book_CRW_late_blight_resistant.xlsx"]
	f2 <- ff[basename(ff) == "02_Pedigree_CRW_late_blight_resistant.xlsx"]
	f3 <- ff[basename(ff) == "03_Check-data_CRW_late_blight_resistant.xlsx"]
	r <- carobiner::read.excel(f1, sheet="Fieldbook")
	r1 <- carobiner::read.excel(f2, sheet="Pedigree")
	r2 <- carobiner::read.excel(f3, sheet="Check Info")

	code <- trimws(as.character(r$CIPN))
	chk <- data.frame(
		variety_code = trimws(as.character(r2[["CIP Number"]])),
		variety_chk_ = trimws(as.character(r2[["Variety name"]]))
	)
	chk <- chk[!is.na(chk$variety_code) & !duplicated(chk$variety_code), ]
	ped <- data.frame(
		variety_code = trimws(as.character(r1$Accession_Number)),
		female_parent = trimws(as.character(r1$Female_AcceNumb)),
		male_parent = trimws(as.character(r1$Male_AcceNumb))
	)
	ped <- ped[!is.na(ped$variety_code) & !duplicated(ped$variety_code), ]

	a <- trimws(as.character(r$AUDPC))
	a[a %in% c("NA", "")] <- NA_character_
	d <- data.frame(
		crop = "potato",
		variety_code = code,
		variety_type = trimws(as.character(r$type)),
		plot_id = paste(r$rowgroup, r$row, r$col, sep="-"),
		AUDPC = as.numeric(a) / 100,
		disease = "potato late blight",
		pathogen = "Phytophthora infestans",
		stress = "disease",
		trial_id = "CWR_LB",
		is_survey = FALSE,
		geo_from_source = FALSE
	)
	d <- merge(d, chk, by="variety_code", all.x=TRUE, sort=FALSE)
	d$variety <- ifelse(!is.na(d$variety_chk_) & nzchar(d$variety_chk_), d$variety_chk_, d$variety_code)
	d$treatment <- d$variety
	d$variety_chk_ <- NULL
	d <- merge(d, ped, by="variety_code", all.x=TRUE, sort=FALSE)
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d)
}
