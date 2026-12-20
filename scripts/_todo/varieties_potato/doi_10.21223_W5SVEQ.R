# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: National Performance Trials and Durability, Uniformity and Stability data collected to support release of 2 LB resistant  varieties in Kenya

The results of National Performance trials in Kenya. It holds the average of 2 seasons: April-August 2015 and October 2015 to February 2016.
"

	issues <- "
	Three candidate rows lack accession numbers (labeled \"unlabeled candidate 1..3\").
	Multi-location national trial across Kenya with no site names, coordinates, fertilizer, irrigation, yield moisture, or single-season dates.
	"

	notes <- "
	Two-season Kenyan NPT means (2015-04 to 2016-02); TTWP (17.1-31.2) and MTWP (11.8-22.8) are mean yields in t/ha (converted to kg/ha) despite CIP's generic kg/plot ontology synonym.
	Not processed: TYPE, SOURCE, TEST STATUS, NPT YRS, DUS YRS, percent above checks, CONTRAST, NMTP, TNTP, THINN, HARV: trial administration or counts without a plot area.
	Not processed: Disease columns PRLV, PVX, PVY, BLT and BWLT: the scale is not stated.
	Not processed: 4415_DataDictionary_ElementDescription.xlsx: documentation or a codebook, not an observation table.
	Not processed: 4415_DataDictionary_UniqueIdentifier.xlsx: documentation or a codebook, not an observation table.
	"

	uri <- "doi:10.21223/W5SVEQ"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;yield_marketable",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 65,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "4415_Data.xlsx"]
	r <- carobiner::read.excel(f1)
	f2 <- ff[basename(ff) == "4415_Material_List.xlsx"]
	r1 <- carobiner::read.excel(f2)
	variety <- trimws(as.character(r$ACCENUMB))
	miss <- is.na(variety) | !nzchar(variety)
	variety[miss] <- paste("unlabeled candidate", seq_len(sum(miss)))
	d <- data.frame(
		variety = variety,
		treatment = variety,
		yield = as.numeric(r$TTWP) * 1000,
		yield_marketable = as.numeric(r$MTWP) * 1000
	)
	chr <- function(x) {
		x <- trimws(as.character(x))
		x[!nzchar(x) | x == "NA"] <- NA_character_
		x
	}
	# Match check names (TIGONI, ASANTE, SHANGI) to Material_List Accession_Number
	d$mkey <- variety
	d$mkey[d$mkey == "TIGONI"] <- "CIP381381.13"
	d$mkey[d$mkey == "ASANTE"] <- "CIP381381.20"
	d$mkey[d$mkey == "SHANGI"] <- "Shangi"
	mat <- data.frame(
		mkey = chr(r1$Accession_Number),
		variety_code = chr(r1$Accession_Number),
		variety_alt = chr(r1$Accession_Name),
		female_parent = chr(r1$Female_AcceNumb),
		male_parent = chr(r1$Male_AcceNumb),
		variety_population = chr(r1$Population)
	)
	mat <- mat[!is.na(mat$mkey) & !duplicated(mat$mkey), ]
	d <- merge(d, mat, by="mkey", all.x=TRUE, sort=FALSE)
	d$mkey <- NULL
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE
	d$country <- "Kenya"
	d$planting_date <- "2015-04"
	d$harvest_date <- "2016-02"
	d$trial_id <- "Kenya_NPT_2015_2016"
	d$on_farm <- NA
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
