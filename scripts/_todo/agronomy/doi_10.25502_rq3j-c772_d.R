# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# sett_portion: head, middle, or bottom of the seed sett.
# field_code: field code (CN1, B21, or B23) from Loc.
# plant_number: individual plant number within the peg/plot (Plant_NO).


carob_script <- function(path) {

"
2015 Elite clones Head, Middle, Bottom

Enhanced breeding for increased productivity and improved quality in West Africa
"

issues <- "
	Filenames containing \"ikenne\" have Loc = Ibadan_B23 (not Ikenne); both alata file pairs kept (different accessions, 32 of 367 keys overlap).
"

notes <- "
	2015 elite yam clones (D. alata -> purple yam, D. rotundata -> yam) crossed with sett portion (head, middle, bottom) at IITA Ibadan.
	Individual plant observations (Plant_NO) kept unaggregated; monthly virus and anthracnose scores (Sep-Nov 2015, incl. NG/JG codes) stored in long.
	Planting dates parsed as m/d/y (8/21/2015 confirms order); IITA Ibadan coordinates (7.4918, 3.9087; geo_from_source = FALSE, geo_uncertainty = 2000 m) assigned.
	MISSING
	yield, fertilizer, and irrigated are not reported.
	NOT PROCESSED
	Mean_virus_sev, Mean_Anthrc_sev (means of monthly scores), ID, data-dictionary.csv, trailing empty columns.
"

	uri <- "doi:10.25502/rq3j-c772/d"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;sett_portion",
		response_vars = "disease_severity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 70,
		carob_effort = 0,
		notes = NA
	)

	f1 <- ff[basename(ff) %in% c(
		"d-alata-bottom-ikenne.csv",
		"d.-alata-bottom.csv",
		"d.-alata-head-ikenne-.csv",
		"d.-alata-head.csv",
		"d.-alata-middle-.csv",
		"d.-alata-middle-ikenne.csv",
		"d.-rotundata-bottom-.csv",
		"d.-rotundata-head-.csv",
		"d.-rotundata-middle.csv"
	)]
	rows <- list()
	for (f in f1) {
		r <- read.csv(f, na.strings=c("", "NA"), check.names=FALSE)
		r <- r[!is.na(r$AccessionNo) & trimws(r$AccessionNo) != "", ]
		anth <- if ("Anthrc_Sev_Sep" %in% names(r)) r$Anthrc_Sev_Sep else r$Anthrc_Sev_Sept
		sp <- gsub("[^a-z]", "", tolower(r$Specie))
		crop <- ifelse(grepl("alata", sp), "purple yam", ifelse(grepl("rotundata", sp), "yam", NA))
		loc <- trimws(r$Loc)
		field <- sub("^[^_]+_?", "", loc)
		rows[[length(rows) + 1]] <- data.frame(
			location = "Ibadan",
			field_code = field,
			country = "Nigeria",
			crop = crop,
			planting_date = as.character(as.Date(trimws(r$planting_date), "%m/%d/%Y")),
			plot_id = as.character(r$PEG_NO),
			variety = trimws(r$AccessionNo),
			sett_portion = tolower(trimws(r$Portion)),
			plant_number = trimws(r$Plant_NO),
			virus_sep = trimws(as.character(r$Virus_Sev_Sep)),
			virus_oct = trimws(as.character(r$Virus_Sev_Oct)),
			virus_nov = trimws(as.character(r$Virus_Sev_Nov)),
			anth_sep = trimws(as.character(anth)),
			anth_oct = trimws(as.character(r$Anthrc_Sev_Oct)),
			anth_nov = trimws(as.character(r$Anthrc_Sev_Nov))
		)
	}
	x <- do.call(rbind, rows)
	x$trial_id <- paste(x$field_code, x$crop, x$planting_date, sep="_")
	x$treatment <- paste(x$variety, x$sett_portion)
	x$record_id <- as.integer(seq_len(nrow(x)))
	x$adm1 <- "Oyo"
	x$latitude <- 7.4918
	x$longitude <- 3.9087
	x$on_farm <- FALSE
	x$is_survey <- FALSE
	x$geo_from_source <- FALSE
	x$geo_uncertainty <- 2000
	x$geo_source <- "gazetteer"
	x$yield_part <- "tubers"

	blank <- function(z) {
		z <- trimws(z)
		z[z %in% c("", "NA")] <- NA
		z
	}
	one <- function(val, disease, date) {
		data.frame(
			record_id = x$record_id,
			disease = disease,
			disease_severity = blank(val),
			date = date
		)
	}
	long <- rbind(
		one(x$virus_sep, "virus", "2015-09"),
		one(x$virus_oct, "virus", "2015-10"),
		one(x$virus_nov, "virus", "2015-11"),
		one(x$anth_sep, "anthracnose", "2015-09"),
		one(x$anth_oct, "anthracnose", "2015-10"),
		one(x$anth_nov, "anthracnose", "2015-11")
	)
	long <- long[!is.na(long$disease_severity), ]

	d <- x[, c("record_id", "trial_id", "country", "adm1", "location", "latitude", "longitude",
		"field_code", "crop", "planting_date", "plot_id", "variety", "sett_portion",
		"treatment", "plant_number", "yield_part", "on_farm", "is_survey", "geo_from_source", "geo_uncertainty", "geo_source")]

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
