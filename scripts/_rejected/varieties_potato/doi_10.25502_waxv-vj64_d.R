# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Varieties are blinded as tricot options A, B, and C without a package-to-variety randomization key in the dataset, and no weighed yield is recorded.

## NOTES
# Varieties are blinded as options A, B, and C without a package-to-variety key; best/worst choice questions are encoded as logical indicators.
# Registration Farm_Geolocation ("lat lon elev precision") is used for farm GPS; form dates are submission timestamps, not planting/harvest dates.

## ISSUES
# Blinded variety codes (A/B/C) lack a randomization key and no weighed yield is recorded.
# No fertilizer, irrigation, or planting/harvest dates.

## NOT PROCESSED
# Telephone, consent, device IMEI, submission UUID, enumerator fields.
# Ranking questions other than best/worst growing, best/worst yield, and best/worst overall (storage, dormancy, taste, tuber size, bacterial wilt, marketability). They name an option, not a measured rate.
# GPS_Point_Longitude / Latitude on the last form: empty or "None". Farm_Geolocation was used.
# data dictionary.
# report_data_pot21a-4datadictionary.csv: documentation or a codebook, not an observation table.

## NEW VARIABLES
# package_id_: tricot package code.
# best_growing_, worst_growing_, best_yield_, worst_yield_, best_overall_, worst_overall_: TRUE when that blinded option was the one named in the matching question.


carob_script <- function(path) {

"
Results from the first season of analysis for 13 potato varieties

A challenge observed is the nature of RTB crops which demand more strategic logistics as the ‘seed’ of RTB crops are not grains but cuttings, suckers or vines. These are bulkier and can be stored for a limited amount of time. Because of this also less pronounced seed systems exist for RTB crops, which can also be considered an advantage to use tricot as an extra important variety dissemination strategy when compared to the approach within grain crops. Participatory variety evaluation efforts have sometimes failed in the past because of their failure to work within established research and extension systems. A main challenge for the project will be to forge lasting collaborations between research and extension around the tricot approach, and to embed the tricot approach in work routines. This means that to the extension system we need to demonstrate that tricot facilitates their work and provides them with tools to generate recommendation domains. It also means we need to demonstrate to research institutes the scientific value of the results (data quality, representation of target population environments, validity of the results).
"

	uri <- "doi:10.25502/waxv-vj64/d"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA; CIP",
		publication = NA,
		project = NA,
		design = "tricot",
		data_type = "on-farm experiment",
		treatment_vars = "variety",
		response_vars = "best_growing_;worst_growing_;best_yield_;worst_yield_;best_overall_;worst_overall_",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 45,
		carob_effort = 0,
		notes = NA
	)

	f <- ff[basename(ff) == "report_data_pot21a-4.csv"]
	r <- read.csv(f, na.strings=c("", "NA", "None"), check.names=TRUE)
	gps <- strsplit(trimws(r$Farm_Geolocation), "\\s+")
	lat <- as.numeric(vapply(gps, function(z) z[1], ""))
	lon <- as.numeric(vapply(gps, function(z) z[2], ""))
	elev <- as.numeric(vapply(gps, function(z) z[3], ""))

	# "Option A" / "Option_C" -> A/B/C. Combined answers like "Variety A - Variety B" are not a single winner.
	one <- function(x) {
		x <- gsub("_", " ", trimws(x))
		hit <- grepl("^Option [ABC]$", x)
		out <- rep(NA_character_, length(x))
		out[hit] <- substr(x[hit], 8, 8)
		out
	}

	base <- data.frame(
		package_id_ = as.character(r$Package_code),
		latitude = lat,
		longitude = lon,
		elevation = elev,
		best_g = one(r$Which_is_the_best_growing_variety),
		worst_g = one(r$Which_is_the_worst_growing_variety),
		best_y = one(r$Which_variety_gives_the_best_yield),
		worst_y = one(r$Which_variety_gives_the_worst_yield),
		best_o = one(r$Which_variety_did_you_like_best_overall),
		worst_o = one(r$Which_variety_did_you_like_least_overall)
	)

	d <- do.call(rbind, lapply(c("A", "B", "C"), function(v) {
		data.frame(
			package_id_ = base$package_id_,
			variety = v,
			treatment = v,
			latitude = base$latitude,
			longitude = base$longitude,
			elevation = base$elevation,
			best_growing_ = base$best_g == v,
			worst_growing_ = base$worst_g == v,
			best_yield_ = base$best_y == v,
			worst_yield_ = base$worst_y == v,
			best_overall_ = base$best_o == v,
			worst_overall_ = base$worst_o == v
		)
	}))
	d$country <- "Rwanda"
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$trial_id <- paste0("POT21A_", d$package_id_)
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$geo_from_source <- TRUE

	carobiner::write_files(path, meta, d)
}
