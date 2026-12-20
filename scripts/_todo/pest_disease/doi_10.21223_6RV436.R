# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Integrated management of late blight on potato

Integrated management of late blight on potato
"

	issues <- "
	Coordinates from GeoNames links in 4296_Localities.xlsx; UoN may be Kabete field station (~9 km west of campus GeoNames 6533921).
	Only marketable tuber yield (MTYA) is reported; stored in both yield_marketable and yield.
	UoN has two 2011 trials (YEAR 2011a/2011b); both planting_date = \"2011\", season = \"long rains\", kept separate in trial_id.
	"

	notes <- "
	Missing: harvest_date, irrigated, on_farm, yield_moisture, N_fertilizer, P_fertilizer, K_fertilizer
	Multi-site potato late blight management trials in Kenya (Koibatek, Limuru, Njabini, University of Nairobi), 2010-2014.
	Ten varieties x three fungicide regimes (Control, Metalaxyl + Mancozeb, Phosphonate).
	Raw AUDPC is in percent-days (0-4645); divided by 100 to fraction-days. rAUDPC already fraction.
	RLB is a variety-level resistance class, mapped to variety_traits (not plot-level severity).
	Not processed: 4296_Data.xlsx Data sheet: Disease_Pressure, Pressure, Disease_reduction, Relative_to_Asante, Yield_increase_relative_to_control (derived).
	Not processed: Calculate_Efficacy and results sheets: derived efficacy and susceptibility summaries.
	"

	uri <- "doi:10.21223/6RV436"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=2,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;fungicide_product",
		response_vars = "yield;yield_marketable;AUDPC;rAUDPC",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 85,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "4296_Data.xlsx"]
	r1 <- carobiner::read.excel(f1, sheet="Data")

	# Coordinates from GeoNames links in 4296_Localities.xlsx; Kenyan counties mapped to GADM adm1
	sites <- data.frame(
		SITE = c("UoN", "Koibatek", "Njabini", "Limuru"),
		adm1 = c("Nairobi", "Baringo", "Nyandarua", "Kiambu"),
		adm2 = c(NA_character_, "Koibatek", NA_character_, "Limuru"),
		location = c("University of Nairobi", "Koibatek", "Njabini", "Limuru"),
		longitude = c(36.8225, 35.8600, 36.6667, 36.6421),
		latitude = c(-1.2794, 0.1300, -0.7167, -1.1136),
		geo_uncertainty = c(10000, 20000, 5000, 5000),
		geo_source = c(
			"GeoNames 6533921 (from 4296_Localities.xlsx)",
			"GeoNames 7909894 (from 4296_Localities.xlsx)",
			"GeoNames 183371 (from 4296_Localities.xlsx)",
			"GeoNames 189386 (from 4296_Localities.xlsx)"
		)
	)
	idx <- match(r1$SITE, sites$SITE)
	stopifnot(!anyNA(idx))

	fung <- trimws(as.character(r1$TREATMENT))
	fmap <- c(
		"Control" = "none",
		"Metalaxyl + Mancozeb" = "metalaxyl;mancozeb",
		"Phosphonate" = "phosphonate"
	)
	fung_product <- unname(fmap[fung])
	stopifnot(!anyNA(fung_product))

	year <- trimws(as.character(r1$YEAR))
	season_code <- trimws(as.character(r1$SEASON))

	d <- data.frame(
		country = "Kenya",
		adm1 = sites$adm1[idx],
		adm2 = sites$adm2[idx],
		location = sites$location[idx],
		longitude = sites$longitude[idx],
		latitude = sites$latitude[idx],
		geo_uncertainty = sites$geo_uncertainty[idx],
		geo_source = sites$geo_source[idx],
		geo_from_source = FALSE,
		trial_id = paste(r1$SITE, year, season_code, sep="_"),
		planting_date = substr(year, 1, 4),
		season = "long rains",
		crop = "potato",
		variety = trimws(as.character(r1$ACCENAME)),
		variety_code = trimws(as.character(r1$ACCENUMB)),
		variety_traits = paste(tolower(trimws(as.character(r1$RLB))), "to late blight"),
		treatment = fung,
		fungicide_product = fung_product,
		fungicide_used = fung != "Control",
		rep = as.integer(r1$REP),
		# MTYA is marketable tuber yield adjusted (t/ha -> kg/ha)
		yield = as.numeric(r1$MTYA) * 1000,
		yield_marketable = as.numeric(r1$MTYA) * 1000,
		yield_part = "tubers",
		yield_isfresh = TRUE,
		# Raw AUDPC is in percent-days; divide by 100 to fraction-days
		AUDPC = as.numeric(r1$AUDPC) / 100,
		rAUDPC = as.numeric(r1$rAUDPC),
		disease = "potato late blight",
		pathogen = "Phytophthora infestans",
		stress = "disease",
		is_survey = FALSE
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
