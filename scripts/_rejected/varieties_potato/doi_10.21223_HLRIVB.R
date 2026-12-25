# R script for "carob"
# license: GPL (>=3)

## REJECTED
# 338 observations that hold only variety names, written down by school students; there is no yield
# or any other measurement. About 50 of the GPS positions are in the city of Cusco, far from the fields.

carob_script <- function(path) {

"
Dataset for: Monitoring of Native potato varieties in Patacancha - Cusco

This dataset contains information from the monitoring of native potatoes registered by students from the Patacancha school, in Cusco -Peru. Nine students participated, recording around 338 observations with 100 unique varieties.
"

issues <- "
	No yield or crop management reported.
	Multiple distinct variety_observation_id entries share identical attributes; preserved via record_id.
"

notes <- "
	Not processed: numeration, variety_id, user_id, location_id: internal ids. The second latitude and longitude copy the first.
	Not processed: Nota: contest label, not a measurement.
"

	uri <- "doi:10.21223/HLRIVB"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "01_data_monitoreo_Patacancha_Cusco.xlsx"]
	r <- carobiner::read.excel(f)
	latn <- grep("^latitude", names(r))[1]
	lonn <- grep("^longitude", names(r))[1]
	loc <- trimws(as.character(r$Locality))
	loc[!nzchar(loc)] <- NA_character_
	loc[is.na(loc)] <- "Patacancha"
	when <- as.character(as.Date(substr(as.character(r$observation_date), 1, 10)))
	alt <- trimws(as.character(r$cu_variety_name))
	alt[!nzchar(alt)] <- NA_character_

	d <- data.frame(
		record_id = as.integer(r$variety_observation_id),
		variety = trimws(as.character(r$variety_name)),
		variety_alt = alt,
		hhid = as.character(r$farmer_id),
		country = "Peru",
		# Raw file shifts GADM levels by one (Ollantaytambo is adm3 district in Urubamba province, Patacancha is the community)
		adm1 = trimws(as.character(r$adm1_region)),
		adm2 = "Urubamba",
		adm3 = trimws(as.character(r$adm2_province)),
		location = ifelse(is.na(loc) | loc == "Patacancha", trimws(as.character(r$adm3_district)), loc),
		latitude = as.numeric(r[[latn]]),
		longitude = as.numeric(r[[lonn]]),
		date = when,
		trial_id = paste("Patacancha", r$farmer_id),
		crop = "potato",
		geo_from_source = TRUE,
		on_farm = TRUE,
		is_survey = TRUE
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
