# R script for "carob"
# license: GPL (>=3)

## REJECTED
# No yields. The 15,857 monitoring visits to plots have no plot or household code, and the unit of the area is not given.
# The other files are vines given out, a list of 132 vine multipliers, and training and health groups.

carob_script <- function(path) {

"
Datasets for: Monitoring Data for Viable Sweetpotato Technologies in Africa (VISTA)Tanzania
"

issues <- "
	Admin names are the recorded spellings, title case, and were not matched to GADM.
	No latitude or longitude.
	missing variables: latitude, longitude
"

notes <- "
	VISTA Tanzania monitoring, 2016. This script uses the decentralized vine multiplier (DVM) register. Respondent names are blank. Village code plus sheet number identifies each record.
	Region, district, ward, and village are columns. Country is Tanzania in the geographic coverage (stored as the terminag name Tanzania).
	Land areas are acres and are stored in hectares. Leased land employed by the multiplier is stored as farmland_rentedin. GPS columns on this file are empty.
	Not processed: VST1 vine distribution, VST2 farmer groups, VST3 agricultural monitoring, VST4 training, and VST8 community health worker files.
	Not processed: DVM names, phone, age band, other crops, irrigation equipment, and net-tunnel measurements.
	Not processed: Acreage in active production. The column is not clearly cropland rather than all land in use.
	Not processed: Codebooks.
	Not processed: VST1 - SP Distribution.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: VST2 - Farmer Group Assessment and Registration.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: VST3 - Monitoring of Agricultural Activities.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: VST4 - Training Event Register.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: VST8A - CHW Group Profile.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
	Not processed: VST8B - CHW Club Attendance.dta: not read. Stata .dta table. Observation records are missing from d until this file is standardized.
"

	uri <- "doi:10.21223/P3/3NGJLV"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 25
	)

	f <- ff[basename(ff) == "VST5 - DVM Mapping.dta"]
	r <- haven::read_dta(f)
	txt <- function(x) {
		if (inherits(x, "haven_labelled") || is.factor(x)) {
			x <- haven::as_factor(x)
		}
		x <- as.character(x)
		bad <- !is.na(x) & is.na(iconv(x, from = "UTF-8", to = "UTF-8"))
		if (any(bad)) {
			x[bad] <- iconv(x[bad], from = "CP1252", to = "UTF-8")
		}
		trimws(x)
	}
	sex <- tolower(txt(r$sex))
	acre <- 0.4046863
	adm2 <- gsub("\u2019", "'", carobiner::fix_name(txt(r$district_name), "title"))
	adm2[adm2 == "Waging'ombe"] <- "Wanging'ombe"

	d <- data.frame(
		trial_id = "VISTA_Tanzania_DVM_2016",
		hhid = paste(txt(r$village_code), txt(r$sheet), sep = "_"),
		country = "Tanzania",
		adm1 = carobiner::fix_name(txt(r$region_name), "title"),
		adm2 = adm2,
		adm3 = carobiner::fix_name(txt(r$ward_name), "title"),
		location = carobiner::fix_name(txt(r$village_name), "title"),
		crop = "sweetpotato",
		sex = sex,
		date = as.character(as.Date(r$date_int)),
		farmland_owned = as.numeric(r$acre_owned) * acre,
		farmland_rentedin = as.numeric(r$acre_leased) * acre,
		farmland_rentedout = as.numeric(r$acre_rented_out) * acre,
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = FALSE
	)
	geo <- data.frame(
		adm2 = c("Chunya", "Gairo", "Iringa", "Mbozi", "Mufindi", "Ulanga", "Wanging'ombe"),
		latitude = c(-8.5333, -6.1333, -7.7700, -9.1000, -8.5900, -8.6833, -9.0500),
		longitude = c(33.4167, 36.8667, 35.6900, 32.9333, 35.2900, 36.7167, 34.6333)
	)
	m <- match(d$adm2, geo$adm2)
	d$latitude <- geo$latitude[m]
	d$longitude <- geo$longitude[m]

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
