# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# harvest_year_: harvest year of the district wheat record.
# district_harvest_area_: harvested wheat area of the Cajeme district, in hectares.

carob_script <- function(path) {

"
(prepared R.A.(Tony) Fischer 14 August 2021)
This dataset contains three data files that were obtained and/or constructed an analysis of 60 years' yield progress with irrigated wheat yield in northwest Mexico:
1. Wheat harvested area and average yield each harvest year for the irrigated Cajeme District of Sonora State, Mexico, from 1960 to 2019.
2. Monthly average Tmax, Tmin, precipitation total and frost days from November 1959 to April 2019.
3. Daily solar radiation (Rs), Tmax and Tmin from November 1967 to April 2019.

The wheat area and yield data were collated by the Cajeme District grain receival authority in Cd Obregon. The weather data come from the CIMMYT station at CIANO/CENEB, centrally located in the Yaqui Valley, with earlier and gap-filled values from other Sonora sources named in the files.
"

	issues <- "
	Hybrid 60-year district wheat yield + CENEB weather compilation; monthly workbook (1960-2019, sole source for 1959-1967) is not yet processed.
	CENEB/CIANO station coordinates are taken from sister dataset hdl:11529/10548098 (geo_from_source = FALSE).
	"

	notes <- "
	District wheat yield for the irrigated Cajeme district, Sonora, and daily weather at the CENEB (formerly CIANO) station in the Yaqui Valley.
	Country and state are the geographic coverage. The title names the Yaqui Valley and says the wheat was irrigated and on-farm. The yield file names Cajeme District.
	Yield is kg/ha of grain received by the district authority. Harvest area is stored in hectares (the file is in 1000 ha).
	The yield sheet also has 1951-1959. Those years are included. The average row and the note row are not.
	Daily radiation is MJ/m2/day and is stored as srad in kJ/m2. Day of year is converted with the calendar year, including day 366 in leap years.
	One day in 2013 has solar radiation stored as question marks. That value is missing. Temperature for that day is kept.
	Not processed: The monthly workbook. It repeats the daily series as November-April means and is the only source for November 1959 to April 1967.
	Not processed: Frost days, January-March averages, and the text columns that name the weather source.
	Not processed: 2. Mean monthly wheat weather 1960 to 2019 Yaqui Valley.xlsx: not read. sheet Sheet1:   2. Mean monthly wheat weather 1960 to 2019 Yaqui Valley (Tony Fischer 14 Aug 2021), ...2, ...3, ...4, ...5, ...6, ...7, ...8, ...9, ...10, ...11, ...12, .... Observation records are missing from d until this file is standardized.
	"

	uri <- "hdl:11529/10548614"
	group <- "weather"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT; CSIRO; CAU",
		publication = "doi:10.1016/j.fcr.2021.108331",
		project = NA,
		design = NA,
		data_type = "compilation",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Cursor Grok 4.7",
		carob_completion = 70,
		carob_effort = 0
	)

	num <- function(z) {
		z <- trimws(as.character(z))
		z[z %in% c("", "na", "NA", "n/a")] <- NA_character_
		z[!is.na(z) & grepl("[[:alpha:]?]", z)] <- NA_character_
		as.numeric(z)
	}

	f1 <- ff[basename(ff) == "1. Annual wheat average yield and harvest area 1960 to 2019 Yaqui Valley.xlsx"]
	r <- carobiner::read.excel(f1, sheet="Sheet1", col_names=FALSE)
	year <- num(r[[4]])
	keep <- !is.na(year) & year >= 1900 & year <= 2100
	d <- data.frame(
		trial_id = paste0("Cajeme-", year[keep]),
		station_id = "CENEB",
		country = "Mexico",
		adm1 = "Sonora",
		location = "Cajeme",
		latitude = round(27 + 20/60, 4),
		longitude = -round(109 + 54/60, 4),
		elevation = 38,
		crop = "wheat",
		yield = num(r[[5]])[keep],
		yield_part = "grain",
		harvest_year_ = year[keep],
		district_harvest_area_ = num(r[[6]])[keep] * 1000,
		irrigated = TRUE,
		on_farm = TRUE,
		is_survey = FALSE,
		geo_from_source = FALSE,
		geo_source = "CIMMYT CENEB Block 910 station (hdl:11529/10548098)"
	)

	f3 <- ff[basename(ff) == "3. Daily Rs, Tmax and Tmin wheat cycle 1968 to 2019 Yaqui Valley.xlsx"]
	r1 <- carobiner::read.excel(f3, sheet="Sheet1", col_names=FALSE)
	yr <- num(r1[[6]])
	day <- num(r1[[7]])
	ok <- !is.na(yr) & !is.na(day)
	when <- as.Date(sprintf("%d %d", yr[ok], day[ok]), format="%Y %j")
	wth <- data.frame(
		station_id = "CENEB",
		station_name = "CENEB",
		date = as.character(when),
		tmax = num(r1[[9]])[ok],
		tmin = num(r1[[10]])[ok],
		srad = num(r1[[8]])[ok] * 1000
	)
	wth <- wth[!is.na(wth$date), ]

	carobiner::write_files(path, meta, d, wth=wth, issues = issues, notes = notes)
}
