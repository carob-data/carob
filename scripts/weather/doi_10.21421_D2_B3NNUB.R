# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
ICRISAT daily weather data : 40 years (1978-2018)

ICRISAT daily weather data is collected since 1978 with parameters like: Max Temperature (deg C),Min Temperature( degree C),Relative Humidity morning(%),Relative Humidity afternoon (%), Wind (km per hour), Rain (mm), Bright Sunshine (hour), Evaporation (mm), Radiation (Mega Joules per sq.m), FAO56-ET(Reference crop evapotranspiration, mm) Online Visualization Link: Weather Trend & Weather Parameter data sheet (2015-07-28)
"

	issues <- "
	Wind is 56 km/h on 2016-02-08, while the neighboring days are near 7 km/h; kept as reported.
	FAO56 reference ET exceeds 10 mm on 116 days, up to 13.6 mm; kept as reported.
	Morning humidity is below afternoon humidity on 146 days; kept as reported.
"

	notes <- "
	Daily records run from 1978-01-01 to 2018-08-31 with no missing dates.
	Catalog collection dates end on 2017-03-31; the workbook dates are used.
	Coordinates are the workbook latitude and longitude.
	Elevation 545 m is from Kesava Rao and Wani, Journal of Agrometeorology 13:3-8.
	The same paper gives the station as 17.53 N, 78.27 E; the workbook coordinates are used.
	RH1 and RH2 are morning and afternoon relative humidity.
	Evap is stored as Epan; ICRISAT reports describe a Class A pan at this observatory.
	FAO56-ET is stored as ETo.
	Radiation is missing on 2017-06-15.
	Cum_Rain is a yearly running total of Rain and is not stored.
	Cum_Rain restarts on 2015-08-01 and does not start at zero in 2018.
	NOT PROCESSED: Cum_Rain; ICRISAT Weather.PNG dashboard image.
	MISSING: anemometer height, humidity observation hour.
"

	uri <- "doi:10.21421/D2/B3NNUB"
	group <- "weather"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 3, minor = 0,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "compilation",
		carob_contributor = NA,
		carob_LLM = "Composer",
		carob_date = "2026-12-23",
		carob_completion = 90,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "ICRISAT Weather 1978 to 2018.xlsx"]
	r <- carobiner::read.excel(f, fix_names = TRUE)
	#stopifnot(length(unique(r$Station)) == 1)
	#stopifnot(!anyDuplicated(as.Date(r$Date)))

	wth <- data.frame(
		station_id = "ICRISAT",
		date = as.character(as.Date(r$Date)),
		tmax = r$MaxT,
		tmin = r$MinT,
		rhmn = r$RH1,
		rhmx = r$RH2,
		# catalog unit is km per hour
		wspd = r$Wind / 3.6,
		prec = r$Rain,
		sunshine_duration = r$SSH,
		# ICRISAT observatory reports describe a Class A evaporation pan
		Epan = r$Evap,
		# catalog unit is MJ/m2
		srad = r$Radiation * 1000,
		ETo = r$FAO56_ET,
		stringsAsFactors = FALSE
	)

	d <- data.frame(
		station_id = "ICRISAT",
		station_name = "ICRISAT",
		country = "India",
		adm1 = "Telangana",
		adm2 = "Medak",
		adm3 = "Sangareddi",
		location = "Patancheru",
		latitude = r$Lat[1],
		longitude = r$Lon[1],
		# Kesava Rao and Wani 2011, Journal of Agrometeorology 13:3-8
		elevation = 545,
		geo_from_source = TRUE,
		on_farm = FALSE,
		is_survey = FALSE,
		stringsAsFactors = FALSE
	)

	carobiner::write_files(path, meta, d, wth = wth, notes = notes, issues = issues)
}
