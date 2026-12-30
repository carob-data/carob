# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Duplicate of doi:10.7910/DVN/U6U4P1, which is kept. All 16,071 daily records (Tillaberi) are the same.
# The title of this dataset has other years (1950 to 1984) than the data; the title of U6U4P1 is right.

# Notes, issues, and columns not processed are in africa_rice_weather() in scripts/weather/_functions.R.

carob_script <- function(path) {

"
Daily weather data for Tillaberi (Niger) from 1950 to 1984

Daily weather data owned or distributed by AfricaRice and available on http://eservices.africarice.org/weatherdata/index.php
"

	uri <- "doi:10.7910/DVN/UA5Q2F"
	group <- "weather"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "AfricaRice",
		carob_contributor = "Robert Hijmans",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "compilation",
		carob_date = "2026-10-30",
		carob_LLM = "Cursor Grok 4.7",
		carob_completion = 75,
		carob_effort = 0.4
	)

	africewth <- carobiner::get_function("africa_rice_weather", path, group)
	out <- africewth(ff)
	carobiner::write_files(path, meta, out$d, wth=out$wth)
}
