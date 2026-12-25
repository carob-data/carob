# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Corn pest and climate monitoring dataset from Mbita points, Kenya, 2022-2024

This dataset corresponds to climate data and maize pests monitoring of Busseola fusca, Chilo partellus, and Spodoptera frugiperda between 2022 and 2024 at Mbita Points, Kenya (0°26'12.45'S, 34°12'21.70'E, altitude 1166 masl). Trapping data include site name, survey date, species, number of individuals, pheromone change dates, and any notes. Climatic data include date, temperature from a BME680 sensor, temperature from a DS18B20 sensor, relative humidity and atmospheric pressure from a BME680 sensor, and visible, IR and UV light from a SI1145 sensor. All date and time data are in UTC. Date were acquired using a Raspberry Pi 3A+ single-board computer."

	issues <- "
	Lure renewals are never recorded for the C. partellus trap and only twice for S. frugiperda, against 35 for B. fusca.
	The weather sensors were in the building nearest to the traps (see the paper), so they do not show field conditions.
	Planting and harvest dates of the maize are not given.
	"

	notes <- "
	Pest incidence is the number of moths caught in a pheromone trap since the previous visit. There was one trap per species.
	The pheromone date is the last recorded lure renewal, or the installation of the trap.
	The pheromone date is NA if the last recorded renewal was more than 100 days before. Lures were renewed about monthly.
	The two temperature sensors (BME680 and DS18B20) are included as two weather stations.
	A DS18B20 temperature of 127.94 is a sensor error and was set to NA.
	The 10-minute sensor data were averaged to hourly values.
	NOT PROCESSED
	Sensor data of January and February 2022. The pressure (above 1015 hPa) is that of sea level, not of Mbita.
	Visible, infrared and UV light. These are raw sensor counts without a unit.
	"

	uri <- "doi:10.23708/VYBAMQ"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRD; CNRS",
		publication = "doi:10.1016/j.dib.2025.112006",
		project = NA,
		design = "Monitoring at one site with one funnel trap with a sex pheromone lure per pest species, next to maize fields",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "pest_incidence",
		carob_contributor = "Illiana Kwenda",
		carob_date = "2026-08-05",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100,
		carob_effort = 5
	)

	f1 <- ff[basename(ff) == "bdd_kenya_mbitaPoints_bf.csv"]
	f2 <- ff[basename(ff) == "bdd_kenya_mbitaPoints_cp.csv"]
	f3 <- ff[basename(ff) == "bdd_kenya_mbitaPoints_sf.csv"]
	f4 <- ff[basename(ff) == "bdd_kenya_mbitaPoints_climate.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	r3 <- read.csv(f3)
	r4 <- read.csv(f4)

	d <- data.frame(
		record_id = 1L,
		country = "Kenya",
		adm1 = "Homa Bay",
		location = "Mbita",
		longitude = 34.206,
		latitude = -0.4368,
		elevation = 1166,
		geo_from_source = TRUE,
		is_survey = TRUE,
		crop = "maize",
		stress = "pests"
	)

	# r is the data of one trap. installed is the day that the trap was installed
	get_trap <- function(r, installed) {
		renewed <- c(installed, r$date[as.logical(r$pheromoneChange)])
		renewed <- renewed[findInterval(as.Date(r$date), as.Date(renewed))]
		renewed[as.Date(r$date) - as.Date(renewed) > 100] <- NA
		data.frame(
			record_id = 1L,
			date = r$date,
			pest_species = r$species,
			pest_incidence = r$numberOfIndividuals,
			pheromone_date = renewed
		)
	}

	long <- rbind(
		get_trap(r1, "2021-11-16"),
		get_trap(r2, "2021-11-16"),
		get_trap(r3, "2022-09-29")
	)

	# weather
	r4 <- r4[r4$dateUTC >= "2022-03-01", ]
	r4$temperatureDS18B20[r4$temperatureDS18B20 > 60] <- NA

	# midnight has no time in the source
	tm <- substr(r4$dateUTC, 12, 19)
	tm[tm == ""] <- "00:00:00"

	wth <- data.frame(
		station_id = "Mbita_BME680",
		date = substr(r4$dateUTC, 1, 10),
		time = tm,
		temp = r4$temperature,
		rhum = r4$rh,
		pressure = r4$pressure
	)

	wth2 <- data.frame(
		station_id = "Mbita_DS18B20",
		date = wth$date,
		time = wth$time,
		temp = r4$temperatureDS18B20
	)
	wth <- carobiner::bindr(wth, wth2)

	agg_hourly <- carobiner::get_function("aggregate_hourly", path, "weather")
	wth <- agg_hourly(wth)
	wth <- wth[!is.na(wth$temp), ]

	wth$timezone <- "UTC"
	wth$country <- "Kenya"
	wth$adm1 <- "Homa Bay"
	wth$location <- "Mbita"
	wth$longitude <- 34.206
	wth$latitude <- -0.4368
	wth$elevation <- 1166
	wth$geo_from_source <- TRUE

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
