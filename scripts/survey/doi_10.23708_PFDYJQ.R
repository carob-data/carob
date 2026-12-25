# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Corn pest and climate monitoring dataset from Nairobi, Kenya, 2022-2024

This dataset corresponds to climate data and maize pests monitoring of Busseola fusca, Chilo partellus, and Spodoptera frugiperda between 2022 and 2024 at Nairobi, Kenya (1°16’12”S, 36°48’17'E, altitude 1700 masl). Trapping data include site name, survey date, species, number of individuals, pheromone change dates, and any notes. Climatic data include date, temperature, relative humidity, and atmospheric pressure from a BME680 sensor. All date and time data are in UTC. Date were acquired using a Raspberry Pi 3A+ single-board computer."

	issues <- "
	The position of the sensor is not described. The relative humidity never exceeds 74%, so it may have been indoors.
	Planting and harvest dates of the maize are not given.
	"

	notes <- "
	Pest incidence is the number of moths caught in a pheromone trap since the previous visit. There was one trap per species.
	The pheromone date is the last recorded lure renewal, or the installation of the trap.
	The pheromone date is NA if the last recorded renewal was more than 100 days before. Lures were renewed about monthly.
	The trap files have 19 exact duplicate rows. These were removed.
	The sensor data, with several readings per minute, were averaged to hourly values.
	NOT PROCESSED
	Sensor data of 2021-01-13. The pressure (1010 hPa) is that of sea level, so they are not from Nairobi.
	"

	uri <- "doi:10.23708/PFDYJQ"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRD; UPS; CNRS; ICIPE",
		publication = "doi:10.1016/j.dib.2025.112006",
		project = NA,
		design = "Monitoring at one site with one funnel trap with a sex pheromone lure per pest species, next to maize fields",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "pest_incidence",
		carob_contributor = "Mitchelle Njukuya",
		carob_date = "2026-08-12",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100,
		carob_effort = 5
	)

	f1 <- ff[basename(ff) == "bdd_kenya_nairobi_bf.csv"]
	f2 <- ff[basename(ff) == "bdd_kenya_nairobi_cp.csv"]
	f3 <- ff[basename(ff) == "bdd_kenya_nairobi_sf.csv"]
	f4 <- ff[basename(ff) == "bdd_kenya_nairobi_climate.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	r3 <- read.csv(f3)
	r4 <- read.csv(f4)

	d <- data.frame(
		record_id = 1L,
		country = "Kenya",
		adm1 = "Nairobi",
		location = "Nairobi",
		longitude = 36.8047,
		latitude = -1.27,
		elevation = 1700,
		geo_from_source = TRUE,
		is_survey = TRUE,
		crop = "maize",
		stress = "pests"
	)

	# r is the data of one trap. installed is the day that the trap was installed
	get_trap <- function(r, installed) {
		r <- unique(r)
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
		get_trap(r1, "2021-11-08"),
		get_trap(r2, "2021-11-08"),
		get_trap(r3, "2022-09-27")
	)

	# weather
	r4 <- r4[substr(r4$dateUTC, 1, 10) != "2021-01-13", ]

	# midnight has no time in the source
	tm <- substr(r4$dateUTC, 12, 19)
	tm[tm == ""] <- "00:00:00"

	wth <- data.frame(
		station_id = "Nairobi",
		date = substr(r4$dateUTC, 1, 10),
		time = tm,
		temp = r4$temperature,
		rhum = r4$rh,
		pressure = r4$pressure
	)

	agg_hourly <- carobiner::get_function("aggregate_hourly", path, "weather")
	wth <- agg_hourly(wth)
	wth <- wth[!is.na(wth$temp), ]

	wth$timezone <- "UTC"
	wth$country <- "Kenya"
	wth$adm1 <- "Nairobi"
	wth$location <- "Nairobi"
	wth$longitude <- 36.8047
	wth$latitude <- -1.27
	wth$elevation <- 1700
	wth$geo_from_source <- TRUE

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
