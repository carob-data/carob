# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Corn pest and climate monitoring dataset from Msambweni, Kwale, Kenya, 2022-2024

This dataset corresponds to climate data and maize pests monitoring of Busseola fusca, Chilo partellus, and Spodoptera frugiperda between 2022 and 2024 at Msambweni (Kwale), Kenya (4°20’38”S, 39°29’21”E, altitude 20 masl). Trapping data include site name, survey date, species, number of individuals, pheromone change dates, and any notes. Climatic data are composed of three files: (i) bdd_kenya_muhaka_field_climate.csv with temperature, relative humidity and dew point from a Hobo MX2301A sensor (ONSET(r)) close to the traps ; (ii) bdd_kenya_muhaka_lab_climate.csv with temperature, relative humidity and dew point from a Hobo MX2301A sensor (ONSET(r)) from a nearby building ; (iii) bdd_kenya_muhaka_rpi_climate.csv with temperature from a BME680 sensor, temperature from a DS18B20 sensor, relative humidity and atmospheric pressure from a BME680 sensor, and visible, IR and UV light from a SI1145 sensor acquired using a Raspberry Pi 3A+ single-board computer in a nearby building. All date and time data are in UTC."

	issues <- "
	Since October 2022, many remarks for the B. fusca trap are like 'New species in Busseola fusca trap 5'.
	The number appears to be the number of moths of another, unidentified, species. These are not included.
	The harvest dates are not recorded.
	The relative humidity of the BME680 sensor increased to 100% during 2023, while that of the Hobo sensor in a building did not.
	"

	notes <- "
	Pest incidence is the number of moths caught in a pheromone trap since the previous visit. There was one trap per species.
	The pheromone date is the last recorded lure renewal, or the installation of the trap.
	The pheromone date is NA if the last recorded renewal was more than 100 days before. Lures were renewed about monthly.
	Planting dates and distances come from the remarks. They are given to records up to 120 days after planting.
	The trap files have 11 exact duplicate rows. These were removed.
	Four sensors are included as four weather stations. Only Muhaka_field was next to the traps, the others were in buildings.
	A DS18B20 temperature above 60 is a sensor error and was set to NA.
	The relative humidity of the BME680 sensor was set to NA from February 2023.
	The 10 and 30-minute sensor data were averaged to hourly values.
	NOT PROCESSED
	Visible, infrared and UV light. These are raw sensor counts without a unit.
	"

	uri <- "doi:10.23708/SM7CWG"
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
		carob_date = "2026-08-01",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100,
		carob_effort = 5
	)

	f1 <- ff[basename(ff) == "bdd_kenya_muhaka_bf.csv"]
	f2 <- ff[basename(ff) == "bdd_kenya_muhaka_cp.csv"]
	f3 <- ff[basename(ff) == "bdd_kenya_muhaka_sf.csv"]
	f4 <- ff[basename(ff) == "bdd_kenya_muhaka_field_climate.csv"]
	f5 <- ff[basename(ff) == "bdd_kenya_muhaka_lab_climate.csv"]
	f6 <- ff[basename(ff) == "bdd_kenya_muhaka_rpi_climate.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	r3 <- read.csv(f3)
	r4 <- read.csv(f4)
	r5 <- read.csv(f5)
	r6 <- read.csv(f6)

	d <- data.frame(
		record_id = 1L,
		country = "Kenya",
		adm1 = "Kwale",
		adm2 = "Msambweni",
		location = "Muhaka",
		longitude = 39.4892,
		latitude = -4.3439,
		elevation = 20,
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
		get_trap(r1, "2021-11-04"),
		get_trap(r2, "2021-11-04"),
		get_trap(r3, "2022-10-18")
	)

	# maize fields from the remarks
	planting <- data.frame(
		planting_date = c("2021-11-21", "2022-04-02"),
		row_spacing = 100,
		plant_spacing = c(30, 75)
	)
	i <- findInterval(as.Date(long$date), as.Date(planting$planting_date))
	i[i == 0] <- NA
	i[as.Date(long$date) > as.Date(planting$planting_date[i]) + 120] <- NA
	long <- cbind(long, planting[i, ])

	# weather
	get_wth <- function(station, r, temp=r$temperature) {
		tm <- substr(r$dateUTC, 12, 19)
		# midnight has no time in the source
		tm[tm == ""] <- "00:00:00"
		data.frame(
			station_id = station,
			date = substr(r$dateUTC, 1, 10),
			time = tm,
			temp = temp
		)
	}

	w1 <- get_wth("Muhaka_field", r4)
	w1$rhum <- r4$rh
	w1$dewp <- r4$dewpoint
	w2 <- get_wth("Muhaka_building", r5)
	w2$rhum <- r5$rh
	w2$dewp <- r5$dewpoint
	w3 <- get_wth("Muhaka_BME680", r6)
	w3$rhum <- r6$rh
	w3$rhum[w3$date >= "2023-02-01"] <- NA
	w3$pressure <- r6$pressure
	w4 <- get_wth("Muhaka_DS18B20", r6, r6$temperatureDS18B20)
	w4$temp[w4$temp > 60] <- NA

	agg_hourly <- carobiner::get_function("aggregate_hourly", path, "weather")
	wth <- agg_hourly(carobiner::bindr(w1, w2, w3, w4))
	wth <- wth[!is.na(wth$temp), ]

	wth$timezone <- "UTC"
	wth$country <- "Kenya"
	wth$adm1 <- "Kwale"
	wth$adm2 <- "Msambweni"
	wth$location <- "Muhaka"
	wth$longitude <- 39.4892
	wth$latitude <- -4.3439
	wth$elevation <- 20
	wth$geo_from_source <- TRUE

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
