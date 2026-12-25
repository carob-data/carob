# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Corn pest and climate monitoring dataset from Taita Hill, Maktau, Kenya, 2022-2024

This dataset corresponds to climate data and maize pests monitoring of Busseola fusca, Chilo partellus, and Spodoptera frugiperda between 2022 and 2024 at Taita Hills, Maktau, Kenya (3°25’33”S, 38°8’23”E, altitude 1090 masl). Trapping data include site name, survey date, species, number of individuals, pheromone change dates, and any notes. Climatic data include date, temperature, relative humidity and dew point. All date and time data are in UTC. Measurements were taken using a Hobo MX2301A sensor (ONSET(r))."

	issues <- "
	The C. partellus trap had a B. fusca lure by mistake around 2022-10-22. It is not known for how long.
	Lure renewals of the C. partellus and S. frugiperda traps are recorded only once or twice, against 25 for B. fusca.
	The harvest of the maize planted on 2021-11-27, 2023-03-29 and 2023-10-05 is not recorded.
	The elevation (1090 m) is the same as given for the Dembwa site (doi:10.23708/IRNHFP). One of the two may be wrong.
	"

	notes <- "
	Pest incidence is the number of moths caught in a pheromone trap since the previous visit. There was one trap per species.
	The pheromone date is the last recorded lure renewal, or the installation of the trap.
	The pheromone date is NA if the last recorded renewal was more than 100 days before. Lures were renewed about monthly.
	Planting and harvest dates come from the remarks in the trap files.
	No maize was planted because of drought, according to remarks from 2022-03-06 to 2022-10-09.
	The 30-minute sensor data were averaged to hourly values.
	Without a recorded harvest (or planting), the date is given to records up to 120 days after planting (or before harvest).
	NOT PROCESSED
	Two S. frugiperda records without a count (2024-01-14 and 2024-06-16) were removed.
	"

	uri <- "doi:10.23708/BDKV4U"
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
		carob_modified_by = "Stella Muthoni",
		carob_date = "2026-08-04",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100,
		carob_effort = 5
	)

	f1 <- ff[basename(ff) == "bdd_kenya_maktau_bf.csv"]
	f2 <- ff[basename(ff) == "bdd_kenya_maktau_cp.csv"]
	f3 <- ff[basename(ff) == "bdd_kenya_maktau_sf.csv"]
	f4 <- ff[basename(ff) == "bdd_kenya_maktau_climate.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)
	r3 <- read.csv(f3)
	r4 <- read.csv(f4)

	d <- data.frame(
		record_id = 1L,
		country = "Kenya",
		adm1 = "Taita-Taveta",
		location = "Maktau",
		longitude = 38.1397,
		latitude = -3.4258,
		elevation = 1090,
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
		get_trap(r1, "2021-11-07"),
		get_trap(r2, "2021-11-07"),
		get_trap(r3, "2022-10-22")
	)
	long <- long[!is.na(long$pest_incidence), ]

	# maize seasons from the remarks
	seasons <- data.frame(
		planting = c("2021-11-27", "2022-11-17", "2023-03-29", "2023-10-05", "2024-03-17"),
		harvest = c(NA, "2023-02-26", NA, NA, "2024-07-14")
	)
	from <- as.Date(ifelse(is.na(seasons$planting), as.character(as.Date(seasons$harvest) - 120), seasons$planting))
	to <- as.Date(ifelse(is.na(seasons$harvest), as.character(as.Date(seasons$planting) + 120), seasons$harvest))
	# no maize in the field anymore, according to the remarks
	to[1] <- as.Date("2022-03-05")
	i <- findInterval(as.Date(long$date), from)
	i[i == 0] <- NA
	i[as.Date(long$date) > to[i]] <- NA
	long$planting_date <- seasons$planting[i]
	long$harvest_date <- seasons$harvest[i]

	# weather
	tm <- substr(r4$dateUTC, 12, 19)

	wth <- data.frame(
		station_id = "Maktau",
		date = substr(r4$dateUTC, 1, 10),
		time = tm,
		temp = r4$temperature,
		rhum = r4$rh,
		dewp = r4$dewpoint
	)

	agg_hourly <- carobiner::get_function("aggregate_hourly", path, "weather")
	wth <- agg_hourly(wth)

	wth$timezone <- "UTC"
	wth$country <- "Kenya"
	wth$adm1 <- "Taita-Taveta"
	wth$location <- "Maktau"
	wth$longitude <- 38.1397
	wth$latitude <- -3.4258
	wth$elevation <- 1090
	wth$geo_from_source <- TRUE

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
