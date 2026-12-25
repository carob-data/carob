# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# trap_place: where the trap was (field 1, field 2, potato store).
# trap_days: number of days since the previous trap count, or since installation.
# station_name: temperature logger nearest to the site, in the weather data.

carob_script <- function(path) {

"Dataset for: Distribution of three species of potato moths in Ecuador

A field study was carried out in the main potato-producing provinces of Ecuador to: (1) examine the distribution of three different species of potato tuber moths (PTM), Tecia solanivora (Ts), Symmetrischema tangolias (St) and Phthorimaea operculella (Po), in potato farm fields and adjacent storage units, and (2) update the Insect Life Cycle Modeling (ILCYM) software to further develop integrated pest management (IPM) strategies for the future. Field tests were carried out in the province of Chimborazo, Tungurahua, Cotopaxi and Bolivar in 2018, and in Cotopaxi and Imbabura in 2019. PTM traps were placed in different field sites selected per province that contained pheromones specific for each of the three PTM species. The traps were evaluated and cleaned over a period of about 6 to 8 months in 15-day intervals and data collected regarding the number of PTM adults trapped per device (data separated in sheets according to location with denomination “_moth_evaluation” per province). Data logger devices were also placed in the nearest canton/parish to the selected field sites in order to register soil temperature, and were evaluated over a similar interval of days (data in the “Wheather_field_experiment” sheet). Finally, two aggregate databases were crossed with temperatura, one with horizontal format  (data in \"All_Databases_t\") and another with vertical format (data in \"All_Databases_t_v\")"

	issues <- "
	The variety, yield and crop management are not reported.
	The abstract says that the loggers measured soil temperature. The daily range, up to 40 degrees C, suggests otherwise.
	The locations of the loggers are not reported. The mean location of the sites that used a logger is given.
	Six loggers are not linked to a site and are not included.
	"

	notes <- "
	Each record is one trapping site. The moths counted at each visit are in the long table, by trap and species.
	There were two traps in fields and one in a potato store. In 2019 there was only one field trap.
	The traps in Bolívar were moved during the season. These sites have one record for each trap location.
	All_Databases_t.xlsx has all counts of the six province files. Planting dates are from the province files.
	The pheromone date is the date that the traps were installed. Renewal is not reported.
	Columns latitud and longitud are UTM easting and northing.
	Hourly temperature was summarized by day. Relative humidity is only available for six loggers.
	Relative humidity values of 1 are errors and were set to NA.
	NOT PROCESSED
	Temperature by visit, and days below 5 and above 25 degrees C (from the logger data).
	Remarks about the crop stage and management at each visit.
	All_Databases_t_v.xlsx (the same data in another format).
	"

	uri <- "doi:10.21223/4GABJO"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP; INIAP; UTN",
		publication = NA,
		project = NA,
		design = "Pheromone traps in potato fields and stores of 62 sites in six provinces, visited about every 15 days",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "pest_incidence",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90,
		carob_effort = 5
	)

	f1 <- ff[basename(ff) == "All_Databases_t.xlsx"]
	f2 <- ff[basename(ff) == "Weather_field_experiment.xlsx"]
	f3 <- ff[basename(ff) == "Cotopaxi_moth_evaluation2019.xlsx"]
	f4 <- ff[basename(ff) == "Imbabura_moth_evaluation2019.xlsx"]
	f5 <- ff[basename(ff) == "Tungurahua_moth_evaluation2018.xlsx"]

	r1 <- carobiner::read.excel(f1, guess_max=1000)
	r2 <- carobiner::read.excel(f2, col_types=c("text", "text", "text", "text", "numeric", "numeric"))
	r3 <- carobiner::read.excel(f3, guess_max=1000)
	r4 <- carobiner::read.excel(f4, guess_max=1000)
	r5 <- carobiner::read.excel(f5, guess_max=1000)

	r1$site <- paste(r1$id, r1$latitud, r1$longitud)
	r1$record_id <- match(r1$site, unique(r1$site))

	v <- c("provincia", "latitud", "longitud", "fsiembra")
	planted <- rbind(r3[, v], r4[, v], r5[, v])
	planted <- unique(planted[!is.na(planted$fsiembra), ])
	planted$planting_date <- as.character(as.Date(planted$fsiembra, "%d-%m-%Y"))
	planted$fsiembra <- NULL

	d <- unique(r1[, c("record_id", "id", "provincia", "canton", "parroquia", "localidad", "codagricultor", "altitud", "utm", "latitud", "longitud", "localidad_t")])
	d <- merge(d, planted, by=c("provincia", "latitud", "longitud"), all.x=TRUE)

	# UTM coordinates
	epsg <- c("17 S"="EPSG:32717", "17 N"="EPSG:32617", "18 N"="EPSG:32618")
	xy <- lapply(names(epsg), \(zone) {
		i <- d$utm == zone
		v <- terra::vect(cbind(d$latitud[i], d$longitud[i]), crs=epsg[[zone]])
		v <- terra::crds(terra::project(v, "EPSG:4326"))
		data.frame(record_id = d$record_id[i], longitude = round(v[, 1], 5), latitude = round(v[, 2], 5))
	})
	d <- merge(d, do.call(rbind, xy), by="record_id")

	d <- data.frame(
		record_id = d$record_id,
		trial_id = as.character(d$id),
		hhid = ifelse(is.na(d$codagricultor), paste0("site_", d$id), d$codagricultor),
		country = "Ecuador",
		adm1 = d$provincia,
		adm2 = carobiner::replace_values(d$canton, c("Pujili", "Saquisili", "Pillaro"), c("Pujilí", "Saquisilí", "Santiago de Pillaro")),
		location = carobiner::fix_name(gsub("\"", "", d$localidad), "title"),
		longitude = d$longitude,
		latitude = d$latitude,
		elevation = d$altitud,
		geo_from_source = TRUE,
		geo_source = as.character(NA),
		station_name = d$localidad_t,
		crop = "potato",
		planting_date = d$planting_date,
		on_farm = TRUE,
		is_survey = TRUE
	)

	installed <- r1[!is.na(r1$finstalacion), c("id", "finstalacion")]
	installed$pheromone_date <- as.character(as.Date(installed$finstalacion, "%d-%m-%Y"))
	installed$finstalacion <- NULL

	traps <- expand.grid(
		species = c("nts", "nst", "npo"),
		trap = c("c1", "c2", "alm"),
		stringsAsFactors = FALSE
	)
	traps$pest_species <- c(nts="Tecia solanivora", nst="Symmetrischema tangolias", npo="Phthorimaea operculella")[traps$species]
	traps$trap_place <- c(c1="field 1", c2="field 2", alm="potato store")[traps$trap]

	long <- lapply(1:nrow(traps), \(i) {
		data.frame(
			record_id = r1$record_id,
			id = r1$id,
			order = as.integer(r1$nevaluacion),
			date = as.character(as.Date(r1$fevaluacion, "%d-%m-%Y")),
			trap_place = traps$trap_place[i],
			trap_days = r1$devaluacion...15,
			pest_species = traps$pest_species[i],
			pest_incidence = as.integer(r1[[paste(traps$species[i], traps$trap[i], sep="_")]])
		)
	})
	long <- do.call(rbind, long)
	long <- long[!is.na(long$pest_incidence), ]
	long <- merge(long, installed, by="id", all.x=TRUE)
	long$id <- NULL

	r2$humedad[which(r2$humedad <= 1)] <- NA
	r2$date <- as.character(as.Date(r2$fecha_t, "%d-%m-%Y"))
	by <- list(station_name=r2$localidad_t, date=r2$date)
	wth <- aggregate(list(temp=r2$temperatura, rhum=r2$humedad), by, mean, na.rm=TRUE)
	wth$tmin <- aggregate(r2$temperatura, by, min, na.rm=TRUE)$x
	wth$tmax <- aggregate(r2$temperatura, by, max, na.rm=TRUE)$x
	wth$rhum[is.nan(wth$rhum)] <- NA
	stations <- aggregate(d[, c("longitude", "latitude", "elevation")], d["station_name"], mean)
	wth <- merge(wth, stations, by="station_name")
	wth$country <- "Ecuador"
	wth$geo_from_source <- FALSE
	wth$geo_uncertainty <- 10000
	wth$geo_source <- "mean location of the trapping sites"

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
