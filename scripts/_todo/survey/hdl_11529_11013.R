# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# field_size_farmer: size of the field as estimated by the farmer, ha (as in hdl:11529/11154; field_size = measured with GPS here)
# grain_moisture: moisture of the grain sample, % (as in hdl:11529/11154)

carob_script <- function(path) {

"
TAMASA Ethiopia. Yield, soil and agronomy data from farmers' maize fields. 2016 Agronomy Panel Survey

Data from crop-cuts as part of the Agronomy Panel Survey (APS) implemented in Oromia in three Zones (East Wollega, West Showa and Jimma). The APS included 16 peasant associations and 76 communities across the western part of Ethiopia in 56 randomly selected 1 X 1 km areas from eight 10km x 10 km sampling grids. Replicated crop cuts were made on farmers maize fields and yield measured. Soil samples were also collected but have not been analysed yet.
"

issues <- "
	plant_density is from the number of 'stands' in 16 m2; it is not clear if that is plants or hills.
	The number of plants per hill (1 or 2) is not used in plant_density.
	The grain is 28 and 32% of the weight of the cobs in two samples (B4-1201, J1-6406); these were kept.
"

notes <- "
	d has the mean of the three quadrats of 16 m2; the long table has the quadrats (rep).
	The yield was computed again from the weights: cobs * grain fraction, at 12.5% moisture.
	In rows 502 to 1005 the total weight had the grain, not the cobs, of the sample (yield 2% too low).
	Nine quadrats have weights but had no yield (J3-6301, J3-9201, J3-9305); it was computed.
	There is no yield for J3-9202; the moisture was not measured.
	In three quadrats the grain is heavier than the cobs it is from (B4-4106, B3-2905); yield is NA.
	Two farms without a crop cut were removed (J3-6302, J3-9306).
	hhid is the key to merge with the household survey (hdl:11529/10548305), where the maize field is plot 1.
	hhid J1.4805 was changed to J1-4805, as in the survey (48 farms).
	Two hhid were used twice; one of each is now B4-4105 and B3-7602, as in the survey (same village).
	Dates that were read as month/day were corrected; one with the year 2006 is 2016.
	A distance between plants of 4 cm was set to NA; the stands do not agree with that.
	Coordinates are for the kebele, from the fertilizer trials of the same project (hdl:11529/10548239) where available.
	For other kebeles they are as in hdl:11529/10548305.
	NOT PROCESSED: barcodes of the grain and soil samples (there are no results).
	MISSING: planting date, variety and fertilizer (these are in hdl:11529/10548305).
"

	uri <- "hdl:11529/11013"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=3,
		project = "TAMASA",
		publication = NA,
		data_organization = "CIMMYT;EIAR",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		related_to = "survey:hdl_11529_10548305",
		carob_contributor = "Fredy Chimire",
		carob_date = "2023-08-17",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "TAMASA_ET_CC_2016F.xlsx"]
	r <- carobiner::read.excel(f, sheet="Revised_Data", na=c("", ".", "none"))

	# the farm is only given for the first of its three quadrats
	record <- cumsum(!is.na(r$`HH-ID`))
	h <- r[!is.na(r$`HH-ID`), ]

	kebeles <- c("Awaysebu"="Away Sobo", "Balawaji"="Bala Waji", "Bari Abo"="Bari Abo", "Cheka Dimtu"="Ceka Dimtu", "Cheka Dimtu"="Cheka dimtu",
		"Dambi Dima"="Denbi Dima", "Dechanedi"="Decha nedi", "Ongobo Bakanisa"="Dongobo Bakanisa", "Gambela Tare"="Gambela tare",
		"Goro Seden"="GoroSeden", "Gudina Walkite"="Gudina Welkite", "Ongobo Bakanisa"="Hongobo Bakamisa", "Lafteka"="Laftaka",
		"Oda Haro"="Oda haro", "Oda Haro"="odda haroo", "Omotocho"="Omo tocho", "Ongobo Bakanisa"="Ongobo Bekenisa", "Sombo Kejo"="Sabo Kejo",
		"Sombo Kejo"="Senbo Kejo", "Saden Kite"="Sadan Kite", "Saden Kite"="Sadan Qite", "Saden Kite"="Sandan Kite", "Saden Kite"="Seden Kite",
		"Soyoadami"="Sayo Adam", "Tarkanfata Gibe"="T/Gibe", "Tarkanfata Gibe"="Terkanfata gibe", "Tikur Balto"="Tikur",
		"Tikur Balto"="Tikur balto", "Tikur Balto"="Tikur Belto", "Tulu Sangota"="Tulu Sengota")

	d <- data.frame(
		record_id = 1:nrow(h),
		hhid = gsub(".", "-", h$`HH-ID`, fixed=TRUE),
		country = "Ethiopia",
		adm1 = "Oromia",
		adm2 = carobiner::replace_values(h$Zone, "West Shoa", "West Shewa"),
		adm3 = carobiner::replace_values(h$Districts, c("Bako", "B/Tibe", "Gobu sayo", "Omonada", "Sokoru"),
			c("Bako Tibe", "Bako Tibe", "Gobu Sayo", "Omo Nada", "Sekoru")),
		location = carobiner::replace_values(h$Kebele, kebeles, names(kebeles)),
		site = h$Community,
		is_survey = TRUE,
		on_farm = TRUE,
		crop_cut = TRUE,
		plot_area = 16, # m2
		field_size = as.numeric(h$`GPS Measured Area (ha)`),
		field_size_farmer = as.numeric(h$`Farmer Estimate Area (ha)`),
		crop = "maize",
		planting_date = "2016",
		row_spacing = as.numeric(h$`Row Distance (cm)`),
		plant_spacing = as.numeric(h$`Plant Distance (cm)`),
		yield_part = "grain",
		yield_moisture = 12.5
	)
	d$field_size_farmer[d$field_size_farmer == 0] <- NA
	d$plant_spacing[d$plant_spacing == 4] <- NA

	# codes that were used twice; the second farm is in the village of the code that is not used
	d$hhid[d$hhid == "B4-1405" & d$location == "Oda Haro"] <- "B4-4105"
	d$hhid[d$hhid == "B3-4602" & d$location == "Cheka Dimtu"] <- "B3-7602"
	d$trial_id <- d$hhid

	# days up to 12 were read by Excel as month/day
	i <- grepl("/", h$Date)
	date <- as.Date(h$Date, "%d/%m/%Y")
	date[!i] <- as.Date(format(as.Date(as.numeric(h$Date[!i]), origin="1899-12-30"), "%Y-%d-%m"))
	d$harvest_date <- gsub("^2006", "2016", as.character(date))

	## the quadrats; from 16 m2 to 1 ha
	cobs <- r$`Field weight of 3 cobs (kg)` + r$`Field weight of remaining cobs (kg)`
	fraction <- r$`Grain Weight of 3 cobs  (kg) (U)` / r$`Field weight of 3 cobs (kg)`
	moisture <- as.numeric(r$`Moisture Cont (%)`)
	dlong <- data.frame(
		record_id = record,
		rep = as.integer(r$`Quadrant no.`),
		plant_density = r$`Stands /16m2` * 625,
		cob_density = r$`Cob no /16m2` * 625,
		fwy_cobs = cobs * 625,
		shelling_percentage = fraction * 100,
		grain_moisture = moisture,
		yield = cobs * fraction * (100 - moisture) / 87.5 * 625
	)
	dlong <- dlong[!is.na(dlong$fwy_cobs), ]
	# grain that is heavier than the cobs
	bad <- dlong$shelling_percentage > 100
	dlong$yield[bad] <- NA
	dlong$shelling_percentage[bad] <- NA

	v <- c("plant_density", "cob_density", "fwy_cobs", "shelling_percentage", "grain_moisture", "yield")
	means <- aggregate(dlong[, v], dlong["record_id"], mean, na.rm=TRUE)
	means[is.na(means)] <- NA
	# farms without a crop cut are not in means
	d <- merge(d, means, by="record_id")

	## coordinates of the kebeles
	geo <- data.frame(
		adm3 = c("Bako Tibe", "Bako Tibe", "Bako Tibe", "Bako Tibe", "Bako Tibe", "Bako Tibe", "Gobu Sayo", "Gobu Sayo", "Gobu Sayo", "Kersa",
			"Omo Nada", "Omo Nada", "Sekoru", "Sekoru", "Tiro Afeta", "Tiro Afeta", "Bako Tibe", "Bako Tibe", "Kersa", "Omo Nada"),
		location = c("Dambi Dima", "Gudina Walkite", "Oda Haro", "Saden Kite", "Tarkanfata Gibe", "Tulu Sangota", "Gambela Tare", "Ongobo Bakanisa", "Sombo Kejo", "Tikur Balto",
			"Goro Seden", "Waktola", "Gudeta Bula", "Liben", "Babo", "Kejelo", "Bari Abo", "Cheka Dimtu", "Babo", "Soyoadami"),
		longitude = c(37.0876, 37.2355, 37.1937, 37.144, 37.1682, 37.1617, 36.9739, 36.9654, 37.0075, 37.0173, 37.2466, 37.2236, 37.3047, 37.35, 36.9739, 37.2337, 37.08, 37.0333, 37.0158, 37.194),
		latitude = c(9.1191, 9.021, 9.043, 9.0888, 9.0517, 9.0772, 9.07, 9.0746, 9.1111, 7.7179, 7.6964, 7.7246, 7.7304, 7.7507, 7.6848, 7.8311, 9.12, 9.0667, 7.7197, 7.726),
		geo_uncertainty = NA,
		geo_source = rep(c("median of the trials in hdl:11529/10548239", "Google Maps"), c(16, 4))
	)
	# the other kebeles have the centroid of the district
	centroid <- data.frame(
		adm3 = c("Kersa", "Omo Nada", "Sekoru", "Tiro Afeta", "Bako Tibe"),
		longitude = c(37.0021, 37.2238, 37.4460, 37.2628, 37.1510),
		latitude = c(7.7676, 7.5385, 8.0053, 7.9720, 9.0841),
		geo_uncertainty = c(25576, 29464, 44137, 25579, 18615),
		geo_source = "GADM 4.1, adm3"
	)
	other <- unique(d[, c("adm3", "location")])
	other <- other[!(paste(other$adm3, other$location) %in% paste(geo$adm3, geo$location)), ]
	geo <- rbind(geo, merge(other, centroid, by="adm3"))
	d <- merge(d, geo, by=c("adm3", "location"), all.x=TRUE)
	d$geo_from_source <- FALSE

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
