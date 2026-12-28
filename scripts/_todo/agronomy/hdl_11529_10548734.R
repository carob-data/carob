# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
wheat experiment with increasing rates of nitrogen to develop a calibration for the GreenSeeker in Guanajuato.

This experiments were established with different rates of nitrogen in order to generate a wide range of values for NDVI and grain yield in order to develop a calibration model for the GreenSeeker in Guanajuato.
"

issues <- "
	'Plants/m2' at harvest (4 to 23 in 2009-2010) is much too low for wheat and was left out.
	Pénjamo 2009-2010: one yield (14.2 t/ha, with 240 kg N/ha) is more than twice that of the other two replicates.
	Celaya and Salamanca 2011-2012: yields vary much between replicates (e.g. 1.7 and 11.5 t/ha in Salamanca).
	Variety, tillage and seed rate are not reported for 2011-2012.
	It is not reported if P and K were applied, nor if there were more irrigations after the first one.
	Except for the two trials on the experimental station in Celaya, it is not reported if the trials were on farm.
"

notes <- "
	The coordinates in the source are whole degrees (20, 101) and were not used.
	Coordinates are for the municipality or its main town; geo_uncertainty is from the borders in GADM 4.1.
	'Municipality' and 'Locality' are switched in the source for 2009-2010 and for the Celaya station.
	Pastor Ortiz and Huipana (José Sixto Verduzco) are in Michoacán, not in Guanajuato.
	The irrigation date is that of the 'preplanting/sowing irrigation'; it is mostly after the planting date.
	irrigation_method and raised beds are from 'planting method' (basin irrigation, corrugations, bed).
	sampled_plot_area is 'Plot size/m2', described as the harvested area.
	Harvest dates that increase by one day per row are a typing error; the first date was used (2 trials).
	Labor de Reyes: the second NDVI date (2013-02-12 to 2013-03-01) has the same error; 2013-02-12 was used.
	Celaya 2011-2012: the NDVI date 2016-03-07 is 2012-03-07.
	Santiaguillo 2012-2013 had frost damage; yields are low.
	The N product is not reported; it is 'unknown' in fertilizer_type.
	'Conservation' tillage is coded as minimum tillage and 'direct planting' as none.
	MISSING: harvest_date (partly), P_fertilizer, K_fertilizer.
	NOT PROCESSED: algorithm Wheat-Guanajuato.xlsx (derived from these data).
"

	uri <- "hdl:11529/10548734"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "GreenSeeker",
		design = NA,
		data_type = "experiment",
		treatment_vars = "N_fertilizer",
		response_vars = "yield;NDVI",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "GreenSeeker Guanajuato2009-2013.xlsx"]
	r1 <- carobiner::read.excel.hdr(f, sheet="2009-2010", hdr=1, skip=2, na=c("", "-"))
	r2 <- carobiner::read.excel.hdr(f, sheet="2010-2011", hdr=1, skip=2, na=c("", "-"))
	r3 <- carobiner::read.excel.hdr(f, sheet="2011-2012", hdr=1, skip=2, na=c("", "-"))
	r4 <- carobiner::read.excel.hdr(f, sheet="2012-2013", hdr=1, skip=2, na=c("", "-"))

	d1 <- data.frame(
		record_id = 1:105,
		season = "2009-2010",
		# municipality and locality are switched, except for "Pénjamo, Pénjamo"
		location = r1$Locality,
		site = r1$Municipality,
		planting_date = as.character(as.Date(r1$Planting.Date)),
		harvest_date = as.character(as.Date(r1$Harvest.date)),
		irrigation_dates = as.character(as.Date(r1$Prepalanting.sowing.irrigation)),
		tillage = r1$Tillage,
		variety = r1$Hibrid,
		planting = r1$planting.method,
		seed_rate = r1$planting.density.Kg.ha,
		N_fertilizer = as.numeric(gsub("N", "", r1$N.at.Planting.kg.ha)),
		rep = r1$REP,
		yield = r1$Yield.at.12pct.hum.kg.ha,
		yield_moisture = 12
	)

	d2 <- data.frame(
		record_id = 106:249,
		season = "2010-2011",
		location = r2$Municipality,
		site = r2$Locality,
		planting_date = as.character(as.Date(r2$Planting.Date)),
		emergence_date = as.character(as.Date(r2$Emerge.date)),
		harvest_date = as.character(as.Date(r2$Harvest.date)),
		irrigation_dates = as.character(as.Date(r2$Prepalanting.sowing.irrigation)),
		tillage = r2$Tillage,
		variety = r2$Hibrid,
		planting = r2$planting.method,
		seed_rate = r2$planting.density.Kg.ha,
		N_fertilizer = as.numeric(gsub("N", "", r2$N.at.Planting.kg.ha)),
		rep = r2$REP,
		sampled_plot_area = r2$Plot.size.m2,
		yield = r2$Yield.at.12pct.hum,
		yield_moisture = 12
	)
	# the date increases by one day per row
	d2$harvest_date[d2$site == "Tepetate de Negrete"] <- "2011-04-28"
	d2$harvest_date[d2$site == "Zempoala"] <- "2011-05-13"

	d3 <- data.frame(
		record_id = 250:321,
		season = "2011-2012",
		location = r3$Municipality,
		site = r3$Locality,
		planting_date = as.character(as.Date(r3$Planting.Date)),
		irrigation_dates = as.character(as.Date(r3$Prepalanting.sowing.irrigation)),
		N_fertilizer = r3$N.at.Planting.kg.ha,
		rep = r3$REP,
		sampled_plot_area = r3$Plot.size.m2,
		yield = r3$Yield.at.12pct.hum,
		yield_moisture = 12
	)

	d4 <- data.frame(
		record_id = 322:375,
		season = "2012-2013",
		location = r4$Municipality,
		site = r4$Locality,
		planting_date = as.character(as.Date(r4$Planting.Date)),
		emergence_date = as.character(as.Date(r4$Emerge.date)),
		irrigation_dates = as.character(as.Date(r4$Prepalanting.sowing.irrigation)),
		tillage = r4$Tillage,
		variety = r4$Hibrid,
		planting = r4$planting.method,
		seed_rate = r4$planting.density.Kg.ha,
		N_fertilizer = r4$N.at.Planting.kg.ha,
		rep = r4$REP,
		sampled_plot_area = r4$Plot.size.m2,
		yield = r4$Yield.at.14pct.hum,
		yield_moisture = 14,
		season_constraint = tolower(r4$Comments)
	)

	d <- carobiner::bindr(d1, d2, d3, d4)

	# the station (INIFAP) in Celaya is under municipality in 2011-2012 and 2012-2013
	i <- d$location %in% c("Campo experimental", "CEBAJ")
	d$location[i] <- "Celaya"
	d$site[i | d$site %in% "Campo experimental"] <- "Campo Experimental Bajío"
	d$on_farm <- ifelse(d$site %in% "Campo Experimental Bajío", FALSE, NA)
	d$site[d$site %in% d$location] <- NA
	d$site <- carobiner::replace_values(d$site, "El Chelin", "El Chelín")
	d$location <- carobiner::replace_values(d$location,
		c("Acambaro", "Penjamo", "Jose Sixto Verduzco"),
		c("Acámbaro", "Pénjamo", "José Sixto Verduzco")
	)

	loc <- data.frame(
		location = c("Pastor Ortiz", "José Sixto Verduzco", "Manuel Doblado", "Pénjamo", "Celaya", "Valle de Santiago", "Acámbaro", "Salamanca", "Jaral del Progreso"),
		adm1 = c("Michoacán", "Michoacán", "Guanajuato", "Guanajuato", "Guanajuato", "Guanajuato", "Guanajuato", "Guanajuato", "Guanajuato"),
		adm2 = c("José Sixto Verduzco", "José Sixto Verduzco", "Manuel Doblado", "Pénjamo", "Celaya", "Valle de Santiago", "Acámbaro", "Salamanca", "Jaral del Progreso"),
		longitude = c(-101.595, -101.595, -101.953, -101.722, -100.816, -101.192, -100.722, -101.196, -101.062),
		latitude = c(20.297, 20.297, 20.729, 20.431, 20.523, 20.393, 20.036, 20.574, 20.373),
		geo_uncertainty = c(17000, 17000, 29000, 40000, 25000, 31000, 31000, 35000, 12000),
		geo_from_source = FALSE,
		geo_source = "LLM memory"
	)
	stopifnot(d$location %in% loc$location)
	d <- merge(d, loc, by="location")
	d <- d[order(d$record_id), ]

	d$trial_id <- paste0(d$location, ifelse(is.na(d$site), "", paste0(", ", d$site)), " ", d$season)
	d$season <- NULL
	d$treatment <- paste0("N", d$N_fertilizer)
	d$plot_id <- paste(d$rep, d$treatment, sep="-")
	d$rep <- as.integer(d$rep)

	d$country <- "Mexico"
	d$crop <- "wheat"
	d$is_survey <- FALSE
	d$yield_part <- "grain"
	d$irrigated <- TRUE
	d$irrigation_method <- carobiner::replace_values(d$planting,
		c("Basin irrigation", "Corrugations", "Corrugado", "Bed"),
		c("basin", "furrow", "furrow", "furrow")
	)
	d$land_prep_method <- carobiner::replace_values(d$tillage,
		c("Conventional", "Conservation", "Direct planting"),
		c("conventional", "minimum tillage", "none")
	)
	i <- d$planting %in% "Bed"
	d$land_prep_method[i] <- paste0(d$land_prep_method[i], ";raised beds")
	d$planting <- d$tillage <- NULL
	d$variety <- carobiner::replace_values(d$variety, "Cortazár", "Cortazar")

	# "N at Planting"
	d$N_splits <- as.integer(d$N_fertilizer > 0)
	d$fertilizer_type <- ifelse(d$N_fertilizer > 0, "unknown", NA)

	# NDVI in long format; the date, NDVI and growth stage are in sets of three columns
	to_long <- function(r, record_id) {
		n <- length(grep("^NDVI", names(r)))
		data.frame(
			record_id = rep(record_id, n),
			date = as.character(as.Date(do.call(c, as.list(r[, grep("_Date$", names(r))])))),
			growth_stage = tolower(trimws(unlist(r[, grep("^Phenology", names(r))], use.names=FALSE))),
			NDVI = unlist(r[, grep("^NDVI", names(r))], use.names=FALSE)
		)
	}
	dlong <- rbind(to_long(r1, d1$record_id), to_long(r2, d2$record_id), to_long(r3, d3$record_id), to_long(r4, d4$record_id))
	dlong <- dlong[!is.na(dlong$NDVI), ]
	dlong$date[dlong$date == "2016-03-07"] <- "2012-03-07"
	# Labor de Reyes: the date of the second reading increases by one day per row
	i <- dlong$record_id %in% d$record_id[d$site %in% "Labor de Reyes"] & dlong$date > "2013-02-06" & dlong$date < "2013-03-16" & dlong$date != "2013-02-23"
	dlong$date[i] <- "2013-02-12"
	dlong$growth_stage <- gsub(" stages", "", dlong$growth_stage)
	dlong$growth_stage <- gsub(" *- *", " - ", gsub("grano lechozo", "milk development", dlong$growth_stage))

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
