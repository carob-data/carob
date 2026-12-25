# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# origin_location: place where the accession was collected.
# origin_latitude: latitude of the collecting site (degrees).
# origin_longitude: longitude of the collecting site (degrees).
# origin_elevation: elevation of the collecting site (m).

carob_script <- function(path) {

"
Dataset for: Mass screening of sweetpotato germplasm for heat tolerance

This dataset presents the results of a screening for heat stress tolerance of 1973 sweetpotato accessions under field conditions in the coastal desert of Northern Peru (Piura). The experiment was laid out as an alpha lattice design with two replications in two consecutive seasons (2013-2014) characterized by hot and moderate temperatures representing a heat stress and a non-heat stress treatment. Yield performance metrics such as storage root yield, vine yield, total biomass yield, number of marketable roots, harvest index, dry matter content and  normalized difference vegetation index (NDVI) were recorded at harvest at 120 days after planting. The dataset includes selected morhological descriptors and passportdata elements  (elevation of germplasm collecting site, country of origin) originating from the database of CIP genebank . The original datasets of the screened accessions can be found at http://genebank.cipotato.org/gringlobal/search.aspx or https://www.genesys-pgr.org/. Climatic data were recorded (air temperature, air humidity, precipitation, solar radiation, and wind speed) every hour with a HOBObase weather station U30 4.0 (Onset Computer Corporation, MA, USA).
"

issues <- "
	Planting dates are not given; the heat-stress season has none, the other season only 2013.
	Values are means of two replicates, and the number of plots behind each mean is unknown.
	In about 55 rows dmy_storage or dmy_residue differs much from fresh yield times dry matter.
	Yields up to 134.6 t/ha and vines up to 385 t/ha are kept; plots were only 1.8 m2.
	One fibrous root value (400261, no stress, 120 days) is 26 kg per plot; kept.
	The methods of the paper could not be read; fertilizer and irrigation are not known.
"

notes <- "
	The harvest index in the data includes fibrous roots, so it is not a storage root index.
	Net plot area is 1.8 m2 (5 plants), derived from trw (kg/plot) and rytha (t/ha).
	The codebook says biom is kg/plot; the values are t/ha, including fibrous and pencil roots.
	Yield is set to zero where rytha is missing and no plant had storage roots (nopr is 0).
	Root size classes average only the replicates that have them, and often do not add up.
	yield_marketable and storage_density are only given where the classes add up to the total.
	Two rows without an accession number are dropped.
	LAI and canopy temperature were only measured in the heat-stress season, at 120 days.
	Hourly weather was summarized by day, for days with at least 23 observations.
	MISSING: harvest_date, irrigated, N_fertilizer, P_fertilizer, K_fertilizer.
	NOT PROCESSED: plot, column, block and replicate, because they are averages of two plots.
	NOT PROCESSED: harvest index, dry matter sample weights, and yield per plant.
	NOT PROCESSED: other canopy temperature statistics (minimum, maximum, median, standard deviation).
"

	uri <- "doi:10.21223/72U7NB"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		publication = "doi:10.1038/s41558-020-00924-4",
		project = NA,
		design = "alpha lattice, 2 replicates",
		data_type = "experiment",
		treatment_vars = "variety;stress;harvest_days",
		response_vars = "yield;yield_marketable;fwy_total;fwy_residue;dmy_storage;dmy_residue;NDVI;LAI;canopy_temperature",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "harvest_traits_mean_across_rep.csv"]
	f2 <- ff[basename(ff) == "harvest_canopy_traits_mean_across_rep.csv"]
	f3 <- ff[basename(ff) == "morph_data_biostat2.csv"]
	f4 <- ff[basename(ff) == "geographic_origin_accessions.csv"]
	f5 <- ff[basename(ff) == "Meteorol_data Piura.xlsb.xlsx"]

	# accession numbers have a decimal comma and must be read as text
	r1 <- utils::read.csv(f1, sep=";", dec=",", colClasses=c(CIPNumber="character"))
	r2 <- utils::read.csv(f2, sep=";", dec=",", colClasses=c(CIPNumber="character"))
	r3 <- utils::read.csv(f3, sep=";", colClasses=c(CIPNumber="character"))
	r4 <- utils::read.csv(f4, sep=";", dec=",", colClasses=c(CIP_number="character"), encoding="UTF-8", na.strings=c("NA", ""))
	# badly encoded Spanish characters
	r4$Location <- gsub("\u251c\u2592", "\u00f1", r4$Location)
	r4$Location <- gsub("\u251c\u2502", "\u00f3", r4$Location)
	r4$Location <- gsub("\u251c\u00a1", "\u00ed", r4$Location)
	r5 <- carobiner::read.excel(f5, fix_names=TRUE)

	# kg/plot to kg/ha
	plot_area <- 1.8
	kgha <- 10000 / plot_area

	d <- data.frame(
		crop = "sweetpotato",
		variety = gsub(",", ".", r1$CIPNumber),
		stress = ifelse(r1$treat == "HS", "heat", "none"),
		harvest_days = r1$dap,
		trial_id = paste0("Piura_", r1$treat),
		planting_date = ifelse(r1$treat == "HS", NA, "2013"),
		yield = r1$rytha * 1000,
		yield_moisture = 100 - r1$dm,
		fwy_total = r1$biom * 1000,
		fwy_residue = r1$fytha * 1000,
		fwy_roots = r1$frw * kgha,
		dmy_storage = r1$dmry * 1000,
		dmy_residue = r1$dmvy * 1000,
		NDVI = r1$ndvi,
		plant_density = r1$noph * kgha,
		plot_area = plot_area
	)

	# root size classes, if marketable and non-marketable roots add up to the total
	crw <- ifelse(is.na(r1$crw), 0, r1$crw)
	ncrw <- ifelse(is.na(r1$ncrw), 0, r1$ncrw)
	nocr <- ifelse(is.na(r1$nocr), 0, r1$nocr)
	nonc <- ifelse(is.na(r1$nonc), 0, r1$nonc)
	ok <- which(abs(crw + ncrw - r1$trw) < 0.02)
	d$yield_marketable <- NA
	d$yield_marketable[ok] <- crw[ok] * kgha
	d$storage_density <- NA
	d$storage_density[ok] <- (nocr[ok] + nonc[ok]) * kgha

	# no plant with storage roots: crop failure
	failed <- is.na(d$yield) & (r1$nopr %in% 0)
	d[failed, c("yield", "yield_marketable", "storage_density")] <- 0
	d <- d[!is.na(d$variety), ]

	canopy <- data.frame(
		variety = gsub(",", ".", r2$CIPNumber),
		stress = "heat",
		harvest_days = r2$dap,
		LAI = r2$LAI_sqm,
		canopy_temperature = r2$Mean_T
	)
	d <- merge(d, canopy, by=c("variety", "stress", "harvest_days"), all.x=TRUE)

	vtype <- data.frame(
		biostat = c("ImpVariety", "Landrace", "LandRace", "Bredline", "BredLine", "AdvBred", "Wild"),
		variety_type = c("improved", "landrace", "landrace", "breeding line", "breeding line", "advanced breeding line", "wild")
	)
	biostat <- data.frame(
		variety = gsub(",", ".", r3$CIPNumber),
		biostat = r3$biostat
	)
	biostat <- merge(biostat, vtype, by="biostat", all.x=TRUE)
	d <- merge(d, biostat[, c("variety", "variety_type")], by="variety", all.x=TRUE)

	origin <- data.frame(
		variety = gsub(",", ".", r4$CIP_number),
		variety_origin = r4$Country_Na,
		origin_location = r4$Location,
		origin_latitude = r4$Latitude_Y,
		origin_longitude = r4$Longitude_X,
		origin_elevation = r4$Elevation
	)
	d <- merge(d, origin, by="variety", all.x=TRUE)

	d$treatment <- paste(d$variety, ifelse(d$stress == "heat", "heat stress", "no heat stress"), d$harvest_days, "days")
	d$country <- "Peru"
	d$adm1 <- "Piura"
	d$location <- "Piura"
	d$latitude <- -5.1945
	d$longitude <- -80.6328
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 20000
	d$geo_source <- "LLM memory"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$yield_part <- "roots"

	# hourly weather. The column names include units and serial numbers of the sensors
	hourly <- data.frame(
		date = format(r5$Date.Time.GMT.05.00, "%Y-%m-%d", tz="UTC"),
		temp = r5[[grep("^Temp", names(r5))]],
		rhum = r5[[grep("^RH", names(r5))]],
		irad = r5[[grep("^Solar", names(r5))]],
		vpd = r5$VPD.kPa * 10   # kPa to hPa
	)
	wth <- stats::aggregate(cbind(temp, rhum, irad, vpd) ~ date, hourly, mean)
	tmin <- stats::aggregate(cbind(tmin = temp) ~ date, hourly, min)
	tmax <- stats::aggregate(cbind(tmax = temp) ~ date, hourly, max)
	nobs <- stats::aggregate(cbind(nobs = temp) ~ date, hourly, length)
	wth <- Reduce(function(x, y) merge(x, y, by="date"), list(wth, tmin, tmax, nobs))
	wth <- wth[wth$nobs >= 23, ]
	wth$nobs <- NULL
	wth$srad <- wth$irad * 86.4   # W/m2 to kJ/m2/day
	wth$irad <- NULL
	wth$country <- "Peru"
	wth$adm1 <- "Piura"
	wth$location <- "Piura"
	wth$latitude <- -5.1945
	wth$longitude <- -80.6328
	wth$geo_from_source <- FALSE

	carobiner::write_files(path, meta, d, wth=wth, issues=issues, notes=notes)
}
