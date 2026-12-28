# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# dmy_spikes: spike dry matter, including the grain (kg/ha)
# IPAR_cumulative: PAR intercepted by the crop since emergence (MJ/m2)
# IPAR_noon: fraction of the PAR intercepted at noon (%)

## NEW VALUES
# data_organization: "UBA" (Universidad de Buenos Aires), "UACH-CL" (Universidad Austral de Chile)


carob_script <- function(path) {

"
Data from the AgMIP-Wheat high-yielding traits experiment for modeling potential production of wheat: field experiments and multi-model simulations

The dataset reported here was created to analyze the value of physiological traits identified by the International Wheat Yield Partnership (IWYP) to improve wheat potential in high-yielding environments. This dataset consists of 11 growing seasons at three high-yielding locations in Buenos Aires (Argentina), Ciudad Obregon (Mexico), and Valdivia (Chile) with the spring wheat cultivar Bacanora and a high-yielding genotype selected from a doubled haploid (DH) population developed from the cross between the Bacanora and Weebil cultivars from the International Maize and Wheat Improvement Center (CIMMYT). This dataset was used in the Agricultural Model Intercomparison and Improvement Project (AgMIP) Wheat Phase 4 to evaluate crop model performance when simulating high-yielding physiological traits and to determine the potential production of wheat using an ensemble of 29 wheat crop models. The field trials were managed for non-stress conditions with full irrigation, fertilizer application, and without biotic stress. Data include local daily weather, soil characteristics and initial soil conditions, cultivar information, and crop measurements (anthesis and maturity dates, total above-ground biomass, final grain yield, yield components, and photosynthetically active radiation interception). Simulations include both daily in-season and end-of-season results for 25 crop variables simulated by 29 wheat crop models. The R code and formatted data used for the statistical analyses are included.
"

issues <- "
	The dataset license is CC0, but the files say 'use restricted according to IWYP CIMMYT agreement'.
	The weather files say 'use limited, no secondary distribution'.
	Ten variety by season combinations have one record; these are probably means over replicates.
	The soil profile for Ciudad Obregon is from a publication, that for Valdivia from USDA and a publication.
	Valdivia 2014: LAI of plot 1 goes from 3.3 to 6.2 to 1.8 within two weeks.
	Valdivia 2013: LAI (1.1 to 3.0) is low for yields of 10 to 14 t/ha.
"

notes <- "
	Trials with the variety Bacanora and the best doubled haploid (DH) line from Bacanora x Weebil at each location.
	The DH line differs by trial (file 'Genotypes'): DH93, DH34, DH18 and DH28; the data files only have 'DH'.
	Valdivia 2010 plots 3, 9 and 12 (DH18, the second best line) only have in-season data, and no yield.
	There are no data for Bacanora in Valdivia in 2010.
	Yield, biomass and seed weight are dry matter.
	Seed density is up to 370 per m2; that is a normal rate for wheat.
	The soil profile is repeated for each record of a location. soil_N_total is organic N.
	soil_FC and soil_PWP are in cm3/cm3; soil_SP is the saturated water content in % (volume).
	Soil organic matter is organic carbon x 1.72 and was left out.
	MISSING: P_fertilizer, K_fertilizer.
	NOT PROCESSED: irrigation events, initial soil water and N, and residue (estimates for the models).
	dmy_total (including at harvest) is in the long table.
	NOT PROCESSED: means over replicates.
	NOT PROCESSED: simulated data and R code.
"

	uri <- "doi:10.7910/DVN/VKWKUP"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT; UBA; UACH-CL",
		publication = "doi:10.18174/odjar.v9i0.18573",
		project = "AgMIP-Wheat;IWYP",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 90
	)

	# the third line has the (ICASA) variable names
	get_file <- function(name) {
		f <- ff[basename(ff) == paste0("CIM_AgMIP_", name, ".txt")]
		read.table(f, header=TRUE, sep="\t", skip=2, fileEncoding="latin1")
	}
	rcrop <- get_file("Obs_crop_summary_plots")
	rday <- get_file("Obs_crop_daily_plots")
	rplant <- get_file("Planting_events")
	rfert <- get_file("Fertilizer_events")
	rfield <- get_file("Fields")
	rtreat <- get_file("Treatments")
	rsoil <- get_file("Soil_profile_layers")
	rwth <- get_file("Weather_daily")

	dcrop <- data.frame(
		trial_id = rcrop$EID,
		PLTID = rcrop$PLTID,
		rep = rcrop$RP,
		plot = rcrop$PLOTno,
		variety = rcrop$CUL_NAME,
		flowering_date = rcrop$ADAT,
		maturity_date = rcrop$MDAT,
		harvest_date = rcrop$HDATE,
		yield = rcrop$GWAM,
		# mg per grain is g per 1000 grains
		seed_weight = rcrop$GWGM,
		grains_per_spike = rcrop$HnoUM,
		# per m2 to per ha
		head_density = rcrop$EnoAD * 10000,
		plant_density = rcrop$PLPAE * 10000,
		# m to cm
		plant_height = rcrop$PHTM * 100
	)
	# add the plots with only in-season data
	dday <- unique(data.frame(
		trial_id = rday$EID,
		PLTID = rday$PLTID,
		rep = rday$RP,
		plot = rday$PLOTno,
		variety = rday$CUL_NAME
	))
	d <- merge(dcrop, dday, by=names(dday), all=TRUE)

	dplant <- data.frame(
		trial_id = rplant$EID,
		planting_date = rplant$PDATE,
		emergence_date = rplant$APLDAE,
		seed_density = rplant$PLPOP * 10000,
		row_spacing = rplant$PLRS,
		# mm to cm
		planting_depth = rplant$PLDP / 10,
		plot_length = rplant$PLTLN,
		plot_width = rplant$PLTWI,
		land_prep_method = ifelse(rplant$PLLAY == "Raised_beds", "raised beds", NA)
	)
	d <- merge(d, dplant, by="trial_id", all.x=TRUE)

	dfert <- aggregate(cbind(N_fertilizer=FEAMN, N_splits=1L) ~ EID, rfert, sum)
	dates <- aggregate(cbind(fertilizer_date=FEDATE) ~ EID, rfert, paste, collapse=";")
	dfert <- merge(dfert, dates, by="EID")
	names(dfert)[1] <- "trial_id"
	d <- merge(d, dfert, by="trial_id", all.x=TRUE)
	d$fertilizer_type <- "UAN"

	dfield <- data.frame(
		trial_id = rfield$EID,
		country = rfield$FL_LOC_1,
		adm1 = gsub("_", " ", rfield$FL_LOC_2),
		location = gsub("_", " ", rfield$FL_NAME),
		site = gsub("_", " ", rfield$FL_NOTES),
		longitude = rfield$FL_LONG,
		latitude = rfield$FL_LAT,
		elevation = rfield$FLELE
	)
	d <- merge(d, dfield, by="trial_id", all.x=TRUE)

	# from file "Genotypes" and, for Valdivia 2010 plots 3, 9, and 12, file "Comments"
	dh <- data.frame(
		variety = "DH",
		trial_id = c("CIMBUA2009IWYPWHB", "CIMCIO2009IWYPWHB", "CIMVAL2008IWYPWHB", "CIMVAL2009IWYPWHB", "CIMVAL2010IWYPWHB"),
		line = c("DH93", "DH34", "DH18", "DH28", "DH28")
	)
	d <- merge(d, dh, by=c("variety", "trial_id"), all.x=TRUE)
	d$line[d$trial_id == "CIMVAL2010IWYPWHB" & d$plot %in% c(3, 9, 12)] <- "DH18"
	d$variety <- ifelse(is.na(d$line), d$variety, d$line)
	d$variety_pedigree <- ifelse(is.na(d$line), NA, "Bacanora x Weebil")
	d$treatment <- d$variety
	d$line <- NULL

	d <- d[order(d$trial_id, d$variety, d$rep), ]
	d$record_id <- 1:nrow(d)
	d$plot_id <- paste(d$variety, d$plot, d$rep, sep="-")
	d$plot <- NULL

	d$crop <- "wheat"
	d$yield_part <- "grain"
	d$yield_moisture <- 0
	d$irrigated <- TRUE
	d$geo_from_source <- TRUE
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	dcr <- data.frame(
		PLTID = rday$PLTID,
		date = rday$DATE,
		dmy_total = rday$CWAD,
		dmy_stems = rday$SWAD,
		dmy_spikes = rday$SDWD,
		LAI = rday$LAID,
		IPAR_cumulative = rday$PARI,
		IPAR_noon = rday$LIPCN
	)
	dcr <- merge(d[, c("record_id", "PLTID")], dcr, by="PLTID")
	dcr$PLTID <- d$PLTID <- NULL

	dsoil <- data.frame(
		SOIL_ID = rsoil$SOIL_ID,
		depth_top = rsoil$SLLT,
		depth_bottom = rsoil$SLLB,
		soil_SP = rsoil$SLSAT * 100,
		soil_FC = rsoil$SLDUL,
		soil_PWP = rsoil$SLLL,
		soil_Ksat = rsoil$SKSAT,
		soil_bd = rsoil$SLBDM,
		# % to mg/kg
		soil_N_total = rsoil$SLNI * 10000,
		soil_SOC = rsoil$SLOC,
		soil_clay = rsoil$SLCLY,
		soil_silt = rsoil$SLSIL,
		soil_sand = rsoil$SLSND,
		soil_pH = rsoil$SLPHW
	)
	soil_id <- unique(data.frame(trial_id = rtreat$EID, SOIL_ID = rtreat$SOIL_ID))
	soil_id <- merge(d[, c("record_id", "trial_id")], soil_id, by="trial_id")
	dsoil <- merge(soil_id, dsoil, by="SOIL_ID")
	dsoil$SOIL_ID <- dsoil$trial_id <- NULL

	dlong <- carobiner::bindr(dcr, dsoil)
	dlong <- dlong[order(dlong$record_id, dlong$date, dlong$depth_top), ]

	wth <- data.frame(
		location = c(BUA="Buenos Aires", CIO="Ciudad Obregon", VAL="Valdivia")[substr(rwth$WST_DATASET, 4, 6)],
		date = rwth$W_DATE,
		# MJ to kJ
		srad = rwth$SRAD * 1000,
		tmin = rwth$TMIN,
		tmax = rwth$TMAX,
		prec = rwth$RAIN,
		# kPa to hPa
		vapr = rwth$VPRSD * 10,
		# km/day to m/s
		wspd = rwth$WIND / 86.4,
		dewp = rwth$TDEW,
		rhum = rwth$RHAVD
	)
	dsite <- unique(dfield[, c("country", "location", "longitude", "latitude", "elevation")])
	wth <- merge(dsite, wth, by="location")

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues=issues, notes=notes)
}
