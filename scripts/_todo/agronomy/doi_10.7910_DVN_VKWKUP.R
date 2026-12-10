# R script for "carob"

## NOTES
# Plot-level measured wheat observations (Bacanora vs DH) at Buenos Aires, Ciudad Obregon, and Valdivia.
# Grain yield is kg DM/ha. Irrigation events are labeled "Model_estimate_to_mitigate_water_stress"; irrigated=TRUE but amounts not used.
# Fertilizer N is urea-ammonium nitrate (FE010) summed from Fertilizer_events.
# Daily in-season crop observations (Obs_crop_daily_plots), soil profile layers (Soil_profile_layers), and initial soil conditions (Initial_condition_layers) are included in long; daily weather in wth.
# Simulations/model output folders and analysis R scripts were intentionally excluded.

## ISSUES
# Irrigation mm are modeled, not measured; irrigation_amount not mapped.
# P and K not in Fertilizer_events (N only); omitted.
# Some seasons have a single plot (means?) rather than three replicates.
# Weather station files have "use limited, no secondary distribution" notes; included as source weather.
# Plant and seed densities exceed terminag upper bounds (source up to 370 plants/m2 = 3.7M/ha); kept as reported.

## NEW VARIABLES
# dmy_spikes_: spike dry weight (kg DM/ha)
# cum_PAR_intercepted_: cumulative intercepted PAR (MJ/m2)
# fIPAR_noon_: fraction of PAR intercepted at noon (%)
# soil_VWC_sat_: saturated soil volumetric water content (cm3/cm3)
# soil_NH4_mass_: initial soil ammonium mass per layer (kg N/ha)
# soil_NO3_mass_: initial soil nitrate mass per layer (kg N/ha)

## NOT PROCESSED
# Simulated crop model outputs (29 wheat models in Step_1/Step_2, Dynamics_*, Summary_*, merged *, *CI*.txt) and R analysis scripts: modeled data, not field observations.
# CIM_AgMIP_Obs_crop_summary_means.txt, CIM_AgMIP_Obs_crop_daily_means.txt, CIM_AgMIP.xlsx, CIM_AgMIP.rar: treatment-mean summaries and archive copies redundant with plot-level files.
# CIM_AgMIP_Irrigation_events.txt: modeled irrigation depths.

carob_script <- function(path) {

"
Data from the AgMIP-Wheat high-yielding traits experiment for modeling potential production of wheat: field experiments and multi-model simulations

The dataset reported here was created to analyze the value of physiological traits identified by the International Wheat Yield Partnership (IWYP) to improve wheat potential in high-yielding environments. This dataset consists of 11 growing seasons at three high-yielding locations in Buenos Aires (Argentina), Ciudad Obregon (Mexico), and Valdivia (Chile) with the spring wheat cultivar Bacanora and a high-yielding genotype selected from a doubled haploid (DH) population developed from the cross between the Bacanora and Weebil cultivars from the International Maize and Wheat Improvement Center (CIMMYT). This dataset was used in the Agricultural Model Intercomparison and Improvement Project (AgMIP) Wheat Phase 4 to evaluate crop model performance when simulating high-yielding physiological traits and to determine the potential production of wheat using an ensemble of 29 wheat crop models. The field trials were managed for non-stress conditions with full irrigation, fertilizer application, and without biotic stress. Data include local daily weather, soil characteristics and initial soil conditions, cultivar information, and crop measurements (anthesis and maturity dates, total above-ground biomass, final grain yield, yield components, and photosynthetically active radiation interception). Simulations include both daily in-season and end-of-season results for 25 crop variables simulated by 29 wheat crop models. The R code and formatted data used for the statistical analyses are included.
"

	uri <- "doi:10.7910/DVN/VKWKUP"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT",
		publication = "doi:10.18174/odjar.v9i0.18573",
		project = "AgMIP-Wheat",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;N_fertilizer",
		response_vars = "yield;dmy_total",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "CIM_AgMIP_Obs_crop_summary_plots.txt"]
	f2 <- ff[basename(ff) == "CIM_AgMIP_Fields.txt"]
	f3 <- ff[basename(ff) == "CIM_AgMIP_Planting_events.txt"]
	f4 <- ff[basename(ff) == "CIM_AgMIP_Fertilizer_events.txt"]
	f5 <- ff[basename(ff) == "CIM_AgMIP_Weather_daily.txt"]
	f7 <- ff[basename(ff) == "CIM_AgMIP_Obs_crop_daily_plots.txt"]
	f8 <- ff[basename(ff) == "CIM_AgMIP_Soil_profile_layers.txt"]
	f9 <- ff[basename(ff) == "CIM_AgMIP_Initial_condition_layers.txt"]
	f10 <- ff[basename(ff) == "CIM_AgMIP_Treatments.txt"]

	r1 <- read.table(f1, header=TRUE, sep="\t", skip=2, check.names=FALSE)
	r2 <- read.table(f2, header=TRUE, sep="\t", skip=2, check.names=FALSE)
	r3 <- read.table(f3, header=TRUE, sep="\t", skip=2, check.names=FALSE)
	r4 <- read.table(f4, header=TRUE, sep="\t", skip=2, check.names=FALSE)

	# Seasonal N (kg/ha) from fertilizer events; same N for Bacanora and DH within a site-year
	nsum <- aggregate(list(N_fertilizer=as.numeric(r4$FEAMN)), list(EID=r4$EID), sum, na.rm=TRUE)

	g <- r2[match(r1$EID, r2$EID), ]
	p <- r3[match(r1$EID, r3$EID), ]
	n <- nsum$N_fertilizer[match(r1$EID, nsum$EID)]

	d <- data.frame(
		trial_id = r1$EID,
		plot_id = as.character(r1$PLTID),
		rep = as.integer(r1$RP),
		variety = r1$CUL_NAME,
		planting_date = as.character(r1$PDATE),
		emergence_date = as.character(r1$PLDAE),
		flowering_date = as.character(r1$ADAT),
		maturity_date = as.character(r1$MDAT),
		harvest_date = as.character(r1$HDATE),
		# mg/seed equals g per 1000 seeds
		seed_weight = as.numeric(r1$GWGM),
		plant_density = as.numeric(r1$PLPAE) * 10000,
		plant_height = as.numeric(r1$PHTM) * 100,
		yield = as.numeric(r1$GWAM),
		dmy_total = as.numeric(r1$CWAM),
		country = g$FL_LOC_1,
		location = gsub("_", " ", g$FL_NAME),
		latitude = as.numeric(g$FL_LAT),
		longitude = as.numeric(g$FL_LONG),
		elevation = as.numeric(g$FLELE),
		row_spacing = as.numeric(p$PLRS),
		seed_density = as.numeric(p$PLPOP) * 10000,
		N_fertilizer = n,
		crop = "wheat",
		yield_part = "grain",
		yield_moisture = 0,
		irrigated = TRUE,
		geo_from_source = TRUE,
		on_farm = FALSE,
		is_survey = FALSE
	)

	d$treatment <- d$variety

	# In-season plot observations, soil profiles, and initial soil conditions in long
	r7 <- read.table(f7, header=TRUE, sep="\t", skip=2, check.names=FALSE)
	r7 <- r7[r7$PLTID %in% d$plot_id, ]
	l_crop <- data.frame(
		trial_id = as.character(r7$EID),
		rep = as.integer(r7$RP),
		variety = as.character(r7$CUL_NAME),
		date = as.character(r7$DATE),
		dmy_total = as.numeric(r7$CWAD),
		LAI = as.numeric(r7$LAID),
		cum_PAR_intercepted_ = as.numeric(r7$PARI),
		fIPAR_noon_ = as.numeric(r7$LIPCN),
		dmy_stems = as.numeric(r7$SWAD),
		dmy_spikes_ = as.numeric(r7$SDWD)
	)
	keep_c <- rowSums(!is.na(l_crop[, -(1:4)])) > 0
	l_crop <- l_crop[keep_c, ]

	r10 <- read.table(f10, header=TRUE, sep="\t", skip=2, check.names=FALSE)
	es_map <- unique(r10[, c("EID", "SOIL_ID")])
	es_map <- es_map[es_map$EID %in% d$trial_id, ]
	r8 <- read.table(f8, header=TRUE, sep="\t", skip=2, check.names=FALSE)
	r8m <- merge(es_map, r8, by="SOIL_ID")
	l_soil <- data.frame(
		trial_id = as.character(r8m$EID),
		depth_top = as.numeric(r8m$SLLT),
		depth_bottom = as.numeric(r8m$SLLB),
		soil_VWC_sat_ = as.numeric(r8m$SLSAT),
		soil_FC = as.numeric(r8m$SLDUL),
		soil_PWP = as.numeric(r8m$SLLL),
		soil_bd = as.numeric(r8m$SLBDM),
		# % -> mg/kg
		soil_N = as.numeric(r8m$SLNI) * 10000,
		soil_Ksat = as.numeric(r8m$SKSAT),
		soil_SOC = as.numeric(r8m$SLOC),
		soil_clay = as.numeric(r8m$SLCLY),
		soil_silt = as.numeric(r8m$SLSIL),
		soil_sand = as.numeric(r8m$SLSND),
		soil_pH = as.numeric(r8m$SLPHW),
		soil_SOM = as.numeric(r8m$SLOMC)
	)

	r9 <- read.table(f9, header=TRUE, sep="\t", skip=2, check.names=FALSE)
	r9 <- r9[r9$EID %in% d$trial_id, ]
	l_init <- data.frame(
		trial_id = as.character(r9$EID),
		date = as.character(r9$ICDAT),
		depth_top = as.numeric(r9$ICTL),
		depth_bottom = as.numeric(r9$ICBL),
		soil_VWC = as.numeric(r9$ICH2O),
		soil_N_min_total = as.numeric(r9$ICN_TOT),
		soil_NH4_mass_ = as.numeric(r9$ICNH4M),
		soil_NO3_mass_ = as.numeric(r9$ICNO3M)
	)

	dlong <- carobiner::bindr(l_crop, l_soil, l_init)

	r5 <- read.table(f5, header=TRUE, sep="\t", skip=2, check.names=FALSE)
	# Weather file prefixes map to Fields coordinates
	loc <- ifelse(grepl("BUA", r5$WST_DATASET), "Buenos Aires",
		ifelse(grepl("CIO", r5$WST_DATASET), "Ciudad Obregon", "Valdivia"))
	wmeta <- data.frame(
		location = c("Buenos Aires", "Ciudad Obregon", "Valdivia"),
		country = c("Argentina", "Mexico", "Chile"),
		latitude = c(-34.60, 27.43, -39.80),
		longitude = c(-58.50, -109.92, -73.25),
		elevation = c(26, 38, 19)
	)
	wm <- wmeta[match(loc, wmeta$location), ]
	wth <- data.frame(
		country = wm$country,
		location = wm$location,
		longitude = wm$longitude,
		latitude = wm$latitude,
		elevation = wm$elevation,
		date = as.character(r5$W_DATE),
		# ICASA SRAD is MJ/m2/d -> terminag srad kJ/m2/d; VPRSD is kPa -> terminag vapr hPa
		srad = as.numeric(r5$SRAD) * 1000,
		tmax = as.numeric(r5$TMAX),
		tmin = as.numeric(r5$TMIN),
		prec = as.numeric(r5$RAIN),
		vapr = as.numeric(r5$VPRSD) * 10,
		# km/d to m/s
		wspd = as.numeric(r5$WIND) / 86.4
	)
	wth <- unique(wth)
	wth <- wth[!is.na(wth$date), ]

	carobiner::write_files(path, meta, d, long=dlong, wth=wth)
}
