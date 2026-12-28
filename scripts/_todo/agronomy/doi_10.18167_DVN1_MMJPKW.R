# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# grain_number: grains per m2
# leaf_number: leaves on the main stem
# root_depth: maximum rooting depth, cm
# dmy_shoots: aboveground dry matter at the observation date (long table), kg/ha
# dmy_grain: grain dry matter at the observation date (long table), kg/ha
# dmy_shoots_sd, dmy_grain_sd, crop_N_sd, LAI_sd: standard deviations between replicates, in the unit of the variable


carob_script <- function(path) {

"
Data for 'The STICS intercrop model accurately reproduces interspecific interactions and yield in  semi-arid West African cereal-legume intercropping systems'

The dataset contains experimental data on cereal-legume intercropping from four sites in West Africa (two sites in Senegal, Mali and Burkina Faso) for crop modelling calibration and use. The dataset contains observed data on sorghum, millet, and cowpea in sole crop and intercrops, soil properties and observed soil water content, management data and weather data.
"

issues <- "
	yield_moisture = 0 is assumed: data are STICS inputs, in which grain yield is dry matter.
	Fertilizer types are STICS codes (urea, AN); the first dose was possibly NPK, so P and K are unknown.
	N'Tarla: grains per m2 are identical in 2017 and 2018, although yields differ.
	N'Tarla: grain N uptake (QNgrain) implies up to 30% N in the grain; not used.
	N'Tarla 2017, second sowing date: N was applied 13 days before sowing.
	Bambey: grain weight is higher than total biomass in some intercropped cowpea (n1_PL_F1_2018).
	Bambey n1_IR_F0_2019: biomass on 2019-10-15 (170 kg/ha) may be a typing error for 1700.
"

notes <- "
	Saria and Sob: means of 3 replicates. Bambey and N'Tarla: a single replicate.
	N of an intercropped plot is the sum of the N given to the cereal and to the cowpea, for both records.
	The management sheet repeats N and residue rows for each irrigation or N date; repeats are removed.
	Yield and dmy_total are the last observation of the season (harvest).
	Bambey n1_IR_F0_2019: two values in column CNplante are N uptake (kg/ha), as in the other plots; moved to crop_N.
	Clay, N and pH are for the topsoil only; field capacity and wilting point are estimated by pedotransfer functions.
	Missing: P_fertilizer, K_fertilizer, land preparation method.

	NOT PROCESSED: Soil: albedo, CsurNsol (model parameters).
	NOT PROCESSED: Crop management: orientrang, Crespc, CsurNres, Nminres, eaures, profres.
	NOT PROCESSED: Crop_and_soil_measurements: ilaxs, idrps, QNgrain, QNrac, QNrac_sd, CNgrain_sd.
	NOT PROCESSED: Weather: CO2_content.
"

	uri <- "doi:10.18167/DVN1/MMJPKW"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD; ISRA; IER; UJKZ",
		publication = "doi:10.1016/j.fcr.2026.110468",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "crop;variety;intercrops;planting_date;plant_density;N_fertilizer;irrigated",
		response_vars = "yield;dmy_total;crop_N;LAI;plant_height;soil_SWC",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "Database_DeFreitas_et_al_2026.xlsx"]

	# read as text because many columns are empty in the first 1000 rows
	r1 <- carobiner::read.excel(f, sheet="Experimental_unit")
	r2 <- carobiner::read.excel(f, sheet="Site_location")
	r3 <- carobiner::read.excel(f, sheet="Crop management", col_types="text") |> type.convert(as.is=TRUE)
	r4 <- carobiner::read.excel(f, sheet="Crop_and_soil_measurements", col_types="text") |> type.convert(as.is=TRUE)
	r5 <- carobiner::read.excel(f, sheet="Soil")
	r6 <- carobiner::read.excel(f, sheet="Weather", col_types="text") |> type.convert(as.is=TRUE)

	## d1: experimental units; one row per crop
	d1 <- data.frame(
		site = r1$site,
		treatment = r1$Experimental_unit,
		soil_name = r1$soil_name,
		management = tolower(r1$crop_management),   # e.g. "n1_PL_F1_2019" and "n1_Pl_F1_2019"
		year = as.integer(sub(".*_", "", r1$weather)),
		crop = sub("_.*", "", r1$crop_cultivar),
		variety = sub("^[^_]+_", "", r1$crop_cultivar),
		intercropped = r1$System == "Intercropping"
	)
	d1$crop[d1$crop == "millet"] <- "pearl millet"
	d1$variety[d1$variety == "beng_raaga"] <- "Beng Raaga"
	d1$variety[d1$variety == "baye_ngagne"] <- "Baye Ngagne"
	d1$variety[d1$variety == "58-74f"] <- "58-74F"
	d1$variety[d1$variety == "souna3"] <- "Souna 3"
	d1$variety[d1$variety == "sangaraka"] <- "Sangaraka"
	# plant_2 is the cowpea of an intercrop
	d1$plant <- ifelse(d1$intercropped & d1$crop == "cowpea", "plant_2", "plant_1")
	d1$intercrops <- "none"
	d1$intercrops[d1$plant == "plant_2"] <- ifelse(d1$site[d1$plant == "plant_2"] == "Senegal_Bambey", "pearl millet", "sorghum")
	d1$intercrops[d1$intercropped & d1$plant == "plant_1"] <- "cowpea"

	d2 <- data.frame(
		site = r2$site,
		country = c(Burkina="Burkina Faso", Mali="Mali", Senegal="Senegal")[sub("_.*", "", r2$site)],
		location = sub(".*_", "", r2$site),
		latitude = r2$latitude,
		longitude = r2$longitude,
		geo_from_source = TRUE
	)
	adm <- data.frame(
		site = c("Burkina_Saria", "Mali_Ntarla", "Senegal_Bambey", "Senegal_Sob"),
		adm1 = c("Centre-Ouest", "Sikasso", "Diourbel", "Fatick")
	)
	d2 <- merge(d2, adm, by="site")

	## d3: management, one row per crop
	d3 <- data.frame(
		management = tolower(r3$crop_management),
		planting_doy = r3$iplt0,
		planting_depth = r3$profsem,
		plant_density = r3$densitesem * 10000,
		row_spacing = r3$interrang * 100,
		land_prep_doy = r3$jultrav,
		tillage_depth = r3$proftrav,
		swc_depth = r3$profmes
	)
	d3 <- unique(d3)   # the sheet has a row for each irrigation, N or residue date

	# N applications; repeated for each irrigation date
	fert <- unique(data.frame(
		management = tolower(r3$crop_management),
		doy = r3$julapN,
		N = r3[[grep("^absolute_value", names(r3))]],
		type = c("AN", NA, "urea")[r3$engrais]
	))
	fert <- fert[!is.na(fert$N), ]
	# whole plot: sum of the two crops of an intercrop
	fert <- merge(fert, d1[, c("management", "site", "treatment", "year")], by="management")
	fert$date <- as.character(as.Date(paste0(fert$year, "-01-01")) + fert$doy - 1)
	fert <- fert[order(fert$date), ]
	d3n <- aggregate(N ~ site + treatment, data=fert, FUN=sum)
	names(d3n)[3] <- "N_fertilizer"
	d3t <- aggregate(cbind(fertilizer_date=date, fertilizer_type=type) ~ site + treatment, data=fert,
		FUN=\(i) paste(unique(i), collapse=";"))
	d3s <- aggregate(cbind(N_splits=date) ~ site + treatment, data=fert, FUN=\(i) length(unique(i)))

	irri <- unique(data.frame(management=tolower(r3$crop_management), doy=r3$julapI, irrigation_amount=r3$amount))
	irri <- irri[!is.na(irri$doy), ]
	d3i <- aggregate(irrigation_amount ~ management, data=irri, FUN=sum)
	irri$irrigation_number <- 1L
	d3i <- merge(d3i, aggregate(irrigation_number ~ management, data=irri, FUN=sum), by="management")

	# residues; repeated for each N date
	d3o <- unique(data.frame(management=tolower(r3$crop_management), OM_doy=r3$julres, OM_amount=r3$qres * 1000))
	d3o <- d3o[!is.na(d3o$OM_amount), ]

	## d4: harvest data, last observation of each crop
	r4$date <- as.Date(r4$Date, origin="1899-12-30")
	moved <- r4$site == "Senegal_Bambey" & !is.na(r4$CNplante)   # N uptake in the wrong column
	r4$QNplante[moved] <- r4$CNplante[moved]
	r4$CNplante[moved] <- NA
	r4 <- r4[order(r4$date), ]
	r4$grain_date <- ifelse(is.na(r4$mafruit), NA, as.character(r4$date))
	last <- function(i) { i <- i[!is.na(i)]; i[length(i)][1] }
	d4 <- aggregate(r4[, c("ilevs", "iflos", "imats", "irecs", "grain_date", "mafruit", "mafruit_sd", "masec_n", "chargefruit", "CNgrain")],
		by=list(site=r4$site, treatment=r4$Experimental_unit, plant=r4$Plant), FUN=last)

	d <- merge(d1, d2, by="site", all.x=TRUE)
	d <- merge(d, d3, by="management", all.x=TRUE)
	d <- merge(d, d3n, by=c("site", "treatment"), all.x=TRUE)
	d <- merge(d, d3t, by=c("site", "treatment"), all.x=TRUE)
	d <- merge(d, d3s, by=c("site", "treatment"), all.x=TRUE)
	d <- merge(d, d3i, by="management", all.x=TRUE)
	d <- merge(d, d3o, by="management", all.x=TRUE)
	d <- merge(d, d4, by=c("site", "treatment", "plant"), all.x=TRUE)
	d <- d[order(d$site, d$year, d$treatment, d$plant), ]
	d$record_id <- seq_len(nrow(d))
	d$trial_id <- paste(d$location, d$year, sep="_")
	d$plot_id <- paste(d$location, d$treatment, sep="_")

	d$fertilizer_used <- !is.na(d$N_fertilizer)
	d$N_splits[!d$fertilizer_used] <- 0L
	d$fertilizer_type[!d$fertilizer_used] <- "none"
	d$N_fertilizer[!d$fertilizer_used] <- 0
	d$irrigated <- !is.na(d$irrigation_amount)
	d$OM_used <- !is.na(d$OM_amount)
	d$OM_type <- ifelse(d$OM_used, "straw", "none")

	# day of the year to date
	day0 <- as.Date(paste0(d$year, "-01-01")) - 1
	d$OM_date <- as.character(day0 + d$OM_doy)
	d$land_prep_date <- as.character(day0 + d$land_prep_doy)
	d$planting_date <- as.character(day0 + d$planting_doy)
	d$emergence_date <- as.character(day0 + d$ilevs)
	d$flowering_date <- as.character(day0 + d$iflos)
	d$maturity_date <- as.character(day0 + d$imats)
	d$harvest_date <- as.character(day0 + d$irecs)
	d$harvest_date[is.na(d$harvest_date)] <- d$grain_date[is.na(d$harvest_date)]

	d$yield <- d$mafruit * 1000
	d$yield_part <- ifelse(d$crop == "cowpea", "seed", "grain")
	d$yield_moisture <- 0
	d$uncertainty <- d$mafruit_sd * 1000
	d$uncertainty_type <- ifelse(is.na(d$uncertainty), NA, "SD")
	d$dmy_total <- d$masec_n * 1000
	d$grain_number <- d$chargefruit
	d$grain_N <- d$CNgrain * 10
	d$station_id <- d$site
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	## long table: observations over time
	d5 <- data.frame(
		site = r4$site,
		treatment = r4$Experimental_unit,
		plant = r4$Plant,
		date = as.character(r4$date),
		plant_height = r4$hauteur * 100,
		LAI = r4$lai_n,
		LAI_sd = r4$lai_n_sd,
		dmy_shoots = r4$masec_n * 1000,
		dmy_shoots_sd = r4$masec_n_sd * 1000,
		dmy_grain = r4$mafruit * 1000,
		dmy_grain_sd = r4$mafruit_sd * 1000,
		dmy_stems = r4$matigestruc_kg_ha,
		dmy_leaves = r4$mafeuil_kg_ha,
		leaf_number = r4$nbfeuille,
		crop_N = r4$QNplante,
		crop_N_sd = r4$QNplante_sd,
		root_depth = r4$zrac,
		soil_SWC = r4$resmes
	)
	d5 <- d5[rowSums(!is.na(d5[, -(1:4)])) > 0, ]
	d5 <- merge(d[, c("site", "treatment", "plant", "record_id", "trial_id", "plot_id", "swc_depth")], d5, by=c("site", "treatment", "plant"))
	d5$depth_top <- ifelse(is.na(d5$soil_SWC), NA, 0)
	d5$depth_bottom <- ifelse(is.na(d5$soil_SWC), NA, d5$swc_depth)

	# soil profile of each plot, 5 layers
	r5 <- r5[order(r5$soil_name, r5$Soil_Layers), ]
	d6 <- data.frame(
		soil_name = r5$soil_name,
		depth_bottom = ave(r5$epc, r5$soil_name, FUN=cumsum),
		soil_bd = r5$DAF,
		soil_FC = r5$HCCF,
		soil_PWP = r5$HMINF,
		soil_clay = ifelse(r5$Soil_Layers == 1, r5$argi, NA),
		soil_N_total = ifelse(r5$Soil_Layers == 1, r5$norg * 10000, NA),
		soil_pH = ifelse(r5$Soil_Layers == 1, r5$pH, NA)
	)
	d6$depth_top <- d6$depth_bottom - r5$epc
	d6 <- merge(d[, c("soil_name", "record_id", "trial_id", "plot_id")], d6, by="soil_name")
	d6 <- d6[order(d6$record_id, d6$depth_top), ]

	long <- carobiner::bindr(d5, d6)
	long[, c("site", "treatment", "plant", "swc_depth", "soil_name")] <- NULL

	## weather
	wth <- data.frame(
		site = r6$site,
		station_id = r6$site,
		station_name = r6$name,
		date = paste(r6$year, r6$month, r6$day, sep="-") |> as.Date() |> as.character(),
		tmin = r6$minimum_temperature,
		tmax = r6$maximum_temperature,
		srad = r6$global_radiation * 1000,   # MJ to kJ
		prec = r6$rainfall,
		wspd = r6$wind,
		vapr = r6$vapour_pressure
	)
	wth <- merge(wth, d2, by="site")
	wth$site <- NULL

	d[, c("site", "management", "plant", "soil_name", "year", "planting_doy", "land_prep_doy", "swc_depth", "OM_doy",
		"ilevs", "iflos", "imats", "irecs", "grain_date", "mafruit", "mafruit_sd", "masec_n", "chargefruit", "CNgrain")] <- NULL

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
