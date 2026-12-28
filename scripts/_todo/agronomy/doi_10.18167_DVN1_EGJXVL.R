# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Data for 'Beyond climate change: the role of integrated soil fertility management for sustaining future maize yield in sub-Saharan Africa'

The dataset contains 15 soil crop model i) input and outputs on long-term experimental data on maize growth and soil organic carbon and ii) climate change and integrated soil fertility management simulation outputs at four sites in sub-Saharan Africa (2026)
"

issues <- "
	Yield is missing for two treatments (+C+N in 2006/07 and -C+N in 2007/08).
	The number of replicates is not reported; the yields are treatment means.
"

notes <- "
	Only the Murewa (Zimbabwe) trial is processed, because the observations of the other three sites are in other datasets.
	Gagnoa (Ivory Coast) is in doi:10.18167/DVN1/MHLKKW, by plot; these yields are 0.85 times the treatment means in that dataset.
	Embu and Machanga (Kenya) are in doi:10.25502/be9y-xh75/d, by plot; the treatment means are the same.
	No crop was sown in 2005/06 and 2008/09, because of logistic problems.
	The first soil preparation was ploughing (20 cm), the second was hand hoeing (10 cm) on the day before planting.
	NOT PROCESSED: model simulations and scenarios, van Genuchten soil hydraulic parameters, growing degree days.
"

	uri <- "doi:10.18167/DVN1/EGJXVL"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = "doi:10.1111/gcb.70720",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "N_fertilizer;P_fertilizer;OM_amount",
		response_vars = "yield;soil_C_stock",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "Trials_yield_observation.csv"]
	f2 <- ff[basename(ff) == "Trials_SOC_observations.csv"]
	f3 <- ff[basename(ff) == "planting.csv"]
	f4 <- ff[basename(ff) == "obs_phenology.csv"]
	f5 <- ff[basename(ff) == "mineral_fertilisation.csv"]
	f6 <- ff[basename(ff) == "organic_amendment.csv"]
	f7 <- ff[basename(ff) == "soil_preparation.csv"]
	f8 <- ff[basename(ff) == "soil_layers_characterisctics_corrected.xlsx"]
	f9 <- ff[basename(ff) == "ZIMU.txt"]

	# each line of the yield file is quoted as a whole; remove these quotes
	x1 <- iconv(readLines(f1), "latin1", "UTF-8")
	r1 <- read.csv(text=gsub('"', "", x1))
	r2 <- read.csv(f2, fileEncoding="latin1")
	r3 <- read.csv2(f3, dec=".", na.strings=c("", "na", "NA"))
	r4 <- read.csv2(f4, dec=".", na.strings=c("", "na", "NA"))
	r5 <- read.csv2(f5, dec=".", na.strings=c("", "na", "NA"))
	r6 <- read.csv2(f6, dec=".", na.strings=c("", "na", "NA"), fileEncoding="latin1")
	r7 <- read.csv(f7, na.strings=c("", "NA"))
	r8 <- carobiner::read.excel(f8, sheet="Feuil1")
	r9 <- read.table(f9, skip=4, col.names=c("year", "doy", "srad", "tmax", "tmin", "rhum", "prec", "wspd"))

	# only Murewa; see the notes
	r1 <- r1[grepl("ZIMU", r1$id_season), ]
	r2 <- r2[r2$id_site == "Zimbabwe", ]
	r8 <- r8[r8$id_soil == "ZIMU", ]

	d1 <- data.frame(
		trial_id = r1$id_season,
		treatment = r1$id_treatment,
		yield = r1$Yield * 1000
	)

	trts <- c("C0N0"="-C-N", "C0N1"="-C+N", "C1N1"="+C+N")

	d3 <- data.frame(
		trial_id = r3$id_season,
		variety = r3$cultivar,
		variety_type = r3$cul_note,
		planting_date = as.character(as.Date(r3$pdate, "%m/%d/%Y")),
		# from plants/m2
		plant_density = r3$plant_population * 10000,
		row_spacing = r3$row_spacing,
		planting_depth = r3$planting_depth
	)

	d4 <- data.frame(
		trial_id = r4$id_season,
		treatment = trts[r4$id_tratnt],
		harvest_date = as.character(as.Date(r4$harvest_date, "%m/%d/%Y"))
	)

	d5 <- data.frame(
		trial_id = r5$id_season,
		treatment = trts[r5$id_treatment],
		N_fertilizer = rowSums(r5[, c("fe_n1", "fe_n2", "fe_n3")], na.rm=TRUE),
		P_fertilizer = rowSums(r5[, c("fe_p1", "fe_p2", "fe_p3")], na.rm=TRUE),
		K_fertilizer = rowSums(r5[, c("fe_k1", "fe_k2", "fe_k3")], na.rm=TRUE),
		N_splits = as.integer(rowSums(r5[, c("fe_n1", "fe_n2", "fe_n3")] > 0, na.rm=TRUE)),
		fertilizer_date = paste(as.Date(r5$fedate1, "%m/%d/%Y"), as.Date(r5$fedate2, "%m/%d/%Y"), as.Date(r5$fedate3, "%m/%d/%Y"), sep=";")
	)
	d5$fertilizer_used <- d5$N_fertilizer > 0
	d5$fertilizer_date[!d5$fertilizer_used] <- NA
	# Murewa received super-phosphate at planting and two top-dressings of ammonium nitrate
	d5$fertilizer_type <- ifelse(d5$fertilizer_used, "SSP;AN", "none")

	d6 <- data.frame(
		trial_id = r6$id_season,
		treatment = trts[r6$id_treatment],
		OM_used = !is.na(r6$om_type),
		OM_type = ifelse(is.na(r6$om_type), "none", "farmyard manure"),
		OM_date = as.character(as.Date(r6$omdate, "%m/%d/%Y")),
		# from t dry matter/ha
		OM_amount = r6$om_amount_DW * 1000,
		N_organic = r6$om_amount_DW * r6$om_n_conc * 10,
		P_organic = r6$om_amount_DW * r6$om_p_conc * 10,
		K_organic = r6$om_amount_DW * r6$om_k_conc * 10
	)
	d6[!d6$OM_used, c("OM_amount", "N_organic", "P_organic", "K_organic")] <- 0

	d7 <- data.frame(
		trial_id = r7$id_season,
		land_prep_method = "ploughing;hoeing",
		land_prep_implement = "mouldboard plough;hoe",
		land_prep_date = paste(as.Date(r7$sprep, "%m/%d/%Y"), as.Date(r7$sprep2, "%m/%d/%Y"), sep=";"),
		tillage_depth = r7$sprep_depth
	)

	d <- merge(d1, d3, by="trial_id", all.x=TRUE)
	d <- merge(d, d4, by=c("trial_id", "treatment"), all.x=TRUE)
	d <- merge(d, d5, by=c("trial_id", "treatment"), all.x=TRUE)
	d <- merge(d, d6, by=c("trial_id", "treatment"), all.x=TRUE)
	d <- merge(d, d7, by="trial_id", all.x=TRUE)

	d$country <- "Zimbabwe"
	d$location <- "Murewa"
	d$longitude <- 31.56644
	d$latitude <- -17.80707
	d$geo_from_source <- TRUE
	d$elevation <- 1262
	d$soil_type <- "Lixisol"
	d$soil_texture <- "sand"

	d$crop <- "maize"
	# no crop was sown in 2005/06 and 2008/09
	d$previous_crop <- ifelse(d$trial_id %in% c("ZIMU_2003_1", "ZIMU_2004_1", "ZIMU_2007_1", "ZIMU_2010_1"), "maize", "none")
	d$yield_part <- "grain"
	d$yield_moisture <- 0
	d$irrigated <- FALSE
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$record_id <- 1:nrow(d)

	# soil carbon stock (0-20 cm), at the start and at the harvest of three seasons
	soc <- data.frame(
		treatment = r2$id_treatment,
		date = r2$Date,
		depth_top = 0,
		depth_bottom = 20,
		# from t/ha
		soil_C_stock = r2$SOC * 100
	)
	soc$trial_id <- c("2002-11-01"="ZIMU_2002_1", "2005-04-23"="ZIMU_2004_1", "2007-05-01"="ZIMU_2006_1", "2011-05-17"="ZIMU_2010_1")[soc$date]
	soc <- merge(soc, d[, c("trial_id", "treatment", "record_id")], by=c("trial_id", "treatment"))
	soc$trial_id <- soc$treatment <- NULL

	# soil profile at the start of the experiment
	soil <- data.frame(
		trial_id = "ZIMU_2002_1",
		depth_top = r8$layer_base_depth - r8$layer_thickness,
		depth_bottom = r8$layer_base_depth,
		soil_bd = r8$bulk_density,
		soil_clay = as.numeric(r8$clay),
		soil_silt = r8$silt,
		soil_sand = r8$sand,
		soil_CEC = r8$cec,
		soil_P = r8[["P_extractable%"]],
		soil_K_exch = r8[["K_extractable%"]],
		soil_Ca_exch = r8[["Ca_extractable%"]],
		soil_pH = r8$pH_water,
		soil_SOC = r8[["organic_C%"]],
		# from %
		soil_N_total = r8[["organic_N%"]] * 10000,
		soil_FC = r8$drained_upper_limit,
		soil_PWP = r8$lower_limit
	)
	long <- carobiner::bindr(soc, soil)

	wth <- data.frame(
		station_id = "ZIMU",
		country = "Zimbabwe",
		location = "Murewa",
		longitude = 31.56644,
		latitude = -17.80707,
		geo_from_source = TRUE,
		elevation = 1262,
		date = as.character(as.Date(paste0(r9$year, "-01-01")) + r9$doy - 1),
		# from MJ/m2
		srad = r9$srad * 1000,
		tmax = r9$tmax,
		tmin = r9$tmin,
		rhum = r9$rhum,
		prec = r9$prec,
		wspd = r9$wspd
	)

	carobiner::write_files(path, meta, d, long=long, wth=wth, notes=notes, issues=issues)
}
