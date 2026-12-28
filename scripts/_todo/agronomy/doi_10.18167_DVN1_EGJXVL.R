# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Data for 'Beyond climate change: the role of integrated soil fertility management for sustaining future maize yield in sub-Saharan Africa'

The dataset contains 15 soil crop model i) input and outputs on long-term experimental data on maize growth and soil organic carbon and ii) climate change and integrated soil fertility management simulation outputs at four sites in sub-Saharan Africa (2026)
"

issues <- "
	Murewa: yield is missing for two treatments (+C+N in 2006/07 and -C+N in 2007/08).
	Machanga: the yields of the first season (2002) are 1.1 to 1.6 times the means of the plots in doi:10.25502/be9y-xh75/d. All others are the same.
	The number of replicates is not reported; the yields are treatment means.
"

notes <- "
	Four long-term trials: Murewa (Zimbabwe), Gagnoa (Ivory Coast), Embu and Machanga (Kenya). Yields are dry matter.
	duplicate_of: the yields of Gagnoa (84 records) are the treatment means of plots in doi:10.18167/DVN1/MHLKKW, multiplied with 0.85 (maize) or 0.875 (soybean).
	duplicate_of: the yields of Embu and Machanga (220 records) are the treatment means of plots in doi:10.25502/be9y-xh75/d. There, the year of the short rains is the year of harvest.
	REMOVED: Embu, first season of 2014 (4 records), without a yield and not in be9y-xh75/d. The yield of the first season of 2002 in Embu is only in be9y-xh75/d.
	The fertilizer products for Embu and Machanga are from be9y-xh75/d; the product with P and K in Gagnoa is not known.
	The amount of manure in Embu and Machanga is dry matter (14 t/ha); it is 4 t C/ha in be9y-xh75/d.
	Murewa: no crop was sown in 2005/06 and 2008/09, because of logistic problems.
	Murewa: the first soil preparation was ploughing (20 cm), the second was hand hoeing (10 cm) on the day before planting.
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
		related_to = "overlaps:doi_10.18167_DVN1_MHLKKW;overlaps:doi_10.25502_be9y-xh75_d",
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
	f9 <- ff[basename(ff) %in% c("ZIMU.txt", "ICGA.txt", "KEEM.txt", "KEMA.txt")]
	f10 <- ff[basename(ff) == "crop_sequence.csv"]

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
	r9 <- lapply(f9, \(f) data.frame(site_code=gsub(".txt", "", basename(f)), read.table(f, skip=4, col.names=c("year", "doy", "srad", "tmax", "tmin", "rhum", "prec", "wspd"))))
	r9 <- do.call(rbind, r9)
	r10 <- read.csv(f10)

	# no yields, and not in be9y-xh75_d
	r1 <- r1[r1$id_season != "KEEM_2014_1", ]

	site <- data.frame(
		site_code = c("ZIMU", "ICGA", "KEEM", "KEMA"),
		country = c("Zimbabwe", "Côte d'Ivoire", "Kenya", "Kenya"),
		location = c("Murewa", "Gagnoa", "Embu", "Machanga"),
		longitude = c(31.56644, -5.93, 37.44999, 37.6666),
		latitude = c(-17.80707, 6.13, -0.49983, -0.7831),
		geo_from_source = TRUE,
		elevation = c(1262, 213, 1380, 1022),
		soil_type = c("Lixisol", "Alfisol", "Humic Nitisol", "Ferralic Arenosol"),
		soil_texture = c("sand", "sandy clay loam", "clay", "sand")
	)

	d1 <- data.frame(
		trial_id = r1$id_season,
		site_code = substr(r1$id_season, 1, 4),
		treatment = r1$id_treatment,
		yield = r1$Yield * 1000
	)

	trts <- c("C0N0"="-C-N", "C0N1"="-C+N", "C1N0"="+C-N", "C1N1"="+C+N")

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
	d5$fertilizer_date <- gsub(";NA|NA;", "", d5$fertilizer_date)
	d5$fertilizer_used <- (d5$N_fertilizer + d5$P_fertilizer + d5$K_fertilizer) > 0
	d5$fertilizer_date[!d5$fertilizer_used] <- NA
	# Murewa received super-phosphate at planting and two top-dressings of ammonium nitrate
	pk <- c(ZIMU="SSP", ICGA="unknown", KEEM="TSP;KCl", KEMA="TSP;KCl")[substr(d5$trial_id, 1, 4)]
	n <- c(ZIMU="AN", ICGA="urea", KEEM="CAN", KEMA="CAN")[substr(d5$trial_id, 1, 4)]
	d5$fertilizer_type <- paste(ifelse(d5$P_fertilizer > 0, pk, "none"), ifelse(d5$N_fertilizer > 0, n, "none"), sep=";")
	d5$fertilizer_type <- gsub("none;(.)|;none$", "\\1", d5$fertilizer_type)

	d6 <- data.frame(
		trial_id = r6$id_season,
		treatment = trts[r6$id_treatment],
		OM_used = !is.na(r6$om_type),
		OM_type = ifelse(is.na(r6$om_type), "none", ifelse(r6$om_type == "manure", "farmyard manure", r6$om_type)),
		OM_date = as.character(as.Date(r6$omdate, "%m/%d/%Y")),
		# from t dry matter/ha
		OM_amount = r6$om_amount_DW * 1000,
		N_organic = r6$om_amount_DW * r6$om_n_conc * 10,
		P_organic = r6$om_amount_DW * r6$om_p_conc * 10,
		K_organic = r6$om_amount_DW * r6$om_k_conc * 10
	)
	d6[!d6$OM_used, c("OM_amount", "N_organic", "P_organic", "K_organic")] <- 0

	zim <- grepl("ZIMU", r7$id_season)
	tilled <- !is.na(r7$sprep)
	d7 <- data.frame(
		trial_id = r7$id_season,
		land_prep_method = ifelse(zim, "ploughing;hoeing", ifelse(grepl("ICGA", r7$id_season), "tillage", "hoeing")),
		land_prep_implement = ifelse(zim, "mouldboard plough;hoe", ifelse(grepl("ICGA", r7$id_season), "cultivator", "hoe")),
		land_prep_date = as.character(as.Date(r7$sprep, "%m/%d/%Y")),
		tillage_depth = r7$sprep_depth
	)
	d7$land_prep_date[zim] <- paste(d7$land_prep_date[zim], as.Date(r7$sprep2[zim], "%m/%d/%Y"), sep=";")
	# no soil preparation is reported for the other seasons
	d7[!tilled, c("land_prep_method", "land_prep_implement", "land_prep_date", "tillage_depth")] <- NA

	d8 <- data.frame(
		trial_id = r10$id_season,
		crop = r10$crop,
		previous_crop = ifelse(r10$id_site == c("", r10$id_site[-nrow(r10)]), c("", r10$crop[-nrow(r10)]), NA)
	)
	d8$previous_crop[d8$previous_crop == "fallow"] <- "none"

	d <- merge(d1, d3, by="trial_id", all.x=TRUE)
	d <- merge(d, d4, by=c("trial_id", "treatment"), all.x=TRUE)
	d <- merge(d, d5, by=c("trial_id", "treatment"), all.x=TRUE)
	d <- merge(d, d6, by=c("trial_id", "treatment"), all.x=TRUE)
	d <- merge(d, d7, by="trial_id", all.x=TRUE)

	d <- merge(d, d8, by="trial_id", all.x=TRUE)
	d <- merge(d, site, by="site_code", all.x=TRUE)
	d <- d[order(match(d$site_code, site$site_code), d$trial_id), ]
	# grassland or fallow before the first season in Murewa
	d$previous_crop[d$trial_id == "ZIMU_2002_1"] <- "none"

	d$yield_part <- ifelse(d$crop == "maize", "grain", "seed")
	d$yield_moisture <- 0
	d$irrigated <- FALSE
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$record_id <- 1:nrow(d)

	# found by comparing the yields with the means of the plots for each season and treatment
	d$duplicate_of <- c(ZIMU=NA, ICGA="doi_10.18167_DVN1_MHLKKW", KEEM="doi_10.25502_be9y-xh75_d", KEMA="doi_10.25502_be9y-xh75_d")[d$site_code]

	# soil carbon stock, at the start and at the harvest of some seasons; linked to the season with the nearest planting date
	soc <- data.frame(
		site_code = c("Zimbabwe"="ZIMU", "Côte d'Ivoire"="ICGA", "Kenya-Embu"="KEEM", "Kenya-Machanga"="KEMA")[r2$id_site],
		treatment = r2$id_treatment,
		date = r2$Date,
		depth_top = 0,
		depth_bottom = ifelse(grepl("Kenya", r2$id_site), 15, 20),
		# from t/ha
		soil_C_stock = r2$SOC * 100
	)
	soc$trial_id <- c("2002-11-01"="ZIMU_2002_1", "2005-04-23"="ZIMU_2004_1", "2007-05-01"="ZIMU_2006_1", "2011-05-17"="ZIMU_2010_1")[soc$date]
	soc$trial_id[soc$site_code != "ZIMU"] <- NA
	for (i in which(soc$site_code != "ZIMU")) {
		x <- d[d$site_code == soc$site_code[i], ]
		soc$trial_id[i] <- x$trial_id[which.min(abs(as.Date(x$planting_date) - as.Date(soc$date[i])))]
	}
	soc <- merge(soc, d[, c("trial_id", "treatment", "record_id")], by=c("trial_id", "treatment"))
	soc$trial_id <- soc$treatment <- soc$site_code <- NULL

	# soil profile at the start of the experiment
	r8 <- r8[order(r8$id_soil, r8$layer_base_depth), ]
	soil <- data.frame(
		trial_id = c(ZIMU="ZIMU_2002_1", ICGA="ICGA_1971_1", KEEM="KEEM_2002_1", KEMA="KEMA_2002_1")[r8$id_soil],
		depth_top = ave(r8$layer_base_depth, r8$id_soil, FUN=\(x) c(0, x[-length(x)])),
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

	d$site_code <- NULL

	i <- match(r9$site_code, site$site_code)
	wth <- data.frame(
		station_id = r9$site_code,
		country = site$country[i],
		location = site$location[i],
		longitude = site$longitude[i],
		latitude = site$latitude[i],
		geo_from_source = TRUE,
		elevation = site$elevation[i],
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
