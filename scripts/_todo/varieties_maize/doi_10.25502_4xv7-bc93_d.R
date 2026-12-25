# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# leaf_senescence: leaf senescence score; high is more dead leaf area (1-10 under drought)

carob_script <- function(path) {

"
Regional trials of Striga resistant and drought tolerant maize hybrids conducted for eight years

Breeding for stress resilient maize varieties and hybrids
"

issues <- "
	Ile-Ife 2019: plant height is hardly above ear height, so one of the two is probably wrong.
	Dalabani was placed in Mali; three older IITA datasets in carob have it in Guinea.
	The position of Kalenda, Kashila, Kudu, Panda, Sabon Gari and Yamtake is uncertain; there are more places with these names.
	For Gambia and Zamfara only the country or state is known.
	Kadawa 2017: grain moisture at harvest is 0 for 32 plots.
	The paper does not say if P and K are given as oxides; P2O5 and K2O were assumed.
	Names are available for 44 of the 143 entries; the other entries have the entry number as variety.
"

notes <- "
	Four groups of trials: full irrigation, drought, Striga (infested and not infested) and rainfed trials in 11 countries.
	Trial management is from the paper (Menkir et al., 2022). Partners managed the rainfed trials; their fertilizer is not reported.
	Yields were adjusted to 15% moisture (paper).
	Drought: irrigation was stopped 35 days after planting.
	Striga: non-infested plots were treated with ethylene to clear the soil of Striga seed.
	Emerged Striga plants were counted per plot (7.5 m2) and are stored as weed_density.
	N, P and K: 30-60-60 at planting and 30 N later (Striga); 60-60-60 and 60 N later (Ikenne).
	Beni Suef (Egypt) is described as rainfed, but maize cannot grow there without irrigation; irrigated is TRUE.
	Plots without any observation were removed (194 rainfed plots and one pair of Striga plots).
	Liberia 2012 (six trials, 720 plots): yields changed to NA; a unit error is likely.
	The median was 650 kg/ha, about 10 g per ear, with normal plants and ears.
	Angwan Malami 2019, plots 135-146: yield 0 with normal plants and ears changed to NA.
	Values 0 and -9 for days to flowering, heights and scores changed to NA.
	Ear heights that are not below the plant height changed to NA.
	Ejiba 2014, plot 91: silking after 3 days changed to 61 (anthesis plus ASI).
	Striga trial Abuja 2019, plot 23: plant and ear height were swapped. Infested heights of plots 23 and 103 (80, 70 cm) changed to NA.
	Striga trial Abuja 2015: plant aspect (0 to 29) has another trait and was changed to NA.
	Full irrigation 2016, replication 1: husk scores above 5 are percentages and were changed to NA.
	Gandajika, Kalenda, Kashila and Nalweyo 2014: husk cover (up to 30) has counts, not scores; changed to NA.
	Gandajika, Kalenda and Kashila 2014: streak virus (up to 14) has counts, not scores; changed to NA.
	Harvested plants per plot (Kadawa 2017) are used for plant_density.
	MISSING: harvest_date.
	NOT PROCESSED: grain moisture and plant stand (Kadawa 2017).
"

	uri <- "doi:10.25502/4xv7-bc93/d"
	group <- "varieties_maize"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA;ABU;CSIR;IER;INRAB",
		publication = "doi:10.3389/fgene.2022.1023318",
		project = "Drought Tolerant Maize for Africa (DTMA); Stress Tolerant Maize for Africa (STMA)",
		design = "alpha lattice",
		data_type = "experiment",
		treatment_vars = "variety;striga_infected",
		response_vars = "yield;anthesis_days;silking_days;asi;plant_height;ear_height;plant_density;ears_plant;husk;aspect;ear_aspect;root_lodging;stalk_lodging;disease_severity;weed_severity;weed_density;leaf_senescence",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "m28fulli_irrigation-data.csv"]
	f2 <- ff[basename(ff) == "m28drought_stress-data.csv"]
	f3 <- ff[basename(ff) == "m28multiloc-data.csv"]
	f4 <- ff[basename(ff) == "m28multiloc-data-ii.csv"]
	f5 <- ff[basename(ff) == "m28striga-data.csv"]

	r1 <- read.csv(f1, na.strings=c("NA", "", "."))
	r1 <- r1[!is.na(r1$YEAR), ]
	r2 <- read.csv(f2, na.strings=c("NA", "", "."))
	r3 <- read.csv(f3, na.strings=c("NA", "", "."))
	r4 <- read.csv(f4, na.strings=c("NA", "", "."))
	r5 <- read.csv(f5, na.strings=c("NA", "", "."))

	# the first three files have the same variables
	agronomy <- function(r, block) {
		data.frame(
			planting_date = as.character(r$YEAR),
			rep = as.integer(r$REP),
			block_id = as.character(block),
			plot = r$PLOT,
			variety_code = as.character(r$ENTRY),
			yield = r$YIELD..kg.ha.,
			anthesis_days = r$Antheis.Day,
			silking_days = r$Silking.date,
			asi = r$ASI,
			plant_height = r$Plant.height,
			ear_height = r$Eear.height,
			ears_plant = r$Ears.per.plant,
			husk = r$Husk.cover,
			ear_aspect = r$Ear.aspect,
			aspect = r$Plant.aspect
		)
	}

	# full irrigation; the column without a name has the block number
	d1 <- agronomy(r1, r1$X)
	d1$trial_id <- paste0("Ikenne_WW_", r1$YEAR)
	d1$stress <- "none"
	d1$husk[d1$husk > 5] <- NA

	# drought
	d2 <- agronomy(r2, r2$BLK)
	d2$trial_id <- paste0("Ikenne_MDS_", r2$YEAR)
	d2$stress <- "drought"
	d2$leaf_senescence <- r2$Leaf.senescence

	d12 <- carobiner::bindr(d1, d2)
	d12$loc_code <- "IKENNE"
	d12$irrigated <- TRUE
	d12$irrigation_method <- "sprinkler"
	d12$plot_length <- 4
	d12$plant_spacing <- 25
	d12$N_fertilizer <- 120
	d12$herbicide_used <- TRUE
	d12$herbicide_product <- "paraquat dichloride;atrazine"
	d12$weeding_method <- "herbicide;manual"

	# rainfed trials
	d3 <- agronomy(r3, r3$BLK)
	d3$loc_code <- r3$LOC
	d3$trial_id <- paste("MET", r3$LOC, r3$YEAR, r3$ENV, sep="_")
	d3$streak <- r3$MSV
	d3$leaf_spot <- r3$Curvularia.leaf.spot

	i <- which(d3$loc_code == "AGWAN_MALAMI" & d3$planting_date == "2019" & d3$plot %in% 135:146)
	d3$yield[i] <- NA
	# yield is 0 but there are no other observations
	i <- which(d3$yield == 0 & is.na(d3$plant_height))
	d3$yield[i] <- NA

	i <- which(d3$loc_code == "EJIBA" & d3$plot == 91)
	d3$silking_days[i] <- 61
	i <- which(d3$anthesis_days == 0 | d3$silking_days == 0)
	d3$asi[i] <- NA
	for (v in c("anthesis_days", "silking_days", "plant_height", "ear_height", "ear_aspect", "aspect")) {
		d3[[v]][which(d3[[v]] <= 0)] <- NA
	}
	i <- d3$loc_code %in% c("GANDAJIKA", "KALENDA", "KASHILE")
	d3$streak[i] <- NA
	d3$husk[i | d3$loc_code == "NALWEYO"] <- NA

	i <- is.na(d3$yield) & is.na(d3$anthesis_days) & is.na(d3$plant_height) & is.na(d3$ears_plant) & is.na(d3$aspect) & is.na(d3$ear_aspect)
	d3 <- d3[!i, ]

	d4 <- data.frame(
		trial_id = paste("MET", r4$LOC, r4$YEAR, r4$ENV, sep="_"),
		loc_code = r4$LOC,
		planting_date = as.character(r4$YEAR),
		rep = as.integer(r4$REP),
		block_id = as.character(r4$BLK),
		plot = r4$PLOT,
		variety_code = as.character(r4$ENTRY),
		yield = r4$YIELD,
		anthesis_days = r4$AD,
		silking_days = r4$SD,
		asi = r4$ASI,
		plant_height = r4$PH,
		ear_height = r4$EH,
		ears_plant = r4$EPP,
		plant_density = r4$NP / 7.5 * 10000,
		root_lodging = as.character(r4$RL),
		stalk_lodging = as.character(r4$SL),
		husk = r4$HC,
		ear_aspect = r4$EA,
		aspect = r4$PA,
		senescence1 = r4$SENES1,
		senescence2 = r4$SENES2
	)
	d34 <- carobiner::bindr(d3, d4)
	d34$irrigated <- d34$loc_code == "BANI_SUEF"
	d34$plot_length <- 5
	d34$plant_spacing <- 50

	# Striga trials; one row in the file has an infested and a non-infested plot
	base <- data.frame(
		trial_id = paste("Striga", r5$LOC, r5$YEAR, r5$ENV, sep="_"),
		loc_code = r5$LOC,
		planting_date = as.character(r5$YEAR),
		rep = as.integer(r5$REP),
		variety_code = as.character(r5$ENTRY)
	)
	infested <- data.frame(base,
		plot = paste0(r5$PLOT, "_infested"),
		striga_infected = TRUE,
		stress = "striga",
		yield = r5$Yield.infested,
		anthesis_days = r5$Anthesis.days.infested,
		silking_days = r5$Silking.days.infested,
		asi = r5$ASI.Infested,
		plant_height = r5$Plant.height.infested,
		ears_plant = r5$Ears.per.plant.infested,
		ear_aspect = r5$Eear.aspect.infested,
		rating1 = r5$Striga.rating.8.WAP,
		rating2 = r5$Striga.rating.10.WAP,
		count1 = r5$Striga.count.8.WAP,
		count2 = r5$Striga.counet.10.WAP
	)
	i <- which(infested$silking_days == 0)
	infested$silking_days[i] <- NA
	infested$asi[i] <- NA
	i <- infested$trial_id == "Striga_ABUJA_2019_15" & infested$plot %in% c("23_infested", "103_infested")
	infested$plant_height[i] <- NA

	control <- data.frame(base,
		plot = paste0(r5$PLOT, "_control"),
		striga_infected = FALSE,
		stress = "none",
		yield = r5$Yield.non.infested,
		anthesis_days = r5$Anthesis.days.non.infested,
		silking_days = r5$Silking.days.non.infested,
		plant_height = r5$Plant.height.non.infested,
		ear_height = r5$Ear.height.non.infested,
		husk = r5$Husk.cover.non.infested,
		ear_aspect = r5$Eear.aspect.non.infested,
		aspect = r5$Plant.aspect.non.infested
	)
	control$aspect[control$trial_id == "Striga_ABUJA_2015_7"] <- NA
	i <- control$trial_id == "Striga_ABUJA_2019_15" & control$plot == "23_control"
	control$plant_height[i] <- 195
	control$ear_height[i] <- 100

	d5 <- carobiner::bindr(infested, control)
	# no observations; the yield is 0 and all days are 48
	d5 <- d5[!(d5$trial_id == "Striga_MOKWA_2019_16" & d5$plot %in% c("41_infested", "41_control")), ]
	d5$striga_trial <- TRUE
	d5$plot_length <- 5
	d5$plant_spacing <- 25
	d5$N_fertilizer <- 60
	d5$weeding_method <- "manual"

	d12$plot <- as.character(d12$plot)
	d34$plot <- as.character(d34$plot)
	d <- carobiner::bindr(d12, d34, d5)
	d$striga_trial[is.na(d$striga_trial)] <- FALSE
	d$striga_infected[is.na(d$striga_infected)] <- FALSE
	d$plot_id <- paste(d$trial_id, d$plot, sep="_")
	d$husk <- as.character(d$husk)
	d$ear_height[which(d$ear_height == 0 | d$ear_height >= d$plant_height)] <- NA

	# trials managed by IITA
	i <- !grepl("^MET", d$trial_id)
	d$on_farm <- ifelse(i, FALSE, NA)
	d$P_fertilizer <- ifelse(i, 60 / 2.29, NA)
	d$K_fertilizer <- ifelse(i, 60 / 1.2051, NA)
	d$fertilizer_dap <- ifelse(i, "0;28", NA)
	d$weeding_done <- ifelse(i, TRUE, NA)

	vars <- unique(data.frame(variety_code = as.character(r4$ENTRY), variety = trimws(r4$NAME)))
	d <- merge(d, vars, by="variety_code", all.x=TRUE)
	i <- is.na(d$variety)
	d$variety[i] <- d$variety_code[i]
	d$variety_type <- ifelse(d$variety == "Local check", "local", "hybrid")
	d$treatment <- d$variety

	# remove the number of the trial or field from the location
	d$location <- carobiner::fix_name(gsub("_", " ", sub("_[0-9]+$", "", d$loc_code)), "title")
	d$location <- carobiner::replace_values(d$location,
		c("Abj", "Mok", "Cari", "Agwan Malami", "Bani Suef", "Birni Kudu", "Bougoumi", "Dutsima", "Ife", "Kashile", "Magadas", "Omu-aran", "Ile-ife", "Sabongari", "Taniina"),
		c("Abuja", "Mokwa", "Suakoko", "Angwan Malami", "Beni Suef", "Birnin Kudu", "Bougouni", "Dutsin-Ma", "Ile-Ife", "Kalenda-Kashila", "Magada", "Omu-Aran", "Ile-Ife", "Sabon Gari", "Tanina"),
		must_have=FALSE)

	geo <- read.csv(text="location,country,latitude,longitude,geo_uncertainty
			Akure,Nigeria,7.257,5.206,10000
			Angwan Malami,Nigeria,10.6329,8.6913,10000
			Askira,Nigeria,10.651,12.909,10000
			Bagauda,Nigeria,11.57,8.385,10000
			Birnin Kudu,Nigeria,11.452,9.478,10000
			Dansadau,Nigeria,11.296,6.519,10000
			Dusu,Nigeria,8.817,12.367,10000
			Dutsin-Ma,Nigeria,12.454,7.497,10000
			Ejiba,Nigeria,8.296,5.643,10000
			Eruwa,Nigeria,7.534,3.418,10000
			Ile-Ife,Nigeria,7.483,4.56,10000
			Ikenne,Nigeria,6.8833,3.7,2000
			Ilorin,Nigeria,8.497,4.542,10000
			Jangeme,Nigeria,12.1844,6.2376,10000
			Kadawa,Nigeria,11.645,8.433,10000
			Kano,Nigeria,12.002,8.592,10000
			Kishi,Nigeria,9.083,3.852,10000
			Kudu,Nigeria,9.276,4.922,10000
			Lapai,Nigeria,9.044,6.571,10000
			Lere,Nigeria,10.386,8.573,10000
			Magada,Nigeria,11.1868,7.8509,10000
			Mokwa,Nigeria,9.296,5.054,10000
			Omu-Aran,Nigeria,8.139,5.103,10000
			Panda,Nigeria,9.2624,7.8385,10000
			Sabon Gari,Nigeria,11.158,7.721,10000
			Samaru,Nigeria,11.16,7.637,10000
			Saminaka,Nigeria,10.412,8.687,10000
			Sheda,Nigeria,8.882,7.053,10000
			Yamtake,Nigeria,11.37,13.38,10000
			Zamfara,Nigeria,12.122,6.224,100000
			Zaria,Nigeria,11.025,7.652,10000
			Abuja,Nigeria,9.1538,7.322,10000
			Damongo,Ghana,9.083,-1.817,10000
			Ejura,Ghana,7.383,-1.367,10000
			Fumesua,Ghana,6.714,-1.512,10000
			Kpeve,Ghana,6.685,0.333,10000
			Nyankpala,Ghana,9.4,-0.981,10000
			Tanina,Ghana,9.9092,-2.4574,10000
			Wa,Ghana,10.06,-2.502,10000
			Yendi,Ghana,9.443,-0.01,10000
			Angaradebou,Benin,11.323,3.041,10000
			Bagou,Benin,10.805,2.711,10000
			Ina,Benin,9.967,2.733,10000
			Bougouni,Mali,11.418,-7.483,10000
			Dalabani,Mali,11.3824,-7.4614,10000
			Kita,Mali,13.035,-9.49,10000
			Samanko,Mali,12.531,-8.068,10000
			Sotuba,Mali,12.66,-7.921,10000
			Beni Suef,Egypt,29.066,31.099,10000
			Manga,Burkina Faso,11.667,-1.072,10000
			Gambia,Gambia,13.443,-15.31,150000
			Gandajika,Democratic Republic of the Congo,-6.745,23.953,10000
			Kalenda,Democratic Republic of the Congo,-7.05,23.517,10000
			Kalenda-Kashila,Democratic Republic of the Congo,-7.1333,23.5333,10000
			Kilissi,Guinea,9.983,-12.667,10000
			Gbedin,Liberia,7.269,-8.817,10000
			Suakoko,Liberia,6.993,-9.581,10000
			Nalweyo,Uganda,1,31.117,10000", strip.white=TRUE)
	d <- merge(d, geo, by="location", all.x=TRUE)
	# very low yields with normal plants and ears; probably a unit error
	d$yield[d$country == "Liberia"] <- NA
	# coordinates and elevation of Ikenne are in the paper
	i <- d$location == "Ikenne"
	d$geo_from_source <- i
	d$geo_source <- ifelse(i, "publication", "LLM memory")
	d$elevation <- ifelse(i, 60, NA)

	d$crop <- "maize"
	d$yield_part <- "grain"
	d$yield_moisture <- 15
	d$row_spacing <- 75
	d$plot_width <- 1.5
	d$plot_area <- d$plot_length * d$plot_width
	d$is_survey <- FALSE
	d$record_id <- 1:nrow(d)

	long <- carobiner::bindr(
		data.frame(record_id = d$record_id, disease = "maize streak virus", disease_severity = as.character(d$streak)),
		data.frame(record_id = d$record_id, disease = "curvularia leaf spot", disease_severity = as.character(d$leaf_spot)),
		data.frame(record_id = d$record_id, DAP = 56L, weed_species = "Striga hermonthica",
			weed_severity = as.character(d$rating1), severity_scale = "1-9", weed_density = d$count1 / d$plot_area * 10000),
		data.frame(record_id = d$record_id, DAP = 70L, weed_species = "Striga hermonthica",
			weed_severity = as.character(d$rating2), severity_scale = "1-9", weed_density = d$count2 / d$plot_area * 10000),
		data.frame(record_id = d$record_id, leaf_senescence = d$leaf_senescence),
		data.frame(record_id = d$record_id, order = 1L, leaf_senescence = d$senescence1),
		data.frame(record_id = d$record_id, order = 2L, leaf_senescence = d$senescence2)
	)
	i <- is.na(long$disease_severity) & is.na(long$weed_severity) & is.na(long$weed_density) & is.na(long$leaf_senescence)
	long <- long[!i, ]

	d[c("plot", "loc_code", "streak", "leaf_spot", "leaf_senescence", "senescence1", "senescence2", "rating1", "rating2", "count1", "count2")] <- NULL

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
