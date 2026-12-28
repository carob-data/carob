# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# spikelet_density: number of spikelets per m2
# filled_grains_panicle: filled grains per panicle
# dmy_panicle: dry matter yield of panicles, including the grain (kg/ha)

carob_script <- function(path) {

"
Replication Data for: Leaf emergence, tillering, plant growth, and yield in response to plant density in a high-yielding aerobic rice crop

The traditional transplanted and flooded rice cropping system is threatened by water shortage and labor cost increase in many Asian countries and is currently evolving toward direct-seeded and water-saving systems. However, yield penalties generally accompany this evolution and ongoing research targets their mitigation. In a previous research, slower plant development rate was observed in aerobic crops, possibly caused by the increased plant density. This possible factor was tested in experiments conducted at IRRI's farm, Los Banos, Philippines, in 2012 and 2013. One elite variety was direct-seeded at three plant distances (6, 10, and 20 cm × 20 cm) and sprinkler-irrigated to keep the soil water potential above−10 kPa. Weekly measurements were made to dissect crop and plant physiological differences. Data from previous experiments on tillering in the greenhouse of four varieties and in fields in aerobic and flooded conditions were added to strengthen the results from the current experiment. The last upper leaves of the main stem appeared faster at higher plant density, thus increase plant density was not the cause for the slower leaf appearance in aerobic than in flooded crops. Plants at higher plant density also had earlier panicle initiation, earlier earing, and 0.8 leaf less than plants at low density. The number of outgrowing tillers was linked to the number of leaves on the main stem by a variety-specific relationship that is independent from plant density and water management. Tiller density was regulated by the cessation of the outgrowth of tillers triggered by the onset of stem elongation at 20-cm plant distance and occurred earlier at shorter distances probably in response to the high root density. Grain yields were significantly higher at higher plant density (6-cm and 10-cm plant distances) and correlated with a higher tiller density. Thus for aerobic crops, seedling density higher than 50 plants per sq meter remains the way to get high yields for the type of variety used in this study.
"

issues <- "
	The harvest of 2013 has plot 1, with the plant distance and grain weights of plot 7; it is taken to be plot 7.
	The rate of nitrogen, phosphorus and potassium fertilizer is not in the dataset or the protocols.
"

notes <- "
	Aerobic rice (sprinkler irrigated) with 3 or 4 plant distances in rows of 20 cm; IRRI, Los Banos, dry seasons of 2012 and 2013.
	Yield is at 14% moisture, from an area of 5 to 6.7 m2 per plot.
	2012: the plots at 15 cm (not in the paper) are included; plots 6 and 12 are at 7 cm, not 20 cm (hill count and plot plan).
	2013: unfilled grains are recomputed with the number of grains that was weighed (426 to 975, not always 1000).
	2013: replications 2 to 4 in the harvest file are 1 to 3 in the weekly data; 1 to 3 is used.
	The sowing date of 2012-13 is from the first weekly sample (2012-12-26, 15 days after sowing).
	The weekly samples and leaf N are in the long table (weekly samples are not available for 15 cm).
	Weather: temperature and radiation that are constant for 5 or more days are set to NA (they are estimates).
	The files Development_, Development_mean_ and Meteo_ for C11, UJ and UE (12 files) are the same as in doi:10.7910/DVN/28202.
	NOT PROCESSED: these 12 files (trials are in 28202); greenhouse trial BG10 (pots); organ-level data of leaves, sheaths and tillers.
"

	uri <- "doi:10.7910/DVN/QDITFO"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=3,
		data_organization = "IRRI;CIRAD",
		publication = "doi:10.1016/j.fcr.2016.09.018",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "plant_spacing;plant_density",
		response_vars = "yield;head_density;grain_fill;seed_weight",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 80
	)

	r1 <- read.csv(ff[basename(ff) == "2012DS UZ1density Harvest Area.csv"])
	r2 <- read.csv(ff[basename(ff) == "2012DS UZ1density Random.csv"])
	r3 <- read.csv(ff[basename(ff) == "Harvest_area_UZ1density_DS2013.csv"])
	r4 <- read.csv(ff[basename(ff) == "2013DS UZ1density Yield Components.csv"])

	# 2012; the plant distance is from the plot plan
	r1$Plant_distance <- NULL
	r1 <- merge(r1, r2, by="Plot_NO")
	h12 <- data.frame(
		trial_id = "UZ_DS2012",
		plot = r1$Plot_NO,
		rep = as.integer(ceiling(r1$Plot_NO / 4)),
		plant_spacing = r1$Plant_distance,
		harvest_date = as.character(as.Date(r1$Harvest_date, "%m/%d/%Y")),
		# g to kg/ha, at 14% moisture
		yield = r1$FiGr_DW * (100 - r1$MC_PC) / 86 / r1$Sampling_area * 10,
		area = r1$Sampling_area,
		panicles = r1$Panicle_count,
		filled = r1$FiGr_DW / r1$KFiGr_DW * 1000,
		unfilled = r1$UnFiGr_DW / r1$KUnFiGr_DW * 1000,
		seed_weight = r1$KFiGr_DW,
		planting_date = "2012-01-06",
		plot_area = 77
	)

	# 2013
	r3$Plot_NO[r3$Plot_NO == 1] <- 7
	r4 <- r4[, c("Plot_NO", "KUnFiGr_DW", "actual_KUnFiGr")]
	names(r4)[2] <- "weight"
	r3 <- merge(r3, r4, by="Plot_NO")
	h13 <- data.frame(
		trial_id = "UZ_DS2013",
		plot = r3$Plot_NO,
		rep = r3$Rep_NO - 1L,
		plant_spacing = r3$Plant_distance,
		harvest_date = as.character(as.Date(r3$Date, "%m/%d/%Y")),
		yield = r3$FiGr_DW * (100 - r3$MC_PC) / 86 / r3$Sampling_area * 10,
		area = r3$Sampling_area,
		panicles = r3$Panicle_count,
		filled = r3$FiGr_DW / r3$KFiGr_DW * 1000,
		unfilled = r3$UnFiGr_DW / r3$weight * r3$actual_KUnFiGr,
		seed_weight = r3$KFiGr_DW,
		planting_date = "2012-12-11",
		plot_area = 63
	)

	d <- rbind(h12, h13)
	# correction of the grain weights for moisture, as in the processed files of the dataset
	d$seed_weight <- d$seed_weight * 0.97 / 0.86
	d$head_density <- d$panicles / d$area * 10000
	d$grain_fill <- 100 * d$filled / (d$filled + d$unfilled)
	# grains per m2
	d$filled <- d$yield * 100 / d$seed_weight
	d$spikelet_density <- d$filled / d$grain_fill * 100
	d$filled_grains_panicle <- d$filled / d$head_density * 10000
	d$filled <- d$unfilled <- d$area <- d$panicles <- NULL

	d$record_id <- 1:nrow(d)
	d$plot_id <- as.character(d$plot)
	d$treatment <- paste0("20 x ", d$plant_spacing, " cm")
	d$row_spacing <- 20
	d$plant_density <- 10000 / (0.2 * d$plant_spacing / 100)

	d$crop <- "rice"
	d$variety <- "Rc222"
	d$yield_part <- "grain"
	d$yield_moisture <- 14
	d$season <- "dry"
	d$planting_method <- "direct seeding"
	d$irrigated <- TRUE
	d$irrigation_method <- "sprinkler"

	d$country <- "Philippines"
	d$adm1 <- "Laguna"
	d$location <- "IRRI, Los Banos"
	d$field_id <- "UZ"
	d$longitude <- 121.2536
	d$latitude <- 14.1675
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000
	d$geo_source <- "LLM memory"
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	weekly <- NULL
	for (year in 2012:2013) {
		b <- read.csv(ff[basename(ff) == paste0("Biomass_mean_plot_UZ1density_DS", year, ".csv")])
		p <- read.csv(ff[basename(ff) == paste0("Phenology_mean_plot_UZ1density_DS", year, ".csv")])
		b <- merge(b, p[, c("Plot_NO", "DAS", "Mplant_height")], by=c("Plot_NO", "DAS"), all=TRUE)
		weekly <- rbind(weekly, data.frame(
			trial_id = paste0("UZ_DS", year),
			plot = b$Plot_NO,
			DAP = b$DAS,
			LAI = b$MLAI,
			# g/m2 to kg/ha
			dmy_total = b$Mshoot_gm2 * 10,
			dmy_leaves = b$Mleaf_gm2 * 10,
			dmy_stems = b$Mstem_gm2 * 10,
			dmy_panicle = b$Mpanicle_gm2 * 10,
			stem_density = b$Mtiller_density * 10000,
			# m to cm
			plant_height = b$Mplant_height * 100
		))
	}

	n <- read.csv(ff[basename(ff) == "2013DS UZ1density Nitrogen.csv"])
	n <- n[which(n$Organ == "Leaf"), ]
	n <- data.frame(
		trial_id = "UZ_DS2013",
		plot = n$Plot,
		DAP = as.integer(as.Date(n$Date, "%m/%d/%Y") - as.Date("2012-12-11")),
		# % to mg/g
		leaf_N = n$N * 10
	)
	long <- merge(weekly, n, by=c("trial_id", "plot", "DAP"), all=TRUE)
	long <- long[rowSums(!is.na(long)) > 3, ]
	long <- merge(d[, c("record_id", "trial_id", "plot")], long, by=c("trial_id", "plot"))
	long$trial_id <- long$plot <- NULL
	d$plot <- NULL

	w12 <- read.csv(ff[basename(ff) == "2012DS UZ1density Meteo.csv"])
	w13 <- read.csv(ff[basename(ff) == "2013DS UZ1density Meteo.csv"])
	w13$RH <- NA
	wth <- rbind(w12[, c("Date", "AirT", "RH", "GR")], w13[, c("Date", "AirT", "RH", "GR")])
	wth <- data.frame(
		country = "Philippines",
		location = "IRRI, Los Banos",
		station_name = "IRRI_UZ",
		longitude = 121.2536,
		latitude = 14.1675,
		date = as.character(as.Date(wth$Date, "%m/%d/%Y")),
		temp = wth$AirT,
		rhum = wth$RH,
		# MJ/m2 to kJ/m2
		srad = wth$GR * 1000
	)
	n <- table(wth$srad)
	wth$srad[wth$srad %in% as.numeric(names(n)[n >= 5])] <- NA
	n <- table(wth$temp)
	wth$temp[wth$temp %in% as.numeric(names(n)[n >= 5])] <- NA
	n <- table(wth$rhum)
	wth$rhum[wth$rhum %in% as.numeric(names(n)[n >= 5])] <- NA
	wth <- wth[!is.na(wth$temp) | !is.na(wth$srad), ]

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
