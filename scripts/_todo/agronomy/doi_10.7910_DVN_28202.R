# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# water_management: "flooded" or "aerobic" (not flooded, unsaturated soil)
# spikelet_density: number of spikelets per m2
# filled_grains_panicle: filled grains per panicle
# dmy_panicle: dry matter yield of panicles, including the grain (kg/ha)

carob_script <- function(path) {

"
Modifications in development and growth of a dual-adapted tropical rice variety grown as either a flooded or an aerobic crop

As the human population continues to grow and competition for natural resources increases, there is a consequent need to produce more food with fewer resources. Flooded rice crops use large quantities of water, which become scarcer for farmers. New methods of saving irrigation water have been tested and released but they often suffer from a yield trade-off. A comparative study was carried out with a recent dual-adapted variety cultivated as either a flooded transplanted crop or a direct-seeded and soil water-saturated crop, referred to as an aerobic crop, to dissect the crop physiological differences induced by crop management. Experiments were conducted at IRRI's experiment station in Los Banos, Philippines, in the dry seasons of 2011 and 2012. Grain yields were 2 tons/ha or 25% lower in the aerobic crop as a result of a complex series of modifications and adjustments in plant architecture and yield components. Four main changes-- higher plant density, slower rate of leaf appearance, lower nitrogen content, and reduced size of all organs--induced by the aerobic crop environment were responsible for three chains of modifications that resulted in lower biomass accumulation and finally lower grain yield. Leaf appearance rates were bilinear in both environments, initially similar in both environments and slower after an inflection point that occurred at the appearance of the 8th leaf in aerobic crops instead of the 11th leaf in flooded crops. As a consequence, two fewer leaves were produced by main tillers in aerobic crops, whose individual leaf area was much lower. In 2012, plant nitrogen content was about 1% lower in the aerobic crop than in the flooded crop during the entire crop duration. Biomass accumulation of the variety used was biphasic in both environments, with high radiation use efficiency during the two phases of effective biomass accumulation in flooded crops,  and the standard radiation use efficiency expected with C3 species in aerobic crops during the same phases.
"

issues <- "
	Yields of C11 2011, UJ, UD3 and UE are from 5 to 15 plants per plot, not from a harvest area, and are not precise.
	In C11 2012 the yield from 5 plants was 0.6 to 1.4 times the yield of the harvest area of the same plot.
	The protocols of C11 have variety I 45; the data have SacG7 (used).
	C11 2011 has one plot per treatment (no replication).
	UE 2012: 4 of 6 plots have exactly 0.5 as the fraction of filled grains (an assumed value); grain_fill is not used.
	Leaf N of plot 5 of UE in the first week (0.76%, others 6.1%) is probably wrong and set to NA.
	The transplanting date of C11 2011 and the rates of fertilizer are not in the dataset or the protocols.
"

notes <- "
	Rice grown flooded (C11, three varieties) or aerobic (UJ, UD3 and UE); IRRI, Los Banos, dry seasons of 2011 and 2012.
	Yield is at 14% moisture; for C11 2012 it is from an area of 5.76 m2 per plot.
	In the other trials it is the mean of the samples at maturity, weighted with the number of plants.
	Sowing date is the date minus the days after sowing of the weekly samples; C11 2012 was transplanted 13 days after sowing.
	Drought in C11 2011: no flooding for 2 weeks, starting 10 to 12 days after transplanting (protocol).
	Irrigation: UD3 has flash flooding, UJ and UE have a center pivot sprinkler (protocols, in doi:10.7910/DVN/QDITFO).
	Weekly samples, leaf N and soil water tension (15 cm; mean per variety, drought plots) are in the long table.
	Weather that is constant for 5 or more days is set to NA. Meteo_UJ_DS2011.csv has the same data as Meteo_C11_DS2011.csv.
	The files Development_, Development_mean_ and Meteo_ (12 files) are also in doi:10.7910/DVN/QDITFO.
	NOT PROCESSED: organ-level data (leaves, sheaths, internodes, tillers); treatment means.
	NOT PROCESSED: Harvest_C11_DS2012.csv (older version, with 2014 as year and an area of 5 instead of 5.76 m2).
"

	uri <- "doi:10.7910/DVN/28202"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "IRRI;CIRAD",
		publication = "doi:10.1016/j.fcr.2013.09.013",
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety;water_management;drought;irrigation_method",
		response_vars = "yield;dmy_total;harvest_index;seed_weight",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 80
	)

	r1 <- read.csv(ff[basename(ff) == "Biomasses_C11_DS2011.csv"])
	r2 <- read.csv(ff[basename(ff) == "Biomasses_C11_DS2012.csv"])
	r3 <- read.csv(ff[basename(ff) == "Biomasses_UJ_DS2011.csv"])
	r4 <- read.csv(ff[basename(ff) == "Biomasses_UE_DS2012.csv"])
	r5 <- read.csv(ff[basename(ff) == "Harvest_area_C11_DS2012.csv"])
	r6 <- read.csv(ff[basename(ff) == "Nanalysis_C11_DS2012.csv"])
	r7 <- read.csv(ff[basename(ff) == "Nanalysis_UE_DS2012.csv"])
	r8 <- read.csv(ff[basename(ff) == "Tensiometer_C11_DS2011.csv"])

	# weight of 1000 grains; the correction for moisture (0.97 / 0.86) is that of the authors
	r1$seed_weight <- r1$HKFiGr14
	r2$seed_weight <- r2$KFiGr14
	r3$seed_weight <- r3$HKFiGr_DW / r3$Actual_HKFiGr * 1000 * 0.97 / 0.86
	r4$seed_weight <- r4$KFiGr14 / 1000

	r1$trial_id <- "C11_DS2011"
	r2$trial_id <- "C11_DS2012"
	r3$trial_id <- "UJ_DS2011"
	r4$trial_id <- "UE_DS2012"
	r1$variety <- r1$Variety
	r2$variety <- r2$Variety
	r3$variety <- r4$variety <- "Rc222"
	r1$drought <- r1$Watering == "Drought"
	r2$drought <- r3$drought <- r4$drought <- FALSE
	r3$HI <- r3$Grain_gm2 / r3$Shoot_gm2
	# A and B in C11 2011 are samples of the same plot
	r1$Rep_NO <- NA
	r4$Rep_NO <- NA
	r3$FilledPC_nb <- r4$FilledPC_nb <- NA

	v <- c("trial_id", "Plot_NO", "Rep_NO", "variety", "drought", "Date", "DAS", "Sample_plant_count",
		"LAI", "Shoot_gm2", "Leaf_gm2", "Stem_gm2", "Panicle_gm2", "Tiller_density",
		"Grain14_gm2", "HI", "seed_weight", "FilledPC_nb")
	x <- rbind(r1[, v], r2[, v], r3[, v], r4[, v])
	x$variety[x$variety == "SACG7"] <- "SacG7"
	x$date <- as.Date(x$Date, "%m/%d/%Y")

	plots <- unique(x[, c("trial_id", "Plot_NO", "Rep_NO", "variety", "drought")])
	last <- aggregate(cbind(date, sown=date - DAS) ~ trial_id + Plot_NO, data=x, max)
	d <- merge(plots, last, by=c("trial_id", "Plot_NO"))

	# means over the samples of a plot, weighted with the number of plants
	m <- x[!is.na(x$Grain14_gm2), ]
	vars <- c("Grain14_gm2", "HI", "seed_weight", "FilledPC_nb")
	n <- aggregate((!is.na(m[, vars])) * m$Sample_plant_count, m[, c("trial_id", "Plot_NO")], sum)
	s <- aggregate(m[, vars] * m$Sample_plant_count, m[, c("trial_id", "Plot_NO")], sum, na.rm=TRUE)
	s[, vars] <- s[, vars] / n[, vars]
	d <- merge(d, s, by=c("trial_id", "Plot_NO"), all.x=TRUE)

	area <- data.frame(
		trial_id = "C11_DS2012",
		Plot_NO = r5$Plot_NO,
		harvested = as.Date(r5$Harvest_date, "%m/%d/%Y"),
		yield_area = r5$Grain14_gm2,
		weight_area = r5$KFiGr_DW * 0.97 / 0.86,
		fill_area = r5$Fertility_rate,
		head_density = r5$Panicle_density * 10000,
		spikelet_density = r5$Tspikelets_density,
		filled_grains_panicle = r5$FiGr_per_panicle
	)
	d <- merge(d, area, by=c("trial_id", "Plot_NO"), all.x=TRUE)
	i <- d$trial_id == "C11_DS2012"
	d$date[i] <- d$harvested[i]
	d$Grain14_gm2[i] <- d$yield_area[i]
	d$seed_weight[i] <- d$weight_area[i]
	d$FilledPC_nb[i] <- d$fill_area[i]
	d$harvested <- d$yield_area <- d$weight_area <- d$fill_area <- NULL
	# NaN to NA
	d[is.na(d)] <- NA

	field <- data.frame(
		field_id = c("C11", "UD3", "UJ", "UE"),
		water_management = c("flooded", "aerobic", "aerobic", "aerobic"),
		irrigation_method = c("continuous flooding", "flood", "center pivot sprinkler", "center pivot sprinkler"),
		planting_method = c("transplanting", "direct seeding", "direct seeding", "direct seeding")
	)
	d$field_id <- ifelse(grepl("^UD3", d$Plot_NO), "UD3", gsub("_.*", "", d$trial_id))
	d <- merge(d, field, by="field_id")
	d <- d[order(d$trial_id, d$field_id, d$Plot_NO), ]

	d <- data.frame(
		record_id = 1:nrow(d),
		trial_id = d$trial_id,
		field_id = d$field_id,
		plot_id = d$Plot_NO,
		rep = as.integer(d$Rep_NO),
		crop = "rice",
		variety = d$variety,
		treatment = paste(d$variety, d$water_management, ifelse(d$drought, "drought", "no drought"), sep="; "),
		water_management = d$water_management,
		irrigated = TRUE,
		irrigation_method = d$irrigation_method,
		drought = d$drought,
		planting_method = d$planting_method,
		planting_date = as.character(as.Date(d$sown)),
		harvest_date = as.character(as.Date(d$date)),
		season = "dry",
		yield = d$Grain14_gm2 * 10,
		yield_moisture = 14,
		yield_part = "grain",
		harvest_index = d$HI * 100,
		seed_weight = d$seed_weight,
		grain_fill = d$FilledPC_nb * 100,
		head_density = d$head_density,
		spikelet_density = d$spikelet_density,
		filled_grains_panicle = d$filled_grains_panicle,
		country = "Philippines",
		adm1 = "Laguna",
		location = "IRRI, Los Banos",
		longitude = 121.2536,
		latitude = 14.1675,
		geo_from_source = FALSE,
		geo_uncertainty = 2000,
		geo_source = "LLM memory",
		on_farm = FALSE,
		is_survey = FALSE
	)
	i <- d$trial_id == "C11_DS2012"
	d$transplanting_date <- ifelse(i, "2012-01-16", NA)
	d$row_spacing <- ifelse(i, 20, NA)
	d$plant_spacing <- ifelse(i, 20, NA)
	d$plant_density <- ifelse(i, 250000, NA)
	d$plot_area <- ifelse(d$trial_id == "C11_DS2011", 80, NA)

	ids <- data.frame(trial_id=d$trial_id, Plot_NO=d$plot_id, record_id=d$record_id)

	weekly <- aggregate(x[, c("LAI", "Shoot_gm2", "Leaf_gm2", "Stem_gm2", "Panicle_gm2", "Tiller_density")],
		x[, c("trial_id", "Plot_NO", "DAS")], mean, na.rm=TRUE)
	weekly[is.na(weekly)] <- NA

	r6$trial_id <- "C11_DS2012"
	r7$trial_id <- "UE_DS2012"
	r7$DAS <- as.integer(as.Date(r7$Date, "%m/%d/%Y") - as.Date("2012-01-27"))
	r7$N_PC[r7$N_PC == 0.762] <- NA
	v <- c("trial_id", "Plot_NO", "DAS", "N_PC")
	weekly <- merge(weekly, rbind(r6[, v], r7[, v]), by=c("trial_id", "Plot_NO", "DAS"), all=TRUE)
	weekly <- merge(weekly, ids, by=c("trial_id", "Plot_NO"))
	weekly <- data.frame(
		record_id = weekly$record_id,
		DAP = weekly$DAS,
		LAI = weekly$LAI,
		# g/m2 to kg/ha
		dmy_total = weekly$Shoot_gm2 * 10,
		dmy_leaves = weekly$Leaf_gm2 * 10,
		dmy_stems = weekly$Stem_gm2 * 10,
		dmy_panicle = weekly$Panicle_gm2 * 10,
		stem_density = weekly$Tiller_density * 10000,
		# % to mg/g
		leaf_N = weekly$N_PC * 10
	)

	tension <- aggregate(cbind(soil_water_tension=Water_potential) ~ Variety + DAS, data=r8, mean)
	names(tension)[1:2] <- c("variety", "DAP")
	tension$variety[tension$variety == "SACG7"] <- "SacG7"
	dry <- d[d$drought, c("record_id", "variety")]
	tension <- merge(dry, tension, by="variety")
	tension$variety <- NULL
	tension$depth <- 15

	long <- carobiner::bindr(weekly, tension)

	w1 <- read.csv(ff[basename(ff) == "Meteo_C11_DS2011.csv"])
	w2 <- read.csv(ff[basename(ff) == "Meteo_C11_DS2012.csv"])
	w3 <- read.csv(ff[basename(ff) == "Meteo_UE_DS2012.csv"])
	w1$station_name <- w2$station_name <- "IRRI_C11"
	w3$station_name <- "IRRI_UE"
	w3$RH <- NA
	v <- c("station_name", "Date", "AirT", "RH", "GR")
	w <- rbind(w1[, v], w2[, v], w3[, v])
	for (i in c("AirT", "RH", "GR")) {
		n <- table(w[[i]])
		w[[i]][w[[i]] %in% as.numeric(names(n)[n >= 5])] <- NA
	}
	w <- w[!is.na(w$AirT) | !is.na(w$GR), ]
	wth <- data.frame(
		country = "Philippines",
		location = "IRRI, Los Banos",
		station_name = w$station_name,
		longitude = 121.2536,
		latitude = 14.1675,
		date = as.character(as.Date(w$Date, "%m/%d/%Y")),
		temp = w$AirT,
		rhum = w$RH,
		# MJ/m2 to kJ/m2
		srad = w$GR * 1000
	)

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
