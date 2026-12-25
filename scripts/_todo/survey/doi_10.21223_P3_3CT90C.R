# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# seed_management (character): how the seed tubers for the next cycle were selected (positive selection, roguing, random).
# seed_cycle (integer): number of the cycle of seed multiplication.
# tubers_plant (numeric): number of tubers per plant.
# tuber_weight_plant (numeric, g): fresh weight of the tubers per plant.
# plants_sampled (integer): number of plants that were sampled.
# pest_damage_incidence (numeric, %): plants with damage by the pest.
# plant_part (character): the part of the plant that the observation is for.
# tuber_disorder (character): disorder of tubers that is not caused by a known pest or disease.
# tuber_disorder_incidence (numeric, %): plants with the tuber disorder.

## NEW VALUES
# disease: blackleg, dry rot, potato smut

carob_script <- function(path) {

"
Dataset for: Potato seed degeneration in Ecuador

Vegetative multiplication of potato in the field can lead to an accumulation of pest and pathogens such as fungi, bacteria and mainly virus in the seed over successive cycles of reproduction. This process is known as seed degeneration, where the main vectors for virus infection and transmission are aphids. This study was carried out to evaluate the rate of seed degeneration in two potato cultivars, at different altitudes and considering the use of different on-farm seed management options in the Ecuadorian Andes with the aim to support the promotion of an integrated seed health strategy. The study involved the cultivars INIAP-Fripapa and Superchola (susceptible and resistant to degeneration, respectively, according to farmers' perceptions). The field trials were carried out at three altitudes ( 3400 masl) during 3 cropping cycles of successive vegetative reproduction. Twelve plots of 49 m2 were planted each year; 2 plots of each cultivar at each altitude/site, in which 3 types of seed management were carried out: positive selection, roguing and random selection. We evaluated: (1) virus incidence (PVX, PVY, PVS, PLRV, APLV and APMoV) in plants at emergence, flowering and in tubers using the DAS-ELISA; (2) abundance of aphids; (3) incidence and severity of pest damage and diseases in tubers; and (4) tuber yield. Similar data were taken from 10 farmers' fields, and separate trials were done to estimate the efficiency of auto-infection (percentage of infected progeny tubers from an infected mother tuber) of PVY at the three altitudes.
"

	issues <- "
	This is an experiment, not a survey. The group should be agronomy.
	Harvest is in g per plant, and the plant density is not given. Yield (kg/ha) can be computed if the density is found.
	The codebook has the descriptions of PVS and PLRV switched; the names of the variables were used.
"

	notes <- "
	Each record is a plot: a cycle, site, variety and type of seed management. There is no replication within a site.
	CIP managed plots at three altitudes; ten other fields were managed by farmers.
	Harvest data are means of 11 to 134 plants per plot.
	Incidence is the percentage of the plants with symptoms on at least one of four tubers, or with a positive ELISA test.
	The planting dates of the farmer fields are linked by location and altitude, because several fields are in the same place.
	INIAP-Lote Oriental in cycle 3 is at 2740 m in the harvest file and at 2765 m in the location file.
	Weather is for cycle 1 (November 2013 to April 2014). Daily values are only for days with 24 hourly values.
	Days 1 to 12 of each month had the day and month switched in the source; this was corrected.
	Rain is taken to be in mm (the gauge has steps of 0.2). Relative humidity above 100% was set to 100%.
	The amounts of fertilizer are not given.
	NOT PROCESSED: aphid traps that were not linked to a plot (cycle 1 of CIP, and the control traps).
"

	uri <- "doi:10.21223/P3/3CT90C"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=3,
		data_organization = "CIP",
		publication = "doi:10.1007/s13593-022-00840-1",
		project = NA,
		design = "unreplicated plots at each site",
		data_type = "experiment",
		treatment_vars = "variety;seed_management;seed_cycle",
		response_vars = "tuber_weight_plant;tubers_plant;disease_incidence",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 85
	)

	nas <- c("", "NA", ".")
	r_loc <- carobiner::read.excel(ff[basename(ff) == "Locations_Data_Potato_seed_degeneration_in_Ecuador.xls"], sheet="Locations data")
	r_harv <- carobiner::read.excel(ff[basename(ff) == "Harvest_Data_Potato_seed_degeneration_in_Ecuador.xls"], sheet="Harvest Data", na=nas)
	r_elisa <- carobiner::read.excel(ff[basename(ff) == "ELISA_Data_Potato_seed_degeneration_in_Ecuador.xls"], sheet="ELISA Data", na=nas)
	r_aphid <- carobiner::read.excel(ff[basename(ff) == "Aphids_Data_Potato_seed_degeneration_in_Ecuador.xls"], sheet="Aphids data", na=nas)
	r_wth <- carobiner::read.excel(ff[basename(ff) == "Weather_Data_Potato_seed_degeneration_in_Ecuador_v2.xls"], sheet="Weather Data", na=nas)

	r_loc$Altitude[r_loc$Location == "INIAP-Lote Oriental" & r_loc$Cycle == 3] <- 2740
	r_harv$Management <- tolower(r_harv$Management)
	r_elisa$Management <- tolower(r_elisa$Management)
	r_aphid$Management <- tolower(r_aphid$Management)

	site <- data.frame(
		Cycle = r_loc$Cycle,
		Location = r_loc$Location,
		Altitude = r_loc$Altitude,
		latitude = r_loc$Latitude,
		longitude = r_loc$Longitude,
		planting_date = as.character(as.Date(r_loc[["Planting date"]])),
		harvest_date = as.character(as.Date(r_loc[["Harvest date"]]))
	)

	plot_vars <- c("Cycle", "Control", "Location", "Altitude", "Variety", "Management")
	plots <- unique(rbind(r_harv[plot_vars], r_elisa[plot_vars]))
	plots <- plots[order(plots$Cycle, plots$Control, plots$Location, plots$Altitude, plots$Variety, plots$Management), ]
	plots$record_id <- seq_len(nrow(plots))

	harvest <- aggregate(cbind(tubers_plant = TubN_Ct_plant, tuber_weight_plant = TubWg_Cp_plant) ~ Cycle + Control + Location + Altitude + Variety + Management, data=r_harv, FUN=mean)
	size <- aggregate(cbind(plants_sampled = Plantnum) ~ Cycle + Control + Location + Altitude + Variety + Management, data=r_harv, FUN=length)

	d <- merge(plots, harvest, by=plot_vars, all.x=TRUE)
	d <- merge(d, size, by=plot_vars, all.x=TRUE)
	d <- merge(d, site, by=c("Cycle", "Location", "Altitude"), all.x=TRUE)

	d <- data.frame(
		record_id = d$record_id,
		trial_id = paste(d$Location, d$Altitude, d$Cycle, sep="_"),
		country = "Ecuador",
		adm1 = ifelse(d$Control == "CIP", "Pichincha", "Tungurahua"),
		location = d$Location,
		latitude = d$latitude,
		longitude = d$longitude,
		elevation = d$Altitude,
		geo_from_source = TRUE,
		planting_date = d$planting_date,
		harvest_date = d$harvest_date,
		crop = "potato",
		variety = d$Variety,
		seed_management = d$Management,
		seed_cycle = as.integer(d$Cycle),
		treatment = paste(d$Variety, d$Management, paste("cycle", d$Cycle), sep="; "),
		plot_area = 49,
		tubers_plant = d$tubers_plant,
		tuber_weight_plant = d$tuber_weight_plant,
		plants_sampled = d$plants_sampled,
		yield = as.numeric(NA),
		yield_part = "tubers",
		yield_isfresh = TRUE,
		yield_moisture = as.numeric(NA),
		on_farm = d$Control == "Farmer",
		is_survey = FALSE
	)
	## the plot size is only known for the plots of CIP
	d$plot_area[d$on_farm] <- NA

	## tubers at harvest
	tubers <- data.frame(
		name = c("BScurf_Inci_0t01", "PScab_Inci_0to1", "CScab_Inci_0to1", "BLeg_Inci_0to1", "DryRut_Inci_0to1", "Smut_Inci_0to1",
			"WWorm_Inci_0to1", "PCN_Inci_0to1", "DamOtherInsects_Inci_0to1",
			"Malform_Inci_0to1", "PhysDam_Inci_0to1", "Cracking_Inci_0to1", "Scracking_Inci_0to1", "MechDamage_Inci_0to1"),
		disease = c("black scurf", "powdery scab", "common scab", "blackleg", "dry rot", "potato smut", rep(NA, 8)),
		pest_species = c(rep(NA, 6), "Andean potato weevil", "Globodera", rep(NA, 6)),
		tuber_disorder = c(rep(NA, 8), "damage by other insects", "malformation", "physiological damage", "cracking", "skin cracking", "mechanical damage")
	)
	inc <- aggregate(r_harv[tubers$name], r_harv[plot_vars], \(x) 100 * mean(x, na.rm=TRUE))
	inc <- merge(inc, plots, by=plot_vars)
	i <- rep(seq_len(nrow(tubers)), each=nrow(inc))
	value <- round(unlist(inc[tubers$name], use.names=FALSE), 1)
	long1 <- data.frame(
		record_id = rep(inc$record_id, nrow(tubers)),
		plant_part = "tubers",
		disease = tubers$disease[i],
		disease_incidence = ifelse(is.na(tubers$disease[i]), NA, paste0(value, "%")),
		pest_species = tubers$pest_species[i],
		pest_damage_incidence = ifelse(is.na(tubers$pest_species[i]), NA, value),
		tuber_disorder = tubers$tuber_disorder[i],
		tuber_disorder_incidence = ifelse(is.na(tubers$tuber_disorder[i]), NA, value)
	)

	## viruses; leaves at emergence and flowering, and tubers after harvest
	virus <- c(PPVX_Inci_0to1="potato virus X", PPVY_Inci_0to1="potato virus Y", PPVS_Inci_0to1="potato virus S", PPLRV_Inci_0to1="potato leafroll virus",
		AAPLV_Inci_0to1="Andean potato latent virus", AAPMoV_Inci_0to1="Andean potato mottle virus")
	r_elisa <- r_elisa[!is.na(r_elisa$PPVY_Inci_0to1), ]
	vinc <- aggregate(r_elisa[names(virus)], r_elisa[c(plot_vars, "Stage", "DAP")], \(x) 100 * mean(x, na.rm=TRUE))
	vinc <- merge(vinc, plots, by=plot_vars)
	long2 <- data.frame(
		record_id = rep(vinc$record_id, length(virus)),
		DAP = as.integer(rep(vinc$DAP, length(virus))),
		growth_stage = rep(c(Emergency="emergence", Flowering="flowering", Tuber="harvested tubers")[vinc$Stage], length(virus)),
		plant_part = rep(ifelse(vinc$Stage == "Tuber", "tubers", "leaves"), length(virus)),
		disease = rep(virus, each=nrow(vinc)),
		disease_incidence = paste0(round(unlist(vinc[names(virus)], use.names=FALSE), 1), "%")
	)

	aphid <- merge(r_aphid, plots, by=plot_vars)
	long3 <- data.frame(
		record_id = aphid$record_id,
		DAP = as.integer(aphid$DAP),
		insect_species = "aphid",
		insect_abundance = as.character(aphid$Aphids_numb)
	)
	long <- carobiner::bindr(long1, long2, long3)

	## hourly to daily weather
	r_wth$HR[r_wth$HR > 100] <- 100
	## Excel read the dates with days 1 to 12 as day/month instead of month/day
	i <- nchar(r_wth$Date) == 5
	r_wth$date <- r_wth$Date
	r_wth$date[i] <- format(as.Date(as.numeric(r_wth$Date[i]), origin="1899-12-30"), "%d/%m/%Y")
	r_wth$date <- as.character(as.Date(r_wth$date, "%m/%d/%Y"))
	key <- r_wth[c("Location", "Altitude", "date")]
	daily <- aggregate(r_wth[c("Temp", "HR")], key, mean)
	names(daily)[4:5] <- c("temp", "rhum")
	daily <- merge(daily, setNames(aggregate(r_wth["Temp"], key, min), c("Location", "Altitude", "date", "tmin")))
	daily <- merge(daily, setNames(aggregate(r_wth["Temp"], key, max), c("Location", "Altitude", "date", "tmax")))
	daily <- merge(daily, setNames(aggregate(r_wth["Rain"], key, sum), c("Location", "Altitude", "date", "prec")))
	daily <- merge(daily, setNames(aggregate(r_wth["Time"], key, length), c("Location", "Altitude", "date", "hours")))
	daily <- daily[daily$hours == 24 & !(is.na(daily$temp) & is.na(daily$prec)), ]
	daily <- merge(daily, site[site$Cycle == 1, c("Location", "Altitude", "latitude", "longitude")], by=c("Location", "Altitude"), all.x=TRUE)
	wth <- data.frame(
		country = "Ecuador",
		location = daily$Location,
		latitude = daily$latitude,
		longitude = daily$longitude,
		elevation = daily$Altitude,
		geo_from_source = TRUE,
		date = daily$date,
		temp = daily$temp,
		tmin = daily$tmin,
		tmax = daily$tmax,
		rhum = daily$rhum,
		prec = daily$prec
	)

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
