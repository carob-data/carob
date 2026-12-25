# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# planting_method: flat, mounds, ridges

carob_script <- function(path) {

"
Dataset for: Accelerated Value Chain Development (AVCD) Program - The Baseline Survey for Orange-Fleshed Sweet Potato in Bungoma, Busia Homa-Bay, and Migori Counties of Kenya

The baseline survey for the Accelerated Value Chain Development (AVCD) program was carried out in some randomly selected wards of Bungoma, Busia, Homa-Bay and Migori counties in March 2016. Average number of members per household was 4.5 with majority being female (56.2). Most households (78.3%) were male headed with average age of household head at 44.9 years.
"

	issues <- "
	Whole numbers in the files are 1000 times too small (e.g. 0.09 for a 90 kg bag). They were corrected.
	It is not certain if maize harvests with a fraction, such as 7.2, are in kg or in 1000 kg.
	The state of the harvest (e.g. shelled or not) was not asked. The harvest is in kg.
"

	notes <- "
	One record for each household, season and crop. The seasons are the long and short rains of 2015.
	Yield is the harvest divided by field_size, the total area with the crop in that season.
	Numbers with a fraction were stored correctly. Harvests of 7.5 to 87.5 (not sugarcane) are therefore in kg.
	Areas up to 0.01 are 1 to 10 acres. This agrees with the total area of the households.
	Harvests of 0 kg (mostly crops that were not harvested yet) and yields below 10 kg/ha are NA.
	Yields above 15,000 kg/ha for grain and seed, and above 150,000 kg/ha for sugarcane, are NA.
	fertilizer_used is TRUE if fertilizer was purchased for the crop.
	The codes 66, 77, 88 and 99 are missing values, also if they are not negative.
	Prices above 300 KES/kg are NA. They seem to be the price of a bag.
	Sex, age, education and occupation are of the head of the household.
	Practices for sweetpotato (vines, intercrop, planting method, irrigation, manure) were asked once for 2015.
	The variety and flesh color are the varieties that were planted in the season.
	The altitudes of two households (-506 and 0 m) were set to NA.
	Crops that were not identified, or reported together (e.g. vegetables and tomatoes), were removed.
	Livestock is in the long data.
	MISSING: planting and harvest dates, fertilizer types and amounts.
	NOT PROCESSED: harvest by sweetpotato variety (not by season, and often in local units), labour, crops by plot, other input costs, variety knowledge, food security, diets, and assets.
"

	uri <- "doi:10.21223/P3/KOVABF"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP",
		publication = NA,
		project = "AVCD",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	fhh <- ff[basename(ff) == "geninfo.sav"]
	fhead <- ff[basename(ff) == "secc1_hhhead_roster.sav"]
	fland <- ff[basename(ff) == "sec2c_landaccess.sav"]
	fplots <- ff[basename(ff) == "sec2c_plots.sav"]
	fsp <- ff[basename(ff) == "sec3b_sp_improvtech.sav"]
	fvar1 <- ff[basename(ff) == "sec3a_plantedvariety.sav"]
	fvar2 <- ff[basename(ff) == "sec3a_sp_planting.sav"]
	fvar3 <- ff[basename(ff) == "sec3a_spvariety.sav"]
	flive <- ff[basename(ff) == "sec4a_livestock_assets.sav"]

	rhh <- haven::read_sav(fhh)
	rhead <- haven::read_sav(fhead)
	rland <- haven::read_sav(fland)
	rplots <- haven::read_sav(fplots)
	rsp <- haven::read_sav(fsp)
	rvar1 <- haven::read_sav(fvar1)
	rvar2 <- haven::read_sav(fvar2)
	rvar3 <- haven::read_sav(fvar3)
	rlive <- haven::read_sav(flive)

	crops <- data.frame(
		name = c("maize", "rice", "sorghum", "cassava", "beans", "groundnuts", "bananas", "pineapple", "sunflower", "sugarcane", "sweetpotato", "mangoes", "soya", "millet", "tobacco", "tea", "watermelon", "coffee", "other"),
		crop = c("maize", "rice", "sorghum", "cassava", "common bean", "groundnut", "banana", "pineapple", "sunflower", "sugarcane", "sweetpotato", "mango", "soybean", "millet", "tobacco", "tea", "watermelon", "coffee", NA),
		yield_part = c("grain", "grain", "grain", "roots", "seed", "seed", "fruit", "fruit", "seed", "stems", "roots", "fruit", "seed", "grain", "leaves", "leaves", "fruit", "seed", NA)
	)

	# The crop data are in one file for each season and question, with one column for each crop
	tabs <- c(area="sec2a_cropsarea", harvest="sec2a_cropsharvest", price="sec2a_cropsprice", sold="sec2a_cropssoldqty", seed="sec2b_cropsseeds", fertilizer="sec2b_cropsfertilizer", manure="sec2b_cropsmanure", pesticide="sec2b_cropspesticide")
	d <- list()
	for (s in c("lr", "sr")) {
		rg <- haven::read_sav(ff[basename(ff) == paste0("sec2a_cropsgrown_", s, ".sav")])
		x <- list()
		for (i in 1:nrow(crops)) {
			j <- which(rg[[paste0(crops$name[i], "_", s)]] == 1)
			x[[i]] <- data.frame(hhid = as.character(rg$hhid)[j], season = rep(s, length(j)), name = rep(crops$name[i], length(j)), oth = as.character(rg[[paste0("other_", s, "oth")]])[j])
		}
		x <- do.call(rbind, x)
		for (tab in names(tabs)) {
			f <- paste0(tabs[tab], "_", s, ".sav")
			f <- gsub("cropsprice_(.*).sav", "crops\\1price.sav", f)
			f <- gsub("cropssoldqty_(.*).sav", "crops\\1soldqty.sav", f)
			f <- ff[basename(ff) == f]
			x[[tab]] <- NA_real_
			# there is no file for manure in the long rains
			if (length(f) == 0) next
			r <- haven::read_sav(f)
			i <- match(x$hhid, r$hhid)
			for (crop in unique(x$name)) {
				v <- grep(paste0("^", crop, "_", s, "_"), names(r), value=TRUE)
				k <- x$name == crop
				x[[tab]][k] <- as.numeric(r[[v[1]]])[i[k]]
			}
		}
		d[[s]] <- x
	}
	d <- do.call(rbind, d)

	# area in acres
	d$area[which(d$area < 0)] <- NA
	i <- which(d$area <= 0.01)
	d$area[i] <- d$area[i] * 1000
	# kg and KES
	for (v in c("harvest", "price", "sold", "seed", "fertilizer", "manure", "pesticide")) {
		d[[v]][which(d[[v]] < 0 | round(d[[v]], 3) %in% c(0.066, 0.077, 0.088, 0.099))] <- NA
		k <- which(v %in% c("harvest", "sold") & d$name != "sugarcane" & d[[v]] >= 7.5 & d[[v]] %% 1 > 0)
		d[[v]] <- d[[v]] * 1000
		d[[v]][k] <- d[[v]][k] / 1000
	}

	i <- match(d$name, crops$name)
	d$crop <- crops$crop[i]
	d$yield_part <- crops$yield_part[i]
	# other crops, as text
	oth <- data.frame(
		oth = c("vegetable", "vegetables", "green grams", "greengrams", "kunde", "lentils", "napier", "napier grass", "nappier grass", "nduma", "simsim", "soya beans", "yams"),
		crop = c("vegetable", "vegetable", "mung bean", "mung bean", "cowpea", "lentil", "napier grass", "napier grass", "napier grass", "taro", "sesame", "soybean", "yam"),
		yield_part = c("leaves", "leaves", "seed", "seed", "seed", "seed", "aboveground biomass", "aboveground biomass", "aboveground biomass", "tubers", "seed", "seed", "tubers")
	)
	i <- match(tolower(trimws(d$oth)), oth$oth)
	k <- d$name == "other"
	d$crop[k] <- oth$crop[i[k]]
	d$yield_part[k] <- oth$yield_part[i[k]]
	d <- d[!is.na(d$crop), ]

	d$field_size <- d$area * 0.4046863
	d$field_size[which(d$field_size == 0)] <- NA
	d$yield <- d$harvest / d$field_size
	d$yield[which(d$yield < 10)] <- NA
	d$yield[which(d$yield > 15000 & d$yield_part %in% c("grain", "seed"))] <- NA
	d$yield[which(d$yield > 150000)] <- NA
	d$yield_isfresh <- TRUE
	d$crop_amount_sold <- d$sold
	d$percentage_sold <- 100 * d$sold / d$harvest
	d$percentage_sold[which(d$harvest == 0 | d$percentage_sold > 100)] <- NA
	d$crop_price <- d$price
	d$crop_price[which(d$crop_price > 300 | d$crop_price == 0)] <- NA
	d$currency <- "KES"
	d$fertilizer_used <- d$fertilizer > 0
	d$seed_cost <- d$seed / d$field_size
	d$fertilizer_cost <- d$fertilizer / d$field_size
	d$fertilizer_cost[which(d$fertilizer_cost > 300000)] <- NA
	d$pesticide_cost <- d$pesticide / d$field_size
	d$OM_cost <- d$manure / d$field_size
	d$OM_used <- d$manure > 0

	# sweetpotato: the varieties that were planted in the season
	key <- paste(rvar3$hhid, rvar3$varietyname)
	other <- as.character(rvar3$varietyoth1)
	i <- which(rvar3$varietyname == "Others2")
	other[i] <- as.character(rvar3$varietyoth2)[i]
	i <- which(rvar3$varietyname == "Others3")
	other[i] <- as.character(rvar3$varietyoth3)[i]
	dvar <- data.frame(
		hhid = as.character(rvar1$hhid),
		variety = as.character(rvar1$plantedvarietyname)
	)
	i <- grep("^Others", dvar$variety)
	dvar$variety[i] <- other[match(paste(dvar$hhid, dvar$variety)[i], key)]
	dvar$variety <- carobiner::fix_name(trimws(dvar$variety), "title")
	# descriptions and unknown names are not varieties
	dvar$variety[grepl("flesh|skin|know|^White$|^Yellow$|^Red$|^Purple$|leaves|Agricult|Vegetables|Care Kenya|Mradi", dvar$variety, ignore.case=TRUE)] <- NA
	i <- match(paste(rvar1$hhid, rvar1$sec3a_plantedvariety_rowid), paste(rvar2$hhid, rvar2$sec3a_sp_planting_rowid))
	dvar$flesh_color <- c("orange", "white", "yellow", "purple")[rvar2$variety_type[i]]
	dvar$season <- as.numeric(rvar2$plantedseason[i])
	d$variety <- d$flesh_color <- NA_character_
	for (i in which(d$crop == "sweetpotato")) {
		j <- dvar$hhid == d$hhid[i] & dvar$season %in% c(match(d$season[i], c("lr", "sr")), 3)
		# only if the names of all varieties are known
		if (any(j) & !anyNA(dvar$variety[j])) d$variety[i] <- paste(sort(unique(dvar$variety[j])), collapse=";")
		if (any(j) & !anyNA(dvar$flesh_color[j])) d$flesh_color[i] <- paste(sort(unique(dvar$flesh_color[j])), collapse=";")
	}

	# sweetpotato practices in 2015
	i <- match(d$hhid, rsp$hhid)
	i[d$crop != "sweetpotato"] <- NA
	inter <- c("maize", "rice", "sorghum", "cassava", "common bean", "groundnut", "banana", "pineapple", "sunflower", "sugarcane", "papaya", "mango", "soybean", "millet", "tea", "coffee", "cowpea", "orange", "passion fruit", "avocado", "onion", "tomato", "cabbage", "sesame")
	d$intercrops <- ifelse(rsp$spintercrop[i] == 0, "none", inter[rsp$mainintercrop[i]])
	d$planting_method <- c("mounds", "ridges", "flat")[rsp$mount_ridge[i]]
	d$irrigated <- rsp$irrigation[i] == 1
	k <- !is.na(i)
	d$OM_used[k] <- (rsp$manuretech[i] == 1)[k]
	d$seed_source <- c("own farm", "farmer in the village", "farmer in the village", "farmer outside the village", "farmer outside the village", "research station", "NGO", "vine multiplier", "farmer organization", NA)[rsp$source_vines[i]]

	# land of the household in the season, in acres
	i <- match(d$hhid, rland$hhid)
	for (v in c("landaccess", "owned", "leasedin", "leasedout")) {
		x <- ifelse(d$season == "lr", as.numeric(rland[[paste0(v, "_lr")]])[i], as.numeric(rland[[paste0(v, "_sr")]])[i])
		x <- ifelse(x <= 0.02, x * 1000, x) * 0.4046863
		d[[c(landaccess="farmland", owned="farmland_owned", leasedin="farmland_rentedin", leasedout="farmland_rentedout")[v]]] <- x
	}
	d$farmland[which(d$farmland == 0)] <- NA
	d$n_fields <- as.integer(rplots$num_plots)[match(d$hhid, rplots$hhid)]
	d$season <- ifelse(d$season == "lr", "long rains", "short rains")

	i <- match(d$hhid, rhead$hhid)
	d$age <- as.numeric(rhead$c1_age)[i]
	d$age[which(d$age < 0)] <- NA
	d$hh_size <- as.numeric(rhead$num_hhmembers)[i]
	d$hh_size[which(d$hh_size == 0)] <- NA
	d$education <- c("none", "primary incomplete", "primary", "secondary incomplete", "secondary", "tertiary", "tertiary incomplete", "adult education", "adult education incomplete", NA)[rhead$c2_hheducation[i]]
	d$occupation <- c("farming", "farm employment", "non-farm employment", "student", "other")[rhead$c4_occptn[i]]

	i <- match(d$hhid, rhh$hhid)
	d$sex <- c("male", "female")[rhh$a6_hhhgender[i]]
	d$country <- "Kenya"
	d$adm1 <- c("Bungoma", "Busia", "Homa Bay", "Migori")[rhh$a11_county[i]]
	d$adm2 <- carobiner::fix_name(as.character(haven::as_factor(rhh$a11_subcounty)), "title")[i]
	d$location <- carobiner::fix_name(gsub("/", " / ", as.character(haven::as_factor(rhh$a12_ward))), "title")[i]
	# latitude, longitude, altitude, accuracy
	gps <- strsplit(trimws(as.character(rhh$a15_gpsloc)), " ")
	gps <- do.call(rbind, lapply(gps, function(x) as.numeric(x[1:4])))
	d$latitude <- gps[i,1]
	d$longitude <- gps[i,2]
	d$elevation <- gps[i,3]
	d$elevation[which(d$elevation < 500)] <- NA
	d$geo_uncertainty <- gps[i,4]
	d$geo_from_source <- TRUE

	d$trial_id <- "AVCD OFSP baseline"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$planting_date <- "2015"
	d$interview_date <- substr(as.character(rhh$a2_dateofsurvey), 1, 10)[i]
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- ifelse(d$fertilizer_used, NA, 0)

	d[c("name", "oth", "area", "harvest", "price", "sold", "seed", "fertilizer", "manure", "pesticide")] <- NULL
	rownames(d) <- NULL

	animals <- c("cattle", "cattle", "cattle", "cattle", "cattle", "goat", "sheep", "donkey", "pig", "chicken", "duck", "rabbit", NA)
	long <- data.frame(
		hhid = as.character(rlive$hhid),
		animal = animals[rlive$livestock_type],
		heads = as.numeric(rlive$currentstock)
	)
	long$heads[which(long$heads < 0)] <- NA
	long <- long[!is.na(long$animal) & !is.na(long$heads) & long$hhid %in% d$hhid, ]
	# bulls, cows, heifers, calves and oxen are all cattle
	long <- aggregate(long["heads"], long[c("hhid", "animal")], sum)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
