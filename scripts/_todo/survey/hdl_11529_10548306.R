# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# field_size_farmer: size of the field as estimated by the farmer, ha (as in hdl:11529/11013; field_size = measured with GPS here)
# grain_moisture: moisture of the grain sample, % (as in hdl:11529/11013)

## NEW VALUES
# disease: "maize lethal necrosis"
# previous_crop: "black pepper"

carob_script <- function(path) {

"
TAMASA Agronomy Panel Survey (APS) 2016: Household and maize crop-cut data from Nigeria

This dataset contains household survey and maize crop-cut data collected in Kaduna, Kano, and Katsina States, Nigeria, during 2016, as part of the Taking Maize Agronomy to Scale in Africa (TAMASA) project. The data were collected through the Agronomy Panel Survey (APS) and include information on farming households, agricultural practices, community characteristics, and maize yield measurements.
"

issues <- "
	The file has one input for the focal plot; the file with the other inputs was not published. fertilizer_type is not complete.
	40 household codes were used for 83 records; these got a suffix (_1, _2, _3) and cannot be merged with the crop cuts.
	Crop cuts of 42 farms could not be linked to a household; 25 codes are not in the survey and 17 were used more than once.
	The yield is 10 times the grain of a sample of 10% of the cobs; the samples may not be exactly 10%.
	For about one third of the farms the grain is less than 25% or more than 90% of the weight of the cobs.
	The distances between plants of 116 and 230 cm are kept; most others are at most 84 cm.
"

notes <- "
	One record for each household: the management of its maize plot (focal plot) in 2016, and the yield if there is a crop cut.
	372 households have a crop cut (hhid is the key). 42 more records only have a crop cut.
	The long table has the quadrats of the crop cuts (hhid, rep) and the animals of the household (hhid, animal, heads).
	The crop cuts have up to three quadrats of 25 m2. d has the mean; the yield is only known for the farm.
	The cobs were weighed fresh. The samples were dried in the sun, shelled, weighed and tested for moisture.
	Coordinates, elevation, and names of wards and villages were removed from this dataset; they are from hdl:11529/11154.
	hdl:11529/11154 has the same 414 crop cuts, with the same yield, but no household data.
	Households without a crop cut have the median coordinates of the crop cuts in their village, ward or LGA.
	KD is Kaduna, KN is Kano and KT is Katsina. The local government areas (adm2) are only known by their code.
	One crop cut (KT0105) had LGA KT03 in hdl:11529/11154; it is KT01 here, as in its code.
	Three households were in the data twice (same answers); one record was kept.
	Plant stands of 3100 (KD01010206), 2275 (KT03010105) and 1 with 60 cobs (KT03061002) in 25 m2 are not possible; NA.
	Three quadrats with 0 stands and no other data were removed.
	The weight of the cobs of 10 quadrats is not possible (more than 0.6 or less than 0.01 kg per cob); NA.
	The number of cobs of two quadrats is not possible (2 and 12 cobs on 21 and 106 plants); NA.
	seed_rate is only known for households with a crop cut (GPS area); rates above 250 kg/ha were set to NA.
	OM_used is the use of animal manure or compost on the plot, or as the first input.
	Numbers of 121240 and 8090 chickens and 2000 cattle were removed.
	A household size and seed amount of zero were set to NA.
	intercropped is what the farmer said; for 45 farms that does not agree with the intercrop in the crop cut.
	NOT PROCESSED: weight of the intercrop (species not known), weight of the samples of 10% of the cobs.
	NOT PROCESSED: amounts of inputs and residues; farm expenses, choice experiment, assets, credit, food security.
	MISSING: area of plots without a crop cut, harvest reported by the farmer, members of the household, other inputs.
"

	uri <- "hdl:11529/10548306"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)
	ff_gps <- carobiner::get_data("hdl:11529/11154", path, "survey")

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT;KUL",
		publication = NA,
		project = "TAMASA",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	r <- carobiner::read.excel(ff[basename(ff) == "NG_APS_HH_main_2016 (blurred).xlsx"], sheet="data", guess_max=2000)
	r_cc <- carobiner::read.excel(ff[basename(ff) == "NG_APS_CC_Yield_2016 (blurred).xlsx"], sheet="Data")
	r_gps <- carobiner::read.excel(ff_gps[basename(ff_gps) == "NG_APS_CC_Yield_2016.xlsx"], sheet="Data")

	# the same household and answers: KD04010103, KD06030503, KT01040504
	r <- r[!(r$hhid %in% c("KD04010103", "KD06030503", "KT01040504") & duplicated(r$hhid)), ]
	code <- r$hhid
	i <- code %in% code[duplicated(code)]
	r$hhid[i] <- paste0(code[i], "_", ave(seq_along(code), code, FUN=seq_along)[i])

	crop_names <- c(maize="maize", sorghum="sorghum", soyabeans="soybean", chilies="chili pepper", beans="common bean", cowpeas="cowpea",
		bulrush_millet="pearl millet", bulrush_mil="pearl millet", pearl_millet="pearl millet", finger_mil="finger millet", groundnut="groundnut",
		paddy="rice", cocoyams="taro", onions="onion", okra="okra", tomatoes="tomato", cassava="cassava", yams="yam", sugar_cane="sugarcane",
		sugarcane="sugarcane", sweet_potatoes="sweetpotato", pigeon_pea="pigeon pea", green_gram="mung bean", chick_peas="chickpea",
		bambara_n="bambara groundnut", sunflower="sunflower", cabbage="cabbage", spinach="spinach", carrot="carrot", amaranths="amaranth",
		pumpkins="pumpkin", cotton="cotton", black_pe="black pepper", finger_millet="finger millet", bulrush_millets="pearl millet",
		pepper="chili pepper", watermelon="watermelon", egg_plant="eggplant", banana="banana")

	intercrops <- r[, c("i1_crop", "i2_crop", "i3_crop", "i4_crop")]
	intercrops[intercrops == r$mc_crop] <- NA
	previous <- r[, grep("^history_y1_m2_", names(r))]
	pnames <- crop_names[gsub("history_y1_m2_", "", names(previous))]
	previous <- previous == "True" | previous == "TRUE"
	previous[is.na(previous)] <- FALSE

	till <- c(handhoe="hoeing", basins="basins", zerotill="none", ploughing="ploughing", ridging="ridge tillage", mounding="hilling")
	fert <- c(npk="NPK", npk_15_15_15="NPK", npk_20_10_10="NPK", urea="urea", ssp="SSP")
	om <- c(cowmanure="cattle dung", chickenmanure="poultry manure", othermanure="animal dung", composta="compost", compostp="compost")
	month <- c(mar="03", apr="04", may="05", jun="06", jul="07", sep="09", nov="11")

	d <- data.frame(
		hhid = r$hhid,
		trial_id = r$hhid,
		code = code,
		country = "Nigeria",
		adm1 = c(KD="Kaduna", KN="Kano", KT="Katsina")[r$state],
		adm2 = r$lga,
		is_survey = TRUE,
		on_farm = TRUE,
		interview_date = as.character(as.Date(r$enumdate)),
		hh_size = ifelse(r$hhsize == 0, NA, r$hhsize),
		electricity = r$mpi3 == "yes",
		crop = crop_names[r$mc_crop],
		planting_date = paste0("2016-", month[r$mc_pmo]),
		intercropped = r$i1_bin == "yes",
		intercrops = apply(intercrops, 1, function(i) paste(sort(unique(na.omit(crop_names[i]))), collapse=";")),
		previous_crop = apply(previous, 1, function(i) paste(unique(na.omit(pnames[i])), collapse=";")),
		variety_type = c(local_recycled="local, recycled", improved_recycled="improved, recycled", local_purchased="local", improved_purchased="improved")[r$mseed2],
		# number of units * kg
		seed_amount = r$mseed3 * c(kg=1, bag_2_kg=2, bag_5_kg=5, bag_10_kg=10, bag_25_kg=25, bag_50_kg=50, bag_90_kg=90, bag_100_kg=100)[r$mseed4],
		seed_source = c(ownproduction="own production", smalltrader="small trader", otherfarmer="other farmer", extensionagent="extension agent",
			stockist_agent="stockist", cooperative="cooperative", otherfarmergroup="farmer group", largecompany="large company", NGOCBO="NGO")[r$mseed6],
		fertilizer_used = r$fertilizer_bin == "yes" | r$inptype %in% names(fert),
		fertilizer_type = fert[r$inptype],
		OM_used = r$inptype %in% names(om) | r$fmanr_cons3 %in% "yes" | r$cmanr_cons3 %in% "yes",
		OM_type = om[r$inptype],
		herbicide_used = ifelse(r$inptype == "herbicide", TRUE, NA),
		fungicide_used = ifelse(r$inptype == "fungicide", TRUE, NA),
		land_prep_method = sapply(strsplit(r$till_1, " "), function(i) paste(na.omit(till[i]), collapse=";")),
		weeding_times = as.integer(r$weedings),
		irrigated = r$irrig_bin == "yes",
		irrigation_method = c(bucket="manual", piped="unknown", pump="unknown", furrow="furrow", other="unknown")[r$irrig_type],
		# minutes of walking, at 5 km/h
		field_distance = ifelse(r$wlk < 0, NA, r$wlk / 60 * 5),
		landscape_position = c(high="upper slope", med="middle slope", low="lower slope")[r$position],
		land_form = c(flat="flat", moderateslope="moderate slope", moderateterraced="moderate terraced", steepslope="steep slope")[r$slpe],
		soil_quality = c(infertile="not fertile", moderate="moderate", fertile="fertile", veryfertile="very fertile")[r$fertility],
		striga_infected = ifelse(r$striga_bin == "dontknow", NA, r$striga_bin == "yes"),
		disease = ifelse(r$disease_choice == "mln", "maize lethal necrosis", NA)
	)
	for (v in c("intercrops", "previous_crop", "land_prep_method")) d[[v]][d[[v]] == ""] <- NA
	d$intercrops[!d$intercropped] <- "none"
	i <- !d$fertilizer_used
	d$fertilizer_type[i] <- "none"
	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- ifelse(i, 0, NA)
	d$OM_type[!d$OM_used] <- "none"

	## crop cuts
	cc <- data.frame(
		code = r_cc$hhid,
		yield = r_cc$`12%_yield(kg/ha)`,
		yield_moisture = 12,
		grain_moisture = r_cc$avgmc,
		field_size = r_cc$area_gps,
		field_size_farmer = r_cc$area_est,
		plot_area = 25, # m2
		row_spacing = r_cc$`rowdist(cm)`,
		plant_spacing = r_cc$`plantdis(cm)`,
		harvest_date = as.character(as.Date(r_cc$enum_date))
	)
	quad <- lapply(1:3, function(i) {
		data.frame(
			code = r_cc$hhid,
			rep = i,
			stands = r_cc[[paste0("q", i, "_stands")]],
			cobs = r_cc[[paste0("q", i, "_ncobs")]],
			weight = r_cc[[paste0("q", i, "_cobswgt1")]],
			intercrop = r_cc[[paste0("q", i, "_intrcrpwgt")]]
		)
	})
	quad <- do.call(rbind, quad)
	# 2 and 12 cobs for 21 and 106 plant stands (KD02020505, KT03030602)
	quad$cobs[which(quad$cobs < quad$stands / 5)] <- NA
	quad$stands[which(quad$stands < 2 | quad$stands > 1000)] <- NA
	# weight per cob in kg
	w <- quad$weight / quad$cobs
	quad$weight[which(w > 0.6 | w < 0.01)] <- NA
	# from 25 m2 to ha
	dquad <- data.frame(
		hhid = quad$code,
		rep = quad$rep,
		plant_density = quad$stands * 400,
		cob_density = quad$cobs * 400,
		fwy_cobs = quad$weight * 400
	)
	v <- c("plant_density", "cob_density", "fwy_cobs")
	dquad <- dquad[rowSums(!is.na(dquad[, v])) > 0, ]
	means <- aggregate(dquad[, v], list(code=dquad$hhid), mean, na.rm=TRUE)
	means[is.na(means)] <- NA
	cc <- merge(cc, means, by="code", all.x=TRUE)
	# a weight larger than zero for the intercrop in any of the quadrats
	inter <- aggregate(quad["intercrop"] > 0, quad["code"], function(x) if (all(is.na(x))) NA else any(x, na.rm=TRUE))
	names(inter)[2] <- "cut_intercropped"
	cc <- merge(cc, inter, by="code", all.x=TRUE)

	# a code that was used for more than one household does not identify the farm
	d$hh_unique <- d$hhid == d$code
	cc$hh_unique <- TRUE
	d <- merge(d, cc, by=c("code", "hh_unique"), all=TRUE)
	d$crop_cut <- !is.na(d$plot_area)
	d$seed_rate <- d$seed_amount / d$field_size
	d$seed_rate[which(d$seed_rate == 0 | d$seed_rate > 250)] <- NA
	d$seed_amount <- NULL

	# farms with a crop cut, but no household data
	i <- is.na(d$hhid)
	d$hhid[i] <- d$code[i]
	d$intercropped[i] <- d$cut_intercropped[i]
	d$cut_intercropped <- NULL
	d$trial_id <- d$hhid
	d$country <- "Nigeria"
	d$adm1[i] <- c(KD="Kaduna", KN="Kano", KT="Katsina")[substr(d$code[i], 1, 2)]
	d$adm2[i] <- substr(d$code[i], 1, 4)
	d$is_survey <- TRUE
	d$on_farm <- TRUE
	d$crop[i] <- "maize"
	d$planting_date[i] <- "2016"
	d$yield_part <- ifelse(d$crop_cut, "grain", NA)

	## coordinates and names
	gps <- data.frame(
		code = r_gps$hhid,
		vcode = substr(r_gps$hhid, 1, 8),
		wcode = substr(r_gps$hhid, 1, 6),
		adm2 = substr(r_gps$hhid, 1, 4),
		adm3 = r_gps$ward,
		location = r_gps$village,
		latitude = r_gps[["_gps_latitude"]],
		longitude = r_gps[["_gps_longitude"]],
		elevation = r_gps[["_gps_altitude"]]
	)
	gps$elevation[gps$elevation == 0] <- NA
	d$vcode <- substr(d$code, 1, 8)
	d$wcode <- substr(d$code, 1, 6)
	# the most common spelling of the names of the wards and villages
	wards <- aggregate(gps[, "adm3", drop=FALSE], gps[, "wcode", drop=FALSE], function(i) names(sort(table(i), decreasing=TRUE))[1])
	villages <- aggregate(gps[, "location", drop=FALSE], gps[, "vcode", drop=FALSE], function(i) names(sort(table(i), decreasing=TRUE))[1])
	d <- merge(d, wards, by="wcode", all.x=TRUE)
	d <- merge(d, villages, by="vcode", all.x=TRUE)

	xy <- c("latitude", "longitude")
	v <- aggregate(gps[, xy], gps[, "vcode", drop=FALSE], stats::median)
	names(v)[2:3] <- c("vlat", "vlon")
	w <- aggregate(gps[, xy], gps[, "wcode", drop=FALSE], stats::median)
	names(w)[2:3] <- c("wlat", "wlon")
	a <- aggregate(gps[, xy], gps[, "adm2", drop=FALSE], stats::median)
	names(a)[2:3] <- c("alat", "alon")
	p <- data.frame(gps[, c("code", xy, "elevation")], hh_unique=TRUE)
	d <- merge(d, p, by=c("code", "hh_unique"), all.x=TRUE)
	d <- merge(d, v, by="vcode", all.x=TRUE)
	d <- merge(d, w, by="wcode", all.x=TRUE)
	d <- merge(d, a, by="adm2", all.x=TRUE)
	d$geo_from_source <- !is.na(d$latitude)
	d$geo_source <- ifelse(d$geo_from_source, NA, ifelse(!is.na(d$vlat), "median of the crop cuts in the village",
			ifelse(!is.na(d$wlat), "median of the crop cuts in the ward", "median of the crop cuts in the LGA")))
	d$latitude <- ifelse(!is.na(d$latitude), d$latitude, ifelse(!is.na(d$vlat), d$vlat, ifelse(!is.na(d$wlat), d$wlat, d$alat)))
	d$longitude <- ifelse(!is.na(d$longitude), d$longitude, ifelse(!is.na(d$vlon), d$vlon, ifelse(!is.na(d$wlon), d$wlon, d$alon)))
	d <- d[, !(names(d) %in% c("code", "vcode", "wcode", "hh_unique", "vlat", "vlon", "wlat", "wlon", "alat", "alon"))]

	## livestock, number owned in 2016
	animals <- c(ls2a="cattle", ls2b="cattle", ls2g="sheep", ls2h="goat", ls2i="goat", ls2j="pig", ls2k="chicken", ls2l="chicken",
		ls2m="duck;goose", ls2n="turkey", ls2o="rabbit", ls2p="guinea fowl")
	long <- lapply(names(animals), function(v) data.frame(hhid=r$hhid, animal=animals[[v]], heads=r[[v]]))
	long <- do.call(rbind, long)
	long <- long[!is.na(long$heads) & long$heads > 0 & long$heads <= 1000, ]
	long <- aggregate(long[, "heads", drop=FALSE], long[, c("hhid", "animal")], sum)

	dlong <- carobiner::bindr(dquad, long)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
