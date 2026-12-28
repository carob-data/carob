# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# yield_green: harvested fresh (green), before maturity, kg/ha (checked: yield, yield_fresh; that is at maturity)
# house_distance_min: walking distance from the house to the field in minutes (checked: house_distance has no unit)
# erosion_control: does the field have permanent erosion control? (checked: management_practices)
# slope_class: slope of the field in classes (checked: land_slope is in degrees)
# soil_acidity: does the farmer think that the soil is acid? (checked: soil_constraint, soil_acidity_sat)
# years_cultivated: number of years out of the last 10 that the field was cultivated (checked: years_fallow)
# management_practices: soil and residue management practices used on the field (checked: land_prep_method, land_form)

## NEW VALUES
# season: meher, belg (main and short rainy season in Ethiopia)
# crop: anchote (Coccinia abyssinica)

carob_script <- function(path) {

"
Tamasa APS Ethiopia 2016

Agronomy Panel Survey
"

issues <- "
	Yields are from the amount that the farmer reported and the area of the field; they are not measured.
	Maize field J1-6402 5 has 1500 kg from 0.0375 ha (40 t/ha); expected yield set to NA. Seven other maize yields are between
	10.7 and 16 t/ha and are probably too high because of errors in the area of small fields; kept.
	Some yields of other crops are also extreme (e.g. niger 24 t/ha, khat 32 t/ha, tomato 42 t/ha), mostly on small fields; kept.
	If a field has no intercrops, but the crop area is below 100% (10 fields), it is not clear what is on the rest of the field.
	The unit of the green harvest is given as kg \"dry equivalent\" and also as fresh kg; assumed to be fresh.
"

notes <- "
	The 2016 data have all fields of 336 households in the Meher and Belg seasons, and details for the maize field
	(plot 1) that was selected in each household.
	duplicate_of: the 712 crop cuts of 2015 are also in hdl:11529/10548214 (Bako, 100), hdl:11529/10548216 (CSA, 382) and
	hdl:11529/10548215 (EIAR, 230). These datasets have the exact coordinates and more variables. Only the main variables are used here.
	One record per field and crop. The household is hhid and trial_id.
	Yield is the dry harvest (kg) divided by the area of the field and the fraction of the crop. For intercrops it is per ha of the crop.
	If the crop was not harvested yet at the time of the survey (November - December 2016) the amount is an estimate by the farmer.
	That is expected_yield and not yield.
	For vegetables, roots, fruits and khat the fresh harvest is the yield if there is no dry harvest.
	For other crops with only a fresh harvest there is no yield, but there is yield_green (e.g. maize sold as green cobs).
	Records without harvest (e.g. young coffee and khat) are kept because they have the crop, area and management.
	Months are of the Ethiopian calendar; converted to dates, using the middle of the week (of 1 to 4) in the month.
	NPS in Ethiopia has 19% N, 38% P2O5 and 7% S. Fertilizer is known for the selected fields only.
	The files have no coordinates. The names of the kebeles were georeferenced. For four kebeles the coordinates that were used
	before are 40 to 230 km outside of the study area (latitude 7.64 to 9.18 and longitude 36.91 to 37.36 in the metadata); these and
	kebeles without coordinates have the centroid of the woreda.
	Bako Tibe is in West Shewa (one field had East Wollega).
	NOT PROCESSED: cost and quantity of inputs per household (not by field); costs of hired labour for each activity and the
	labour by activity (labour is the sum); land disputes and ownership details; amounts of insecticide (liters of unknown product);
	previous maize production; fertilizer types used from 2004 to 2008 (Ethiopian calendar).
"

	uri <- "hdl:11529/10548305"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIMMYT",
		publication = NA,
		project = "TAMASA",
		related_to = "overlaps:hdl_11529_10548214;overlaps:hdl_11529_10548215;overlaps:hdl_11529_10548216",
		carob_date = "2025-08-05",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 80
	)

	f1 <- ff[basename(ff) == "TAMASA_ET_APS_ALL_PLOTS_Meher_2016.xlsx"]
	f2 <- ff[basename(ff) == "TAMASA_ET_APS_ALL_PLOTS_Belg_2016.xlsx"]
	f3 <- ff[basename(ff) == "TAMASA_ET_APS_FOCAL_PLOT_2016.xlsx"]

	# all fields
	r1a <- carobiner::read.excel(f1, sheet="Characterstics_all_plots_2016")
	# production and family labour by field, Meher and Belg
	r1b <- carobiner::read.excel(f1, sheet="Prod&family labor_Meher_2016")
	r1c <- carobiner::read.excel(f1, sheet="Hired services_Meher_2016")
	r2a <- carobiner::read.excel(f2, sheet="Belg_production_2016 ")
	r2b <- carobiner::read.excel(f2, sheet="Belg_family labor_2016")
	r2c <- carobiner::read.excel(f2, sheet="Belg_hired_services_2016")
	# the selected maize field: management, inputs, practices, planting, crop history
	r3a <- carobiner::read.excel(f3, sheet="Focal_plot_merged_2016")
	r3b <- carobiner::read.excel(f3, sheet="Input_focal_2016")
	r3c <- carobiner::read.excel(f3, sheet="Other_mgt_focal_2016")
	r3d <- carobiner::read.excel(f3, sheet="Planting_focal_2016")
	r3e <- carobiner::read.excel(f3, sheet="Agronomic_history_2016")

	# from the Ethiopian calendar (month and week in the 2015/16 season) to the date in the middle of the week
	et_date <- function(month, week) {
		start <- c(Hidar="2015-11-11", Tahasas="2015-12-11", Tir="2016-01-10", Yekatit="2016-02-09", Megabit="2016-03-10",
			Miyazia="2016-04-09", Ginbot="2016-05-09", Sane="2016-06-08", Hamle="2016-07-08", Nahase="2016-08-07",
			Nehase="2016-08-07", Meskerem="2016-09-11")
		week[week > 4] <- NA
		x <- as.Date(start[month])
		out <- as.character(x + 7 * week - 4)
		ifelse(is.na(week), substr(as.character(x), 1, 7), out)
	}

	d1 <- data.frame(
		hhid = r1a$hhid,
		plot_id = as.character(r1a$plotid),
		field_size = r1a$p1,
		house_distance_min = r1a$p2,
		land_use = r1a$p3,
		land_tenure = r1a$p4,
		irrigated = r1a$p8 == "yes",
		erosion_control = r1a$p10 == "yes"
	)
	d1$irrigated[r1a$p8 == "Missing"] <- NA
	d1$erosion_control[r1a$p10 == "Missing"] <- NA
	d1$land_tenure <- carobiner::replace_values(d1$land_tenure,
		c("wned", "borrowed without compensation", "Missing"), c("owned", "borrowed", NA))

	# Labour is in days; -9, 97 and 208 are codes for missing values
	labour <- function(x) {
		x <- as.matrix(x)
		x[x < 0 | x == 97 | x == 208] <- NA
		out <- rowSums(x, na.rm=TRUE)
		ifelse(rowSums(!is.na(x)) == 0, NA, out)
	}
	
	# one record for each of up to three crops (a, b, c) in a field
	d2a <- lapply(c("a", "b", "c"), \(i) data.frame(
		season = "meher",
		hhid = r1b$hhid,
		adm2 = r1b$zone,
		adm3 = r1b$woreda,
		location = r1b$kebele,
		plot_id = as.character(r1b$plotid),
		crop = r1b[[paste0("c3", i)]],
		other = r1b[[paste0("c3", i, "_other")]],
		area = r1b[[paste0("c4", i)]],
		harvested = r1b[[paste0("c5", i)]],
		fresh = r1b[[paste0("c6", i)]],
		dry = r1b[[paste0("c7", i)]],
		previous_crop = r1b$c9,
		land_prep_traction = r1b$traction,
		land_prep_times = r1b$nplough,
		plot_labour_hh = labour(r1b[, grep("^flab_[lpwh]", names(r1b))])
	))
	d2b <- lapply(c("a", "b"), \(i) data.frame(
		season = "belg",
		hhid = r2a$hhid,
		adm2 = r2a$zone,
		adm3 = r2a$woreda,
		location = r2a$kebele,
		plot_id = as.character(r2a$plotid),
		crop = r2a[[paste0("bc3", i)]],
		other = r2a[[paste0("bc3", i, "_oth")]],
		area = r2a[[paste0("bc4", i)]],
		harvested = r2a[[paste0("bc5", i)]],
		fresh = r2a[[paste0("bc6", i)]],
		dry = r2a[[paste0("bc7", i)]],
		previous_crop = r2a$bc9
	))
	d <- do.call(carobiner::bindr, c(d2a, d2b))
	d <- d[!is.na(d$crop) & (d$crop != "Missing"), ]
	d$dry[d$dry == -99] <- NA

	i <- grepl("^Other", d$crop) & !(d$other %in% c(NA, "missing", "Missing"))
	d$crop[i] <- d$other[i]
	oldcrop <- c("Chat (khat/miraa)", "Hop (Gesho)", "Nigerseed / nug", "Red teff", "White teff", "Mixed teff", "Bread wheat",
		"Durum wheat", "Field peas /ater", "Faba beans", "Desi chickpea", "Kabuli chickpea", "Haricot bean", "Haricot Bean", "Irish potato",
		"Soya bean", "Sweet potato", "Sugar cane", "Rapeseed/gomenzer", "Enset+", "Enser", "Taro(Godere)", "Taro/Godere", "Tarro", "Tarrow", "Soya bean ", "Other cereal", "Otherfodder", "Linseed", "Finger millet", "Other root/veg", "Other legume",
		"Other oil crop", "Other perennial crop", "Unchote", "Onion", "Barley", "Pepper", "Missing")
	newcrop <- c("khat", "gesho", "niger", "teff", "teff", "teff", "wheat",
		"durum wheat", "pea", "faba bean", "chickpea", "chickpea", "common bean", "common bean", "potato",
		"soybean", "sweetpotato", "sugarcane", "rapeseed", "enset", "enset", "taro", "taro", "taro", "taro", "soybean", "unknown", "forage crop", "flax", "finger millet", "vegetable", "legume",
		"unknown", "unknown", "anchote", "onion", "barley", "pepper", NA)
	d$variety <- ifelse(d$crop %in% c("Red teff", "White teff", "Mixed teff", "Desi chickpea", "Kabuli chickpea"), tolower(d$crop), NA)
	d$crop <- tolower(carobiner::replace_values(d$crop, oldcrop, newcrop, must_have=FALSE))
	d$crop <- gsub("^soya bean$", "soybean", gsub("^enser$", "enset", d$crop))
	d$previous_crop <- tolower(carobiner::replace_values(d$previous_crop, oldcrop, newcrop, must_have=FALSE))

	# other crops in the same field
	key <- paste(d$season, d$hhid, d$plot_id)
	d$intercrops <- sapply(seq_along(key), \(i) paste(unique(d$crop[(key == key[i]) & (d$crop != d$crop[i])]), collapse=";"))
	d$intercrops[d$intercrops == ""] <- "none"
	d$intercropped <- d$intercrops != "none"

	d <- merge(d, d1, by=c("hhid", "plot_id"), all.x=TRUE)

	d$intercrop_fraction <- ifelse(d$intercropped, d$area / 100, NA)
	size <- d$field_size * d$area / 100
	isfresh <- d$crop %in% c("vegetable", "onion", "tomato", "cabbage", "kale", "potato", "sweetpotato", "taro", "anchote", "enset",
		"garlic", "pepper", "khat", "banana", "mango", "avocado", "papaya", "sugarcane", "unknown")
	production <- ifelse(isfresh & !(d$dry %in% 1:1e6 | d$dry > 0), d$fresh, d$dry)
	production[production == 0] <- NA
	done <- d$harvested %in% "yes"
	d$yield <- ifelse(done, production / size, NA)
	d$expected_yield <- ifelse(!done, production / size, NA)
	d$expected_yield[d$expected_yield > 39000] <- NA
	d$yield_green <- ifelse(isfresh | d$fresh == 0, NA, d$fresh / size)
	d$yield_isfresh <- TRUE
	d$yield_moisture <- as.numeric(NA)
	d$other <- d$area <- d$harvested <- d$fresh <- d$dry <- NULL

	d$land_prep_traction <- carobiner::replace_values(d$land_prep_traction,
		c("oxen", "Hand hoe", "mech", "Other"), c("animal", "manual", "tractor", "unknown"))
	d$land_prep_times[d$land_prep_times > 16] <- NA
	d$land_prep_times <- as.integer(d$land_prep_times)

	# hired labour
	d3 <- data.frame(
		season = rep(c("meher", "belg"), c(nrow(r1c), nrow(r2c))),
		hhid = c(r1c$hhid, r2c$hhid),
		plot_id = as.character(c(r1c$plotid, r2c$plotid)),
		hired_labour = c(r1c$flaborv, r2c$hlpu) == "yes",
		labour_cost = c(rowSums(r1c[, c("hire_ll", "hire_pl", "hire_wl", "hire_hl")]), rowSums(r2c[, c("hire_llh", "hire_plh", "hire_wlh", "hire_hlh")]))
	)
	d3 <- d3[!is.na(d3$plot_id), ]
	d <- merge(d, d3, by=c("season", "hhid", "plot_id"), all.x=TRUE)
	# from the field to 1 ha
	d$labour_cost <- d$labour_cost / d$field_size
	d$currency <- "ETB"

	# management of the selected field
	weeding <- data.frame(
		w1 = et_date(r3a$wd1mo, r3a$wd1wk),
		w2 = et_date(r3a$wd2mo, r3a$wd2wk),
		w3 = et_date(r3a$wd3m0, r3a$wd3wk)
	)
	method <- data.frame(r3a$wd1type, r3a$wd2type, r3a$wd3type)
	d4 <- data.frame(
		hhid = r3a$hhid,
		slope_class = carobiner::replace_values(r3a$slpe, "fla", "flat"),
		landscape_position = tolower(r3a$pos_p),
		irrigation_method = c("furrow irrigation"="furrow", "watering can"="manual", "treadle pump"="manual")[r3a$irr2],
		soil_quality = gsub(" \\(.*", "", r3a$fertility),
		soil_acidity = r3a$acidty,
		disease_incidence = r3a$disease,
		striga_infected = r3a$striga == "yes",
		years_cultivated = ifelse(r3a$cult < 0, NA, r3a$cult),
		land_prep_date = et_date(r3a$prepsoil, 5),
		land_prep_method = ifelse(grepl("Minimum", r3a$till1), "minimum tillage", ifelse(grepl("hoe", r3a$till1), "hoeing", "ploughing")),
		weeding_times = as.integer(r3a$weed),
		weeding_dates = apply(weeding, 1, \(i) paste(na.omit(i), collapse=";")),
		weeding_method = apply(method, 1, \(i) paste(unique(i[i %in% c("manual", "chemical")]), collapse=";")),
		variety = r3a$seed2,
		variety_type = tolower(r3a$seed1),
		seed_amount = r3a$seed3,
		seed_source = tolower(r3a$seed5),
		fertilizer_used = r3a$chemfert == "yes"
	)
	d4$variety[r3a$seed2 %in% "Other"] <- r3a$seed2_oth[r3a$seed2 %in% "Other"]
	d4$variety[d4$variety %in% "NA"] <- NA
	d4$landscape_position[d4$landscape_position == "missing"] <- NA
	d4$soil_quality[d4$soil_quality == "Missing"] <- NA
	d4$weeding_method[d4$weeding_method == ""] <- NA
	d4$weeding_method <- gsub("chemical", "herbicide", d4$weeding_method)

	d5 <- data.frame(
		hhid = r3d$hhid,
		planting_date = et_date(r3d$month, r3d$week)
	)[r3d$crop == "Maize", ]
	d5 <- d5[!duplicated(d5$hhid), ]
	d4 <- merge(d4, d5, by="hhid", all.x=TRUE)

	# fertilizer: one row per product and household, kg per field
	i <- r3b$inptype %in% c("NPS", "UREA", "DAP") & (r3b$amd3b != "missing")
	d6 <- data.frame(
		hhid = r3b$hhid,
		type = gsub("UREA", "urea", r3b$inptype),
		amount = r3b$amd3a,
		date = et_date(r3b$amd2a, r3b$amd2b)
	)[i, ]
	d6 <- d6[order(d6$hhid, d6$date), ]
	kg <- function(p) tapply(d6$amount * (d6$type == p), d6$hhid, sum)
	d6 <- data.frame(
		hhid = sort(unique(d6$hhid)),
		fertilizer_type = tapply(d6$type, d6$hhid, \(i) paste(unique(i), collapse=";")),
		fertilizer_date = tapply(d6$date, d6$hhid, \(i) paste(unique(na.omit(i)), collapse=";")),
		fertilizer_amount = tapply(d6$amount, d6$hhid, sum),
		N_fertilizer = kg("urea") * 0.46 + kg("NPS") * 0.19 + kg("DAP") * 0.18,
		P_fertilizer = (kg("NPS") * 0.38 + kg("DAP") * 0.46) / 2.29,
		K_fertilizer = 0,
		S_fertilizer = kg("NPS") * 0.07
	)
	d4 <- merge(d4, d6, by="hhid", all.x=TRUE)

	om <- r3b$inptype %in% grep("Compost", r3b$inptype, value=TRUE)
	d7 <- data.frame(
		hhid = r3b$hhid[om],
		OM_amount = r3b$amd3a[om],
		OM_type = "compost"
	)
	d4 <- merge(d4, d7, by="hhid", all.x=TRUE)
	d4$OM_used <- !is.na(d4$OM_amount)
	pesticide <- \(p) r3b[r3b$inptype %in% p, ]
	d8 <- data.frame(
		hhid = pesticide("Insecticide")$hhid,
		insecticide_used = TRUE,
		insecticide_dates = et_date(pesticide("Insecticide")$amd2a, pesticide("Insecticide")$amd2b)
	)
	d8 <- d8[!duplicated(d8$hhid), ]
	d4 <- merge(d4, d8, by="hhid", all.x=TRUE)
	d4$insecticide_used <- d4$insecticide_used %in% TRUE
	d4$fungicide_used <- d4$hhid %in% pesticide("Fungicide")$hhid
	d4$lime_used <- d4$hhid %in% pesticide("Lime")$hhid

	practice <- r3c[(r3c$cons1 == "yes") & !(r3c$cons3 %in% "no"), ]
	practice <- tapply(tolower(gsub("/", " or ", practice$practice)), practice$hhid, \(i) paste(unique(i), collapse=";"))
	d9 <- data.frame(hhid=names(practice), management_practices=as.vector(practice))
	d4 <- merge(d4, d9, by="hhid", all.x=TRUE)
	d4$management_practices[is.na(d4$management_practices)] <- "none"

	# main season crops, from 2004 to 2008 (Ethiopian calendar)
	r <- r3e[(r3e$hists == "main/Meher") & !is.na(r3e$hist2), ]
	r <- r[order(r$hhid, r$histy), ]
	crop <- trimws(gsub("\\?|\\.", "", r$hist2))
	crop <- carobiner::replace_values(crop, c("Maize (not green)", oldcrop), c("maize", newcrop), must_have=FALSE)
	crop <- tapply(tolower(crop), r$hhid, \(i) paste(i, collapse=";"))
	d10 <- data.frame(hhid=names(crop), crop_rotation=as.vector(crop))
	d4 <- merge(d4, d10, by="hhid", all.x=TRUE)

	# the selected field is plot 1 in the Meher season
	names(d4)[names(d4) == "variety"] <- "focal_variety"
	d4$season <- "meher"
	d4$plot_id <- "1"
	d4$crop <- "maize"
	d <- merge(d, d4, by=c("season", "hhid", "plot_id", "crop"), all.x=TRUE)
	d$variety <- ifelse(is.na(d$focal_variety), d$variety, d$focal_variety)
	d$focal_variety <- NULL

	# from the field to 1 ha
	v <- c("fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "S_fertilizer", "OM_amount")
	d[v] <- d[v] / d$field_size
	d[v][d$fertilizer_used %in% FALSE, 1:5] <- 0
	d$OM_amount[d$OM_used %in% FALSE] <- 0
	d$seed_rate <- d$seed_amount / d$field_size
	d$seed_amount <- NULL

	d$trial_id <- d$hhid
	d$country <- "Ethiopia"
	d$adm1 <- "Oromia"
	d$adm2 <- carobiner::replace_values(d$adm2, "West shewa", "West Shewa")
	d$adm3 <- carobiner::replace_values(d$adm3, "Gobu sayo", "Gobu Sayo")
	d$adm2[d$adm3 == "Bako Tibe"] <- "West Shewa"
	d$location <- gsub("Tullu Sangota", "Tulu Sangota", d$location)

	geo <- data.frame(
		adm3 = c("Gobu Sayo", "Gobu Sayo", "Gobu Sayo", "Bako Tibe", "Bako Tibe", "Bako Tibe", "Kersa", "Kersa", "Omo Nada", "Omo Nada"),
		location = c("Gambela Tare", "Ongobo Bakanisa", "Sombo Kejo", "Bari abbo", "Saden Kite", "cheka dimtu", "Babo", "Tikur Balto", "Goro Seden", "Soyoadami"),
		longitude = c(37.0167, 36.9925, 36.9820, 37.08, 37.14, 37.0333, 37.0158, 37.244861, 37.210083, 37.1940),
		latitude = c(9.0667, 9.0992, 9.1700, 9.12, 9.12, 9.0667, 7.7197, 7.669250, 7.67665, 7.7260),
		geo_uncertainty = NA,
		geo_source = "Google Maps"
	)
	geo1 <- data.frame(
		adm3 = c("Kersa", "Omo Nada", "Sekoru", "Tiro Afeta", "Bako Tibe"),
		longitude = c(37.0021, 37.2238, 37.4460, 37.2628, 37.1510),
		latitude = c(7.7676, 7.5385, 8.0053, 7.9720, 9.0841),
		geo_uncertainty = c(25576, 29464, 44137, 25579, 18615),
		geo_source = "GADM 4.1, adm3"
	)
	kebele <- unique(d[, c("adm3", "location")])
	kebele <- kebele[!(paste(kebele$adm3, kebele$location) %in% paste(geo$adm3, geo$location)), ]
	geo <- rbind(geo, merge(kebele, geo1, by="adm3")[, names(geo)])
	d <- merge(d, geo, by=c("adm3", "location"), all.x=TRUE)
	d$geo_from_source <- FALSE

	d$is_survey <- TRUE
	d$on_farm <- TRUE
	d$planting_date[is.na(d$planting_date)] <- "2016"

	part <- c(maize="grain", teff="grain", wheat="grain", "durum wheat"="grain", barley="grain", sorghum="grain", "finger millet"="grain",
		niger="seed", pea="seed", "faba bean"="seed", chickpea="seed", "common bean"="seed", soybean="seed", rapeseed="seed", flax="seed",
		lupin="seed", legume="seed", coffee="seed", pepper="fruit", tomato="fruit", mango="fruit", avocado="fruit", banana="fruit", papaya="fruit",
		potato="tubers", sweetpotato="roots", taro="roots", anchote="roots", onion="bulbs", garlic="bulbs", cabbage="leaves", kale="leaves",
		khat="leaves", gesho="leaves", sugarcane="stems", enset="stems")
	d$yield_part <- part[d$crop]

	# crop cuts of 2015; these fields are also in three other datasets
	f4 <- ff[basename(ff) == "ET_BAko agronomy data_2015_02Jun17 (Blurred).xlsx"]
	f5 <- ff[basename(ff) == "ET_Baseline_CSA_2015_02Jun17 (Blurred).xlsx"]
	f6 <- ff[basename(ff) == "ET_Baseline_EIAR_2015 (Blurred).xlsx"]
	r4 <- carobiner::read.excel(f4, sheet="Raw_Data", na=c("", "n/a", "."))
	r5 <- carobiner::read.excel(f5, sheet="Revised_data", na=c("", "."))
	r6 <- carobiner::read.excel(f6, sheet="Revised_data", na=c("", "n/a", "."))
	names(r6) <- trimws(names(r6))
	r4 <- r4[!is.na(r4$`plot ID`), ]
	r5$id <- 1:nrow(r5)
	r6$id <- 1:nrow(r6)
	r6 <- r6[r6$`Name of variety` != "No maize in the radius", ]

	cuts <- rbind(
		data.frame(
			hhid = paste0("Bako_", r4$`plot ID`),
			latitude = r4$Latitude,
			longitude = r4$Longitude,
			variety = r4$`Type of Variety`,
			field_size = r4$`Farm size (ha)`,
			plant_density = r4$`Average Number of crop stand /16m2` * 625,
			yield = r4$`Average yield kg/ha or (Q1+Q2)/2`,
			duplicate_of = "hdl_11529_10548214"
		),
		data.frame(
			hhid = paste0("CSA_", r5$id),
			latitude = r5$latitude,
			longitude = r5$longitude,
			variety = r5$`Name of variety`,
			field_size = r5$`Field area (ha)`,
			plant_density = r5$`Number of crop stands /16m2` * 625,
			# from cob to grain weight, as in 10548216
			yield = r5$`Moisture adjusted grain  yield (kg /ha)` * 0.81,
			duplicate_of = "hdl_11529_10548216"
		),
		data.frame(
			hhid = paste0("EIAR_", r6$id),
			latitude = r6$Latitude,
			longitude = r6$Longitude,
			variety = r6$`Name of variety`,
			field_size = r6$`Field_area (ha)`,
			plant_density = rowMeans(sapply(r6[c("Quadrats[1]-Crop stand count", "Quadrats[2]-crop stand count", "Quadrats[3]/num_stands")], as.numeric), na.rm=TRUE) * 625,
			yield = rowMeans(sapply(r6[c("Quadrant(1)-Grain yield kg/ha", "Quadrant(2)-Grain yield kg/ha", "Quadrant(3)-Grain yield kg/ha")], as.numeric), na.rm=TRUE),
			duplicate_of = "hdl_11529_10548215"
		)
	)
	cuts$yield[is.nan(cuts$yield)] <- NA
	# errors in the sample weights that are corrected in 10548215
	cuts$yield[cuts$hhid %in% c("EIAR_106", "EIAR_178", "EIAR_184")] <- NA
	cuts$field_size[cuts$field_size == 0] <- NA
	cuts$variety <- trimws(cuts$variety)
	cuts$trial_id <- cuts$hhid
	cuts$country <- "Ethiopia"
	cuts$crop <- "maize"
	cuts$yield_part <- "grain"
	cuts$yield_isfresh <- TRUE
	cuts$crop_cut <- TRUE
	cuts$plot_area <- 16
	cuts$on_farm <- TRUE
	cuts$is_survey <- TRUE
	cuts$harvest_date <- "2015"
	cuts$geo_from_source <- TRUE
	cuts$geo_uncertainty <- ifelse(grepl("Bako", cuts$hhid), 78000, 7800) # rounded to 1 or 0.1 degrees
	d <- carobiner::bindr(d, cuts)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
