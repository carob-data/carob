# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# erosion_control: structures to control erosion on the plot (as in the TAMASA surveys, hdl:11529/10548039)

carob_script <- function(path) {

"
Pathways to sustainable intensification in Eastern and Southern Africa - Tanzania 2015

The Adoption Pathways project was part of a portfolio of projects that has contributed to the broader theme of sustainable intensification research led by the International Maize and Wheat Improvement Center (CIMMYT) and made possible by the contribution of several teams from national and international research groups brought together by funding from the Australian Centre for International Agricultural Research (ACIAR). The project was undertaken in the five Eastern and Southern African countries of Ethiopia, Kenya, Malawi, Mozambique and Tanzania. This file is the Tanzania 2015 plot-level crop production module.
"

issues <- "
	There is no information on location, not even the region or district.
	The names and labels of the fertilizer variables contradict each other (planting or top-dressing). The products are unknown.
	In 14 percent of the crops the plot harvests do not add up to the household harvest in Module 3 Part B; no values were changed.
	Prices are per kg, per bag or for the whole sale. crop_price is only given for 50 to 5000 TSh.
"

notes <- "
	One record for each crop on a sub-plot in a season (short rains 2014/15 or long rains 2015).
	hhid is the household code of the panel; this is the third wave (panel 3).
	Areas were converted from acres to ha.
	The harvest is the dry harvest in kg. For roots, vegetables and fruits it is the fresh and dry harvest.
	Green maize and green beans are not included, as in the household harvest of Module 3 Part B.
	Yield is the harvest divided by the area of the sub-plot and the share of the crop in that area.
	Yield is NA if the share of an intercrop is not known or zero.
	Harvests of zero were set to NA.
	Yields below 10 kg/ha, and above 15 t/ha (cereals), 5 t/ha (legumes, oilseeds) and 60 t/ha (other crops), were set to NA.
	N, P and K are zero without fertilizer, and NA for the plots with fertilizer.
	Seed rates are only given for grain crops, because seed is in kg or in number. Rates above 250 kg/ha were set to NA.
	Fertilizer above 1000 and manure above 100000 kg/ha were set to NA.
	insecticide_used is the use of pesticides other than herbicides.
	Labour is persons times days, for land preparation, weeding, harvesting and threshing on the sub-plot, for all its crops.
	Labour of more than 365 days was set to NA. The hours per day were not used because many are totals.
	The distance to the field was computed from walking minutes, at 5 km/h. market_timeto is in minutes, to the main market.
	previous_crop is the main crop in 2013/14.
	Minimum tillage is as reported by the farmer, also for plots that were ploughed.
	The crops 'bale', 'trees' and 'fruit trees' were removed.
	The animals of the household are in the long format (hhid, animal, heads).
	The file 'Module 3 Part B Utilization of crops harvested - BLURRED.sav' is a copy of the plot data.
	NOT PROCESSED: soil depth classes, costs, credit, assets, income, food, shocks, decision making, time use.
	MISSING: moisture of the harvest, planting and harvest dates, age and sex of the household head.
"

	uri <- "hdl:11529/11128"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=3,
		data_organization = "CIMMYT;EIAR;SUA;EGERTON;EMU",
		publication = NA,
		project = "Adoption Pathways",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 75
	)

	r_plot <- haven::read_sav(ff[grepl("^Module 3 Part A1.*Plot level", basename(ff))])
	r_hh <- haven::read_sav(ff[grepl("^Module 2 Part A.*BLURRED 2.sav$", basename(ff))])
	r_infra <- haven::read_dta(ff[grepl("^Module 2 Part C", basename(ff))])
	r_price <- haven::read_dta(ff[grepl("^Module 3 Part B,C,D", basename(ff))])
	r_animal <- haven::read_dta(ff[grepl("^Module 11 PART A", basename(ff))])

	crop_labels <- attr(r_plot$cropgrwn1, "labels")
	previous_labels <- attr(r_plot$prevcrpgrwn16, "labels")
	price_labels <- attr(r_price$cropgrwn, "labels")
	varieties <- attr(r_plot$cropvar1, "labels")
	r <- as.data.frame(haven::zap_labels(r_plot))
	r[r == -99 | r == -88 | r == -77] <- NA

	crop_names <- c("maize"="maize", "haricot bean"="common bean", "common bean"="common bean", "soyabean"="soybean", "soybean"="soybean", "pigeonpea"="pigeon pea", "pigeon pea"="pigeon pea",
		"groundnut"="groundnut", "cowpea"="cowpea", "wheat"="wheat", "barley"="barley", "sorghum"="sorghum", "finger millet"="finger millet", "pearl millet"="pearl millet",
		"rice"="rice", "desi chickpea"="chickpea", "chickpea"="chickpea", "field pea"="pea", "sunflower"="sunflower", "sesame"="sesame", "sesame (simsim)"="sesame", "linseed"="linseed",
		"cassava"="cassava", "sweet potato"="sweetpotato", "onion"="onion", "pepper"="chili pepper", "tomato"="tomato", "banana"="banana", "orange"="orange", "mango"="mango",
		"greengram"="mung bean", "cotton"="cotton", "yams"="yam", "cardamon"="cardamom", "cocoa"="cocoa", "sugarcane"="sugarcane", "sugar cane"="sugarcane", "pineapple"="pineapple",
		"watermelon"="watermelon", "local vegetables"="vegetable", "pumpkin"="pumpkin", "capsicum"="chili pepper", "gabbage"="cabbage", "cabbage"="cabbage",
		# other crops, as text
		"african egg plant"="african eggplant", "nyanya chungu"="african eggplant", "coconut tree"="coconut", "coconut trees"="coconut", "coconut"="coconut", "ngano"="wheat",
		"ngwala"="lablab", "ngwara"="lablab", "pinapple"="pineapple", "rosera"="roselle", "soya lishe"="soybean", "tobacco"="tobacco", "beans"="common bean")

	stress <- c("pests", "disease", "excess water", "drought", "frost", "hail")
	stress[c(100, 102)] <- c("farm animals", "other")
	stresses <- cbind(stress[ifelse(r$stress1 == 0, NA, r$stress1)], stress[ifelse(r$stress2 == 0, NA, r$stress2)])
	stresses <- apply(stresses, 1, function(i) paste(sort(unique(i)), collapse=";"))
	stresses[stresses == ""] <- ifelse(r$stressincde[stresses == ""] == 0, "none", NA)

	control <- c("terraces", NA, "grass strips", "trees", NA, "soil bunds", "stone bunds", "box ridges")
	controls <- sapply(r[, c("soilwtrcnsrv1", "soilwtrcnsrv2", "soilwtrcnsrv3")], function(i) control[i])
	controls <- apply(controls, 1, function(i) paste(sort(unique(i)), collapse=";"))
	controls[controls == ""] <- ifelse(r$soilwtrcnsrv1[controls == ""] == 11, "none", NA)

	# number of persons (a41a) and days (ba41a) for land preparation, weeding (W), and harvesting and threshing of three crops
	activity <- c("", "W", "H", "T", "HH", "HT", "PH", "PT")
	family <- paste0(rep(activity, each=3), "a41", c("a", "b", "c"))
	hired <- paste0(rep(activity, each=2), "a42", c("a", "b"))
	family_days <- r[, family] * r[, gsub("a41", "ba41", family)]
	hired_days <- r[, hired] * r[, gsub("a42", "ba42", hired)]

	no_herbicide <- r$herbtype == 4 | (r$herbtype == 99 & tolower(trimws(r$otherherbtype)) %in% c("", "0", "none"))
	fertilizer <- r$amtplant + r$amttopdr
	area <- ifelse(r$subpltsize == 0, NA, r$subpltsize * 0.404686)

	p <- data.frame(
		hhid = as.character(r$hhldid),
		plot_id = paste0(r$plotcode, "-", r$subplot),
		season = c("short rains", "long rains")[r$season],
		planting_date = c("2014", "2015")[r$season],
		farmland_owned = r$totlandowned * 0.404686,
		field_size = area,
		field_distance = r$plotdist / 60 * 5,
		land_tenure = c("owned", "rented in", "rented out", "borrowed in", "borrowed out")[r$subplotenure],
		land_ownedby = c("household head", "spouse", "head and spouse", "other household member", "other")[ifelse(r$subpltownhh == 99, 5, r$subpltownhh)],
		intercropped = r$intercrp == 1,
		previous_crop = crop_names[tolower(names(previous_labels)[match(r$prevcrpgrwn16, previous_labels)])],
		residue_prevcrop_used = r$crpresidue == 1,
		previous_crop_residue_perc = ifelse(r$crpresidue == 0, 0, r$crpredfrm),
		planting_method = c("line sowing", "broadcasting", "line sowing;broadcasting")[r$planmthod],
		soil_quality = c("good", "medium", "low")[r$soilfert],
		soil_color = c("black", "brown", "red", "grey")[r$soiltype],
		land_form = c("gentle slope", "medium slope", "steep slope")[r$soilslpe],
		erosion_control = controls,
		land_prep_method = ifelse(r$nomitilbfre == 1, "minimum tillage", "conventional"),
		land_prep_traction = c("animal", "tractor", "manual")[r$plowmethod],
		land_prep_times = as.integer(ifelse(r$plowfreq > 10, NA, r$plowfreq)),
		irrigated = r$irrigation == 1,
		weeding_times = as.integer(ifelse(r$weedfreq > 10, NA, r$weedfreq)),
		herbicide_used = !no_herbicide,
		herbicide_product = ifelse(no_herbicide, "none", ifelse(r$herbtype == 1, "glyphosate", ifelse(r$herbtype == 3, "acetochlor",
			ifelse(grepl("d", tolower(r$otherherbtype)) & grepl("4|two", tolower(r$otherherbtype)), "2,4-D", "unknown")))),
		insecticide_used = r$amtpest > 0,
		fertilizer_used = fertilizer > 0,
		fertilizer_type = ifelse(fertilizer > 0, "unknown", "none"),
		fertilizer_amount = fertilizer / area,
		N_fertilizer = ifelse(fertilizer > 0, NA, 0),
		P_fertilizer = ifelse(fertilizer > 0, NA, 0),
		K_fertilizer = ifelse(fertilizer > 0, NA, 0),
		OM_used = r$modemanapp != 4 | r$compapp == 1,
		OM_type = ifelse(r$modemanapp != 4, ifelse(r$compapp == 1, "animal dung;compost", "animal dung"), ifelse(r$compapp == 1, "compost", "none")),
		OM_amount = ifelse(r$modemanapp == 4 & r$compapp == 0, 0, ifelse(r$compapp == 1, NA, rowSums(r[, c("ownmanr", "bghtmanr")], na.rm=TRUE) / area)),
		stress = stresses,
		plot_labour_hh = ifelse(is.na(r$a41b), NA, rowSums(family_days, na.rm=TRUE)),
		plot_labour_hired = ifelse(is.na(r$a42a), NA, rowSums(hired_days, na.rm=TRUE))
	)
	p$fertilizer_amount[which(p$fertilizer_amount > 1000)] <- NA
	# manure was used, but no amount is given
	p$OM_amount[which(p$OM_amount > 100000 | (p$OM_used & p$OM_amount == 0))] <- NA
	p$plot_labour_hh[which(p$plot_labour_hh > 365)] <- NA
	p$plot_labour_hired[which(p$plot_labour_hired > 365)] <- NA

	# up to three crops on a plot
	x <- lapply(1:3, function(i) data.frame(p,
		label = tolower(names(crop_labels)[match(r[[paste0("cropgrwn", i)]], crop_labels)]),
		other = tolower(trimws(r[[paste0("othcropgrwn", i)]])),
		variety_code = r[[paste0("cropvar", i)]],
		variety_other = if (i == 1) trimws(r$othcropvar1) else "",
		share = r[[paste0("areashare", i)]],
		dry = r[[paste0("amtdry", i)]],
		fresh = r[[paste0("amtfresh", i)]],
		seed_own = r[[paste0("nobghtseed", i)]],
		seed_bought = r[[paste0("bghtseed", i)]],
		source = r[[paste0("mnsrcseed", i)]]
	))
	x <- do.call(rbind, x)
	x$crop <- crop_names[ifelse(x$label %in% names(crop_names), x$label, x$other)]
	x <- x[!is.na(x$crop), ]

	key <- c("hhid", "plot_id", "season")
	mixed <- split(x$crop, do.call(paste, x[key]))
	x$intercrops <- mapply(function(all, crop) paste(sort(setdiff(all, crop)), collapse=";"), mixed[do.call(paste, x[key])], x$crop)
	x$intercropped <- x$intercropped | x$intercrops != ""
	x$intercrops[x$intercrops == ""] <- ifelse(x$intercropped[x$intercrops == ""], NA, "none")

	## yield
	cereals <- c("maize", "wheat", "barley", "sorghum", "finger millet", "pearl millet", "rice")
	legumes_oilseeds <- c("common bean", "soybean", "pigeon pea", "groundnut", "cowpea", "chickpea", "pea", "sunflower", "sesame", "linseed", "mung bean", "lablab")
	dry_crops <- c(cereals, legumes_oilseeds, "cardamom", "cocoa", "coconut", "cotton", "tobacco")
	x$share[is.na(x$share) & !x$intercropped] <- 100
	x$area <- x$field_size * ifelse(x$share > 0, x$share, NA) / 100
	x$yield <- ifelse(x$crop %in% dry_crops, x$dry, rowSums(x[, c("dry", "fresh")], na.rm=TRUE)) / x$area
	maxyield <- ifelse(x$crop %in% cereals, 15000, ifelse(x$crop %in% legumes_oilseeds, 5000, 60000))
	x$yield[which(x$yield < 10 | x$yield > maxyield)] <- NA
	x$yield_isfresh <- TRUE
	x$yield_part <- ifelse(x$crop %in% cereals, "grain", ifelse(x$crop %in% c(legumes_oilseeds, "cardamom", "cocoa", "coconut", "cotton"), "seed", "fruit"))
	x$yield_part[x$crop %in% c("cassava", "sweetpotato")] <- "roots"
	x$yield_part[x$crop == "yam"] <- "tubers"
	x$yield_part[x$crop == "onion"] <- "bulbs"
	x$yield_part[x$crop %in% c("cabbage", "vegetable", "tobacco", "roselle")] <- "leaves"
	x$yield_part[x$crop == "sugarcane"] <- "stems"

	## seed
	seed <- rowSums(x[, c("seed_own", "seed_bought")], na.rm=TRUE)
	x$seed_rate <- ifelse(seed > 0 & x$crop %in% c(cereals, legumes_oilseeds), seed / x$area, NA)
	x$seed_rate[which(x$seed_rate > 250)] <- NA
	sources <- c("own production", "gift from family or neighbour", "other farmer", "on-farm trial", "demonstration plot", "cooperative", "local seed producer", "trader", "agro-dealer", "seed company", "NGO")
	sources[c(100:102, 104, 105)] <- c("government", "trader", "seed company", "research centre", "other")
	x$seed_source <- sources[x$source]

	## varieties
	x$variety_type <- ifelse(x$variety_code %in% 92, "local", ifelse(x$variety_code %in% 97, "improved", NA))
	x$variety <- names(varieties)[match(x$variety_code, varieties)]
	x$variety[x$variety_code %in% 92:99] <- NA
	i <- which(x$variety_code == 99)
	x$variety[i] <- x$variety_other[i]
	low <- tolower(x$variety)
	x$variety[low %in% c("", "88", "yellow cornes", "soya")] <- NA
	x$variety[grepl("^pioner|^pioneer", low)] <- "PHB 3253"
	x$variety[low %in% c("pioner", "pioneer")] <- "Pioneer"
	x$variety[grepl("^zam", low)] <- "Zamseed"
	x$variety[grepl("^zam.*606|^sam.*606", low)] <- "ZMS 606"
	x$variety[grepl("^samseed", low)] <- "Zamseed"
	x$variety[grepl("^sc 403", low)] <- "SC 403"
	x$variety[low %in% "dk 513, stuka and simba"] <- "DK 513;Situka M-1;Simba"
	x$variety[low %in% "sidiko and dk"] <- "SeedCo;DK"

	x <- x[, !(names(x) %in% c("label", "other", "variety_code", "variety_other", "share", "dry", "fresh", "seed_own", "seed_bought", "source", "area"))]

	## prices, shilling per kg
	price <- data.frame(
		hhid = as.character(r_price$hhldid),
		crop = crop_names[tolower(names(price_labels)[match(r_price$cropgrwn, price_labels)])],
		season = c("long rains", "short rains")[r_price$season2],
		crop_price = as.numeric(r_price$M3C8),
		currency = "TZS"
	)
	price <- price[which(price$crop_price >= 50 & price$crop_price <= 5000 & !is.na(price$crop)), ]
	price <- aggregate(price[, "crop_price", drop=FALSE], price[, c("hhid", "crop", "season", "currency")], mean)

	## household
	r_hh <- as.data.frame(haven::zap_labels(r_hh))
	hh <- data.frame(
		hhid = as.character(r_hh$hhldid),
		hh_size = r_hh$MALE_15ORMORE + r_hh$FEM_15ORMORE + r_hh$CHILDREN,
		education_years = r_hh$hhheducation
	)
	hh <- hh[!is.na(hh$hhid), ]
	infra <- data.frame(hhid=as.character(r_infra$hhldid), market_timeto=as.numeric(r_infra$dstmnmkt))

	d <- merge(x, hh, by="hhid", all.x=TRUE)
	d <- merge(d, infra, by="hhid", all.x=TRUE)
	d <- merge(d, price, by=c("hhid", "crop", "season"), all.x=TRUE)
	d$trial_id <- d$hhid
	d$country <- "Tanzania"
	d$longitude <- d$latitude <- as.numeric(NA)
	d$geo_from_source <- FALSE
	d$is_survey <- TRUE
	d$on_farm <- TRUE

	## livestock
	animals <- c(rep("cattle", 6), "goat;sheep", "pig", "donkey", "horse", "mule", "poultry")
	r_animal <- as.data.frame(haven::zap_labels(r_animal))
	long <- data.frame(hhid=as.character(r_animal$hhldid), animal=animals[r_animal$LIV_ASSET], heads=r_animal$totno)
	# the answers of the main respondent
	long <- long[which(r_animal$Respondent_type == 1 & long$heads > 0 & !is.na(long$animal) & long$hhid %in% d$hhid), ]
	long <- aggregate(long[, "heads", drop=FALSE], long[, c("hhid", "animal")], sum)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
